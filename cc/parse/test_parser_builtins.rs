//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parser unit tests: builtins, attributes, and statement expressions
//

#![allow(clippy::approx_constant)]

use super::test_parser::{
    check_name, first_statement, first_statement_of, parse_expr, parse_expr_under,
    parse_expr_with_vars, parse_tu, with_statement_expr,
};
use super::test_parser_stmts::parse_decl;
use crate::float::IntegralRounding;
use crate::parse::ast::{
    BinaryOp, Expr, ExprKind, ExternalDecl, InlineLibraryFn, MathErrno, MemoryFn, Stmt,
};
use crate::parse::parser::Parser;
use crate::strings::StringTable;
use crate::symbol::SymbolTable;
use crate::target::Target;
use crate::token::lexer::Tokenizer;
use crate::types::{TypeKind, TypeModifiers, TypeTable};

/// C17 6.5.2.3p3/p4: `s.m` and `p->m` have the *so-qualified* version of the
/// member's type -- the member's type plus the qualifiers of the object.
///
/// The parser is where that type is formed, and it took the member's declared
/// type unchanged: a member of a `volatile` object read as an ordinary `int`
/// (so DCE deleted the load) and a member of a `const` object was assignable.
#[test]
fn test_a_member_access_is_qualified_by_the_object() {
    let quals = |src: &str, decls: &str| -> TypeModifiers {
        let code = format!("struct S {{ int a; }};\nstruct N {{ struct S in; }};\n{decls}\nvoid t(void) {{ {src}; }}");
        let (tu, types, _, _) = parse_tu(&code).unwrap();
        let Stmt::Expr(expr) = first_statement(&tu) else {
            panic!("{src}: expected an expression statement");
        };
        types.qualifiers(expr.typ.expect("a typed expression"))
    };
    const NONE: TypeModifiers = TypeModifiers::empty();

    // The object's qualifiers, in each spelling that reaches a member.
    assert_eq!(
        quals("vs.a", "volatile struct S vs;"),
        TypeModifiers::VOLATILE
    );
    assert_eq!(quals("cs.a", "const struct S cs;"), TypeModifiers::CONST);
    assert_eq!(
        quals("cvs.a", "const volatile struct S cvs;"),
        TypeModifiers::CONST | TypeModifiers::VOLATILE
    );
    assert_eq!(
        quals("vsa[1].a", "volatile struct S vsa[2];"),
        TypeModifiers::VOLATILE
    );
    assert_eq!(
        quals("vn.in.a", "volatile struct N vn;"),
        TypeModifiers::VOLATILE,
        "the intermediate member is qualified too, and carries it downward"
    );
    assert_eq!(
        quals("vt.a", "typedef volatile struct S VS; VS vt;"),
        TypeModifiers::VOLATILE
    );

    // `->` takes them from the *pointee*, which is the object it names.
    assert_eq!(
        quals("vp->a", "volatile struct S *vp;"),
        TypeModifiers::VOLATILE
    );
    assert_eq!(
        quals("qp->a", "struct S *volatile qp;"),
        NONE,
        "`struct S *volatile` qualifies the pointer, not what it points at"
    );

    // `_Atomic` does not travel: there is no atomic access to one member of an
    // atomic object, and gcc does not pretend otherwise.
    assert_eq!(quals("as.a", "_Atomic struct S as;"), NONE);

    // An unqualified object leaves the member's declared type alone -- and a
    // qualifier on the *member* still reaches the access, which is the
    // direction that always worked.
    assert_eq!(quals("s.a", "struct S s;"), NONE);
    assert_eq!(
        quals("vm.v", "struct M { volatile int v; }; struct M vm;"),
        TypeModifiers::VOLATILE
    );
}

/// C17 6.3.2.1p2: converting an lvalue to a value drops the qualifiers, so an
/// arithmetic result is never qualified.
///
/// `common_type` and `integer_promote` answer with one of the operands' own
/// type ids, so `volatile int + int` came out `volatile int` -- a qualifier on
/// the type of a value, which nothing may read as "this expression touched a
/// volatile object".
#[test]
fn test_an_arithmetic_result_is_unqualified() {
    let quals = |src: &str| -> TypeModifiers {
        let code = format!(
            "struct S {{ int a; long l; }};\nvolatile struct S vs;\nvolatile int vi;\n\
             void t(void) {{ {src}; }}"
        );
        let (tu, types, _, _) = parse_tu(&code).unwrap();
        let Stmt::Expr(expr) = first_statement(&tu) else {
            panic!("{src}: expected an expression statement");
        };
        types.qualifiers(expr.typ.expect("a typed expression"))
    };
    const NONE: TypeModifiers = TypeModifiers::empty();

    // The usual arithmetic conversions, a shift (whose result is the promoted
    // *left* operand's type), and a unary operator.
    assert_eq!(quals("vs.a + 1"), NONE);
    assert_eq!(quals("1 + vs.a"), NONE);
    assert_eq!(quals("vs.l * vs.a"), NONE);
    assert_eq!(quals("vi | 1"), NONE);
    assert_eq!(quals("vs.a << 1"), NONE);
    assert_eq!(quals("-vs.a"), NONE);
    assert_eq!(quals("~vi"), NONE);
    assert_eq!(quals("1 ? vs.a : 0"), NONE);

    // The lvalue itself keeps them: that is the whole point of the rule above,
    // and the assignment check and the volatile marker both read it.
    assert_eq!(quals("vs.a"), TypeModifiers::VOLATILE);
}

// Library builtins: abs, fabs, creal, conj, ... as checked calls

/// The in-place call `expr` is, as (function, arguments), or a panic naming
/// `src` and what it was instead.
fn inline_call_args<'e>(src: &str, expr: &'e Expr) -> (InlineLibraryFn, &'e [Expr]) {
    match &expr.kind {
        ExprKind::InlineLibraryCall { func, args, .. } => (*func, args),
        other => panic!("{src}: expected an InlineLibraryCall, got {other:?}"),
    }
}

/// The in-place call of one argument `expr` is, as (function, argument).
fn inline_call<'e>(src: &str, expr: &'e Expr) -> (InlineLibraryFn, &'e Expr) {
    match inline_call_args(src, expr) {
        (func, [arg]) => (func, arg),
        (func, args) => panic!("{src}: {func:?} has {} arguments", args.len()),
    }
}

/// Each integer magnitude, bare or reserved, is computed in place at the
/// function's own type, with the argument converted to it as the prototype
/// would.
#[test]
fn test_int_abs_builtins() {
    // The spelling, the type it answers, and whether an `int` argument is
    // converted to reach it.
    type Want = fn(&TypeTable) -> crate::types::TypeId;
    let cases: &[(&str, Want, bool)] = &[
        ("abs(i)", |t| t.int_id, false),
        ("__builtin_abs(i)", |t| t.int_id, false),
        ("labs(i)", |t| t.long_id, true),
        ("__builtin_labs(i)", |t| t.long_id, true),
        ("llabs(i)", |t| t.longlong_id, true),
        ("__builtin_llabs(i)", |t| t.longlong_id, true),
        ("imaxabs(i)", |t| t.long_id, true),
        ("__builtin_imaxabs(i)", |t| t.long_id, true),
    ];
    for (src, want, converted) in cases {
        let (expr, types, _, _) = parse_expr_with_vars(src, &["i"]).unwrap();
        assert_eq!(expr.typ, Some(want(&types)), "{src}");
        let (func, arg) = inline_call(src, &expr);
        assert_eq!(func, InlineLibraryFn::IntAbs, "{src}");
        assert_eq!(arg.typ, Some(want(&types)), "{src}");
        assert_eq!(
            matches!(arg.kind, ExprKind::Cast { .. }),
            *converted,
            "{src}"
        );
    }
}

/// `fabs`, `fabsf` and `fabsl` are all computed in place, each at its own
/// type.
#[test]
fn test_fabs_builtins() {
    let (expr, types, _, _) = parse_expr_with_vars("fabs(i)", &["i"]).unwrap();
    let (func, arg) = inline_call("fabs(i)", &expr);
    assert_eq!(func, InlineLibraryFn::Fabs);
    assert_eq!(expr.typ, Some(types.double_id));
    assert_eq!(arg.typ, Some(types.double_id), "the int converts to double");

    let (expr, types, _, _) = parse_expr_with_vars("__builtin_fabsf(i)", &["i"]).unwrap();
    let (func, _) = inline_call("__builtin_fabsf(i)", &expr);
    assert_eq!(func, InlineLibraryFn::Fabs);
    assert_eq!(expr.typ, Some(types.float_id));

    let (expr, types, _, _) = parse_expr_with_vars("fabsl(i)", &["i"]).unwrap();
    let (func, arg) = inline_call("fabsl(i)", &expr);
    assert_eq!(func, InlineLibraryFn::Fabs);
    assert_eq!(expr.typ, Some(types.longdouble_id));
    assert_eq!(
        arg.typ,
        Some(types.longdouble_id),
        "the int converts to long double"
    );
}

/// `copysign`, `copysignf` and `copysignl`, bare or reserved, are computed in
/// place at their own type, each of the two arguments converted to it.
#[test]
fn test_copysign_builtins() {
    type Want = fn(&TypeTable) -> crate::types::TypeId;
    let cases: &[(&str, Want)] = &[
        ("copysign(i, f)", |t| t.double_id),
        ("__builtin_copysign(i, f)", |t| t.double_id),
        ("copysignf(i, f)", |t| t.float_id),
        ("__builtin_copysignf(i, f)", |t| t.float_id),
        ("copysignl(i, f)", |t| t.longdouble_id),
        ("__builtin_copysignl(i, f)", |t| t.longdouble_id),
    ];
    for (src, want) in cases {
        let (expr, types, _, _) = parse_expr_with_vars(src, &["i", "f"]).unwrap();
        assert_eq!(expr.typ, Some(want(&types)), "{src}");
        let (func, args) = inline_call_args(src, &expr);
        assert_eq!(func, InlineLibraryFn::CopySign, "{src}");
        assert_eq!(args.len(), 2, "{src}");
        for arg in args {
            assert_eq!(arg.typ, Some(want(&types)), "{src}: an argument");
        }
    }
}

/// `sqrt`, `sqrtf` and `sqrtl`, bare or reserved, are computed in place at
/// their own type, reporting a domain error through `errno` by default, and
/// carry the library name a call path needs.
#[test]
fn test_sqrt_builtins() {
    type Want = fn(&TypeTable) -> crate::types::TypeId;
    let cases: &[(&str, Want, &str)] = &[
        ("sqrt(i)", |t| t.double_id, "sqrt"),
        ("__builtin_sqrt(i)", |t| t.double_id, "sqrt"),
        ("sqrtf(i)", |t| t.float_id, "sqrtf"),
        ("__builtin_sqrtf(i)", |t| t.float_id, "sqrtf"),
        ("sqrtl(i)", |t| t.longdouble_id, "sqrtl"),
        ("__builtin_sqrtl(i)", |t| t.longdouble_id, "sqrtl"),
    ];
    for (src, want, callee) in cases {
        let (expr, types, strings, _) = parse_expr_with_vars(src, &["i"]).unwrap();
        assert_eq!(expr.typ, Some(want(&types)), "{src}");
        let (func, arg) = inline_call(src, &expr);
        assert_eq!(func, InlineLibraryFn::Sqrt(MathErrno::Set), "{src}");
        assert_eq!(arg.typ, Some(want(&types)), "{src}: the int converts");
        let ExprKind::InlineLibraryCall { name, .. } = expr.kind else {
            unreachable!()
        };
        check_name(&strings, name, callee);
    }
}

/// `-fno-math-errno` drops the domain-error path; `-O0` calls the library
/// for a bare spelling, and for any spelling that must still set `errno`,
/// as gcc does.
#[test]
fn test_sqrt_follows_the_library_call_policy() {
    use super::LibraryCallPolicy;
    let no_errno = LibraryCallPolicy {
        optimizing: true,
        math_errno: false,
    };
    let (expr, _, _, _) = parse_expr_under("sqrt(i)", &["i"], no_errno).unwrap();
    let (func, _) = inline_call("sqrt(i)", &expr);
    assert_eq!(func, InlineLibraryFn::Sqrt(MathErrno::Ignored));

    let is_call = |e: &Expr| matches!(e.kind, ExprKind::Call { .. });
    let o0 = |math_errno| LibraryCallPolicy {
        optimizing: false,
        math_errno,
    };
    for (src, math_errno, called) in [
        ("sqrt(i)", true, true),
        ("__builtin_sqrt(i)", true, true),
        ("sqrt(i)", false, true),
        ("__builtin_sqrt(i)", false, false),
        ("fabs(i)", true, false),
        ("copysign(i, i)", true, false),
    ] {
        let (expr, types, _, _) = parse_expr_under(src, &["i"], o0(math_errno)).unwrap();
        assert_eq!(is_call(&expr), called, "{src} errno={math_errno}");
        assert_eq!(expr.typ, Some(types.double_id), "{src}");
    }
}

/// The six roundings and their `f` forms, bare or reserved, are computed in
/// place at their own type and named for the call a target may still make.
#[test]
fn test_rounding_builtins() {
    use IntegralRounding::*;
    for (base, how) in [
        ("floor", Floor),
        ("ceil", Ceil),
        ("trunc", Trunc),
        ("round", Round),
        ("rint", Rint),
        ("nearbyint", NearbyInt),
    ] {
        for suffix in ["", "f"] {
            for prefix in ["", "__builtin_"] {
                let src = format!("{prefix}{base}{suffix}(i)");
                let (expr, types, strings, _) = parse_expr_with_vars(&src, &["i"]).unwrap();
                let want = if suffix.is_empty() {
                    types.double_id
                } else {
                    types.float_id
                };
                assert_eq!(expr.typ, Some(want), "{src}");
                let (func, arg) = inline_call(&src, &expr);
                assert_eq!(func, InlineLibraryFn::RoundToIntegral(how), "{src}");
                assert_eq!(arg.typ, Some(want), "{src}");
                let ExprKind::InlineLibraryCall { name, .. } = expr.kind else {
                    unreachable!()
                };
                check_name(&strings, name, &format!("{base}{suffix}"));
            }
        }
    }
}

/// `fmin`, `fmax`, `fma` and their `f` forms, bare or reserved, are computed
/// in place at their own type, every argument converted to it; nothing
/// narrows.
#[test]
fn test_min_max_fma_builtins() {
    for (src, func, float) in [
        ("fmin(i, f)", InlineLibraryFn::FMin, false),
        ("__builtin_fminf(i, f)", InlineLibraryFn::FMin, true),
        ("fmaxf(f, i)", InlineLibraryFn::FMax, true),
        ("__builtin_fmax(f, f)", InlineLibraryFn::FMax, false),
        ("fma(i, f, i)", InlineLibraryFn::Fma, false),
        ("__builtin_fmaf(i, i, i)", InlineLibraryFn::Fma, true),
    ] {
        let (expr, types, _, _) = parse_expr_with_vars(src, &["i", "f"]).unwrap();
        let want = if float {
            types.float_id
        } else {
            types.double_id
        };
        assert_eq!(expr.typ, Some(want), "{src}");
        let (got, args) = inline_call_args(src, &expr);
        assert_eq!(got, func, "{src}");
        assert_eq!(args.len(), func.arity(), "{src}");
        assert!(args.iter().all(|a| a.typ == Some(want)), "{src}");
    }
}

/// A `float` argument to a `double` rounding is rounded as a `float`, by
/// the `f` form, and the exact answer widened: the call is still a
/// `double`, and still a call to the function the program named, whose
/// definition would displace it. A `double` argument is not narrowed, and a
/// root never is.
#[test]
fn test_rounding_narrows_a_float_argument() {
    let decls = "float f; double d;";
    with_statement_expr(decls, "floor(f)", |p, e| {
        assert_eq!(e.typ, Some(p.types.double_id));
        let (func, arg) = inline_call("floor(f)", e);
        assert_eq!(
            func,
            InlineLibraryFn::RoundToIntegral(IntegralRounding::Floor)
        );
        assert_eq!(arg.typ, Some(p.types.float_id), "not converted to double");
        let ExprKind::InlineLibraryCall { name, narrowed, .. } = e.kind else {
            unreachable!()
        };
        assert_eq!(name, crate::kw::FLOOR, "the function called");
        let narrowed = narrowed.expect("computed by floorf");
        assert_eq!(narrowed.name, crate::kw::FLOORF);
        assert_eq!(narrowed.typ, p.types.float_id);
    });
    with_statement_expr(decls, "__builtin_rint(d)", |p, e| {
        assert_eq!(e.typ, Some(p.types.double_id));
        inline_call("__builtin_rint(d)", e);
        assert!(matches!(
            e.kind,
            ExprKind::InlineLibraryCall { narrowed: None, .. }
        ));
    });
    with_statement_expr(decls, "sqrt(f)", |p, e| {
        let (_, arg) = inline_call("sqrt(f)", e);
        assert_eq!(arg.typ, Some(p.types.double_id), "a root is not narrowed");
    });
}

/// At `-O0` a bare rounding is a call to the function it names, whatever
/// its argument, and a `__builtin_` one is computed in place.
#[test]
fn test_rounding_at_o0() {
    let o0 = super::LibraryCallPolicy {
        optimizing: false,
        math_errno: true,
    };
    let called = |src: &str, vars: &[&str]| {
        let (expr, types, strings, symbols) = parse_expr_under(src, vars, o0).unwrap();
        assert_eq!(expr.typ, Some(types.double_id), "{src}");
        let e = match &expr.kind {
            ExprKind::Cast { expr, .. } => expr.as_ref(),
            _ => &expr,
        };
        let ExprKind::Call { func, .. } = &e.kind else {
            panic!("{src} at -O0 is not a call: {:?}", e.kind);
        };
        let ExprKind::Ident(sym) = func.kind else {
            panic!("{src} at -O0 names no function");
        };
        strings.get(symbols.get(sym).name).to_string()
    };
    assert_eq!(called("ceil(i)", &["i"]), "ceil");
    // The call the program wrote, as gcc makes it: a `float` argument is
    // narrowed only where c17 computes the answer itself.
    assert_eq!(called("ceil(f)", &["f"]), "ceil");
    // Unless the answer is a constant, which it is at every level -- and it
    // is the constant *itself*, not the in-place form: at -O0 nothing folds
    // that form afterwards, and a back end with no instruction for the
    // function lowers it back to the library call, which is how `fmin` came
    // to answer one thing at -O0 and another at -O2. A root's domain error
    // and a direction-dependent `rint` are not constants.
    for (src, want) in [
        ("ceil(2.5)", 3.0),
        ("sqrt(4.0)", 2.0),
        ("fmin(1.0, 2.0)", 1.0),
    ] {
        let (expr, _, _, _) = parse_expr_under(src, &[], o0).unwrap();
        let ExprKind::FloatLit(v) = expr.kind else {
            panic!("{src} at -O0 is not a constant: {:?}", expr.kind);
        };
        assert_eq!(v.to_f64(), want, "{src}");
    }
    assert_eq!(called("sqrt(-1.0)", &[]), "sqrt");
    assert_eq!(called("rint(2.5)", &[]), "rint");
    let (expr, _, _, _) = parse_expr_under("__builtin_ceil(i)", &["i"], o0).unwrap();
    inline_call("__builtin_ceil(i)", &expr);
}

/// A definition of `sqrt` or a rounding above the call displaces the
/// builtin -- an old-style one taking nothing included, whose call takes
/// nothing -- while a definition of `abs` does not.
#[test]
fn test_definition_displaces_a_late_expanded_builtin() {
    fn returned(src: &str) -> ExprKind {
        let (tu, _, _, _) = parse_tu(src).unwrap();
        let Stmt::Return(Some(e)) = first_statement_of(&tu, 1) else {
            panic!("{src}: expected a return");
        };
        e.kind.clone()
    }
    let is_call = |k: &ExprKind| matches!(k, ExprKind::Call { .. });
    assert!(is_call(&returned(
        "double sqrt(double x) { return x; } double f(double y) { return sqrt(y); }"
    )));
    assert!(is_call(&returned(
        "float rintf() { return 1.0f; } float f(void) { return rintf(); }"
    )));
    // A `float` argument asks about the function called, not its `f` form:
    // `floor` is displaced, and `floorf` displaces nothing.
    assert!(is_call(&returned(
        "double floor(double x) { return x; } double f(float y) { return floor(y); }"
    )));
    assert!(matches!(
        returned("float floorf(float x) { return x; } double f(float y) { return floor(y); }"),
        ExprKind::InlineLibraryCall { .. }
    ));
    assert!(matches!(
        returned("int abs(int v) { return v; } int f(int y) { return abs(y); }"),
        ExprKind::InlineLibraryCall { .. }
    ));
    // A weak definition may be replaced at link time; gcc keeps the builtin.
    assert!(matches!(
        returned(
            "__attribute__((weak)) double sqrt(double x) { return x; }\n\
             double f(double y) { return sqrt(y); }"
        ),
        ExprKind::InlineLibraryCall { .. }
    ));
}

/// A declaration of `copysign` keeps the builtin only if both parameters, not
/// just the first, match the library's.
#[test]
fn test_copysign_incompatible_declaration_displaces_builtin() {
    fn returned_is_copysign(src: &str) -> bool {
        let (tu, _, _, _) = parse_tu(src).unwrap();
        matches!(
            first_statement(&tu),
            Stmt::Return(Some(e)) if matches!(
                e.kind,
                ExprKind::InlineLibraryCall { func: InlineLibraryFn::CopySign, .. }
            )
        )
    }
    assert!(returned_is_copysign(
        "double copysign(double, double); double f(void) { return copysign(1, 2); }"
    ));
    assert!(returned_is_copysign(
        "double copysign(); double f(void) { return copysign(1.0, 2.0); }"
    ));
    assert!(!returned_is_copysign(
        "double copysign(double, int); double f(void) { return copysign(1, 2); }"
    ));
    assert!(!returned_is_copysign(
        "double copysign(double); double f(void) { return copysign(1); }"
    ));
    assert!(!returned_is_copysign(
        "double copysign(double, double, ...); double f(void) { return copysign(1, 2); }"
    ));
}

/// A declaration of `abs` with a type incompatible with `int abs(int)` makes
/// it an ordinary function; the compatible declaration keeps the builtin.
#[test]
fn test_int_abs_incompatible_declaration_displaces_builtin() {
    fn returned_is_int_abs(src: &str) -> bool {
        let (tu, _, _, _) = parse_tu(src).unwrap();
        matches!(
            first_statement(&tu),
            Stmt::Return(Some(e)) if matches!(
                e.kind,
                ExprKind::InlineLibraryCall { func: InlineLibraryFn::IntAbs, .. }
            )
        )
    }
    assert!(!returned_is_int_abs(
        "struct S { int a; }; struct S abs(int); struct S f(void) { return abs(1); }"
    ));
    assert!(!returned_is_int_abs(
        "long abs(long); long f(void) { return abs(1); }"
    ));
    assert!(returned_is_int_abs(
        "int abs(int); int f(void) { return abs(1); }"
    ));
    assert!(returned_is_int_abs(
        "extern int abs(const int); int f(void) { return abs(1); }"
    ));
    assert!(returned_is_int_abs(
        "int abs(); int f(void) { return abs(1); }"
    ));
}

/// A bare name that is not being called is an ordinary identifier: here the
/// variable `abs`, which also displaces the builtin.
#[test]
fn test_int_abs_bare_name_not_called_is_an_identifier() {
    let (expr, _, _, _) = parse_expr_with_vars("abs + 1", &["abs"]).unwrap();
    assert!(!matches!(expr.kind, ExprKind::InlineLibraryCall { .. }));
}

/// Each complex accessor, bare or reserved, computes its half or the
/// conjugate in place, of its argument converted to the complex type its
/// suffix names.
#[test]
fn test_complex_accessor_builtins() {
    type Want = fn(&TypeTable) -> crate::types::TypeId;
    use InlineLibraryFn::{ComplexImag, ComplexReal, Conjugate};
    let cases: &[(&str, InlineLibraryFn, Want, Want)] = &[
        (
            "creal(z)",
            ComplexReal,
            |t| t.double_id,
            |t| t.complex_double_id,
        ),
        (
            "__builtin_cimag(z)",
            ComplexImag,
            |t| t.double_id,
            |t| t.complex_double_id,
        ),
        (
            "crealf(z)",
            ComplexReal,
            |t| t.float_id,
            |t| t.complex_float_id,
        ),
        (
            "cimagl(z)",
            ComplexImag,
            |t| t.longdouble_id,
            |t| t.complex_longdouble_id,
        ),
        (
            "conj(z)",
            Conjugate,
            |t| t.complex_double_id,
            |t| t.complex_double_id,
        ),
        (
            "__builtin_conjf(z)",
            Conjugate,
            |t| t.complex_float_id,
            |t| t.complex_float_id,
        ),
    ];
    for (src, want_func, want_typ, want_arg) in cases {
        let code = format!("double _Complex z; void t(void) {{ {src}; }}");
        let (tu, types, _, _) = parse_tu(&code).unwrap();
        let Stmt::Expr(expr) = first_statement(&tu) else {
            panic!("{src}: expected an expression statement");
        };
        let (func, arg) = inline_call(src, expr);
        assert_eq!(func, *want_func, "{src}");
        assert_eq!(expr.typ, Some(want_typ(&types)), "{src}");
        assert_eq!(arg.typ, Some(want_arg(&types)), "{src}");
        // Only a precision other than `double` needs a conversion.
        let converted = want_arg(&types) != types.complex_double_id;
        assert_eq!(
            matches!(arg.kind, ExprKind::Cast { .. }),
            converted,
            "{src}"
        );
    }
}

/// A `creal` declared with some other type is the program's own function.
#[test]
fn test_complex_accessor_incompatible_declaration_displaces_builtin() {
    let code = "struct S { int a; }; struct S creal(int);\n\
                int t(void) { return creal(1).a; }";
    assert!(parse_tu(code).is_ok());
}

/// `memcpy`, `memset`, `memmove`, `mempcpy` and `bcopy`, bare or reserved,
/// are block memory nodes whose arguments are converted as the prototype
/// says, and whose constant length is folded to a `size_t` literal.
#[test]
fn test_memory_builtins() {
    use MemoryFn::{Copy, CopyToEnd, Move, MoveSourceFirst, Set};
    let decls = "char *d; const char *s; int c; unsigned char n;";
    let cases = [
        ("memcpy(d, s, 16)", Copy),
        ("__builtin_memcpy(d, s, 8 + 8)", Copy),
        ("memset(d, c, 16)", Set),
        ("__builtin_memset(d, 'x', 16)", Set),
        ("memmove(d, s, 16)", Move),
        ("__builtin_memmove(d, s, 16)", Move),
        ("mempcpy(d, s, 16)", CopyToEnd),
        ("__builtin_mempcpy(d, s, 16)", CopyToEnd),
        ("bcopy(s, d, 16)", MoveSourceFirst),
        ("__builtin_bcopy(s, d, 16)", MoveSourceFirst),
    ];
    for (stmt, want) in cases {
        with_statement_expr(decls, stmt, |p, e| {
            let t = &*p.types;
            let ExprKind::InlineLibraryCall {
                func: InlineLibraryFn::Memory(mem),
                args,
                ..
            } = &e.kind
            else {
                panic!("{stmt}: expected a block memory call, got {:?}", e.kind);
            };
            assert_eq!(*mem, want, "{stmt}");
            let [first, second, n] = args.as_slice() else {
                panic!("{stmt}: {} arguments", args.len());
            };
            let (ret, first_typ, second_typ) = match mem {
                Copy | Move | CopyToEnd => (t.void_ptr_id, t.void_ptr_id, t.const_void_ptr_id),
                Set => (t.void_ptr_id, t.void_ptr_id, t.int_id),
                MoveSourceFirst => (t.void_id, t.const_void_ptr_id, t.void_ptr_id),
            };
            assert_eq!(e.typ, Some(ret), "{stmt}");
            assert_eq!(first.typ, Some(first_typ), "{stmt}");
            assert_eq!(second.typ, Some(second_typ), "{stmt}");
            assert_eq!(n.typ, Some(t.ulong_id), "{stmt}");
            assert!(
                matches!(n.kind, ExprKind::IntLit(16)),
                "{stmt}: {:?}",
                n.kind
            );
        });
    }
    // A length known only at run time is converted, not folded.
    with_statement_expr(decls, "memcpy(d, s, n)", |p, e| {
        let ExprKind::InlineLibraryCall {
            func: InlineLibraryFn::Memory(MemoryFn::Copy),
            args,
            ..
        } = &e.kind
        else {
            panic!("expected memcpy, got {:?}", e.kind);
        };
        let n = &args[2];
        assert_eq!(n.typ, Some(p.types.ulong_id));
        assert!(matches!(n.kind, ExprKind::Cast { .. }), "{:?}", n.kind);
    });
}

/// The declaration `<string.h>` writes keeps `memcpy` a builtin, `restrict`
/// and all; one of another type, or a non-weak definition, makes it the
/// program's own function.
#[test]
fn test_memory_builtin_declarations() {
    fn is_memcpy(decl: &str) -> bool {
        let src = format!("{decl}\nvoid t(char *d, char *s) {{ memcpy(d, s, 4); }}");
        let (tu, _, _, _) = parse_tu(&src).unwrap();
        // `t`, which follows any definition `decl` makes.
        let t = tu
            .items
            .iter()
            .filter(|item| matches!(item, ExternalDecl::FunctionDef(_)))
            .count()
            - 1;
        matches!(
            first_statement_of(&tu, t),
            Stmt::Expr(e) if matches!(
                e.kind,
                ExprKind::InlineLibraryCall { func: InlineLibraryFn::Memory(MemoryFn::Copy), .. }
            )
        )
    }
    assert!(is_memcpy(""));
    assert!(is_memcpy(
        "void *memcpy(void *restrict, const void *restrict, unsigned long);"
    ));
    assert!(is_memcpy("void *memcpy();"));
    assert!(!is_memcpy("char *memcpy(char *, char *, int);"));
    assert!(!is_memcpy("void *memcpy(void *, void *, unsigned long);"));
    assert!(!is_memcpy(
        "void *memcpy(void *, const void *, unsigned long, ...);"
    ));
    assert!(!is_memcpy(
        "void *memcpy(void *d, const void *s, unsigned long n) { return d; }"
    ));
    assert!(is_memcpy(
        "__attribute__((weak)) void *memcpy(void *d, const void *s, unsigned long n) { return d; }"
    ));
}

/// `bcopy` keeps its builtin under the declaration `<strings.h>` writes,
/// which returns `void` and takes the source first, and loses it to any
/// other declaration or to a definition; `mempcpy` likewise.
#[test]
fn test_bcopy_and_mempcpy_declarations() {
    fn is_builtin(decl: &str, call: &str) -> bool {
        let src = format!("{decl}\nvoid t(char *d, char *s) {{ {call}; }}");
        let (tu, _, _, _) = parse_tu(&src).unwrap();
        let t = tu
            .items
            .iter()
            .filter(|item| matches!(item, ExternalDecl::FunctionDef(_)))
            .count()
            - 1;
        matches!(
            first_statement_of(&tu, t),
            Stmt::Expr(e) if matches!(
                e.kind,
                ExprKind::InlineLibraryCall { func: InlineLibraryFn::Memory(_), .. }
            )
        )
    }
    let bcopy = "bcopy(s, d, 4)";
    assert!(is_builtin("", bcopy));
    assert!(is_builtin(
        "void bcopy(const void *, void *, unsigned long);",
        bcopy
    ));
    assert!(!is_builtin("void bcopy(char *, char *, int);", bcopy));
    assert!(!is_builtin(
        "void *bcopy(const void *, void *, unsigned long);",
        bcopy
    ));
    assert!(!is_builtin(
        "void bcopy(const void *s, void *d, unsigned long n) {}",
        bcopy
    ));
    let mempcpy = "mempcpy(d, s, 4)";
    assert!(is_builtin(
        "void *mempcpy(void *restrict, const void *restrict, unsigned long);",
        mempcpy
    ));
    assert!(!is_builtin("char *mempcpy(char *, char *, int);", mempcpy));
    assert!(!is_builtin(
        "void *mempcpy(void *d, const void *s, unsigned long n) { return d; }",
        mempcpy
    ));
}

/// A library builtin's result is a value: `creal(z)` is not the object
/// `__real__ z` designates, even though it reads the same half.
#[test]
fn test_library_builtin_result_is_not_an_lvalue() {
    let decls = "double _Complex z; int i; double d;";
    for stmt in [
        "creal(z)",
        "__builtin_cimag(z)",
        "conj(z)",
        "abs(i)",
        "fabs(d)",
    ] {
        let lvalue = with_statement_expr(decls, stmt, |p, e| p.is_lvalue(e));
        assert!(!lvalue, "`{stmt}` is an lvalue");
    }
    for stmt in ["__real__ z", "__imag__ z"] {
        let lvalue = with_statement_expr(decls, stmt, |p, e| p.is_lvalue(e));
        assert!(lvalue, "`{stmt}` is not an lvalue");
    }
}

/// A null pointer constant is an integer constant expression with the value
/// 0, or one cast to `void *` (C17 6.3.2.3p3) -- no other cast, and no
/// integer constant that a pointer was converted to reach (6.6p6).
#[test]
fn test_null_pointer_constants() {
    let decls = "int *p; enum { Z };";
    for (stmt, null) in [
        ("0", true),
        ("0L", true),
        ("'\\0'", true),
        ("1 - 1", true),
        ("Z", true),
        ("(long)0", true),
        ("(int)0.0", true),
        ("(void *)0", true),
        ("(void *)(1 - 1)", true),
        ("sizeof p - sizeof p", true),
        ("1", false),
        ("(void *)1", false),
        ("(char *)0", false),
        ("(int *)0", false),
        ("(const void *)0", false),
        ("(int)(char *)0", false),
        ("(int)(long)(char *)0", false),
        ("(void *)(long)(char *)0", false),
        ("p", false),
    ] {
        let got = with_statement_expr(decls, stmt, |p, e| p.is_null_pointer_constant(e));
        assert_eq!(got, null, "{stmt}");
    }
}

/// `return` is checked by the parser against the enclosing function's
/// declared return type, with the simple-assignment constraints.
#[test]
fn test_return_is_checked_against_the_declared_type() {
    for src in [
        "int f(void) { return; }",
        "void f(void) { return 1; }",
        "void h(void); int f(void) { return h(); }",
        "struct A { int x; }; struct B { int x; }; struct A f(struct B b) { return b; }",
    ] {
        let before = crate::diag::error_count();
        let _ = parse_tu(src);
        assert!(crate::diag::error_count() > before, "{src}: accepted");
    }
    for src in [
        "int *f(void) { return 5; }",
        "int *f(void) { return (char *)0; }",
        "int *f(void) { return (int)(char *)0; }",
    ] {
        let before = crate::diag::warning_count();
        let _ = parse_tu(src);
        assert!(crate::diag::warning_count() > before, "{src}: not warned");
    }
}

/// An argument the prototype rejects, or the wrong number of them, is
/// reported by the ordinary call checks, and the call is not lowered: a zero
/// of the return type stands in for it, so nothing converts a structure to
/// an `int`.
#[test]
fn test_library_builtin_bad_arguments_are_not_lowered() {
    let decls = "struct S { int a; } s; int *p;";
    type Want = fn(&TypeTable) -> crate::types::TypeId;
    let cases: &[(&str, Want)] = &[
        ("abs(s)", |t| t.int_id),
        ("__builtin_fabsf(p)", |t| t.float_id),
        ("creal(s)", |t| t.double_id),
        ("conj(s)", |t| t.complex_double_id),
        ("abs(1, 2)", |t| t.int_id),
        ("abs()", |t| t.int_id),
        ("floor(s)", |t| t.double_id),
    ];
    for (stmt, want) in cases {
        with_statement_expr(decls, stmt, |p, e| {
            assert_eq!(e.typ, Some(want(p.types)), "{stmt}");
            assert!(
                !matches!(
                    e.kind,
                    ExprKind::InlineLibraryCall { .. } | ExprKind::Call { .. }
                ),
                "`{stmt}` was lowered: {:?}",
                e.kind
            );
        });
    }
}

/// The checks are the ordinary call's: they say a call is sound exactly when
/// the arguments fit the prototype, whoever asks.
#[test]
fn test_check_call_answers_soundness() {
    let decls = "struct S { int a; } s; int *p; int i; int F(int);";
    let sound = |call: &str| {
        with_statement_expr(decls, call, |p, e| {
            let ExprKind::Call { func, args, .. } = &e.kind else {
                panic!("{call}: expected a call");
            };
            let func_type = p.resolved_function_type(func);
            p.check_call(func_type, None, args, e.pos)
        })
    };
    assert!(sound("F(i)"));
    assert!(sound("F(p)"), "a pointer to int is a warning, not an error");
    assert!(!sound("F(s)"));
    assert!(!sound("F(1, 2)"));
    assert!(!sound("F()"));
}

/// The one argument of a bit builtin's node: the population count under
/// `parity`'s mask, and the argument of the `ffs` call.
fn bit_builtin_operand(e: &Expr) -> &Expr {
    match &e.kind {
        ExprKind::Bswap16 { arg }
        | ExprKind::Bswap32 { arg }
        | ExprKind::Bswap64 { arg }
        | ExprKind::Ctz { arg }
        | ExprKind::Ctzl { arg }
        | ExprKind::Ctzll { arg }
        | ExprKind::Clz { arg }
        | ExprKind::Clzl { arg }
        | ExprKind::Clzll { arg }
        | ExprKind::Clrsb { arg }
        | ExprKind::Clrsbl { arg }
        | ExprKind::Clrsbll { arg }
        | ExprKind::Popcount { arg }
        | ExprKind::Popcountl { arg }
        | ExprKind::Popcountll { arg } => arg,
        ExprKind::Binary {
            op: BinaryOp::BitAnd,
            left,
            ..
        } => bit_builtin_operand(left),
        ExprKind::Call { args, .. } if args.len() == 1 => &args[0],
        other => panic!("not a bit builtin: {other:?}"),
    }
}

/// A bit builtin's argument converts to its parameter type, as in a call
/// through gcc's prototype for it (C17 6.5.2.2p7): the node reads a
/// converted value, never the argument's own bits.
#[test]
fn test_bit_builtins_convert_their_argument() {
    use crate::types::TypeId;
    let decls = "double d; unsigned u;";
    type Want = fn(&TypeTable) -> TypeId;
    // (call, parameter type, result type)
    let cases: &[(&str, Want, Want)] = &[
        ("__builtin_bswap16(d)", |t| t.ushort_id, |t| t.ushort_id),
        ("__builtin_bswap32(d)", |t| t.uint_id, |t| t.uint_id),
        (
            "__builtin_bswap64(d)",
            |t| t.ulonglong_id,
            |t| t.ulonglong_id,
        ),
        ("__builtin_ctz(d)", |t| t.uint_id, |t| t.int_id),
        ("__builtin_ctzl(d)", |t| t.ulong_id, |t| t.int_id),
        ("__builtin_ctzll(d)", |t| t.ulonglong_id, |t| t.int_id),
        ("__builtin_clz(d)", |t| t.uint_id, |t| t.int_id),
        ("__builtin_clzll(u)", |t| t.ulonglong_id, |t| t.int_id),
        ("__builtin_clrsb(d)", |t| t.int_id, |t| t.int_id),
        ("__builtin_clrsbl(u)", |t| t.long_id, |t| t.int_id),
        ("__builtin_popcount(d)", |t| t.uint_id, |t| t.int_id),
        ("__builtin_popcountl(d)", |t| t.ulong_id, |t| t.int_id),
        ("__builtin_parity(d)", |t| t.uint_id, |t| t.int_id),
        ("__builtin_parityll(u)", |t| t.ulonglong_id, |t| t.int_id),
        ("__builtin_ffs(d)", |t| t.int_id, |t| t.int_id),
        ("__builtin_ffsl(u)", |t| t.long_id, |t| t.int_id),
        ("__builtin_ffsll(d)", |t| t.longlong_id, |t| t.int_id),
    ];
    for (stmt, param, ret) in cases {
        with_statement_expr(decls, stmt, |p, e| {
            assert_eq!(e.typ, Some(ret(p.types)), "{stmt}: result type");
            let arg = bit_builtin_operand(e);
            let want = param(p.types);
            assert_eq!(arg.typ, Some(want), "{stmt}: operand type");
            let ExprKind::Cast { cast_type, .. } = arg.kind else {
                panic!("{stmt}: operand not converted: {:?}", arg.kind);
            };
            assert_eq!(cast_type, want, "{stmt}");
        });
    }
    // An argument of the parameter type is passed as it is.
    with_statement_expr(decls, "__builtin_ctz(u)", |_, e| {
        assert!(matches!(bit_builtin_operand(e).kind, ExprKind::Ident(_)));
    });
}

/// An argument no assignment converts -- a structure -- is an error, as in
/// an ordinary call, and the call is not built: a zero of the result type
/// stands in for it.
#[test]
fn test_bit_builtins_reject_a_structure_argument() {
    let decls = "struct S { int a; } s;";
    for stmt in [
        "__builtin_ctz(s)",
        "__builtin_parity(s)",
        "__builtin_bswap16(s)",
        "__builtin_ffs(s)",
        "__builtin_clz(1, 2)",
    ] {
        let before = crate::diag::error_count();
        with_statement_expr(decls, stmt, |_, e| {
            // The count is process-wide and only grows, so a concurrent test
            // can add to it but never hide this one's error.
            assert!(crate::diag::error_count() > before, "{stmt}: accepted");
            assert!(
                matches!(&e.kind, ExprKind::IntLit(0))
                    || matches!(&e.kind, ExprKind::Cast { expr, .. }
                        if matches!(expr.kind, ExprKind::IntLit(0))),
                "{stmt}: built {:?}",
                e.kind
            );
        });
    }
}

/// A bit builtin of an integer constant expression is one itself, as in gcc,
/// and reads its argument converted to the parameter type: `ctz(-1)` counts
/// the zeros of `UINT_MAX`, `clrsb(-1)` the sign bits of a signed -1. `ctz`
/// and `clz` of 0 are gcc's folded value, the operand width.
#[test]
fn test_bit_builtins_of_constants_are_constant_expressions() {
    for (call, want) in [
        ("__builtin_bswap16(0x12345)", 0x4523),
        ("__builtin_bswap32(0x12345678)", 0x7856_3412),
        (
            "__builtin_bswap64(0x0102030405060708)",
            0x0807_0605_0403_0201,
        ),
        ("__builtin_bswap64(0xff)", 0xff00_0000_0000_0000),
        ("__builtin_ctz(-1)", 0),
        ("__builtin_ctz(1u << 31)", 31),
        ("__builtin_ctzll(1ull << 40)", 40),
        ("__builtin_ctz(0)", 32),
        ("__builtin_ctzl(0)", 64),
        ("__builtin_clz(1)", 31),
        ("__builtin_clz(0x100000000)", 32),
        ("__builtin_clzll(0)", 64),
        ("__builtin_clrsb(0)", 31),
        ("__builtin_clrsb(-1)", 31),
        ("__builtin_clrsb(1)", 30),
        ("__builtin_clrsbll(-5)", 60),
        ("__builtin_popcount(-1)", 32),
        ("__builtin_popcountll(-1)", 64),
        ("__builtin_parity(7)", 1),
        ("__builtin_parityl(3)", 0),
        ("__builtin_ffs(0)", 0),
        ("__builtin_ffs(8)", 4),
        ("__builtin_ffsll(1ll << 40)", 41),
    ] {
        with_statement_expr("", call, |p, e| {
            assert_eq!(p.eval_const_expr(e), Some(want), "{call}");
        });
    }
    // A variable argument is no constant, and `ffs` of one is still a call.
    with_statement_expr("int i;", "__builtin_ffs(i)", |p, e| {
        assert_eq!(p.eval_const_expr(e), None);
        assert!(matches!(e.kind, ExprKind::Call { .. }), "{:?}", e.kind);
    });
}

// __builtin_flt_rounds test

#[test]
fn test_builtin_flt_rounds() {
    // __builtin_flt_rounds() returns 1 (round to nearest, IEEE 754 default)
    let (expr, types, _, _) = parse_expr("__builtin_flt_rounds()").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(1)));
    assert_eq!(expr.typ, Some(types.int_id));
}

// __builtin_expect test

#[test]
fn test_builtin_expect() {
    // __builtin_expect(expr, expected) returns expr converted to `long`
    let (expr, types, _, _) = parse_expr("__builtin_expect(42, 1)").unwrap();
    assert_eq!(expr.typ, Some(types.long_id));
    match expr.kind {
        ExprKind::Cast { expr: inner, .. } => {
            assert!(matches!(inner.kind, ExprKind::IntLit(42)));
        }
        _ => panic!("Expected Cast wrapping IntLit(42), got {:?}", expr.kind),
    }
}

#[test]
fn test_builtin_expect_with_expression() {
    // __builtin_expect wraps the first argument in a `long` rvalue conversion
    let (expr, types, strings, symbols) =
        parse_expr_with_vars("__builtin_expect(x, 0)", &["x"]).unwrap();
    assert_eq!(expr.typ, Some(types.long_id));
    match expr.kind {
        ExprKind::Cast { expr: inner, .. } => match inner.kind {
            ExprKind::Ident(sym_id) => {
                check_name(&strings, symbols.get(sym_id).name, "x");
            }
            _ => panic!("Expected Ident inside Cast, got {:?}", inner.kind),
        },
        _ => panic!("Expected Cast wrapping Ident, got {:?}", expr.kind),
    }
}

// Wide character literal test

#[test]
fn test_wide_char_literal() {
    let (expr, types, _, _) = parse_expr("L'A'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(65)));
    assert_eq!(expr.typ, Some(types.wchar_id));
}

/// An escape in a prefixed literal is bounded by the element type, not by a
/// byte (C17 6.4.4.4p9): `L'\x1234'` is 0x1234 where it was 0x34, and a
/// `wchar_t` unit takes the target's signedness -- `L'\xffffffff'` is -1
/// where `wchar_t` is `int` and 4294967295 where it is `unsigned int`.
#[test]
fn test_prefixed_escapes_keep_their_width() {
    use crate::target::{Arch, Os};
    for (arch, os, all_ones) in [
        (Arch::X86_64, Os::Linux, -1i64),
        (Arch::Aarch64, Os::Linux, 0xffff_ffff),
        (Arch::Aarch64, Os::MacOS, -1),
    ] {
        let parse = |src: &str| {
            let mut strings = StringTable::new();
            let mut tokenizer = Tokenizer::new(src.as_bytes(), 0, &mut strings);
            let tokens = tokenizer.tokenize();
            let mut symbols = SymbolTable::new();
            let mut types = TypeTable::new(&Target::new(arch, os));
            let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
            parser.skip_stream_tokens();
            parser.parse_expression().unwrap().kind
        };
        for (src, want) in [
            ("L'\\x1234'", 0x1234),
            ("L'\\777'", 0o777),
            ("L'\\xffffffff'", all_ones),
            ("u'\\x1234'", 0x1234),
            // Out of range: diagnosed, then the low bits, as gcc keeps.
            ("u'\\x12345'", 0x2345),
            ("U'\\xffffffff'", 0xffff_ffff),
        ] {
            assert!(
                matches!(parse(src), ExprKind::CharLit(v) if v == want),
                "{src} on {arch}-{os}: {:?}",
                parse(src)
            );
        }
        match parse("L\"\\x1234\\xffffffff\\U0001F600\"") {
            ExprKind::WideStringLit(u) => assert_eq!(u, [0x1234, 0xffff_ffff, 0x1f600]),
            other => panic!("{other:?}"),
        }
        // A character beyond the BMP is a surrogate pair in UTF-16; an
        // escaped unit is not a character and is never encoded.
        match parse("u\"\\xd800\\U0001F600\\x12345\"") {
            ExprKind::Utf16StringLit(u) => assert_eq!(u, [0xd800, 0xd83d, 0xde00, 0x2345]),
            other => panic!("{other:?}"),
        }
        match parse("U\"\\xffffffff\\777\"") {
            ExprKind::Utf32StringLit(u) => assert_eq!(u, [0xffff_ffff, 0o777]),
            other => panic!("{other:?}"),
        }
        // A plain piece takes the run's prefix (6.4.5p5), so its escape is a
        // `char16_t` unit, bounded and truncated as one.
        match parse("\"\\x12345\" u\"a\"") {
            ExprKind::Utf16StringLit(u) => assert_eq!(u, [0x2345, 0x61]),
            other => panic!("{other:?}"),
        }
        // Out of range for `char`: diagnosed, then the low eight bits.
        assert!(matches!(parse("'\\x141'"), ExprKind::CharLit(0x41)));
    }
}

/// A prefixed literal takes the target's `wchar_t`, `char16_t` or
/// `char32_t` -- and `wchar_t` is `unsigned int` under AAPCS64, which Linux
/// follows, where it was `int` on every target.
#[test]
fn test_prefixed_literal_types_follow_the_target() {
    use crate::target::{Arch, Os};
    for (arch, os, wchar_unsigned) in [
        (Arch::X86_64, Os::Linux, false),
        (Arch::X86_64, Os::MacOS, false),
        (Arch::Aarch64, Os::Linux, true),
        (Arch::Aarch64, Os::FreeBSD, true),
        (Arch::Aarch64, Os::MacOS, false),
    ] {
        for src in ["L'A'", "L\"ab\"", "u'A'", "u\"ab\"", "U'A'", "U\"ab\""] {
            let mut strings = StringTable::new();
            let mut tokenizer = Tokenizer::new(src.as_bytes(), 0, &mut strings);
            let tokens = tokenizer.tokenize();
            let mut symbols = SymbolTable::new();
            let mut types = TypeTable::new(&Target::new(arch, os));
            let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
            parser.skip_stream_tokens();
            let expr = parser.parse_expression().unwrap();
            let typ = expr.typ.unwrap();
            let elem = types.base_type(typ).unwrap_or(typ);
            let (kind, unsigned) = match src.as_bytes()[0] {
                b'L' => (TypeKind::Int, wchar_unsigned),
                b'u' => (TypeKind::Short, true),
                _ => (TypeKind::Int, true),
            };
            assert_eq!(types.kind(elem), kind, "{src} on {arch}-{os}");
            assert_eq!(types.is_unsigned(elem), unsigned, "{src} on {arch}-{os}");
        }
    }
}

#[test]
fn test_wide_char_escape() {
    let (expr, _, _, _) = parse_expr("L'\\n'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(10)));
}

// Hex float suffix fix test (f16/f32/f64 are hex digits, not suffixes)

#[test]
fn test_hex_float_not_f16_suffix() {
    // 0x1f16 should be parsed as hex integer 0x1f16, not 0x1 with f16 suffix
    let (expr, types, _, _) = parse_expr("0x1f16").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(0x1f16)));
    // Should be int or long, not float16
    let kind = types.kind(expr.typ.unwrap());
    assert!(matches!(kind, TypeKind::Int | TypeKind::Long));
}

#[test]
fn test_hex_float_not_f32_suffix() {
    // 0xABCf32 should be hex integer, not hex with f32 suffix
    let (expr, types, _, _) = parse_expr("0xABCf32").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(0xabcf32)));
    let kind = types.kind(expr.typ.unwrap());
    assert!(matches!(kind, TypeKind::Int | TypeKind::Long));
}

#[test]
fn test_hex_float_not_f64_suffix() {
    // 0x123f64 should be hex integer
    let (expr, types, _, _) = parse_expr("0x123f64").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(0x123f64)));
    let kind = types.kind(expr.typ.unwrap());
    assert!(matches!(kind, TypeKind::Int | TypeKind::Long));
}

#[test]
fn test_hex_float_with_exponent() {
    // 0x1.0p5 is a valid hex float (uses p exponent, not e)
    let (expr, types, _, _) = parse_expr("0x1.0p5").unwrap();
    assert!(matches!(expr.kind, ExprKind::FloatLit(_)));
    assert_eq!(expr.typ, Some(types.double_id));
}

/// A hex float names a binary value exactly, so a long significand must not be
/// mangled by the accumulator that reads it.
///
/// The significand was read into a `u64` and divided by `1u64 << (4 * digits)`.
/// At 16 fraction digits that shift is 64, which wraps to a shift of 0 in
/// release builds -- so `0x1.0000000000000002p0` came out as **3.0** instead of
/// a value just above 1. Wrong by a factor of three, silently, in a C99
/// feature the conformance matrix listed as passing.
#[test]
fn test_hex_float_long_significand_is_not_mangled() {
    // 16 fraction digits: exactly the width that used to wrap.
    let (expr, _types, _, _) = parse_expr("0x1.0000000000000002p+0").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => {
            assert!(
                (v.to_f64() - 1.0).abs() < 1e-15,
                "0x1.0000000000000002p0 is just above 1.0, got {v}"
            );
        }
        other => panic!("expected FloatLit, got {other:?}"),
    }

    // 31 significand digits, all set: 2^124 - 1, which rounds to 2^124 at
    // double precision. Exercises a significand far wider than the mantissa.
    let (expr, _types, _, _) = parse_expr("0xfffffffffffffffffffffffffffffffp0").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => assert_eq!(v.to_f64(), f64::powi(2.0, 124), "got {v}"),
        other => panic!("expected FloatLit, got {other:?}"),
    }
}

/// Exponents beyond double's range must not be reached through an infinity.
#[test]
fn test_hex_float_extreme_exponents() {
    for (src, want) in [
        ("0x1p-1074", f64::from_bits(1)), // smallest subnormal
        ("0x1p-1080", 0.0),               // underflows to zero
        ("0x1p+2000", f64::INFINITY),     // overflows to infinity
    ] {
        let (expr, _types, _, _) = parse_expr(src).unwrap();
        match expr.kind {
            ExprKind::FloatLit(v) => assert_eq!(v.to_f64(), want, "{src}"),
            other => panic!("expected FloatLit for {src}, got {other:?}"),
        }
    }
}

/// C17 6.7.6.1: `_Atomic` is a type qualifier, so it belongs in the qualifier
/// run after a `*` exactly like `const`.
///
/// Three copies of that loop had drifted apart and only the one in
/// `parse_declarator` listed `_Atomic`, so `int *_Atomic p;` parsed inside a
/// function and failed at file scope -- and worse, `int *_Atomic;` was
/// *accepted*, because `_Atomic` fell through to the name position and became
/// the identifier. Both file-scope paths (`parse_external_decl` and
/// `parse_function_def`) now share one helper with the declarator's.
#[test]
fn test_atomic_is_a_pointer_qualifier() {
    for src in [
        "int *_Atomic p;",
        "int *const _Atomic p;",
        "int *_Atomic const p;",
        "int *restrict _Atomic p;",
        "static int *_Atomic p;",
    ] {
        let parsed = parse_decl(src);
        assert!(parsed.is_ok(), "{src} should parse: {:?}", parsed.err());
    }
}

/// The qualifier must not be usable as the declared name.
#[test]
fn test_atomic_is_not_an_identifier() {
    assert!(
        parse_decl("int *_Atomic;").is_err(),
        "`int *_Atomic;` names nothing and must be rejected, not treated as a \
         declaration of a variable called _Atomic"
    );
}

// Alignment tests

#[test]
fn test_alignas_on_variable() {
    let (decl, _types, _strings, _symbols) = parse_decl("_Alignas(16) int x;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    assert_eq!(decl.declarators[0].explicit_align, Some(16));
}

#[test]
fn test_alignas_zero_no_effect() {
    let (decl, _types, _strings, _symbols) = parse_decl("_Alignas(0) int x;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    assert_eq!(decl.declarators[0].explicit_align, None);
}

#[test]
fn test_multiple_alignas_strictest_wins() {
    let (decl, _types, _strings, _symbols) = parse_decl("_Alignas(8) _Alignas(16) int x;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    assert_eq!(decl.declarators[0].explicit_align, Some(16));
}

#[test]
fn test_alignas_below_natural_alignment_error() {
    let result = parse_decl("_Alignas(1) int x;");
    assert!(result.is_err());
}

#[test]
fn test_attr_aligned_on_variable() {
    let (decl, _types, _strings, _symbols) =
        parse_decl("int __attribute__((aligned(16))) x;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    assert_eq!(decl.declarators[0].explicit_align, Some(16));
}

#[test]
fn test_attr_aligned_no_args_defaults_to_16() {
    let (decl, _types, _strings, _symbols) = parse_decl("int __attribute__((aligned)) x;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    assert_eq!(decl.declarators[0].explicit_align, Some(16));
}

#[test]
fn test_attr_aligned_on_struct_member() {
    let (tu, types, _strings, _symbols) =
        parse_tu("struct S { char a; int __attribute__((aligned(16))) b; char c; }; struct S x;")
            .unwrap();
    // The variable `x` of type `struct S` should have alignment 16
    if let ExternalDecl::Declaration(ref decl) = tu.items[1] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.align(typ).bytes(), 16);
    }
}

#[test]
fn test_attr_aligned_on_struct_tag() {
    let (tu, types, _strings, _symbols) =
        parse_tu("struct __attribute__((aligned(32))) S { int x; int y; }; struct S var;").unwrap();
    // The variable type should have alignment 32
    if let ExternalDecl::Declaration(ref decl) = tu.items[1] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.align(typ).bytes(), 32);
    }
}

#[test]
fn test_attr_aligned_on_typedef() {
    let (tu, types, _strings, _symbols) =
        parse_tu("typedef int __attribute__((aligned(16))) aligned_int_t; aligned_int_t x;")
            .unwrap();
    // The variable's type should have alignment 16
    if let ExternalDecl::Declaration(ref decl) = tu.items[1] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.align(typ).bytes(), 16);
    }
}

#[test]
fn test_combined_alignas_and_attr_aligned() {
    // _Alignas(16) + __attribute__((aligned(32))) — strictest (32) wins
    let (decl, _types, _strings, _symbols) =
        parse_decl("_Alignas(16) int __attribute__((aligned(32))) x;").unwrap();
    assert_eq!(decl.declarators[0].explicit_align, Some(32));
}

#[test]
fn test_aligned_typedef_as_struct_member() {
    let (tu, types, _strings, _symbols) = parse_tu(
        "typedef int __attribute__((aligned(16))) ai_t; \
         struct S { char a; ai_t b; char c; }; struct S x;",
    )
    .unwrap();
    // struct S should inherit alignment 16 from typedef member
    if let ExternalDecl::Declaration(ref decl) = tu.items[2] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.align(typ).bytes(), 16);
    }
}

/// The layout of the type of the last declaration's first declarator:
/// member offsets, size and alignment.
fn last_struct_layout(src: &str) -> (Vec<u64>, u64, u64) {
    let (tu, types, _strings, _symbols) = parse_tu(src).unwrap();
    let Some(ExternalDecl::Declaration(decl)) = tu.items.last() else {
        panic!("{src}: the last item is not a declaration");
    };
    let typ = decl.declarators[0].typ;
    let composite = types.composite(typ).expect("a struct or union");
    let offsets = composite.members.iter().map(|m| m.offset.get()).collect();
    (
        offsets,
        types.byte_size(typ).get(),
        types.align(typ).bytes(),
    )
}

/// `packed` on a member drops that member's alignment to 1 wherever the
/// member's declaration writes it, and an `aligned` alongside raises it back.
/// Written among the specifiers it reaches every declarator, as `aligned`
/// does; after a declarator, that declarator alone. Every layout is gcc's.
#[test]
fn test_packed_on_struct_member() {
    for (src, offsets, size, align) in [
        ("struct { char a; int b __attribute__((packed)); } x;", &[0, 1][..], 5, 1),
        ("struct { char a; __attribute__((packed)) int b; } x;", &[0, 1], 5, 1),
        ("struct { char a; int __attribute__((packed)) b; } x;", &[0, 1], 5, 1),
        ("struct { char a; int b __attribute__((packed)), c; } x;", &[0, 1, 8], 12, 4),
        ("struct { char a; __attribute__((packed)) int b, c; } x;", &[0, 1, 5], 9, 1),
        ("struct { char a; __attribute__((aligned(8))) int b, c; } x;", &[0, 8, 16], 24, 8),
        ("struct { char a; int b __attribute__((packed, aligned(2))); } x;", &[0, 2], 6, 2),
        ("struct { char a; int b __attribute__((aligned(1))); } x;", &[0, 4], 8, 4),
        (
            "struct { char a; struct { char x; int y; } s __attribute__((packed)); } x;",
            &[0, 1],
            9,
            1,
        ),
        // A struct-level `packed` leaves a member's own `aligned` in force.
        (
            "struct __attribute__((packed)) { char a; int b __attribute__((aligned(4))); char c; } x;",
            &[0, 4, 8],
            12,
            4,
        ),
        // gcc ignores `packed` on an anonymous member.
        (
            "struct { char a; __attribute__((packed)) struct { char x; int y; }; } x;",
            &[0, 4],
            12,
            4,
        ),
        ("union { char a; int b __attribute__((packed)); } x;", &[0, 0], 4, 1),
    ] {
        assert_eq!(
            last_struct_layout(src),
            (offsets.to_vec(), size, align),
            "{src}"
        );
    }
}

/// `packed` reaches no declaration but the member it is written on: not the
/// struct declared after an object that wrote it, where gcc ignores it, nor
/// the member whose array bound holds a type-name that wrote it.
#[test]
fn test_packed_reaches_only_its_member() {
    for src in [
        "int g __attribute__((packed)); struct T { char a; int b; } t;",
        "struct { char a; int b[sizeof(int __attribute__((packed)))]; } x;",
    ] {
        let (offsets, _, align) = last_struct_layout(src);
        assert_eq!((offsets[1], align), (4, 4), "{src}");
    }
}

/// An `_Alignas` keyword is its own member declaration's: the next member's
/// bit-field must not be rejected for it.
#[test]
fn test_alignas_does_not_reach_the_next_bitfield() {
    let (offsets, size, align) =
        last_struct_layout("struct { _Alignas(8) int a; int b:3; char c; } x;");
    assert_eq!((offsets[2], size, align), (5, 8, 8));
}

/// The argument is an integer constant expression, not one numeric token:
/// a hex or suffixed literal, arithmetic, `sizeof` and a parenthesised value
/// all fold.
#[test]
fn test_attr_aligned_constant_expressions() {
    for (src, align) in [
        ("int __attribute__((aligned(0x40))) x;", 64),
        ("int __attribute__((aligned(16UL))) x;", 16),
        ("int __attribute__((aligned(2 * sizeof(int)))) x;", 8),
        ("int __attribute__((aligned((0x20)))) x;", 32),
        ("int x __attribute__((__aligned__(1 << 5)));", 32),
    ] {
        let (decl, _types, _strings, _symbols) = parse_decl(src).unwrap();
        assert_eq!(decl.declarators[0].explicit_align, Some(align), "{src}");
    }
}

/// An enumerator in `aligned` is its value, not a name the attribute ignores.
#[test]
fn test_attr_aligned_enumerator() {
    let (tu, _types, _strings, _symbols) =
        parse_tu("enum { A = 32 }; int __attribute__((aligned(A))) x;").unwrap();
    let ExternalDecl::Declaration(ref decl) = tu.items[1] else {
        panic!("Expected Declaration");
    };
    assert_eq!(decl.declarators[0].explicit_align, Some(32));
}

/// A `vector_size` past 2^31 bytes still aligns to 16, as gcc's does.
///
/// The width was rounded to a power of two and then cast to `u32` before the
/// cap was applied, so 2^32 bytes and more came out with alignment 0.
#[test]
fn test_attr_vector_size_wide_alignment() {
    if let Err(e) = parse_tu(
        "typedef long V __attribute__((vector_size(8589934592L)));\n\
         _Static_assert(_Alignof(V) == 16, \"align\");\n\
         _Static_assert(sizeof(V) == 8589934592UL, \"size\");",
    ) {
        panic!("should have parsed: {e}");
    }
}
