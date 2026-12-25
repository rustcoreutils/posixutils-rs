//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parser unit tests: multi-target semantics and compatibility
//

#![allow(clippy::approx_constant)]

use super::test_parser::{parse_expr, parse_tu, parse_tu_for, with_statement_expr};
use super::test_parser_stmts::{parse_decl, parse_func};
use crate::parse::ast::{
    BinaryOp, BlockItem, Expr, ExprKind, ExternalDecl, FunctionDef, Label, Stmt, UnaryOp,
};
use crate::parse::parser::Parser;
use crate::strings::StringTable;
use crate::symbol::SymbolTable;
use crate::target::Target;
use crate::token::lexer::Tokenizer;
use crate::types::{TypeId, TypeKind, TypeModifiers, TypeTable};

/// x86-64 Linux: x87 `long double`, and `__float128`.
pub(super) fn x86_64_linux() -> Target {
    Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux)
}

/// The Linux targets, whose `long double` is wider than `double`.
pub(super) fn linux_targets() -> [Target; 2] {
    [
        x86_64_linux(),
        Target::new(crate::target::Arch::Aarch64, crate::target::Os::Linux),
    ]
}

/// Unary `+` and `-` leave a GNU complex integer's type alone.
///
/// `integer_promote` switches on `kind()`, which answers a complex type's
/// base kind, so `_Complex short` looked like a `short` and promoted to
/// `int` -- and the conversion that carries out the promotion then kept only
/// the real half, so `+z` came out `(3, 0)`. gcc and clang give `+z` the
/// type of `z`. The real `short` beside it is the control: 6.5.3.3p2 still
/// promotes that one.
#[test]
fn test_unary_plus_leaves_a_complex_integer_alone() {
    for op in ["+", "-"] {
        let (expr, types, _strings, _symbols) =
            parse_expr(&format!("{op}(_Complex short)1")).unwrap();
        let t = expr.typ.expect("a unary arithmetic operator has a type");
        assert!(
            types.is_complex_integer(t),
            "`{op}` on a complex integer keeps both halves' type"
        );
        assert_eq!(
            types.value_bits(t).get(),
            types.value_bits(types.short_id).get() * 2,
            "`{op}` does not widen it to _Complex int either"
        );
    }

    // The control: a real narrow operand still promotes.
    let (expr, types, _strings, _symbols) = parse_expr("+(short)1").unwrap();
    assert_eq!(expr.typ, Some(types.int_id));
}

/// Where each element of an array's initializer list lands, and where the
/// cursor goes next: a positional element takes the cursor, an index moves it
/// past itself, and a range moves it past its *high* end.
#[test]
fn test_array_slot_follows_the_cursor() {
    use crate::parse::ast::{array_slot, Designator};
    let mut cursor = 0;
    assert_eq!(array_slot(&[], &mut cursor), (0, 0, None));
    assert_eq!(cursor, 1);
    assert_eq!(
        array_slot(&[Designator::IndexRange(4, 6)], &mut cursor),
        (4, 6, Some(0))
    );
    assert_eq!(cursor, 7);
    assert_eq!(array_slot(&[], &mut cursor), (7, 7, None));
    assert_eq!(
        array_slot(&[Designator::Index(2)], &mut cursor),
        (2, 2, Some(0))
    );
    assert_eq!(cursor, 3);
}

// Attribute declarations: `__attribute__((...));` standing alone

/// The block items of a function body.
fn body_items(func: &FunctionDef) -> &[BlockItem] {
    match &func.body {
        Stmt::Block(items) => items,
        other => panic!("function body is not a block: {other:?}"),
    }
}

/// The block items of the `switch` that is the first statement of `func`.
fn switch_items(func: &FunctionDef) -> &[BlockItem] {
    let BlockItem::Statement(stmt) = &body_items(func)[0] else {
        panic!("first item is not a statement");
    };
    let Stmt::Switch { body, .. } = stmt.as_ref() else {
        panic!("first statement is not a switch: {stmt:?}");
    };
    match body.as_ref() {
        Stmt::Block(items) => items,
        other => panic!("switch body is not a block: {other:?}"),
    }
}

/// `__attribute__((fallthrough));` is a null statement in either spelling,
/// whether it follows a statement or is itself the labeled statement -- not
/// a declaration that declares nothing.
#[test]
fn test_fallthrough_attribute_is_a_null_statement() {
    let (func, _, _, _) = parse_func(
        "int f(int x) { switch (x) { case 1: x++; __attribute__((fallthrough));\n\
         case 2: __attribute__((__fallthrough__)); default: break; } return x; }",
    )
    .unwrap();
    let items = switch_items(&func);
    assert_eq!(items.len(), 4, "{items:?}");
    // `case 1: x++;` is one item, holding the statement it labels.
    assert!(matches!(&items[1], BlockItem::Statement(s) if matches!(**s, Stmt::Empty)));
    let BlockItem::Statement(case2) = &items[2] else {
        panic!("case 2 is not a statement");
    };
    let Stmt::Labeled {
        labels,
        stmt: labeled,
    } = case2.as_ref()
    else {
        panic!("not a case: {case2:?}");
    };
    assert!(matches!(labels.as_slice(), [Label::Case(..)]), "{labels:?}");
    assert!(matches!(**labeled, Stmt::Empty), "{labeled:?}");
}

/// Outside every `switch` the fallthrough statement is an error, as in gcc,
/// in a block and as the body of an `if`.
#[test]
fn test_fallthrough_attribute_outside_a_switch_is_an_error() {
    for src in [
        "void f(void) { __attribute__((fallthrough)); }",
        "void f(int x) { if (x) __attribute__((fallthrough)); }",
        "void f(void) { for (;;) { __attribute__((fallthrough)); break; } }",
    ] {
        let before = crate::diag::error_count();
        parse_func(src).unwrap_or_else(|e| panic!("{src}: {e:?}"));
        assert!(crate::diag::error_count() > before, "{src}: no error");
    }
}

/// Any other attribute standing alone is an empty declaration: accepted, and
/// it leaves nothing pending for the declaration after it.
#[test]
fn test_other_attribute_statement_is_empty() {
    let (func, _, _, _) =
        parse_func("void f(void) { __attribute__((aligned(64))); int y; }").unwrap();
    let items = body_items(&func);
    assert!(matches!(&items[0], BlockItem::Statement(s) if matches!(**s, Stmt::Empty)));
    let BlockItem::Declaration(decl) = &items[1] else {
        panic!("second item is not a declaration: {:?}", items[1]);
    };
    assert_eq!(decl.declarators[0].explicit_align, None);
}

/// A declaration that begins with an attribute is still a declaration, in a
/// block and at file scope, and a lone attribute list at file scope is an
/// empty declaration that the next one parses after.
#[test]
fn test_attribute_led_declarations_still_declare() {
    let (func, _, _, _) =
        parse_func("void g(void) { __attribute__((unused)) int x; x = 1; }").unwrap();
    let BlockItem::Declaration(decl) = &body_items(&func)[0] else {
        panic!("attribute-led local is not a declaration");
    };
    assert_eq!(decl.declarators.len(), 1);

    let (tu, _, _, _) = parse_tu(
        "__attribute__((unused));\n\
         __attribute__((constructor)) void f(void) {}\n\
         __attribute__((unused)) static int z;\n",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 3);
    assert!(matches!(&tu.items[0], ExternalDecl::Declaration(d) if d.declarators.is_empty()));
    assert!(matches!(tu.items[1], ExternalDecl::FunctionDef(_)));
    assert!(matches!(&tu.items[2], ExternalDecl::Declaration(d) if d.declarators.len() == 1));
}

/// The lookahead sees an attribute declaration only when nothing but
/// attribute lists stands before the `;`.
#[test]
fn test_at_attribute_declaration_lookahead() {
    for (src, expected) in [
        ("__attribute__((fallthrough));", true),
        ("__attribute__((a)) __attribute((b(1, (2))));", true),
        ("__attribute__((unused)) int x;", false),
        ("__attribute__((fallthrough)) x++;", false),
        ("int x;", false),
        (";", false),
    ] {
        let mut strings = StringTable::new();
        let tokens = Tokenizer::new(src.as_bytes(), 0, &mut strings).tokenize();
        let mut symbols = SymbolTable::new();
        let mut types = TypeTable::new(&Target::host());
        let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        parser.skip_stream_tokens();
        assert_eq!(parser.at_attribute_declaration(), expected, "{src}");
    }
}

/// A function designator decays before the additive operators type it, as an
/// array does: `f - g` is a `ptrdiff_t` and `f + 1` a pointer to `f`'s type,
/// the same as the operators give a function pointer.
#[test]
fn test_additive_operators_decay_a_function_designator() {
    let decls = "int f(int); int g(int); int (*fp)(int);";
    for stmt in ["f - g", "fp - f", "f - fp", "fp - fp"] {
        with_statement_expr(decls, stmt, |p, e| {
            assert_eq!(e.typ, Some(p.types.long_id), "{stmt}: result type");
        });
    }
    for stmt in ["f + 1", "1 + f", "f - 1", "fp + 1"] {
        with_statement_expr(decls, stmt, |p, e| {
            let t = e.typ.expect("typed");
            assert_eq!(p.types.kind(t), TypeKind::Pointer, "{stmt}");
            let pointee = p.types.base_type(t).unwrap();
            assert_eq!(p.types.kind(pointee), TypeKind::Function, "{stmt}");
        });
    }
}

/// Indexing wants a pointer to a complete object type (C17 6.5.2.1p1), so a
/// pointer to a function is refused on either side of the brackets, though
/// gcc's arithmetic on one is accepted.
#[test]
fn test_subscripting_a_function_pointer_is_rejected() {
    let decls = "int f(int); int (*fp)(int);";
    for stmt in ["fp[0]", "0[fp]", "(&f)[1]"] {
        let before = crate::diag::error_count();
        with_statement_expr(decls, stmt, |_, _| {
            // The count is process-wide and only grows, so a concurrent test
            // can add to it but never hide this one's error.
            assert!(crate::diag::error_count() > before, "{stmt}: accepted");
        });
    }
}

/// `__builtin_assume_aligned` is a call through gcc's prototype
/// `void *(const void *, size_t, ...)`: its result is a `void *` -- whatever
/// the pointer's pointee and qualifiers -- and every argument that is more
/// than a literal is kept, for its side effects.
#[test]
fn test_assume_aligned_yields_void_ptr_and_keeps_its_arguments() {
    let decls = "const char *p; int k; long n;";
    // (call, operands kept beside the pointer)
    for (stmt, kept) in [
        ("__builtin_assume_aligned(p, 16)", 0),
        ("__builtin_assume_aligned(p, 16, 4)", 0),
        ("__builtin_assume_aligned(p, n)", 1),
        ("__builtin_assume_aligned(p, 4, k++)", 1),
        ("__builtin_assume_aligned(p, n, k++)", 2),
    ] {
        with_statement_expr(decls, stmt, |p, e| {
            assert_eq!(e.typ, Some(p.types.void_ptr_id), "{stmt}: result type");
            let ptr = match &e.kind {
                ExprKind::Comma(parts) => {
                    assert_eq!(parts.len(), kept + 1, "{stmt}: operands");
                    parts.last().unwrap()
                }
                _ => {
                    assert_eq!(kept, 0, "{stmt}: operands dropped");
                    e
                }
            };
            assert!(
                matches!(ptr.kind, ExprKind::Cast { cast_type, .. }
                    if cast_type == p.types.void_ptr_id),
                "{stmt}: pointer not converted: {:?}",
                ptr.kind
            );
        });
    }
}

/// What gcc rejects in a call to `__builtin_assume_aligned`: an argument
/// the prototype cannot convert, too few or too many arguments, and a
/// misalignment that is not an integer. A null `void *` stands in.
#[test]
fn test_assume_aligned_rejects_bad_arguments() {
    let decls = "struct S { int a; } s; char *p; double d;";
    for stmt in [
        "__builtin_assume_aligned(s, 16)",
        "__builtin_assume_aligned(p, s)",
        "__builtin_assume_aligned(p)",
        "__builtin_assume_aligned(p, 16, 0, 1)",
        "__builtin_assume_aligned(p, 16, d)",
        "__builtin_assume_aligned(p, 16, p)",
    ] {
        let before = crate::diag::error_count();
        with_statement_expr(decls, stmt, |p, e| {
            // The count is process-wide and only grows, so a concurrent test
            // can add to it but never hide this one's error.
            assert!(crate::diag::error_count() > before, "{stmt}: accepted");
            assert_eq!(e.typ, Some(p.types.void_ptr_id), "{stmt}: result type");
            assert!(
                matches!(&e.kind, ExprKind::Cast { expr, .. }
                    if matches!(expr.kind, ExprKind::IntLit(0))),
                "{stmt}: built {:?}",
                e.kind
            );
        });
    }
}

/// An argument a builtin requires to be an integer constant is one only if
/// it is an integer constant expression (C17 6.6p6): an enumerator, a cast
/// of a floating constant and `sizeof` are; a floating constant, a `const`
/// object and a variable are not. The range decides in from out.
#[test]
fn test_constant_argument_is_an_integer_constant_expression() {
    use super::builtin_args::ConstantArgument::{InRange, NotConstant, OutOfRange};
    let decls = "enum E { A = 2 }; const int ci = 1; int i; double d;";
    for (stmt, expected) in [
        ("3", InRange(3)),
        ("A", InRange(2)),
        ("(int)1.0", InRange(1)),
        ("sizeof(int) - 3", InRange(1)),
        ("4", OutOfRange(4)),
        ("-1", OutOfRange(-1)),
        ("1.0", NotConstant),
        ("ci", NotConstant),
        ("i", NotConstant),
        ("d", NotConstant),
    ] {
        let got = with_statement_expr(decls, stmt, |p, e| p.constant_argument(e, 0..=3));
        assert_eq!(got, expected, "{stmt}");
    }
}

/// What gcc calls integral: the integer types, `_Bool` and enumerations --
/// not a complex integer, a floating type or a pointer.
#[test]
fn test_is_integral_is_gccs_integral_type() {
    let decls = "enum E { A } e; _Bool b; char c; __int128 w; unsigned long u;\
                 _Complex int ci; double d; int *p;";
    for (stmt, integral) in [
        ("e", true),
        ("b", true),
        ("c", true),
        ("w", true),
        ("u", true),
        ("ci", false),
        ("d", false),
        ("p", false),
    ] {
        let got = with_statement_expr(decls, stmt, |p, e| p.is_integral(e.typ.unwrap()));
        assert_eq!(got, integral, "{stmt}");
    }
}

/// The classification builtins take any real floating argument and nothing
/// else; a rejection is an error.
#[test]
fn test_require_floating_argument_takes_real_floating_only() {
    let decls = "float f; long double ld; _Float16 h; const double cd = 0; int i;\
                 enum E { A } e; _Bool b; char *p; _Complex double z; struct S { int a; } s;";
    for (stmt, floating) in [
        ("f", true),
        ("ld", true),
        ("h", true),
        ("cd", true),
        ("i", false),
        ("e", false),
        ("b", false),
        ("p", false),
        ("z", false),
        ("s", false),
    ] {
        let before = crate::diag::error_count();
        let got = with_statement_expr(decls, stmt, |p, e| {
            p.require_floating_argument(e, crate::kw::BUILTIN_ISNAN)
        });
        assert_eq!(got, floating, "{stmt}");
        if !floating {
            assert!(crate::diag::error_count() > before, "{stmt}: not reported");
        }
    }
}

/// A count is judged against a minimum and an optional maximum, as every
/// call's is.
#[test]
fn test_check_argument_count_bounds() {
    for (given, min, max, ok) in [
        (2, 2, Some(2), true),
        (1, 2, Some(2), false),
        (3, 2, Some(2), false),
        (5, 1, None, true),
        (0, 1, None, false),
        (3, 0, Some(3), true),
        (4, 0, Some(3), false),
    ] {
        let got = with_statement_expr("", "0", |p, _| {
            p.check_argument_count(
                Some(crate::kw::BUILTIN_FFS),
                given,
                min,
                max,
                p.current_pos(),
            )
        });
        assert_eq!(got, ok, "{given} of {min}..{max:?}");
    }
}

/// A builtin call rejected by its checks is not built: a zero of its type
/// stands in, so nothing downstream sees an operand it cannot handle.
#[test]
fn test_rejected_builtin_calls_are_a_typed_zero() {
    let decls = "int i; double d; _Bool b; char *p; struct S { int a; } s;\
                 struct I; __builtin_va_list ap;";
    for (stmt, typ) in [
        ("__builtin_isnan(i)", TypeKind::Int),
        ("__builtin_fpclassify(i, 1, 2, 3, 4, d)", TypeKind::Int),
        ("__builtin_complex(1, 2)", TypeKind::Complex),
        ("__builtin_complex(1.0f, 2.0)", TypeKind::Complex),
        ("__builtin_add_overflow(1, 2, &d)", TypeKind::Bool),
        ("__builtin_add_overflow(1, 2, &b)", TypeKind::Bool),
        ("__builtin_mul_overflow_p(1, 2, b)", TypeKind::Bool),
        ("__builtin_object_size(p, i)", TypeKind::Long),
        ("__builtin_prefetch(p, i)", TypeKind::Void),
        ("__atomic_fetch_add(&b, 1, 0)", TypeKind::Bool),
        ("__atomic_load_n(i, 0)", TypeKind::Int),
        ("__atomic_always_lock_free(i, 0)", TypeKind::Bool),
        ("__builtin_alloca(s)", TypeKind::Pointer),
        ("__builtin_va_arg(ap, void)", TypeKind::Int),
        ("__builtin_va_arg(ap, struct I)", TypeKind::Int),
        ("__builtin_va_arg(ap, int[])", TypeKind::Int),
        ("__builtin_va_arg(ap, int(void))", TypeKind::Int),
    ] {
        let before = crate::diag::error_count();
        with_statement_expr(decls, stmt, |p, e| {
            assert!(crate::diag::error_count() > before, "{stmt}: accepted");
            assert_eq!(p.types.kind(e.typ.unwrap()), typ, "{stmt}: type");
            let zero = match &e.kind {
                ExprKind::Cast { expr, .. } => expr,
                _ => e,
            };
            assert!(
                matches!(zero.kind, ExprKind::IntLit(0)),
                "{stmt}: built {:?}",
                e.kind
            );
        });
    }
}

/// `va_arg` takes any complete object type (C17 7.16.1.1p2) -- an array, a
/// pointer to a variably modified one, a defined tag, a type the default
/// argument promotions change (gcc only warns) -- and yields a value of it.
#[test]
fn test_va_arg_of_a_complete_object_type_is_built() {
    let decls = "struct S { int a; } s; enum E { A }; struct I; __builtin_va_list ap; int n;";
    for (stmt, typ) in [
        ("__builtin_va_arg(ap, int[3])", TypeKind::Array),
        ("__builtin_va_arg(ap, int(*)[n])", TypeKind::Pointer),
        ("__builtin_va_arg(ap, struct S)", TypeKind::Struct),
        ("__builtin_va_arg(ap, struct I *)", TypeKind::Pointer),
        ("__builtin_va_arg(ap, enum E)", TypeKind::Enum),
        ("__builtin_va_arg(ap, char)", TypeKind::Char),
        ("__builtin_va_arg(ap, float)", TypeKind::Float),
    ] {
        with_statement_expr(decls, stmt, |p, e| {
            // A variably modified type-name's extents wrap the value.
            let value = match &e.kind {
                ExprKind::VmTypeName { expr, .. } => expr,
                _ => e,
            };
            assert!(
                matches!(value.kind, ExprKind::VaArg { .. }),
                "{stmt}: built {:?}",
                e.kind
            );
            assert_eq!(p.types.kind(e.typ.unwrap()), typ, "{stmt}: type");
        });
    }
}

/// The suffixed classification builtins and the typed checked arithmetic
/// have gcc's prototypes, so their arguments convert: `__builtin_isnanf(i)`
/// tests a `float`, `__builtin_sadd_overflow(1.5, ...)` adds `int`s.
#[test]
fn test_prototyped_generic_builtins_convert_their_arguments() {
    let decls = "int i; long double ld;";
    with_statement_expr(decls, "__builtin_isnanf(i)", |p, e| {
        let ExprKind::FpTest { arg, .. } = &e.kind else {
            panic!("built {:?}", e.kind);
        };
        assert_eq!(arg.typ, Some(p.types.float_id));
    });
    with_statement_expr(decls, "__builtin_signbitl(i)", |p, e| {
        let ExprKind::FpTest { arg, .. } = &e.kind else {
            panic!("built {:?}", e.kind);
        };
        assert_eq!(arg.typ, Some(p.types.longdouble_id));
    });
    with_statement_expr(decls, "__builtin_sadd_overflow(1.5, ld, &i)", |p, e| {
        let ExprKind::CheckedArith { a, b, .. } = &e.kind else {
            panic!("built {:?}", e.kind);
        };
        assert_eq!(a.typ, Some(p.types.int_id));
        assert_eq!(b.typ, Some(p.types.int_id));
    });
}

// ============================================================================
// Operand constraints of the operators (C17 6.5.3.3, 6.5.5-6.5.15)
// ============================================================================

/// A table of types for the operand-rule tests: one of each shape an operand
/// can have once arrays and functions have decayed.
struct OperandTypes {
    types: TypeTable,
    structure: crate::types::TypeId,
    union: crate::types::TypeId,
    complex_int: crate::types::TypeId,
    long_ptr: crate::types::TypeId,
    fn_ptr: crate::types::TypeId,
}

fn operand_types() -> OperandTypes {
    use crate::types::{RecordDef, Type};
    let mut types = TypeTable::new(&Target::host());
    let structure = types.intern_struct(RecordDef::incomplete(None));
    let union = types.intern_union(RecordDef::incomplete(None));
    let complex_int = types.make_complex(types.int_id).unwrap();
    let long_ptr = types.intern(Type::pointer(types.long_id));
    let function = types.intern(Type::function(types.int_id, vec![], false, false));
    let fn_ptr = types.intern(Type::pointer(function));
    OperandTypes {
        types,
        structure,
        union,
        complex_int,
        long_ptr,
        fn_ptr,
    }
}

/// Which types each operand class admits. A structure or union is in none of
/// them; a complex integer is not an integer, though `is_integer` says so.
#[test]
fn operand_class_admits_its_types_and_no_aggregate() {
    use super::operand_rule::OperandClass::*;
    let t = operand_types();
    let ty = &t.types;
    // (type, Integer, IntegerOrComplex, Real, Arithmetic, Scalar)
    let table = [
        (ty.int_id, [true, true, true, true, true]),
        (ty.bool_id, [true, true, true, true, true]),
        (ty.double_id, [false, false, true, true, true]),
        (ty.complex_double_id, [false, true, false, true, true]),
        (t.complex_int, [false, true, false, true, true]),
        (ty.int_ptr_id, [false, false, false, false, true]),
        (t.structure, [false, false, false, false, false]),
        (t.union, [false, false, false, false, false]),
        (ty.void_id, [false, false, false, false, false]),
    ];
    for (typ, expected) in table {
        for (class, want) in [Integer, IntegerOrComplex, Real, Arithmetic, Scalar]
            .into_iter()
            .zip(expected)
        {
            assert_eq!(
                class.admits(ty, typ),
                want,
                "{:?} of {}",
                class,
                ty.format_type(typ, None)
            );
        }
    }
}

/// The unary operators' classes, as gcc applies them: `~` takes a complex
/// operand (its conjugate), and `++` a complex one too.
#[test]
fn unary_operator_classes() {
    use super::operand_rule::{OperandClass, UnaryOperator};
    for (op, class, name) in [
        (UnaryOperator::Plus, OperandClass::Arithmetic, "unary plus"),
        (
            UnaryOperator::Minus,
            OperandClass::Arithmetic,
            "unary minus",
        ),
        (
            UnaryOperator::Complement,
            OperandClass::IntegerOrComplex,
            "bit-complement",
        ),
        (
            UnaryOperator::Not,
            OperandClass::Scalar,
            "unary exclamation mark",
        ),
        (UnaryOperator::Increment, OperandClass::Scalar, "increment"),
        (UnaryOperator::Decrement, OperandClass::Scalar, "decrement"),
    ] {
        assert_eq!(op.operand_class(), class);
        assert_eq!(op.name(), name);
    }
}

/// Every binary operator against representative operand pairs, with gcc's
/// verdict for each.
#[test]
fn binary_operand_verdicts() {
    use super::operand_rule::{binary_operand_verdict, Operand, OperandVerdict::*};
    let t = operand_types();
    let ty = &t.types;
    let v = |typ| Operand {
        typ,
        null_constant: false,
    };
    let zero = Operand {
        typ: ty.int_id,
        null_constant: true,
    };
    let (int, dbl, cplx, ptr, s) = (
        v(ty.int_id),
        v(ty.double_id),
        v(ty.complex_double_id),
        v(ty.int_ptr_id),
        v(t.structure),
    );
    let (lptr, vptr, fptr) = (v(t.long_ptr), v(ty.void_ptr_id), v(t.fn_ptr));
    let vnull = Operand {
        typ: ty.void_ptr_id,
        null_constant: true,
    };
    use BinaryOp::*;
    let table = [
        // Aggregates satisfy no operator.
        (Add, s, int, Invalid),
        (Add, int, s, Invalid),
        (Mul, s, s, Invalid),
        (Eq, s, s, Invalid),
        (Lt, int, s, Invalid),
        (LogAnd, int, v(t.union), Invalid),
        (BitAnd, s, int, Invalid),
        // Integer-only operators.
        (Mod, dbl, int, Invalid),
        (Mod, cplx, int, Invalid),
        (Shl, int, cplx, Invalid),
        (BitXor, v(t.complex_int), int, Invalid),
        (Shr, ptr, int, Invalid),
        (BitOr, v(ty.bool_id), int, Valid),
        // Arithmetic, complex included.
        (Mul, cplx, dbl, Valid),
        (Mul, ptr, int, Invalid),
        (Eq, cplx, int, Valid),
        (Lt, cplx, int, Invalid),
        // Pointer forms of + and -.
        (Add, ptr, int, Valid),
        (Add, int, ptr, Valid),
        (Add, ptr, ptr, Invalid),
        (Add, ptr, dbl, Invalid),
        (Sub, ptr, int, Valid),
        (Sub, int, ptr, Invalid),
        (Sub, ptr, ptr, Valid),
        (Sub, ptr, lptr, Invalid),
        (Sub, ptr, vptr, Invalid),
        // Comparisons with pointers.
        (Lt, ptr, ptr, Valid),
        (Lt, ptr, lptr, DistinctPointers),
        (Lt, ptr, vptr, DistinctPointers),
        (Eq, ptr, vptr, Valid),
        (Eq, ptr, lptr, DistinctPointers),
        (Eq, ptr, int, PointerInteger),
        (Gt, int, ptr, PointerInteger),
        (Eq, ptr, zero, Valid),
        (Gt, ptr, zero, Valid),
        (Eq, ptr, dbl, Invalid),
        // `void *` against a function pointer: gcc's -pedantic extension
        // for equality, unless the `void *` is a null pointer constant, and
        // distinct types for ordering.
        (Eq, vptr, fptr, FunctionPointerVoid),
        (Ne, fptr, vptr, FunctionPointerVoid),
        (Eq, fptr, vnull, Valid),
        (Lt, vptr, fptr, DistinctPointers),
        (Eq, ptr, fptr, DistinctPointers),
        // Logical operators take any scalar.
        (LogOr, ptr, cplx, Valid),
        (LogAnd, s, int, Invalid),
    ];
    for (op, l, r, want) in table {
        assert_eq!(
            binary_operand_verdict(ty, op, l, r),
            want,
            "{} {} {}",
            ty.format_type(l.typ, None),
            op.spelling(),
            ty.format_type(r.typ, None)
        );
    }
}

/// Pointers to arrays whose elements differ only in qualifiers: gcc takes
/// C2x's rule that an array is exactly as qualified as its elements, so
/// `char (*)[19] - const char (*)[19]` is a valid difference (glibc's nss
/// subtracts so) and the comparisons are of compatible pointers; only
/// `-pedantic` objects. Arrays of different element types stay invalid.
#[test]
fn binary_operand_verdicts_qualified_arrays() {
    use super::operand_rule::{binary_operand_verdict, Operand, OperandVerdict::*};
    use crate::types::{ArrayExtent, Type};
    let mut ty = TypeTable::new(&Target::host());
    let (char_id, int_id, long_id) = (ty.char_id, ty.int_id, ty.long_id);
    let mut ptr_to_array = |elem: TypeId, n: usize, quals: TypeModifiers| {
        let elem = ty.qualified_with(elem, quals);
        let array = ty.intern(Type::array_of(
            elem,
            ArrayExtent::Known(crate::units::ElemCount::from_usize(n)),
        ));
        Operand {
            typ: ty.intern(Type::pointer(array)),
            null_constant: false,
        }
    };
    let plain = ptr_to_array(char_id, 19, TypeModifiers::empty());
    let konst = ptr_to_array(char_id, 19, TypeModifiers::CONST);
    let vol = ptr_to_array(int_id, 3, TypeModifiers::VOLATILE);
    let cint = ptr_to_array(int_id, 3, TypeModifiers::CONST);
    let clong = ptr_to_array(long_id, 3, TypeModifiers::CONST);
    let short = ptr_to_array(char_id, 18, TypeModifiers::CONST);
    use BinaryOp::*;
    let table = [
        (Sub, plain, konst, QualifiedArrays),
        (Sub, konst, plain, QualifiedArrays),
        (Sub, vol, cint, QualifiedArrays),
        (Lt, plain, konst, QualifiedArrays),
        (Eq, konst, plain, QualifiedArrays),
        (Sub, konst, konst, Valid),
        (Sub, cint, clong, Invalid),
        (Sub, plain, short, Invalid),
        (Eq, cint, clong, DistinctPointers),
    ];
    for (op, l, r, want) in table {
        assert_eq!(
            binary_operand_verdict(&ty, op, l, r),
            want,
            "{} {} {}",
            ty.format_type(l.typ, None),
            op.spelling(),
            ty.format_type(r.typ, None)
        );
    }
}

/// C17 6.7.6.2p1: an array's element type shall be neither incomplete nor a
/// function type, wherever the array type is formed -- a declaration, a
/// parameter, a member, a pointer to it, a type-name -- and the type is still
/// formed, so parsing carries on.
#[test]
fn test_array_of_incomplete_element_type_is_reported() {
    for src in [
        "struct I; extern struct I a[2];",
        "struct I; struct I (*q)[2]; struct I { int x; };",
        "struct I; void f(struct I a[]);",
        "struct I; struct S { struct I m[2]; };",
        "enum E; extern enum E a[2];",
        "extern int a[3][];",
        "extern int (a[2])[];",
        "extern void x[2];",
        "void (a[2]);",
        "int (a[2])(void);",
        "int n = sizeof(struct I[2]);",
        "int n = sizeof(void[2]);",
        "int n = sizeof(int[2](void));",
    ] {
        let before = crate::diag::error_count();
        parse_tu(src).unwrap_or_else(|e| panic!("{src}: {e:?}"));
        assert!(crate::diag::error_count() > before, "{src}: accepted");
    }
}

/// A suffix reads left to right from the identifier: `a[2](void)` is an
/// array of two functions, not a function returning an array, and a grouped
/// declarator's extents apply over the outer suffix.
#[test]
fn test_array_suffix_derivation_order() {
    let (decl, types, _, _) = parse_decl("int a[2](void);").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Array);
    assert_eq!(
        types.kind(types.base_type(typ).unwrap()),
        TypeKind::Function
    );

    let (decl, types, _, _) = parse_decl("int (a[2])[3];").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.array_extent(typ).known().map(|n| n.get()), Some(2));
    let elem = types.base_type(typ).unwrap();
    assert_eq!(types.array_extent(elem).known().map(|n| n.get()), Some(3));
    assert_eq!(types.kind(types.base_type(elem).unwrap()), TypeKind::Int);
}

/// The type of a conditional expression whose arms are pointers, or a pointer
/// and something else (C17 6.5.15p6), spelled as gcc's `_Generic` reports it.
///
/// A null pointer constant takes the other arm's type, even when it is
/// `(void *)0` -- which is a pointer, but is not what the arm contributes.
/// Compatible pointees merge to their composite type, so an array of unknown
/// size meets `[3]` as `[3]` and a function without a prototype meets
/// `(void)` as `(void)`. Pointers to incompatible types give `void *`, which
/// is gcc's answer, and a pointer beside a nonzero integer stays a pointer.
#[test]
fn test_conditional_pointer_result_types() {
    let decls = "int c; int *p; char *cp; const int *cip; volatile int *vip; \
                 void *vp; const void *cvp; int (*fp)(void); int (*fnp)(); \
                 const int (*cap)[]; int (*a3)[3]; unsigned *up;";
    for (expr, want) in [
        ("c ? p : (void *)0", "int *"),
        ("c ? (void *)0 : p", "int *"),
        ("c ? cip : (void *)0", "const int *"),
        ("c ? fp : (void *)0", "int (*)(void)"),
        ("c ? p : 0", "int *"),
        ("c ? p : 0L", "int *"),
        ("c ? p : (const void *)0", "const void *"),
        ("c ? p : (char *)0", "void *"),
        ("c ? p : cp", "void *"),
        ("c ? cip : cp", "void *"),
        ("c ? p : up", "void *"),
        ("c ? p : 1", "int *"),
        ("c ? 5 : vip", "volatile int *"),
        ("c ? p : vp", "void *"),
        ("c ? cip : vp", "const void *"),
        ("c ? cvp : vip", "const volatile void *"),
        ("c ? cip : vip", "const volatile int *"),
        ("c ? cap : a3", "const int (*)[3]"),
        ("c ? a3 : cap", "const int (*)[3]"),
        ("c ? fnp : fp", "int (*)(void)"),
        ("c ? fp : fnp", "int (*)(void)"),
        ("c ? fp : vp", "void *"),
    ] {
        let src = format!("{decls} __typeof__({expr}) r;");
        let (tu, types, _, _) = parse_tu(&src).unwrap();
        let Some(ExternalDecl::Declaration(decl)) = tu.items.last() else {
            panic!("{expr}: expected a declaration");
        };
        let typ = decl.declarators[0].typ;
        assert_eq!(types.format_type(typ, None), want, "{expr}");
    }
}

/// One `void` arm makes the conditional `void`, as gcc types it, whichever
/// arm it is and whatever the other is -- so its value cannot be used, and
/// the only diagnostic is gcc's `-pedantic` one, which is off here.
#[test]
fn test_conditional_with_one_void_arm_is_void() {
    let decls = "void f(void); int c, x; int *p; struct S { int a; } s;";
    for expr in ["c ? f() : x", "c ? x : f()", "c ? p : f()", "c ? f() : s"] {
        let src = format!("{decls} __typeof__({expr}) *r;");
        let before = crate::diag::error_count();
        let (tu, types, _, _) = parse_tu(&src).unwrap();
        assert_eq!(crate::diag::error_count(), before, "{expr}: an error");
        let Some(ExternalDecl::Declaration(decl)) = tu.items.last() else {
            panic!("{expr}: expected a declaration");
        };
        let typ = decl.declarators[0].typ;
        assert_eq!(types.format_type(typ, None), "void *", "{expr}");
    }
}

/// C17 6.5.15p3 admits only these pairs of arms; any other is an error, which
/// leaves the conditional untyped so no enclosing operator reports it again.
/// The accepted pairs are proved in `cc/tests/diagnostics`, where a stray
/// error from a concurrent test cannot reach the count.
#[test]
fn test_conditional_mismatched_arms_are_errors() {
    for src in [
        "struct S { int a; } s; struct T { int a; } t; int c; void f(void) { c ? s : t; }",
        "struct S { int a; } s; int c; void f(void) { c ? s : 1; }",
        "int *p; int c; void f(void) { c ? 1.0 : p; }",
        "int *p; int c; void f(void) { c ? p : 0.0; }",
    ] {
        let before = crate::diag::error_count();
        parse_tu(src).unwrap_or_else(|e| panic!("{src}: {e:?}"));
        assert!(crate::diag::error_count() > before, "{src}: accepted");
    }
}

/// `cleanup(fn)` belongs to the declarator it is written on, or to every
/// declarator when written among the specifiers, as gcc reads it; a trailing
/// one replaces the specifiers'. Each becomes the checked call `fn(&var)`,
/// and a `static` gets none.
#[test]
fn test_cleanup_attribute_reaches_its_declarator() {
    let src = "void c(int *p); void d(int *p);\n\
               void f(void) {\n\
                 int a, b __attribute__((cleanup(c))), e;\n\
                 __attribute__((cleanup(d))) int g, h __attribute__((__cleanup__(c)));\n\
                 int __attribute__((cleanup(c))) i = 1, j = 2;\n\
                 static int s __attribute__((cleanup(c)));\n\
                 int k __attribute__((cleanup(d))) = sizeof(long), l;\n\
               }\n";
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let (tu, _types, strings, symbols) = parse_tu_for(src, &target).unwrap();
    let name = |sym| strings.get(symbols.get(sym).name).to_string();
    let body = tu
        .items
        .iter()
        .find_map(|item| match item {
            ExternalDecl::FunctionDef(f) => Some(&f.body),
            _ => None,
        })
        .unwrap();
    let Stmt::Block(items) = body else {
        panic!("a function body is a block");
    };
    let mut got = Vec::new();
    for item in items {
        let BlockItem::Declaration(decl) = item else {
            continue;
        };
        for d in &decl.declarators {
            let cleanup = d.cleanup.as_ref().map(|call| {
                let ExprKind::Call { func, args, .. } = &call.kind else {
                    panic!("a cleanup is a call");
                };
                let ExprKind::Ident(callee) = func.kind else {
                    panic!("a cleanup calls its function by name");
                };
                // The one argument is the variable's own address.
                let [arg] = &args[..] else {
                    panic!("a cleanup takes one argument");
                };
                assert!(
                    matches!(&arg.kind, ExprKind::Unary { op: UnaryOp::AddrOf, operand }
                        if matches!(operand.kind, ExprKind::Ident(v) if v == d.symbol)),
                    "the argument of {}'s cleanup is &{0}",
                    name(d.symbol)
                );
                name(callee)
            });
            got.push((name(d.symbol), cleanup));
        }
    }
    let want: Vec<(String, Option<String>)> = [
        ("a", None),
        ("b", Some("c")),
        ("e", None),
        ("g", Some("d")),
        ("h", Some("c")),
        ("i", Some("c")),
        ("j", Some("c")),
        ("s", None),
        ("k", Some("d")),
        ("l", None),
    ]
    .into_iter()
    .map(|(n, c)| (n.to_string(), c.map(str::to_string)))
    .collect();
    assert_eq!(got, want);
}

/// `target("...")` and `target_clones(...)` reach the definition's
/// attributes, accumulated over its declarations as gcc accumulates them:
/// one written on a prototype applies to the definition after it.
#[test]
fn test_target_attributes_reach_the_definition() {
    use crate::target::{Arch, Os};
    use crate::target_attr::{parse_target, parse_target_clones};
    let x86 = Target::new(Arch::X86_64, Os::Linux);
    let (tu, _types, strings, _symbols) = parse_tu_for(
        "__attribute__((__target__(\"sse4.1,popcnt\"))) int e(int);\n\
         int e(int x) { return x; }\n\
         __attribute__((target_clones(\"sse4.2\", \"default\"))) int s(int x) { return x; }\n\
         int p(int x) { return x; }\n",
        &x86,
    )
    .unwrap();
    let def = |name: &str| {
        tu.items
            .iter()
            .find_map(|item| match item {
                ExternalDecl::FunctionDef(f) if strings.get(f.name) == name => Some(f),
                _ => None,
            })
            .unwrap()
    };
    assert_eq!(
        def("e").attrs.target,
        Some(parse_target("sse4.1,popcnt", Arch::X86_64).0)
    );
    assert!(def("e").attrs.clones.is_none());
    let items = ["sse4.2".to_string(), "default".to_string()];
    assert_eq!(
        def("s").attrs.clones,
        parse_target_clones(&items, Arch::X86_64).0
    );
    assert!(def("s").attrs.clones.is_some());
    assert!(def("p").attrs.target.is_none() && def("p").attrs.clones.is_none());
}

#[test]
fn test_conditional_promotes_bitfields() {
    let src = r#"
struct S {
    unsigned u3:3;
    unsigned u31:31;
    unsigned u32:32;
    unsigned long ul31:31;
    unsigned long ul32:32;
    unsigned long long ull31:31;
    unsigned long long ull33:33;
};
int check(struct S s, int c) {
    _Static_assert(_Generic(c ? s.u3 : 1, int: 1, default: 0), "u3");
    _Static_assert(_Generic(c ? s.u31 : 1, int: 1, default: 0), "u31");
    _Static_assert(_Generic(c ? s.u32 : 1, unsigned int: 1, default: 0), "u32");
    _Static_assert(_Generic(c ? s.ul31 : 1, int: 1, default: 0), "ul31");
    _Static_assert(_Generic(c ? s.ul32 : 1, unsigned int: 1, default: 0), "ul32");
    _Static_assert(_Generic(c ? s.ull31 : 1, int: 1, default: 0), "ull31");
    // GCC / C17 6.7.2.1p10: a wide bit-field keeps its own precision type
    // (neither promoted to int/unsigned int nor equal to 64-bit unsigned long
    // long), and widens to unsigned long long when combined with a 64-bit operand.
    _Static_assert(
        _Generic(c ? s.ull33 : 1, int: 0, unsigned int: 0, unsigned long long: 0, default: 1),
        "ull33 keeps 33-bit precision"
    );
    _Static_assert(
        _Generic(c ? s.ull33 : 1ULL, unsigned long long: 1, default: 0),
        "ull33 + 1ULL widens to unsigned long long"
    );
    _Static_assert(_Generic(s.u31 ?: 1, int: 1, default: 0), "elvis u31");
    return 0;
}
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_array_parameter_qualifiers() {
    let src = r#"
typedef int T1[];
typedef const int T2[];
void proto(int ca[const 2], int va[volatile 2], int ra[restrict 2],
           int sca[static const 2], int bare[const], int (pa)[const 2],
           const T1 c, T2 d) {
    _Static_assert(_Generic(&ca, int *const *: 1, default: 0), "ca");
    _Static_assert(_Generic(&va, int *volatile *: 1, default: 0), "va");
    _Static_assert(_Generic(&ra, int *restrict *: 1, default: 0), "ra");
    _Static_assert(_Generic(&sca, int *const *: 1, default: 0), "sca");
    _Static_assert(_Generic(&bare, int *const *: 1, default: 0), "bare");
    _Static_assert(_Generic(&pa, int *const *: 1, default: 0), "pa");
    _Static_assert(_Generic(&c, const int **: 1, default: 0), "const typedef array");
    _Static_assert(_Generic(&d, const int **: 1, default: 0), "typedef const array");
}
void knr(a)
    int a[const 2];
{
    _Static_assert(_Generic(&a, int *const *: 1, default: 0), "knr");
}
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_parenthesized_array_abstract_declarator() {
    let src = r#"
typedef int intx4[4];
int f8(intx4, int);
int f8(int ([4]), int);
int f8(int y[4], int i) { return y[i]; }
_Static_assert(sizeof(int ([4])) == 4 * sizeof(int), "parenthesized array type-name");
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_label_may_shadow_typedef_name() {
    let src = r#"
typedef int x;
int f(int k) {
    x v = k;
    if (v > 0) goto x;
    return 0;
x:
    return v;
}
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_knr_param_struct_tag_stays_in_function_scope() {
    let src = r#"
void func4(q)
    struct p { int a; int b; int c; } *q;
{
    struct p local = *q;
    (void)local.c;
}
struct p { int a; int b; int c; int d; };
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_distinct_scope_struct_tags_incompatible() {
    let src = r#"
struct S;
void f(struct S *p);
void g(void) {
    struct S { int x; } s;
    f(&s);
}
"#;
    crate::diag::capture_diagnostics();
    parse_tu(src).unwrap();
    let lines = crate::diag::take_captured_diagnostics();
    assert!(
        lines
            .iter()
            .any(|l| l.contains("incompatible pointer type")),
        "expected incompatible pointer warning for distinct struct S tags, got: {lines:?}"
    );
}

#[test]
fn test_transparent_union_propagates_to_qualified_copies() {
    let src = r#"
union U { int *i; long *l; };
extern const union U cu;
typedef union U TU __attribute__((transparent_union));
const union U cu;
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_zero_length_array_conflicts_with_sized_redeclaration() {
    let src = "extern int a[0];\nint a[5];\n";
    crate::diag::capture_diagnostics();
    parse_tu(src).unwrap();
    let lines = crate::diag::take_captured_diagnostics();
    assert!(
        lines.iter().any(|l| l.contains("conflicting types")),
        "expected conflicting types for extern int a[0]; int a[5];, got: {lines:?}"
    );
}

#[test]
fn test_knr_vla_parameter_binds_earlier_param_and_preserves_vm_dims() {
    let src = r#"
int f(n, a) int n; int a[n][n]; { return a[1][1] + (int)sizeof(a[0]); }
int h(n, a) int n; int a[][n]; { return a[2][0]; }
"#;
    let before = crate::diag::error_count();
    let (tu, _, _, _) = parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
    for item in &tu.items {
        if let ExternalDecl::FunctionDef(f) = item {
            assert_eq!(
                f.params[1].vm_dims.len(),
                1,
                "K&R VLA parameter should preserve inner vm_dims"
            );
        }
    }
}

#[test]
fn test_error_in_typename_does_not_leak_scope() {
    let src = r#"
void f(void) {
    (void)sizeof(struct { int a[({ for (int zz = 0; zz < ; ) ; 1; })]; });
}
void g(void) {
    int y = zz;
    (void)y;
}
"#;
    crate::diag::capture_diagnostics();
    let _ = parse_tu(src);
    let lines = crate::diag::take_captured_diagnostics();
    assert!(
        lines.iter().any(|l| l.contains("'zz' undeclared")),
        "expected 'zz' to be undeclared in g() after error recovery in f(), got: {lines:?}"
    );
}

#[test]
fn test_type_table_preserves_real_target_and_unqualifies_vectors() {
    let mut target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    target.short_wchar = true;
    target.plain_char = crate::target::CharSignedness::Unsigned;
    let mut types = TypeTable::new(&target);
    assert!(types.target().short_wchar);
    assert_eq!(
        types.target().plain_char,
        crate::target::CharSignedness::Unsigned
    );
    let vec_ty = types.vector_of(types.int_id, 4, None);
    let const_vec = types.qualified_with(vec_ty, TypeModifiers::CONST);
    let unqual = types.unqualified_through_arrays(const_vec);
    assert!(types.qualifiers(unqual).is_empty());
    assert!(types.types_compatible_qualified(unqual, vec_ty));
}

#[test]
fn test_parser_nesting_depth_limit_reports_error_cleanly() {
    std::thread::Builder::new()
        .stack_size(256 * 1024 * 1024)
        .spawn(|| {
            let depth = 10_300;
            let src = format!("int x = {}1{};", "(".repeat(depth), ")".repeat(depth));
            let Err(err) = parse_tu(&src) else {
                panic!("expected nesting depth error");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected error: {}",
                err.message
            );
            // Nested compound blocks, prefix chains, and nested calls are all
            // bounded cleanly by the nesting guard too (PARSER-5).
            let deep_blocks = format!("void f(void) {}{}", "{".repeat(depth), "}".repeat(depth));
            let Err(err) = parse_tu(&deep_blocks) else {
                panic!("expected nesting depth error on blocks");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected block error: {}",
                err.message
            );
            let deep_not = format!("int f(int x) {{ return {}x; }}", "!".repeat(depth));
            let Err(err) = parse_tu(&deep_not) else {
                panic!("expected nesting depth error on prefix chain");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected prefix error: {}",
                err.message
            );
            // Right-recursive assignment, ternary, elvis, typeof, nested
            // structs, and nested abstract parameter lists must all hit the
            // nesting depth guard cleanly (PARSER-5).
            let deep_assign = format!("void f(int a) {{ {}1; }}", "a = ".repeat(depth));
            let Err(err) = parse_tu(&deep_assign) else {
                panic!("expected nesting depth error on assignment chain");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected assign error: {}",
                err.message
            );
            let deep_ternary = format!("int f(int a) {{ return {}0; }}", "a ? 1 : ".repeat(depth));
            let Err(err) = parse_tu(&deep_ternary) else {
                panic!("expected nesting depth error on ternary chain");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected ternary error: {}",
                err.message
            );
            let deep_elvis = format!("int f(int a) {{ return {}0; }}", "a ?: ".repeat(depth));
            let Err(err) = parse_tu(&deep_elvis) else {
                panic!("expected nesting depth error on elvis chain");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected elvis error: {}",
                err.message
            );
            let deep_typeof = format!("{}int{} x;", "__typeof__(".repeat(depth), ")".repeat(depth));
            // `try_parse_type_name` recovers via `diag::error` + resync rather
            // than aborting the TU, so check that it diagnoses the depth error
            // without overflowing the stack.
            let before = crate::diag::error_count();
            let _ = parse_tu(&deep_typeof);
            assert!(
                crate::diag::error_count() > before,
                "expected nesting depth diagnostic on typeof chain"
            );
            let deep_struct = format!(
                "{}int x;{} s;",
                "struct { ".repeat(depth),
                " } a;".repeat(depth)
            );
            let Err(err) = parse_tu(&deep_struct) else {
                panic!("expected nesting depth error on nested structs");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected struct error: {}",
                err.message
            );
            let deep_params = format!(
                "void f({}void{});",
                "void (".repeat(depth),
                ")".repeat(depth)
            );
            let Err(err) = parse_tu(&deep_params) else {
                panic!("expected nesting depth error on nested parameter lists");
            };
            assert!(
                err.message.contains("nesting depth limit exceeded"),
                "unexpected params error: {}",
                err.message
            );
        })
        .unwrap()
        .join()
        .unwrap();
}

/// Syntax errors describe tokens in plain English rather than Rust `Debug`
/// output (`Number("2")`, `StreamEnd`, `None`) (PARSER-14).
#[test]
fn test_syntax_errors_use_human_token_descriptions() {
    let Err(err1) = parse_tu("int x = 1 2;") else {
        panic!("expected syntax error");
    };
    assert!(
        err1.message.contains("numeric constant") && !err1.message.contains("Number("),
        "unexpected error: {}",
        err1.message
    );
    let Err(err2) = parse_tu("int f(void) { return ") else {
        panic!("expected syntax error");
    };
    assert!(
        err2.message.contains("end of input") && !err2.message.contains("StreamEnd"),
        "unexpected error: {}",
        err2.message
    );
}

#[test]
fn test_offsetof_invalid_member_diagnoses_without_panic() {
    let src = r#"
struct S { int a; };
struct U;
unsigned long f1(void) { return __builtin_offsetof(struct S, nosuch); }
unsigned long f2(void) { return __builtin_offsetof(struct S, a.b); }
unsigned long f3(void) { return __builtin_offsetof(struct S, a[1]); }
unsigned long f4(void) { return __builtin_offsetof(int, a); }
unsigned long f5(void) { return __builtin_offsetof(struct U, a); }
"#;
    crate::diag::capture_diagnostics();
    parse_tu(src).unwrap();
    let lines = crate::diag::take_captured_diagnostics();
    assert!(lines
        .iter()
        .any(|l| l.contains("has no member named 'nosuch'")));
    assert!(lines.iter().any(|l| l.contains("not a structure or union")));
    assert!(lines
        .iter()
        .any(|l| l.contains("neither array nor pointer")));
    assert!(lines.iter().any(|l| l.contains("undefined type")));
}

#[test]
fn test_sizeof_typeof_with_declarator_suffix_and_compound_literal() {
    let src = r#"
void f(int x, char c) {
    _Static_assert(sizeof(typeof(x) *) == sizeof(int *), "ptr");
    _Static_assert(sizeof(typeof(c)[4]) == 4, "array");
    _Static_assert(sizeof(typeof(x) const) == sizeof(int), "const");
    _Static_assert(sizeof(typeof(x)(*)(void)) == sizeof(int (*)(void)), "fnptr");
    _Static_assert(sizeof((typeof(x)){1}) == sizeof(int), "compound");
}
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
}

#[test]
fn test_builtin_expect_is_long_rvalue_and_overflow_atomic_return_bool() {
    let src = r#"
void f(int x, int arr[10]) {
    _Static_assert(_Generic(__builtin_expect(x, 1), long: 1, default: 0), "long");
    _Static_assert(sizeof(__builtin_expect(arr, 1)) == sizeof(long), "decayed");
    int res;
    _Static_assert(_Generic(__builtin_add_overflow(1, 2, &res), _Bool: 1, default: 0), "ovf bool");
    _Static_assert(_Generic(__atomic_compare_exchange_n(&res, &res, 1, 0, 0, 0), _Bool: 1, default: 0), "cas bool");
}
"#;
    let before = crate::diag::error_count();
    parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);

    // Must not be assignable or addressable.
    crate::diag::capture_diagnostics();
    parse_tu("void g(int x) { __builtin_expect(x, 1) = 5; (void)&__builtin_expect(x, 1); }\n")
        .unwrap();
    let lines = crate::diag::take_captured_diagnostics();
    assert!(
        lines
            .iter()
            .filter(|l| l.contains("lvalue required"))
            .count()
            >= 2,
        "expected lvalue errors for __builtin_expect, got: {lines:?}"
    );
}

#[test]
fn test_c11_atomic_argument_validation_and_generic_type_formatting() {
    let src = r#"
struct S { int x; };
void f(struct S s, double d, int x) {
    (void)__c11_atomic_load(5, 5);
    (void)__c11_atomic_fetch_add(s, 1, 5);
    (void)__c11_atomic_fetch_add(&d, 1, 5);
    (void)__c11_atomic_compare_exchange_strong(&x, 3, 4, 5, 5);
    (void)_Generic(&s, int: 1);
}
"#;
    crate::diag::capture_diagnostics();
    parse_tu(src).unwrap();
    let lines = crate::diag::take_captured_diagnostics();
    assert!(
        lines
            .iter()
            .filter(|l| l.contains("incompatible with argument"))
            .count()
            >= 4,
        "expected 4 __c11_atomic_* diagnostics, got: {lines:?}"
    );
    assert!(
        lines.iter().any(|l| l.contains("struct S *")),
        "expected formatted 'struct S *' in _Generic diagnostic, got: {lines:?}"
    );
}

#[test]
fn test_null_pointer_constant_rejects_non_ice_expressions() {
    let src = r#"
void f(int x) {
    int *p;
    p = 0 && x;
    p = 0 ? x : 0;
    p = 0.0 == 1.0;
    p = (int)+0.0f;
    (void)p;
}
"#;
    crate::diag::capture_diagnostics();
    parse_tu(src).unwrap();
    let lines = crate::diag::take_captured_diagnostics();
    assert!(
        lines
            .iter()
            .filter(|l| l.contains("makes pointer from integer"))
            .count()
            >= 4,
        "expected 4 non-NPC integer-to-pointer warnings, got: {lines:?}"
    );
}

#[test]
fn test_bitfield_wide_and_float_operands_not_truncated() {
    let src = r#"
struct E { unsigned long long addr:48; unsigned long long pfn:40; };
struct B { unsigned u7:7; };
void f(struct E e, unsigned long long off, struct B b) {
    (void)(e.addr + off);
    (void)(e.pfn + 1.0);
    _Static_assert(_Generic((b.u7 = 5) - 6, int: 1, default: 0), "assign bitfield promotes");
    _Static_assert(_Generic((b.u7 += 5) - 6, int: 1, default: 0), "compound bitfield promotes");
    _Static_assert(_Generic((++b.u7) - 6, int: 1, default: 0), "preinc bitfield promotes");
    _Static_assert(_Generic((b.u7, b.u7) - 128, int: 1, default: 0), "comma bitfield promotes");
}
"#;
    let before = crate::diag::error_count();
    let (tu, types, _, _) = parse_tu(src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
    let ExternalDecl::FunctionDef(func) = &tu.items[2] else {
        panic!("expected f");
    };
    let Stmt::Block(items) = &func.body else {
        panic!("expected block");
    };
    // Both `e.addr + off` and `e.pfn + 1.0` must widen off BitfieldInt.
    for item in items.iter().take(2) {
        if let BlockItem::Statement(stmt) = item {
            if let Stmt::Expr(Expr {
                kind: ExprKind::Cast { expr, .. },
                ..
            }) = stmt.as_ref()
            {
                assert_eq!(
                    expr.typ.and_then(|t| types.bitfield_precision(t)),
                    None,
                    "wide/float operand must not leave bitfield_precision narrowing: {expr:?}"
                );
            }
        }
    }
}

#[test]
fn test_long_constant_sum_parses_linearly() {
    let mut src = String::from("int x = 1");
    for _ in 0..5000 {
        src.push_str("+1");
    }
    src.push_str(";\n");
    let start = std::time::Instant::now();
    let before = crate::diag::error_count();
    parse_tu(&src).unwrap();
    assert_eq!(crate::diag::error_count(), before);
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "5000-term constant sum took {:?}",
        start.elapsed()
    );
}

#[test]
fn test_wide_bitfield_constexpr_switch_and_vector_checks() {
    // HIGH-3: constexpr folds BitfieldInt at its declared bit precision.
    let src_const = r#"
struct S { unsigned long long u40 : 40; };
extern struct S s;
_Static_assert((0 ? s.u40 : -1) == 0xffffffffffULL, "ternary -1 narrows to 40 bits");
_Static_assert(-(0 ? s.u40 : 1) == 0xffffffffffULL, "unary - narrows to 40 bits");
"#;
    let before = crate::diag::error_count();
    parse_tu(src_const).unwrap();
    assert_eq!(crate::diag::error_count(), before);

    // HIGH-2: switch case conversion narrows to wide bit-field precision,
    // diagnosing duplicate cases that collide modulo 2^40.
    let src_switch_dup = r#"
struct S { unsigned long long u40 : 40; };
int f(struct S s) {
    switch (s.u40) {
        case -1: return 1;
        case 0xffffffffffULL: return 2;
        default: return 0;
    }
}
"#;
    let before = crate::diag::error_count();
    let (tu, types, strings, symbols) = parse_tu(src_switch_dup).unwrap();
    crate::parse::stmt_check::check_translation_unit(
        &tu,
        &symbols,
        &types,
        &strings,
        crate::float::FpRounding::ToNearest,
    );
    assert!(
        crate::diag::error_count() > before,
        "case -1 and case 0xffffffffffULL must collide in switch(s.u40)"
    );

    // MEDIUM-1: vector initializer list type-checks every positional element.
    let src_vec_init = r#"
typedef int v4 __attribute__((vector_size(16)));
struct S { int a; };
v4 f(struct S s) { v4 x = { s, 2, 3, 4 }; return x; }
"#;
    let before = crate::diag::error_count();
    let _ = parse_tu(src_vec_init);
    assert!(
        crate::diag::error_count() > before,
        "incompatible struct in vector initializer must error"
    );

    // MEDIUM-2: &v[0] on a register vector variable is rejected.
    let src_reg_vec = r#"
typedef int v4 __attribute__((vector_size(16)));
int *f(void) { register v4 v = {1,2,3,4}; return &v[0]; }
"#;
    let before = crate::diag::error_count();
    let _ = parse_tu(src_reg_vec);
    assert!(
        crate::diag::error_count() > before,
        "&v[0] on register vector must error"
    );
}
