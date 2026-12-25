//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parser unit tests: semantic checks, switch, labels, and constant_p
//

#![allow(clippy::approx_constant)]

use super::test_parser::{
    parse_expr, parse_expr_for, parse_expr_under, parse_expr_with_vars, parse_tu, parse_tu_for,
    with_statement_expr_for,
};
use super::test_parser_semantics::{linux_targets, x86_64_linux};
use super::test_parser_stmts::{parse_decl, parse_func};
use crate::parse::ast::{
    BlockItem, CalleeBinding, Declaration, Expr, ExprKind, ExternalDecl, FpTest, Label, LibFn,
    Stmt, TranslationUnit,
};
use crate::parse::parser::Parser;
use crate::strings::StringTable;
use crate::symbol::SymbolTable;
use crate::target::Target;
use crate::token::lexer::Tokenizer;
use crate::types::{TypeId, TypeKind, TypeModifiers, TypeTable};

/// `vector_size` folds its argument the same way.
#[test]
fn test_attr_vector_size_constant_expression() {
    let (tu, types, _strings, _symbols) = parse_tu(
        "typedef int V __attribute__((vector_size(2 * sizeof(int)))); \
         typedef float W __attribute__((vector_size(sizeof(float) * 4))); \
         V v; W w;",
    )
    .unwrap();
    for (item, size) in [(2, 8), (3, 16)] {
        let ExternalDecl::Declaration(ref decl) = tu.items[item] else {
            panic!("Expected Declaration");
        };
        assert_eq!(types.byte_size(decl.declarators[0].typ).get(), size);
    }
}

#[test]
fn test_attr_aligned_nonpow2_ignored() {
    // Non-power-of-2 is diagnosed and not applied
    let (decl, _types, _strings, _symbols) =
        parse_decl("int __attribute__((aligned(3))) x;").unwrap();
    assert_eq!(decl.declarators[0].explicit_align, None);
}

#[test]
fn test_int128_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("__int128 x;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int128);
    assert!(!types.is_unsigned(decl.declarators[0].typ));
}

#[test]
fn test_int128_t_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("__int128_t x;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int128);
    assert!(!types.is_unsigned(decl.declarators[0].typ));
}

#[test]
fn test_uint128_t_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("__uint128_t x;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int128);
    assert!(types.is_unsigned(decl.declarators[0].typ));
}

#[test]
fn test_unsigned_int128_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("unsigned __int128 x;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int128);
    assert!(types.is_unsigned(decl.declarators[0].typ));
}

#[test]
fn test_signed_int128_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("signed __int128 x;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int128);
    assert!(!types.is_unsigned(decl.declarators[0].typ));
}

#[test]
fn test_int128_sizeof() {
    let (_, types, _, _) = parse_decl("__int128 x;").unwrap();
    assert_eq!(types.value_bits(types.int128_id).get(), 128);
    assert_eq!(types.value_bits(types.uint128_id).get(), 128);
    assert_eq!(types.align(types.int128_id).bytes(), 16);
    assert_eq!(types.align(types.uint128_id).bytes(), 16);
}

#[test]
fn test_int128_struct_member() {
    let code = "struct s { __uint128_t v[32]; } x;";
    let (decl, types, _strings, _symbols) = parse_decl(code).unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Struct);
    // 32 * 16 = 512 bytes
    assert_eq!(types.byte_size(typ).get(), 512);
}

// C11 `_Generic` type-generic selection (C17 6.5.1.1)

/// `_Generic` is resolved at parse time and the *selected* association's
/// expression is returned verbatim -- there is no `ExprKind::Generic`. These
/// tests assert exactly that, since it is the property everything downstream
/// (constant folding, `cflow`/`cxref` visitors, the linearizer's exhaustive
/// match) relies on.
#[test]
fn test_generic_selects_matching_association() {
    let (expr, _types, _strings, _symbols) =
        parse_expr("_Generic(1, int: 11, double: 22, default: 33)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(11)));
}

#[test]
fn test_generic_falls_back_to_default() {
    let (expr, _types, _strings, _symbols) =
        parse_expr("_Generic(1.0f, int: 11, double: 22, default: 33)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(33)));
}

#[test]
fn test_generic_selects_by_float_type() {
    let (expr, _types, _strings, _symbols) =
        parse_expr("_Generic(1.0, int: 11, double: 22, default: 33)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(22)));
}

/// The result carries the selected expression's own type, not the controlling
/// expression's.
#[test]
fn test_generic_result_type_is_the_selected_arm() {
    let (expr, types, _strings, _symbols) =
        parse_expr("_Generic(1, int: 1.5, default: 2)").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Double);
}

#[test]
fn test_generic_nested() {
    let (expr, _types, _strings, _symbols) =
        parse_expr("_Generic(1, int: _Generic(1.0, double: 7, default: 8), default: 9)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(7)));
}

/// A `default`-only selection is legal and always chosen.
#[test]
fn test_generic_default_only() {
    let (expr, _types, _strings, _symbols) = parse_expr("_Generic(1, default: 5)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(5)));
}

/// The controlling expression contributes its type after lvalue conversion,
/// so a qualified type selects the unqualified association (6.5.1.1p2).
#[test]
fn test_generic_strips_qualifiers_from_the_controlling_type() {
    let (expr, _types, _strings, _symbols) =
        parse_expr("_Generic((const int)1, int: 11, default: 22)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(11)));
}

/// `default` need not come last, and association order does not matter.
#[test]
fn test_generic_default_may_precede_associations() {
    let (expr, _types, _strings, _symbols) =
        parse_expr("_Generic(1, default: 33, int: 11)").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(11)));
}

/// C17 6.7.2p2 lists the declaration specifiers as a *set*: `int long` names
/// the same type as `long int`, and `int short` the same as `short int`.
///
/// The specifier tally settled `base_kind` on whichever of the two arrived
/// first, so `long` reaching an already-`int` tally left the kind at `Int`
/// and produced a four-byte `long`. Only this order broke; every test in the
/// suite spelled the size first.
#[test]
fn test_size_specifier_after_int_still_names_the_size() {
    for (src, want) in [
        ("long int x;", TypeKind::Long),
        ("int long x;", TypeKind::Long),
        ("short int x;", TypeKind::Short),
        ("int short x;", TypeKind::Short),
        ("long long int x;", TypeKind::LongLong),
        ("int long long x;", TypeKind::LongLong),
        ("long int long x;", TypeKind::LongLong),
        ("unsigned int long x;", TypeKind::Long),
        ("int unsigned long x;", TypeKind::Long),
    ] {
        let (decl, types, _strings, _symbols) = parse_decl(src).unwrap();
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), want, "{src}");
    }
}

/// A size named twice in either order is still `long long`, and the
/// unsignedness of the spelling survives the promotion of the kind.
#[test]
fn test_size_specifier_order_preserves_signedness() {
    let (decl, types, _strings, _symbols) = parse_decl("int unsigned long x;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Long);
    assert!(types.modifiers(typ).contains(TypeModifiers::UNSIGNED));
}

/// A `switch` body that is not a compound statement must still contain the
/// statement its `case` label prefixes.
///
/// When a `case` label was a marker carrying the value and not the labeled
/// statement, `switch (x) case 1: return 2;` gave the marker the entire body
/// and made the `return` a *sibling* of the switch -- reached whatever the
/// value of `x`.
#[test]
fn test_switch_with_non_compound_body_keeps_its_labelled_statement() {
    let (func, _types, _strings, _symbols) =
        parse_func("int f(int x) { switch (x) case 1: return 2; return 0; }").unwrap();

    let Stmt::Block(items) = &func.body else {
        panic!("function body is not a block");
    };
    // The switch and the trailing `return 0;` -- and nothing else. The
    // labelled statement must not escape the switch, which is what this has
    // always been about; it now stays because the label *holds* it rather
    // than because a synthetic block was wrapped around the pair.
    assert_eq!(
        items.len(),
        2,
        "the labelled statement escaped the switch: {items:#?}"
    );

    let BlockItem::Statement(first) = &items[0] else {
        panic!("first item is not a statement")
    };
    let Stmt::Switch { body, .. } = &**first else {
        panic!("first item is not a switch: {first:#?}");
    };
    // One statement, as C17 6.8.4 says: the label, carrying its own.
    let Stmt::Labeled {
        labels,
        stmt: labelled,
    } = &**body
    else {
        panic!("switch body is not the case label: {body:#?}");
    };
    assert!(
        matches!(labels.as_slice(), [Label::Case(..)]),
        "{labels:#?}"
    );
    assert!(matches!(**labelled, Stmt::Return(Some(_))), "{labelled:#?}");
}

/// The converse: a body that opens a block, and one that carries no label, are
/// shaped exactly as before. Without these the fix could pass by wrapping
/// every switch body, which would churn the lowering of every existing switch.
#[test]
fn test_switch_bodies_that_need_no_wrapping_are_unchanged() {
    let (func, _types, _strings, _symbols) =
        parse_func("int f(int x) { switch (x) { case 1: return 2; } return 0; }").unwrap();
    let Stmt::Block(items) = &func.body else {
        panic!("not a block")
    };
    let BlockItem::Statement(first) = &items[0] else {
        panic!("first item is not a statement")
    };
    let Stmt::Switch { body, .. } = &**first else {
        panic!("not a switch")
    };
    let Stmt::Block(inner) = &**body else {
        panic!("a braced body should stay a block")
    };
    // One item now -- the label and the statement it carries -- where the
    // label used to be a marker with the statement beside it.
    assert_eq!(inner.len(), 1, "{inner:#?}");

    // No label at all: the single statement is returned verbatim, not wrapped.
    let (func, _types, _strings, _symbols) =
        parse_func("int f(int x) { int n = 0; switch (x) n = 5; return n; }").unwrap();
    let Stmt::Block(items) = &func.body else {
        panic!("not a block")
    };
    let BlockItem::Statement(second) = &items[1] else {
        panic!("second item is not a statement")
    };
    let Stmt::Switch { body, .. } = &**second else {
        panic!("not a switch")
    };
    assert!(
        matches!(**body, Stmt::Expr(_)),
        "an unlabelled body gained a wrapper: {body:#?}"
    );
}

// Libc-alias builtins: the type of the synthesized declaration
//
// These lower to an ordinary call to the same-named library function. When no
// header has declared it -- which is the case the torture suite exercises --
// c17 synthesizes the declaration, and the return type it picks is what the
// call expression carries. A pointer-returning entry typed `int` here
// truncates the returned address to 32 bits at run time.

/// Every pointer-returning libc alias must parse to a pointer-typed call.
#[test]
fn test_library_builtin_pointer_returns() {
    for (call, base) in [
        ("__builtin_strcpy(0, 0)", TypeKind::Char),
        ("__builtin_strncpy(0, 0, 0)", TypeKind::Char),
        ("__builtin_stpcpy(0, 0)", TypeKind::Char),
        ("__builtin_strcat(0, 0)", TypeKind::Char),
        ("__builtin_strncat(0, 0, 0)", TypeKind::Char),
        ("__builtin_strchr(0, 0)", TypeKind::Char),
        ("__builtin_strrchr(0, 0)", TypeKind::Char),
        ("__builtin_strstr(0, 0)", TypeKind::Char),
        ("__builtin_malloc(0)", TypeKind::Void),
        ("__builtin_calloc(0, 0)", TypeKind::Void),
        ("__builtin_realloc(0, 0)", TypeKind::Void),
    ] {
        let (expr, types, _, _) = parse_expr(call).unwrap();
        assert!(
            matches!(expr.kind, ExprKind::Call { .. }),
            "{call} did not lower to a call"
        );
        let typ = expr.typ.unwrap_or_else(|| panic!("{call} has no type"));
        assert_eq!(
            types.kind(typ),
            TypeKind::Pointer,
            "{call} returns {:?}, not a pointer -- a 64-bit address would be truncated",
            types.kind(typ)
        );
        assert_eq!(
            types.kind(types.base_type(typ).unwrap()),
            base,
            "{call} points at the wrong type"
        );
    }
}

/// The integer- and void-returning aliases, for the same reason in reverse:
/// widening `int` to a pointer would be just as wrong.
#[test]
fn test_library_builtin_scalar_returns() {
    for (call, want) in [
        ("__builtin_memcmp(0, 0, 1)", TypeKind::Int),
        ("__builtin_strncmp(0, 0, 1)", TypeKind::Int),
        ("__builtin_printf(0)", TypeKind::Int),
        ("__builtin_sprintf(0, 0)", TypeKind::Int),
        ("__builtin_snprintf(0, 0, 0)", TypeKind::Int),
        ("__builtin_puts(0)", TypeKind::Int),
        ("__builtin_abort()", TypeKind::Void),
        ("__builtin_exit(0)", TypeKind::Void),
        ("__builtin_free(0)", TypeKind::Void),
    ] {
        let (expr, types, _, _) = parse_expr(call).unwrap();
        assert!(
            matches!(expr.kind, ExprKind::Call { .. }),
            "{call} did not lower to a call"
        );
        let typ = expr.typ.unwrap_or_else(|| panic!("{call} has no type"));
        assert_eq!(types.kind(typ), want, "{call} has the wrong return type");
    }
}

/// The printf family is variadic *after* a fixed format argument. Declaring it
/// variadic from argument zero misplaces that argument on Apple arm64, where
/// variadic arguments go on the stack and fixed ones stay in registers.
#[test]
fn test_library_builtin_printf_family_fixed_arity() {
    for (call, fixed) in [
        ("__builtin_printf(0)", 1usize),
        ("__builtin_sprintf(0, 0)", 2),
        ("__builtin_snprintf(0, 0, 0)", 3),
    ] {
        let (expr, types, _, _) = parse_expr(call).unwrap();
        let ExprKind::Call { func, .. } = &expr.kind else {
            panic!("{call} did not lower to a call");
        };
        let ftyp = func.typ.unwrap();
        let info = types.fn_type(ftyp).expect("function type");
        assert!(info.variadic, "{call} must be variadic");
        assert_eq!(
            info.params.as_ref().map(|p| p.len()),
            Some(fixed),
            "{call} has the wrong fixed-argument count"
        );
    }
}

// __complex__ / __complex: gcc's spellings of _Complex
//
// Without them, `__complex__ float f(void)` parses as a declaration naming no
// type and draws the implicit-int diagnostic, which blames the wrong thing.

/// All three spellings produce the same type.
#[test]
fn test_gnu_complex_spellings_agree() {
    let mut seen: Vec<(&str, TypeKind, u32)> = Vec::new();
    for decl in [
        "_Complex double v;",
        "__complex__ double v;",
        "__complex double v;",
    ] {
        let (d, types, _, _) = parse_decl(decl).unwrap_or_else(|e| panic!("{decl}: {e:?}"));
        let typ = d.declarators[0].typ;
        seen.push((decl, types.kind(typ), types.value_bits(typ).get()));
    }
    let (first_spelling, first_kind, first_bits) = seen[0];
    for (spelling, kind, bits) in &seen[1..] {
        assert_eq!(
            (*kind, *bits),
            (first_kind, first_bits),
            "{spelling} gave a different type than {first_spelling}"
        );
    }
    // And it really is complex, not a bare double that happened to match.
    assert_eq!(first_bits, 128, "_Complex double should be two doubles");
}

/// The GNU spellings carry the COMPLEX modifier in a type-name position too
/// (a cast or a `sizeof`), not only in a declaration.
#[test]
fn test_gnu_complex_in_type_name() {
    for spelling in ["_Complex float", "__complex__ float", "__complex float"] {
        let src = format!("sizeof({spelling})");
        let (expr, types, _, _) = parse_expr(&src)
            .unwrap_or_else(|e| panic!("{spelling} failed to parse as a type name: {e:?}"));
        let ExprKind::SizeofType(typ, _) = expr.kind else {
            panic!("sizeof({spelling}) gave {:?}", expr.kind);
        };
        assert_eq!(
            types.value_bits(typ).get(),
            64,
            "{spelling} in a type name is not a complex float"
        );
    }
}

/// `_Imaginary` is a type specifier c17 provides no type for (C17 6.7.2p2;
/// the types are Annex G's): every use is diagnosed, and the declaration goes
/// on as `_Complex` so nothing after it trips over the same mistake.
///
/// It used to be tagged only as a reserved name, so `_Imaginary double x;`
/// was not a declaration at all: it drew implicit-int and then "keyword
/// cannot be used as a name", neither of which names the actual problem.
#[test]
fn test_imaginary_is_diagnosed_and_recovers_as_complex() {
    for decl in [
        "_Imaginary double v;",
        "double _Imaginary v;",
        "_Imaginary v;",
    ] {
        let before = crate::diag::error_count();
        let (d, types, _, _) = parse_decl(decl).unwrap_or_else(|e| panic!("{decl}: {e:?}"));
        // The count is process-wide and only grows, so a concurrent test can
        // add to it but never hide this one's error.
        assert!(
            crate::diag::error_count() > before,
            "{decl}: _Imaginary was accepted without a diagnostic"
        );
        let typ = d.declarators[0].typ;
        assert!(
            types.is_complex(typ),
            "{decl}: did not recover as a complex type"
        );
    }
    // In a type-name (a cast, `sizeof`) it is always the specifier.
    let before = crate::diag::error_count();
    let (expr, types, _, _) =
        parse_expr("sizeof(float _Imaginary)").unwrap_or_else(|e| panic!("{e:?}"));
    assert!(crate::diag::error_count() > before);
    let ExprKind::SizeofType(typ, _) = expr.kind else {
        panic!("sizeof(float _Imaginary) gave {:?}", expr.kind);
    };
    assert_eq!(types.value_bits(typ).get(), 64);
}

/// Where only a declarator's name can stand, `_Imaginary` is that name, as a
/// typedef name would be: `int _Imaginary;` misuses a keyword, and must say
/// so rather than complain that c17 lacks imaginary types.
#[test]
fn test_imaginary_in_name_position_is_a_keyword_misused() {
    for src in [
        "int _Imaginary;",
        "int _Imaginary = 0;",
        "int _Imaginary[2];",
        "int _Imaginary, y;",
        "void g(int _Imaginary);",
        "int _Imaginary(void);",
        "struct S { int _Imaginary : 3; };",
    ] {
        match parse_tu(src) {
            Err(e) => assert!(
                e.to_string()
                    .contains("'_Imaginary' is a keyword and cannot be used as a name"),
                "{src}: wrong message: {e}"
            ),
            Ok(_) => panic!("{src}: accepted a keyword as a name"),
        }
    }
}

/// `_Complex` applies to the integer types too, and doubles their size.
///
/// The `COMPLEX` size multiplier reached only the floating kinds, so
/// `sizeof(_Complex int)` was 4 -- the width of one half -- and every write
/// of an imaginary part landed one object past the end of the storage.
#[test]
fn test_complex_integer_type_sizes() {
    for (spelling, want_bits) in [
        ("_Complex signed char", 16),
        ("_Complex unsigned char", 16),
        ("_Complex short", 32),
        ("_Complex unsigned short", 32),
        ("_Complex int", 64),
        ("_Complex unsigned", 64),
        ("_Complex unsigned int", 64),
        ("_Complex long", 128),
        ("_Complex unsigned long", 128),
        ("_Complex long long", 128),
        // The GNU spellings mean the same thing here as for floating bases.
        ("__complex__ int", 64),
        ("__complex int", 64),
        // And the floating ones are unchanged.
        ("_Complex float", 64),
        ("_Complex double", 128),
    ] {
        let src = format!("sizeof({spelling})");
        let (expr, types, _, _) =
            parse_expr(&src).unwrap_or_else(|e| panic!("{spelling} did not parse: {e:?}"));
        let ExprKind::SizeofType(typ, _) = expr.kind else {
            panic!("sizeof({spelling}) gave {:?}", expr.kind);
        };
        assert_eq!(
            types.value_bits(typ).get(),
            want_bits,
            "{spelling} is the wrong width"
        );
        assert!(types.is_complex(typ), "{spelling} is not complex");
    }
}

/// An imaginary constant with an integer value is a `_Complex int`.
///
/// These were rejected outright while c17 had no complex integer type --
/// deliberately, rather than being given a floating type, which would have
/// changed what the program computes. Both markers are accepted, and the
/// literal becomes a complex value with a zero real part whose *own* type
/// matches the base's family: giving an integer's real half a `FloatLit` made
/// the constant folder carry an integer complex as two floats.
#[test]
fn test_imaginary_integer_constants() {
    for (src, want_bits) in [
        ("2i", 64),
        ("2j", 64),
        ("2I", 64),
        ("200i", 64),
        ("2uli", 128),
        ("2lli", 128),
    ] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let typ = expr.typ.unwrap_or_else(|| panic!("{src} has no type"));
        assert!(
            types.is_complex_integer(typ),
            "{src} should be a complex *integer*"
        );
        assert_eq!(types.value_bits(typ).get(), want_bits, "{src} width");
        let ExprKind::BuiltinComplex { real, imag } = &expr.kind else {
            panic!("{src} gave {:?}", expr.kind);
        };
        // The real half is an integer zero, not a floating one.
        assert!(
            matches!(real.kind, ExprKind::IntLit(0)),
            "{src}: real half is {:?}",
            real.kind
        );
        assert!(
            matches!(imag.kind, ExprKind::IntLit(_)),
            "{src}: imaginary half is {:?}",
            imag.kind
        );
    }

    // The control: the same numbers without a marker stay real.
    for src in ["2", "200", "2ul", "2ll"] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let typ = expr.typ.unwrap_or_else(|| panic!("{src} has no type"));
        assert!(!types.is_complex(typ), "{src} should not be complex");
    }

    // A floating imaginary constant still gets a floating complex type and a
    // floating zero.
    for src in ["1.0i", "1.0fi", "1.0li"] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let typ = expr.typ.unwrap_or_else(|| panic!("{src} has no type"));
        assert!(
            types.is_complex_float(typ),
            "{src} should be a complex float"
        );
        let ExprKind::BuiltinComplex { real, .. } = &expr.kind else {
            panic!("{src} gave {:?}", expr.kind);
        };
        assert!(
            matches!(real.kind, ExprKind::FloatLit(_)),
            "{src}: real half is {:?}",
            real.kind
        );
    }
}

/// The GNU imaginary marker on a hexadecimal floating constant.
///
/// Only the suffix after the binary exponent may carry the marker; before the
/// `p`, `a`-`f` are digits, so `0xfp0i` is `15i` and not a `float`. The marker
/// combines with `f`/`l` on either side, as it does on a decimal constant.
#[test]
fn test_imaginary_hex_float_constants() {
    for (src, want, base) in [
        ("0x1.8p1i", 3.0, 'd'),
        ("0xfp0i", 15.0, 'd'),
        ("0xFp0I", 15.0, 'd'),
        ("0x1p0fi", 1.0, 'f'),
        ("0x1p-1if", 0.5, 'f'),
        ("0x2p-1iL", 1.0, 'l'),
        ("0x1.8p0Li", 1.5, 'l'),
        ("0xAp0j", 10.0, 'd'),
        ("0x1P+2i", 4.0, 'd'),
    ] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let typ = expr.typ.unwrap_or_else(|| panic!("{src} has no type"));
        assert!(
            types.is_complex_float(typ),
            "{src} should be a complex float"
        );
        let ExprKind::BuiltinComplex { real, imag } = &expr.kind else {
            panic!("{src} gave {:?}", expr.kind);
        };
        assert!(
            matches!(real.kind, ExprKind::FloatLit(v) if v.to_f64() == 0.0),
            "{src}: real half is {:?}",
            real.kind
        );
        assert!(
            matches!(imag.kind, ExprKind::FloatLit(v) if v.to_f64() == want),
            "{src}: imaginary half is {:?}",
            imag.kind
        );
        let want_base = match base {
            'f' => types.float_id,
            'l' => types.longdouble_id,
            _ => types.double_id,
        };
        assert_eq!(imag.typ, Some(want_base), "{src} base type");
    }

    // The control: without a marker, a hex float stays real, and its `f`
    // digits are still digits.
    for (src, want) in [("0xfp0", 15.0), ("0x1.8p1", 3.0), ("0xfp0f", 15.0)] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let typ = expr.typ.unwrap_or_else(|| panic!("{src} has no type"));
        assert!(!types.is_complex(typ), "{src} should not be complex");
        assert!(
            matches!(expr.kind, ExprKind::FloatLit(v) if v.to_f64() == want),
            "{src} gave {:?}",
            expr.kind
        );
    }
}

/// The imaginary marker with every `_FloatN` suffix c17 has a type for, in
/// both orders, as gcc accepts it.
///
/// The marker used to be found in "the trailing run of letters", and the
/// digits of `f16` ended that run, so `2.0if16` was rejected while
/// `2.0f16i` was accepted.
#[test]
fn test_imaginary_marker_with_float_n_suffixes() {
    for (suffix, want) in [
        ("f16", TypeKind::Float16),
        ("F16", TypeKind::Float16),
        ("f32", TypeKind::Float),
        ("f64", TypeKind::Double),
        ("f", TypeKind::Float),
        ("l", TypeKind::LongDouble),
        ("", TypeKind::Double),
    ] {
        for marker in ["i", "j", "I", "J"] {
            for src in [
                format!("2.5{marker}{suffix}"),
                format!("2.5{suffix}{marker}"),
                format!("0x1.4p1{marker}{suffix}"),
                format!("0x1.4p1{suffix}{marker}"),
                format!("25e-1{marker}{suffix}"),
            ] {
                let (expr, types, _, _) =
                    parse_expr(&src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
                let typ = expr.typ.unwrap();
                assert!(types.is_complex_float(typ), "{src} should be complex");
                let ExprKind::BuiltinComplex { real, imag } = &expr.kind else {
                    panic!("{src} gave {:?}", expr.kind);
                };
                assert!(
                    matches!(real.kind, ExprKind::FloatLit(v) if v.to_f64() == 0.0),
                    "{src}: real half is {:?}",
                    real.kind
                );
                assert!(
                    matches!(imag.kind, ExprKind::FloatLit(v) if v.to_f64() == 2.5),
                    "{src}: imaginary half is {:?}",
                    imag.kind
                );
                assert_eq!(types.kind(imag.typ.unwrap()), want, "{src} base type");
            }
        }
    }
}

/// `f128`/`q` with the marker in both orders, where the target has binary128.
#[test]
fn test_imaginary_marker_with_binary128_suffixes() {
    for src in ["2.0if128", "2.0f128i", "2.0iq", "2.0qi", "0x1p1iF128"] {
        let (expr, types, _, _) = parse_expr_for(src, &x86_64_linux())
            .unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let ExprKind::BuiltinComplex { imag, .. } = &expr.kind else {
            panic!("{src} gave {:?}", expr.kind);
        };
        assert_eq!(types.kind(imag.typ.unwrap()), TypeKind::Float128, "{src}");
    }
}

/// Where gcc places the marker, and where it does not.
///
/// It may stand between an integer's `u` and its `l`s and on a hex integer,
/// but only once, and never inside another suffix: not between the `f` and
/// the digits of `f16`, not inside `ll`.
#[test]
fn test_imaginary_marker_placement() {
    for (src, want_bits) in [
        ("1uil", 128),
        ("1liu", 128),
        ("1ill", 128),
        ("1llui", 128),
        ("0x1i", 64),
        ("0xfi", 64),
        ("0b1i", 64),
    ] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        let typ = expr.typ.unwrap();
        assert!(types.is_complex_integer(typ), "{src} should be complex int");
        assert_eq!(types.value_bits(typ).get(), want_bits, "{src} width");
    }
    for src in [
        "2.0fi16", "2.0f1i6", "2.0f16ij", "2.0iif", "1lil", "1.0ii", "2.0Lif", "1if16", "1f16i",
    ] {
        assert!(parse_expr(src).is_err(), "{src} should be rejected");
    }
}

/// An automatic object is refused where it is declared only past the frame
/// bound, [`crate::types::TypeTable::MAX_FRAME_BYTES`]: `PTRDIFF_MAX` less what the prologue
/// adds, as gcc's is. Up to it the object has a slot, however far from the
/// frame register; the backends reach it through a register.
///
/// One rule, asked from four places, because an automatic object, a prototyped
/// parameter, a K&R parameter and a compound literal are four different
/// productions bound by four different functions. The three convergence points
/// below them (`Function::add_local`, `Linearizer::insert_local`,
/// `SymbolTable::declare`) all lack a `Position`, and the first two also see
/// compiler temporaries that have no declaration to point at.
///
/// Every object here is past two gigabytes, which is where the bound stood
/// while frame displacements were 32 bits wide.
#[test]
fn test_stack_object_past_the_frame_bound_is_rejected() {
    for src in [
        // An automatic object, in each of the scopes that can declare one.
        "int f(void){ char a[3000000000]; return a[0]; }",
        "int f(void){ int a[600000000]; return a[0]; }",
        "int f(void){ struct S { char x[3000000000]; } s; return s.x[0]; }",
        "int f(void){ register char a[3000000000]; return a[0]; }",
        "int f(void){ { { char a[3000000000]; return a[0]; } } }",
        "int f(void){ for (char a[3000000000];;) return a[0]; }",
        // A by-value parameter, prototyped and unnamed and nested.
        "struct S { char x[3000000000]; }; int f(struct S s);",
        "struct S { char x[3000000000]; }; void f(struct S);",
        "struct S { char x[3000000000]; }; int f(struct S s){ return s.x[0]; }",
        "struct S { char x[3000000000]; }; int (*fp)(struct S);",
        "struct S { char x[3000000000]; }; int f(int, struct S, int);",
        // A K&R parameter, whose real type arrives after the identifier list.
        "struct S { char x[3000000000]; }; int f(a) struct S a; { return a.x[0]; }",
        // A compound literal inside a function: automatic storage duration by
        // C17 6.5.2.5p5, and not a declaration.
        "struct S { char x[3000000000]; };\n\
         void sink(struct S *); void f(void){ sink(&(struct S){0}); }",
    ] {
        if let Err(e) = parse_tu(src) {
            panic!("{src}\nshould have been accepted: {e}");
        }
        // The same declaration of an object of `PTRDIFF_MAX` bytes, which C
        // can describe and no frame can hold.
        let past = src
            .replace("char a[3000000000]", "char a[0x7fffffffffffffff]")
            .replace("int a[600000000]", "char a[0x7fffffffffffffff]")
            .replace("char x[3000000000]", "char x[0x7fffffffffffffff]");
        match parse_tu(&past) {
            Err(e) => assert!(
                e.to_string().contains("maximum stack object size"),
                "{past}\nwas rejected, but not for its size: {e}"
            ),
            Ok(_) => panic!("{past}\nshould have been rejected"),
        }
    }
}

/// Static storage duration is not the frame's problem.
///
/// The guard that keeps the new ceiling from becoming a second, tighter
/// `max_object_bytes`. `array_parameter_decays` and the pointer case are the two
/// that break if the parameter check is moved before the C17 6.7.5.3 adjustment:
/// that parameter is a `char *`. A variable length array has no static extent to
/// measure, so the rule declines to answer: its extent is subtracted from the
/// stack pointer at run time, and the frame holds only a pointer to it.
#[test]
fn test_static_object_larger_than_a_frame_slot_is_accepted() {
    for src in [
        "char big[3000000000];",
        "int f(void){ static char big[3000000000]; return big[0]; }",
        "int f(void){ extern char big[3000000000]; return big[0]; }",
        "_Thread_local char big[3000000000];",
        "int f(char a[3000000000]){ return a[0]; }",
        "struct S { char x[3000000000]; }; int f(struct S *p){ return p->x[0]; }",
        "typedef char T[3000000000]; unsigned long f(void){ return sizeof(T); }",
        "int f(int n){ char a[n]; return a[0]; }",
        "int f(int n){ char a[n][3000000000]; return a[0][0]; }",
        "int f(void){ char a[1000000000]; return a[0]; }",
    ] {
        if let Err(e) = parse_tu(src) {
            panic!("{src}\nshould have parsed: {e}");
        }
    }
}

/// An object may be as large as `PTRDIFF_MAX`, gcc's bound, and `sizeof` and
/// every spelling of a member offset fold exactly up to it.
///
/// The bound was `u64::MAX / 8` because struct layout accumulated its bits in
/// a `usize`, so gcc.c-torture `991014-1` -- a struct of 2^63 - 496 bytes --
/// was refused. Each `_Static_assert` below is gcc's answer.
#[test]
fn test_object_up_to_ptrdiff_max_is_accepted() {
    let src = "\
        struct H { short buf[(1L << 62) - 256]; int a, b, c, d; };\n\
        union U { int a; char buf[(1L << 62) - 256]; };\n\
        struct B { char pad[5000000000L]; int x; unsigned f : 3, g : 5; long y; };\n\
        struct E { char buf[9223372036854775807L]; };\n\
        _Static_assert(sizeof(struct H) == 9223372036854775312UL, \"H\");\n\
        _Static_assert(sizeof(union U) == 4611686018427387648UL, \"U\");\n\
        _Static_assert(sizeof(struct E) == 9223372036854775807UL, \"E\");\n\
        _Static_assert(__builtin_offsetof(struct H, d) == 9223372036854775308UL, \"d\");\n\
        _Static_assert((unsigned long)&((struct H *)0)->b == 9223372036854775300UL, \"b\");\n\
        _Static_assert(__builtin_offsetof(struct B, y) == 5000000008UL, \"y\");\n\
        _Static_assert(sizeof(struct B) == 5000000016UL, \"B\");\n\
        _Static_assert(sizeof(struct B[3]) == 15000000048UL, \"B[3]\");\n\
        _Static_assert(sizeof(char[9223372036854775807L]) == 9223372036854775807UL, \"max\");\n";
    if let Err(e) = parse_tu(src) {
        panic!("should have parsed: {e}");
    }
}

/// One byte past `PTRDIFF_MAX` is refused, in each of the shapes that can
/// reach it, and the message names the bound.
#[test]
fn test_object_past_ptrdiff_max_is_rejected() {
    for (src, needle) in [
        (
            "char a[9223372036854775808UL];",
            "size of array is too large",
        ),
        ("int a[2305843009213693952L];", "size of array is too large"),
        (
            "char a[4000000000L][4000000000L];",
            "size of array is too large",
        ),
        (
            "struct H { short buf[(1L << 62) - 256]; int a; }; struct H h[2];",
            "size of array is too large",
        ),
        (
            "struct S { char a[9223372036854775807L]; int b; };",
            "type 'struct S' is too large",
        ),
        (
            "struct S { char a[9223372036854775807L]; char b; };",
            "type 'struct S' is too large",
        ),
        (
            "struct S { char a[9223372036854775807L]; char b[9223372036854775807L]; \
             char c[9223372036854775807L]; };",
            "type 'struct S' is too large",
        ),
        (
            "union U { char a[9223372036854775807L]; int b; };",
            "type 'union U' is too large",
        ),
        (
            "struct { char a[9223372036854775807L]; int b; } s;",
            "type 'struct <anonymous>' is too large",
        ),
    ] {
        match parse_tu(src) {
            Err(e) => {
                let e = e.to_string();
                assert!(e.contains(needle), "{src}\nwrong message: {e}");
                assert!(
                    e.contains("maximum object size of 9223372036854775807 bytes"),
                    "{src}\nmessage does not name the bound: {e}"
                );
            }
            Ok(_) => panic!("{src}\nshould have been rejected"),
        }
    }
}

/// The level of `__builtin_frame_address`/`__builtin_return_address` is folded
/// at parse time, so the AST carries the number of frames to walk rather than
/// an expression the backend would have to evaluate.
#[test]
fn test_frame_builtin_level_is_a_parsed_constant() {
    let (expr, ..) = parse_expr("__builtin_return_address(1 + 1)").unwrap();
    assert!(matches!(expr.kind, ExprKind::ReturnAddress { level: 2 }));
    let (expr, ..) = parse_expr("__builtin_frame_address(0)").unwrap();
    assert!(matches!(expr.kind, ExprKind::FrameAddress { level: 0 }));
}

/// `__builtin_unwind_init()` takes no arguments and has type void.
#[test]
fn test_unwind_init_parses() {
    let (expr, types, ..) = parse_expr("__builtin_unwind_init()").unwrap();
    assert!(matches!(expr.kind, ExprKind::UnwindInit));
    assert_eq!(expr.typ, Some(types.void_id));
    assert!(parse_expr("__builtin_unwind_init(1)").is_err());
}

/// gcc rejects a level that is not a non-negative integer constant.
#[test]
fn test_frame_builtin_level_must_be_constant() {
    for src in [
        "__builtin_return_address(n)",
        "__builtin_frame_address(n)",
        "__builtin_return_address(-1)",
    ] {
        match parse_expr_with_vars(src, &["n"]) {
            Err(err) => assert!(
                err.message.contains("invalid argument"),
                "{src}: {}",
                err.message
            ),
            Ok(_) => panic!("{src} should be rejected"),
        }
    }
}

/// `aligned` on a function reaches the definition's attributes from every
/// place it can be written -- a prototype's trailing attribute, the position
/// before the specifiers, the definition -- and the largest wins.
#[test]
fn test_function_aligned_attribute_is_gathered() {
    let src = "void a(void) __attribute__((aligned(256)));\n\
               void a(void) {}\n\
               __attribute__((aligned(64))) void b(void) {}\n\
               void c(void) __attribute__((aligned(128)));\n\
               __attribute__((aligned(32))) void c(void) {}\n\
               void d(void) {}\n";
    let (tu, _types, strings, _symbols) = parse_tu(src).unwrap();
    let aligns: Vec<(String, Option<u32>)> = tu
        .items
        .iter()
        .filter_map(|item| match item {
            ExternalDecl::FunctionDef(f) => Some((strings.get(f.name).to_string(), f.attrs.align)),
            _ => None,
        })
        .collect();
    assert_eq!(
        aligns,
        [
            ("a".to_string(), Some(256)),
            ("b".to_string(), Some(64)),
            ("c".to_string(), Some(128)),
            ("d".to_string(), None),
        ]
    );
}

/// `__alignof__` of an aligned function is a constant the parser folds.
#[test]
fn test_alignof_of_an_aligned_function() {
    let src = "void f(void) __attribute__((aligned(512)));\n\
               unsigned long n = __alignof__(f);\n";
    let (tu, ..) = parse_tu(src).unwrap();
    let init = tu.items.iter().find_map(|item| match item {
        ExternalDecl::Declaration(d) => d.declarators.first()?.init.clone(),
        _ => None,
    });
    let init = init.expect("n has an initializer");
    assert!(
        matches!(init.kind, ExprKind::IntLit(512)),
        "{:?}",
        init.kind
    );
}

/// `__builtin_signbit` reads the sign at its argument's own type, a
/// `_Float16` widened to `float`; `__builtin_signbitf` and
/// `__builtin_signbitl` convert theirs to the type they name. Each is a bit
/// test, never a call.
#[test]
fn test_signbit_is_type_generic() {
    let (tu, types, _, _) = parse_tu(
        "float f; double d; long double l; _Float16 h;\n\
         int a = 0; void t(void) { a = __builtin_signbit(f); a = __builtin_signbit(d); \
         a = __builtin_signbit(l); a = __builtin_signbit(h); a = __builtin_signbitf(d); \
         a = __builtin_signbitl(f); }\n",
    )
    .unwrap();
    let body = tu
        .items
        .iter()
        .find_map(|i| match i {
            ExternalDecl::FunctionDef(f) => Some(&f.body),
            _ => None,
        })
        .unwrap();
    let Stmt::Block(items) = body else {
        panic!("expected a block")
    };
    let rhs: Vec<&Expr> = items
        .iter()
        .filter_map(|i| match i {
            BlockItem::Statement(s) => match s.as_ref() {
                Stmt::Expr(e) => match &e.kind {
                    ExprKind::Assign { value, .. } => Some(value.as_ref()),
                    _ => None,
                },
                _ => None,
            },
            _ => None,
        })
        .collect();
    let want = [
        types.float_id,
        types.double_id,
        types.longdouble_id,
        types.float_id,
        types.float_id,
        types.longdouble_id,
    ];
    assert_eq!(rhs.len(), want.len());
    for (i, (e, typ)) in rhs.iter().zip(want).enumerate() {
        assert_eq!(e.typ, Some(types.int_id), "#{i}");
        match &e.kind {
            ExprKind::FpTest {
                test: FpTest::SignBit,
                arg,
            } => assert_eq!(arg.typ, Some(typ), "#{i}: the operand's type"),
            other => panic!("#{i}: expected a sign-bit test, got {other:?}"),
        }
    }
}

/// `__builtin_issignaling` tests its operand at the operand's own type, on
/// every target and for every floating type: unlike `signbit`, it can take
/// no conversion on the way, since converting a signalling NaN to another
/// format quiets it.
#[test]
fn test_issignaling_tests_its_operand_unconverted() {
    use crate::target::{Arch, Os};
    let types = [
        "float",
        "double",
        "long double",
        "_Float16",
        "_Float32",
        "_Float64",
        "_Float128",
        "_Float32x",
        "_Float64x",
    ];
    for arch in [Arch::X86_64, Arch::Aarch64] {
        let target = Target::new(arch, Os::Linux);
        for t in types {
            with_statement_expr_for(
                &target,
                &format!("{t} v;"),
                "__builtin_issignaling(v)",
                |p, e| {
                    assert_eq!(e.typ, Some(p.types.int_id), "{arch:?} {t}");
                    let ExprKind::FpTest {
                        test: FpTest::IsSignaling,
                        arg,
                    } = &e.kind
                    else {
                        panic!(
                            "{arch:?} {t}: expected an issignaling test, got {:?}",
                            e.kind
                        );
                    };
                    assert!(
                        matches!(arg.kind, ExprKind::Ident(_)),
                        "{arch:?} {t}: the operand is converted: {:?}",
                        arg.kind
                    );
                    assert_eq!(p.eval_const_expr(e), None, "{arch:?} {t}: a variable");
                },
            );
        }
    }
}

/// `__builtin_issignaling` of a constant is an integer constant expression,
/// as in gcc 13, and the constant is quieted wherever the program would
/// quiet it: a conversion to another format and arithmetic quiet it, a
/// negation and a conversion to the same format do not.
#[test]
fn test_issignaling_of_a_constant_is_a_constant_expression() {
    use crate::target::{Arch, Os};
    let cases = [
        ("__builtin_nans(\"\")", 1),
        ("__builtin_nansf(\"0x123\")", 1),
        ("__builtin_nansl(\"\")", 1),
        ("__builtin_nansf16(\"\")", 1),
        ("__builtin_nansf128(\"\")", 1),
        ("__builtin_nansf32x(\"\")", 1),
        ("__builtin_nansf64x(\"\")", 1),
        ("-__builtin_nans(\"\")", 1),
        ("(double)__builtin_nansf32x(\"\")", 1),
        ("__builtin_nan(\"\")", 0),
        ("__builtin_nanl(\"0x234\")", 0),
        ("__builtin_inf()", 0),
        ("-__builtin_inff()", 0),
        ("0.0L", 0),
        ("1.5", 0),
        ("(float)__builtin_nans(\"\")", 0),
        ("(long double)__builtin_nans(\"\")", 0),
        ("__builtin_nans(\"\") * 1.0", 0),
        ("__builtin_nansf(\"\") + 0.0f", 0),
    ];
    for target in [
        Target::new(Arch::X86_64, Os::Linux),
        Target::new(Arch::Aarch64, Os::Linux),
        Target::new(Arch::Aarch64, Os::MacOS),
    ] {
        for (arg, want) in cases {
            // Apple has no binary128, so neither of the types that are one.
            let wide = arg.contains("f128") || arg.contains("f64x");
            if wide && target.os == Os::MacOS {
                continue;
            }
            // Apple's `long double` is `double`, so that conversion is none.
            let same_format = target.os == Os::MacOS && arg.starts_with("(long double)");
            let want = if same_format { 1 } else { want };
            let call = format!("__builtin_issignaling({arg})");
            with_statement_expr_for(&target, "", &call, |p, e| {
                let at = (target.arch, target.os);
                assert_eq!(p.eval_const_expr(e), Some(want), "{at:?}: {call}");
            });
        }
    }
}

/// `vector_size` marks its type, so a vector is not the same type as a plain
/// array of its elements -- which is what lets a value use of one be told
/// apart and refused.
#[test]
fn test_vector_size_type_is_marked() {
    let (decl, types, _strings, symbols) =
        parse_decl("int __attribute__((vector_size(8))) x;").unwrap();
    let typ = symbols.get(decl.declarators[0].symbol).typ;
    assert!(types.is_vector(typ));
    let (decl, types, _strings, symbols) = parse_decl("int y[2];").unwrap();
    assert!(!types.is_vector(symbols.get(decl.declarators[0].symbol).typ));
}

/// `mode` and `vector_size` are recognised by their `SUPPORTED_ATTR` tag like
/// every other attribute: both spellings apply, and a spelling the table does
/// not list is warned about as ignored and is ignored.
#[test]
fn test_attr_mode_and_vector_size_follow_the_tag() {
    for (src, size, vector) in [
        ("int __attribute__((mode(QI))) x;", 1, false),
        ("int __attribute__((__mode__(__QI__))) x;", 1, false),
        ("int __attribute__((__mode(QI))) x;", 4, false),
        ("int __attribute__((vector_size(8))) x;", 8, true),
        ("int __attribute__((__vector_size__(8))) x;", 8, true),
        ("int __attribute__((__vector_size(8))) x;", 4, false),
    ] {
        let (decl, types, _strings, symbols) = parse_decl(src).unwrap();
        let typ = symbols.get(decl.declarators[0].symbol).typ;
        assert_eq!(types.byte_size(typ).get(), size, "{src}");
        assert_eq!(types.is_vector(typ), vector, "{src}");
    }
}

/// Two tagless definitions with the same members are distinct types, while a
/// qualified variant of one stays compatible with it (C17 6.7.2.3p5).
#[test]
fn test_tagless_composites_have_identity() {
    let (tu, types, _strings, symbols) =
        parse_tu("struct { int x; } a;\nstruct { int x; } b;\ntypedef struct { int x; } T;\nconst T c;\nT d;\n")
            .unwrap();
    let typ = |i: usize| match &tu.items[i] {
        ExternalDecl::Declaration(decl) => symbols.get(decl.declarators[0].symbol).typ,
        _ => panic!("item {i} is not a declaration"),
    };
    let (a, b) = (typ(0), typ(1));
    assert!(
        !types.types_compatible(a, b),
        "two tagless definitions must be distinct"
    );
    // `types_compatible` ignores top-level qualifiers.
    let (c, d) = (typ(3), typ(4));
    assert!(
        types.types_compatible(c, d),
        "const T and T share a definition"
    );
}

/// Every declarator of a list gets the attributes written among the
/// specifiers, and only its own trailing ones -- gcc's rule. A function
/// declarator after the first, or at block scope, has its attributes
/// recorded like the first one's: `g` and `k` below lost their `aligned`,
/// `a2` lost the specifiers' one, and `wb` its `weak`.
#[test]
fn test_attributes_follow_their_declarator_in_a_list() {
    let src = "void f(void), g(void) __attribute__((aligned(32)));\n\
               __attribute__((aligned(16))) void a1(void), a2(void);\n\
               void b1(void) __attribute__((aligned(64))), b2(void);\n\
               __attribute__((weak)) int wa, wb;\n\
               void f(void) {} void g(void) {} void a1(void) {} void a2(void) {}\n\
               void b1(void) {} void b2(void) {}\n\
               void outer(void) { void k(void) __attribute__((aligned(128))), m(void); }\n\
               void k(void) {} void m(void) {}\n";
    let (tu, _types, strings, symbols) = parse_tu(src).unwrap();
    let aligns: std::collections::BTreeMap<String, Option<u32>> = tu
        .items
        .iter()
        .filter_map(|item| match item {
            ExternalDecl::FunctionDef(f) => Some((strings.get(f.name).to_string(), f.attrs.align)),
            _ => None,
        })
        .collect();
    let expect: std::collections::BTreeMap<String, Option<u32>> = [
        ("f", None),
        ("g", Some(32)),
        ("a1", Some(16)),
        ("a2", Some(16)),
        ("b1", Some(64)),
        ("b2", None),
        ("outer", None),
        ("k", Some(128)),
        ("m", None),
    ]
    .into_iter()
    .map(|(n, a)| (n.to_string(), a))
    .collect();
    assert_eq!(aligns, expect);

    let weak: Vec<(String, bool)> = tu
        .items
        .iter()
        .filter_map(|item| match item {
            ExternalDecl::Declaration(d) => Some(d.declarators.iter()),
            _ => None,
        })
        .flatten()
        .map(|d| {
            let name = strings.get(symbols.get(d.symbol).name).to_string();
            (name, d.symbol_attrs.weak)
        })
        .filter(|(n, _)| n.starts_with('w'))
        .collect();
    assert_eq!(weak, [("wa".to_string(), true), ("wb".to_string(), true)]);
}

/// `alias("target")` and `ifunc("resolver")` are symbol attributes like
/// `weak`: each reaches the declarator it is written on and no other, in
/// either spelling, and says which of the two it is. `ifunc` on a variable
/// is dropped.
#[test]
fn test_alias_attribute_reaches_its_declarator() {
    use crate::parse::ast::AliasForm;
    let (tu, _types, strings, symbols) = parse_tu(
        "int a;\n\
         extern int b __attribute__((alias(\"a\"))), c;\n\
         int f(void) __attribute__((__alias__(\"g\")));\n\
         int h(void) __attribute__((ifunc(\"r\"))), i(void);\n\
         int j(void) __attribute__((__ifunc__(\"r\")));\n\
         int v __attribute__((ifunc(\"r\")));\n",
    )
    .unwrap();
    let got: Vec<(String, Option<(String, AliasForm)>)> = tu
        .items
        .iter()
        .filter_map(|item| match item {
            ExternalDecl::Declaration(d) => Some(d.declarators.iter()),
            _ => None,
        })
        .flatten()
        .map(|d| {
            let name = strings.get(symbols.get(d.symbol).name).to_string();
            let attr = d.symbol_attrs.alias.clone();
            (name, attr.map(|a| (a.target, a.form)))
        })
        .collect();
    let want: Vec<(String, Option<(String, AliasForm)>)> = [
        ("a", None),
        ("b", Some(("a", AliasForm::Alias))),
        ("c", None),
        ("f", Some(("g", AliasForm::Alias))),
        ("h", Some(("r", AliasForm::Ifunc))),
        ("i", None),
        ("j", Some(("r", AliasForm::Ifunc))),
        // Only a function can be indirect: gcc warns and drops it.
        ("v", None),
    ]
    .into_iter()
    .map(|(n, t)| (n.to_string(), t.map(|(t, f)| (t.to_string(), f))))
    .collect();
    assert_eq!(got, want);
}

/// The expression `fname`'s body returns in its first statement.
fn returned_expr<'t>(tu: &'t TranslationUnit, strings: &StringTable, fname: &str) -> &'t Expr {
    let body = tu
        .items
        .iter()
        .find_map(|item| match item {
            ExternalDecl::FunctionDef(f) if strings.get(f.name) == fname => Some(&f.body),
            _ => None,
        })
        .unwrap_or_else(|| panic!("no definition of {fname}"));
    let Stmt::Block(items) = body else {
        panic!("{fname}: body is not a block");
    };
    let Some(BlockItem::Statement(stmt)) = items.first() else {
        panic!("{fname}: expected a statement");
    };
    let Stmt::Return(Some(expr)) = &**stmt else {
        panic!("{fname}: expected a return statement");
    };
    expr
}

/// The binding and library tag of the call `fname` returns.
fn returned_call(
    tu: &TranslationUnit,
    strings: &StringTable,
    fname: &str,
) -> (CalleeBinding, Option<LibFn>) {
    let ExprKind::Call { binding, known, .. } = &returned_expr(tu, strings, fname).kind else {
        panic!("{fname}: expected a call");
    };
    (*binding, *known)
}

/// A library function spelled `__builtin_X` is a call to the library's `X`;
/// the same function called by its own name is a call to whatever the unit
/// declares, which may be an inline definition. Both are known to call it.
#[test]
fn test_library_builtin_call_binds_to_the_library() {
    let (tu, _types, strings, _symbols) = parse_tu(
        "char *strncpy(char *, const char *, unsigned long);\n\
         char *lib(char *d) { return __builtin_strncpy(d, d, 1); }\n\
         char *own(char *d) { return strncpy(d, d, 1); }\n",
    )
    .unwrap();
    assert_eq!(
        returned_call(&tu, &strings, "lib"),
        (CalleeBinding::Library, Some(LibFn::Strncpy))
    );
    assert_eq!(
        returned_call(&tu, &strings, "own"),
        (CalleeBinding::Declared, Some(LibFn::Strncpy))
    );
}

/// A call to a library function the optimizer knows is tagged with it
/// where the name still means that function: declared with the library's
/// prototype, by its old spelling (`index`), with a `FILE *` of the
/// program's own, and even past a definition in the unit, since defining a
/// reserved name is undefined (C17 7.1.3p2) and gcc folds `__printf_chk`
/// past one.
#[test]
fn test_known_library_call_is_tagged() {
    let (tu, _types, strings, _symbols) = parse_tu(
        "unsigned long strlen(const char *);\n\
         char *index(const char *, int);\n\
         struct F;\n\
         int fputs(const char *restrict, struct F *restrict);\n\
         int __printf_chk(int flag, const char *fmt, ...) { return flag; }\n\
         unsigned long len(void) { return strlen(\"ab\"); }\n\
         char *ix(const char *s) { return index(s, 'a'); }\n\
         int put(struct F *f) { return fputs(\"x\", f); }\n\
         int chk(void) { return __printf_chk(1, \"%d\", 2); }\n",
    )
    .unwrap();
    let known = |f| returned_call(&tu, &strings, f).1;
    assert_eq!(known("len"), Some(LibFn::Strlen));
    assert_eq!(known("ix"), Some(LibFn::Strchr));
    assert_eq!(known("put"), Some(LibFn::Fputs));
    assert_eq!(known("chk"), Some(LibFn::PrintfChk));
}

/// Where the name is the program's, the call is an ordinary one: a
/// prototype that is not the library's (a different parameter, or a `...`
/// the library does not have), and a call through a pointer rather than by
/// name.
#[test]
fn test_known_library_call_is_not_tagged_where_the_name_is_the_programs() {
    let (tu, _types, strings, _symbols) = parse_tu(
        "int strlen(int);\n\
         int puts(const char *, ...);\n\
         unsigned long strnlen(const char *, unsigned long);\n\
         int len(void) { return strlen(3); }\n\
         int put(void) { return puts(\"x\", 1); }\n\
         unsigned long ptr(void) { return (&strnlen)(\"ab\", 1); }\n\
         unsigned long own(void) { return strnlen(\"ab\", 1); }\n",
    )
    .unwrap();
    let known = |f| returned_call(&tu, &strings, f).1;
    assert_eq!(known("len"), None);
    assert_eq!(known("put"), None);
    assert_eq!(known("ptr"), None);
    assert_eq!(known("own"), Some(LibFn::Strnlen));
}

/// The declaration a builtin reaches for must be a function.
///
/// `int __clear_cache;` binds a reserved name to an object, so there is no
/// function of that name to call. Reusing the object's symbol made
/// `__builtin___clear_cache` a call through its own storage; declining
/// leaves the diagnostic the caller already had. This is the test
/// `builtin_is_shadowed` ends with, applied where a builtin declares the
/// library function rather than where a bare call looks one up.
#[test]
fn test_library_builtin_declines_a_name_bound_to_an_object() {
    let body = "void f(char *a, char *b) { __builtin___clear_cache(a, b); }\n";
    assert!(
        parse_tu(&format!("int __clear_cache;\n{body}")).is_err(),
        "`int __clear_cache;` is an object, so __builtin___clear_cache has \
         no function to call and must not reuse the object's symbol"
    );
    // The control: with the name left alone, the builtin still declares it.
    assert!(
        parse_tu(body).is_ok(),
        "with nothing shadowing it, __builtin___clear_cache must still parse"
    );
}

/// `__builtin_puts` with no declaration of `puts` in scope declares it with
/// the library's own prototype -- so its arguments are checked and
/// converted, and the call is known.
#[test]
fn test_undeclared_known_builtin_gets_the_library_prototype() {
    let (tu, types, strings, symbols) =
        parse_tu("int f(void) { return __builtin_puts(\"hi\"); }\n").unwrap();
    assert_eq!(
        returned_call(&tu, &strings, "f"),
        (CalleeBinding::Library, Some(LibFn::Puts))
    );
    let ExprKind::Call { func, .. } = &returned_expr(&tu, &strings, "f").kind else {
        unreachable!("returned_call found a call");
    };
    let ExprKind::Ident(puts) = func.kind else {
        panic!("expected a call by name");
    };
    let ft = types.fn_type(symbols.get(puts).typ).expect("function type");
    assert_eq!(ft.ret, types.int_id);
    assert_eq!(ft.params.as_deref(), Some(&[types.const_char_ptr_id][..]));
    assert!(!ft.variadic);
}

/// `strncmp` or `memcmp` of the constant length 0 is 0 as it is parsed, at
/// every level, with each argument still evaluated; any other length, and
/// a function that is not one of the two, stays a call.
#[test]
fn test_zero_length_compare_is_zero_with_its_arguments_evaluated() {
    let (tu, _types, strings, _symbols) = parse_tu(
        "typedef unsigned long size_t;\n\
         int strncmp(const char *, const char *, size_t);\n\
         int memcmp(const void *, const void *, size_t);\n\
         int n(const char *p) { return strncmp(p++, \"x\", 0); }\n\
         int m(const char *p) { return __builtin_memcmp(p, p, 2 - 2); }\n\
         int one(const char *p) { return strncmp(p, \"x\", 1); }\n",
    )
    .unwrap();
    for f in ["n", "m"] {
        let ExprKind::Comma(parts) = &returned_expr(&tu, &strings, f).kind else {
            panic!("{f}: expected the arguments, then 0");
        };
        assert_eq!(parts.len(), 4, "{f}");
        assert!(matches!(parts[3].kind, ExprKind::IntLit(0)), "{f}");
    }
    assert_eq!(returned_call(&tu, &strings, "one").1, Some(LibFn::Strncmp));
}

/// A statement expression whose last statement is a labeled expression
/// statement takes that expression's value, as gcc does (compile/pr17913).
/// The labels stay where they were, labelling an empty statement.
#[test]
fn test_stmt_expr_labeled_last_statement_has_its_value() {
    let (expr, types, _, _) = parse_expr("({ a: b: 5; })").unwrap();
    let ExprKind::StmtExpr { stmts, result } = &expr.kind else {
        panic!("expected StmtExpr");
    };
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(matches!(result.kind, ExprKind::IntLit(5)));
    let [BlockItem::Statement(stmt)] = stmts.as_slice() else {
        panic!("expected one labeled statement: {stmts:#?}");
    };
    let Stmt::Labeled { labels, stmt } = &**stmt else {
        panic!("expected a labeled statement: {stmt:#?}");
    };
    assert!(matches!(
        labels.as_slice(),
        [Label::Named { .. }, Label::Named { .. }]
    ));
    assert!(matches!(**stmt, Stmt::Empty));
}

/// A `case` or `default` label in front of the last statement is a label like
/// any other: the statement expression keeps its value, so the one error such
/// a program earns is "switch jumps into statement expression", not a second
/// one about a `void` value.
#[test]
fn test_stmt_expr_case_labeled_last_statement_has_its_value() {
    for src in ["({ case 1: 5; })", "({ default: 5; })"] {
        let (expr, types, _, _) = parse_expr(src).unwrap();
        let ExprKind::StmtExpr { stmts, result } = &expr.kind else {
            panic!("expected StmtExpr");
        };
        assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int, "{src}");
        assert!(matches!(result.kind, ExprKind::IntLit(5)), "{src}");
        let [BlockItem::Statement(label)] = stmts.as_slice() else {
            panic!("{src}: expected one label");
        };
        assert!(
            matches!(&**label, Stmt::Labeled { labels, stmt }
                if matches!(labels.as_slice(), [Label::Case(..) | Label::Default(_)])
                    && matches!(**stmt, Stmt::Empty)),
            "{src}"
        );
    }
}

/// `Expr::defines_label` finds a label in a statement expression at any
/// depth, and nothing else counts as one.
#[test]
fn test_expr_defines_label() {
    let (expr, _, _, _) = parse_expr("1 ? 2 : ({ a: 3; })").unwrap();
    let ExprKind::Conditional {
        then_expr,
        else_expr,
        ..
    } = &expr.kind
    else {
        panic!("expected Conditional");
    };
    assert!(!then_expr.defines_label());
    assert!(else_expr.defines_label());

    let nested = "(1, -({ int x = ({ if (1) { b: ; } 1; }); x; }))";
    assert!(parse_expr(nested).unwrap().0.defines_label());
    for src in ["({ 1; })", "({ int y = 2; y; })", "1 + 2"] {
        assert!(!parse_expr(src).unwrap().0.defines_label(), "{src}");
    }
}

/// The alignment of a type-name written with `__attribute__((aligned(N)))`,
/// wherever the attribute stands in it.
#[test]
fn test_type_name_attributes() {
    for (src, want) in [
        ("_Alignof(int __attribute__((aligned(16))))", 16),
        ("_Alignof(__attribute__((aligned(8))) int)", 8),
        ("_Alignof(const __attribute__((aligned(16))) long)", 16),
        ("_Alignof(int __attribute__((aligned(16))) *)", 16),
        ("_Alignof(int * __attribute__((aligned(16))))", 16),
        ("_Alignof(int __attribute__((aligned(2))))", 2),
        ("_Alignof(int __attribute__((packed)))", 4),
    ] {
        let (expr, types, _, _) = parse_expr(src).unwrap();
        let ExprKind::AlignofType(typ) = expr.kind else {
            panic!("{src}: expected AlignofType, got {:?}", expr.kind);
        };
        assert_eq!(types.align(typ).bytes(), want, "{src}");
    }
}

/// A type-name's attributes are its own. Before, the type-name wrote them to
/// the enclosing declaration's slots, and a struct's member list read the
/// enclosing declaration's alignment as its first member's.
#[test]
fn test_type_name_attributes_do_not_reach_the_declaration() {
    let (decl, _, _, _) =
        parse_decl("char c = sizeof(int * __attribute__((aligned(64))));").unwrap();
    assert_eq!(decl.declarators[0].explicit_align, None);

    let (decl, types, _, _) = parse_decl("_Alignas(16) struct { char a; char b; } x;").unwrap();
    assert_eq!(decl.declarators[0].explicit_align, Some(16));
    assert_eq!(types.byte_size(decl.declarators[0].typ).get(), 2);
}

/// `aligned` on a reference to an existing tag is the declaration's, as gcc
/// has it: it aligns `z`, and the struct itself keeps its alignment.
#[test]
fn test_aligned_on_a_tag_reference_aligns_the_declaration() {
    let (tu, types, _, _) =
        parse_tu("struct S { int a; }; struct S __attribute__((aligned(32))) z;").unwrap();
    let ExternalDecl::Declaration(decl) = &tu.items[1] else {
        panic!("expected a declaration");
    };
    assert_eq!(decl.declarators[0].explicit_align, Some(32));
    assert_eq!(types.align(decl.declarators[0].typ).bytes(), 4);
}

/// The qualifiers written before a `typeof` belong to the type it names, in a
/// type-name as in a declaration. The type-name copy of the specifier loop
/// returned the operand's type the moment it had parsed it, so the `const`
/// in `(const typeof(int) *)` was read and then dropped.
#[test]
fn test_type_name_keeps_qualifiers_before_typeof() {
    let (expr, types, _, _) = parse_expr("(const typeof(int) *)0").unwrap();
    let ExprKind::Cast { cast_type, .. } = expr.kind else {
        panic!("expected a cast");
    };
    let pointee = types.base_type(cast_type).expect("a pointer");
    assert_eq!(types.kind(pointee), TypeKind::Int);
    assert!(types.modifiers(pointee).contains(TypeModifiers::CONST));
}

/// C17 6.7p1 lets the declaration specifiers come in any order, so a
/// specifier may follow `typeof(..)`, `_Atomic(..)` or an enum specifier as
/// it may follow `int`. Each of those arms returned as soon as it had parsed
/// its type, and the specifier after it was read as the declarator's name.
#[test]
fn test_specifiers_may_follow_a_complete_type_specifier() {
    let (decl, types, _, _) = parse_decl("typeof(int) const x = 1;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Int);
    assert!(types.modifiers(typ).contains(TypeModifiers::CONST));

    let (decl, types, _, _) = parse_decl("_Atomic(int) const y = 1;").unwrap();
    let typ = decl.declarators[0].typ;
    assert!(types
        .modifiers(typ)
        .contains(TypeModifiers::CONST | TypeModifiers::ATOMIC));

    let (decl, _, _, _) = parse_decl("enum E { A } static e;").unwrap();
    assert!(decl.declarators[0]
        .storage_class
        .contains(crate::types::StorageClass::STATIC));
}

/// A typedef name is a type specifier only where no other type specifier has
/// been given (C17 6.7.2p2 lists no combination that includes one), so in
/// `unsigned T;` the typedef name is the identifier being declared -- an
/// `unsigned int` that hides the typedef. It was taken as the type.
#[test]
fn test_typedef_name_after_a_type_specifier_is_the_declarator() {
    let (tu, types, strings, symbols) = parse_tu("typedef char T; unsigned T;").unwrap();
    let ExternalDecl::Declaration(decl) = &tu.items[1] else {
        panic!("expected a declaration");
    };
    let declared = &decl.declarators[0];
    let sym = symbols.get(declared.symbol);
    assert_eq!(strings.get(sym.name), "T");
    assert_eq!(types.kind(declared.typ), TypeKind::Int);
    assert!(types.is_unsigned(declared.typ));
}

/// `typeof(int[n++])`'s extent is evaluated once for the declaration: an
/// unnamed typedef ahead of the declarators carries the size expression, and
/// each declarator names the evaluated extent rather than repeating `n++`.
#[test]
fn test_typeof_extent_is_bound_once_per_declaration() {
    let (tu, _types, _strings, _symbols) =
        parse_tu("void f(int n) { typeof(int[n++]) a, b; }").unwrap();
    let ExternalDecl::FunctionDef(func) = &tu.items[0] else {
        panic!("expected a function definition");
    };
    let Stmt::Block(items) = &func.body else {
        panic!("expected a block");
    };
    let BlockItem::Declaration(decl) = &items[0] else {
        panic!("expected a declaration");
    };
    let [hidden, a, b] = decl.declarators.as_slice() else {
        panic!("expected the unnamed typedef and two declarators");
    };
    assert!(hidden
        .storage_class
        .contains(crate::types::StorageClass::TYPEDEF));
    let [size] = hidden.vla_sizes.as_slice() else {
        panic!("the unnamed typedef carries the one size expression");
    };
    assert!(matches!(size.kind, ExprKind::PostInc(_)));
    for d in [a, b] {
        let [extent] = d.vla_sizes.as_slice() else {
            panic!("one extent per declarator");
        };
        assert!(matches!(extent.kind, ExprKind::VmTypedefExtent(sym, 0) if sym == hidden.symbol));
    }
}

/// The declarators of every file-scope position -- first, grouped, later in
/// the list -- and block scope's are bound by one path, so each gets the
/// same symbol kind and the same function type. A grouped or later function
/// declarator was bound as a *variable*, and only the first one's type
/// carried `noreturn`.
#[test]
fn test_every_declarator_position_binds_the_same_way() {
    let src = "void a(void) __attribute__((noreturn));\n\
               void (b)(void) __attribute__((noreturn));\n\
               int x, c(void) __attribute__((noreturn));\n\
               _Noreturn void d(void), (e)(void);\n\
               void outer(void) { void k(void) __attribute__((noreturn)); }\n";
    let (tu, types, strings, symbols) = parse_tu(src).unwrap();
    let mut seen = Vec::new();
    let mut check = |decl: &Declaration| {
        for d in &decl.declarators {
            let sym = symbols.get(d.symbol);
            let name = strings.get(sym.name).to_string();
            if name == "x" {
                continue;
            }
            assert_eq!(sym.kind, crate::symbol::SymbolKind::Function, "{name}");
            assert!(
                types.fn_type(d.typ).is_some_and(|f| f.noreturn),
                "{name} must be noreturn"
            );
            seen.push(name);
        }
    };
    for item in &tu.items {
        match item {
            ExternalDecl::Declaration(decl) => check(decl),
            ExternalDecl::FunctionDef(func) => {
                let Stmt::Block(items) = &func.body else {
                    panic!("expected a block");
                };
                for item in items {
                    if let BlockItem::Declaration(decl) = item {
                        check(decl);
                    }
                }
            }
            ExternalDecl::Asm { .. } => {}
        }
    }
    assert_eq!(seen, ["a", "b", "c", "d", "e", "k"]);
}

/// `returns_twice` is carried into the function's type, as `noreturn` is,
/// from this declaration or an earlier one of the name, so every direct call
/// after it sees it. gcc ignores it on a typedef or a pointer, and so does
/// c17: those types stay ordinary.
#[test]
fn test_returns_twice_is_carried_on_the_function_type() {
    let src = "int a(void *) __attribute__((returns_twice));\n\
               int b(void *);\n\
               int b(void *) __attribute__((__returns_twice__));\n\
               int b(void *);\n\
               int c(void *);\n\
               typedef int T(void *) __attribute__((returns_twice));\n\
               int (*p)(void *) __attribute__((returns_twice));\n";
    let (tu, types, strings, symbols) = parse_tu(src).unwrap();
    let mut seen = Vec::new();
    for item in &tu.items {
        let ExternalDecl::Declaration(decl) = item else {
            continue;
        };
        for d in &decl.declarators {
            let name = strings.get(symbols.get(d.symbol).name).to_string();
            let fn_id = if types.kind(d.typ) == crate::types::TypeKind::Pointer {
                types.base_type(d.typ).unwrap()
            } else {
                d.typ
            };
            let twice = types.fn_type(fn_id).is_some_and(|f| f.returns_twice);
            seen.push((name, twice));
        }
    }
    let expect = [
        ("a", true),
        ("b", false),
        ("b", true),
        ("b", true),
        ("c", false),
        ("T", false),
        ("p", false),
    ];
    let expect: Vec<(String, bool)> = expect.iter().map(|&(n, t)| (n.to_string(), t)).collect();
    assert_eq!(seen, expect);
}

/// A later typedef declarator gets its trailing alignment, and a later or
/// grouped declarator completes an earlier `extern` array.
#[test]
fn test_later_declarators_align_and_complete() {
    let (_tu, types, strings, symbols) = parse_tu(
        "typedef int A, B __attribute__((aligned(16)));\n\
         extern int p[]; extern int q[];\n\
         int z, p[4];\n\
         int (q)[5];\n",
    )
    .unwrap();
    let find = |name: &str| {
        let id = strings.lookup(name).expect("interned");
        symbols
            .lookup(id, crate::symbol::Namespace::Ordinary)
            .unwrap_or_else(|| panic!("no symbol {name}"))
            .typ
    };
    assert_eq!(types.get(find("B")).explicit_align, Some(16));
    assert_eq!(types.get(find("A")).explicit_align, None);
    assert_eq!(
        types.array_extent(find("p")).known().map(|n| n.get()),
        Some(4)
    );
    assert_eq!(
        types.array_extent(find("q")).known().map(|n| n.get()),
        Some(5)
    );
}

/// `ms_abi` belongs to the function *type*, as gcc has it: a definition, a
/// prototype, a pointer to a function, a typedef and a parameter each carry
/// it, and `sysv_abi` names the x86-64 default. Read off the types the
/// declarations bound.
#[test]
fn test_calling_convention_is_part_of_the_function_type() {
    use crate::abi::CallingConv::{Win64, C};
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let (tu, types, strings, symbols) = parse_tu_for(
        &"int f(int a, int b) MS;\n\
          MS int g(void) { return 0; }\n\
          int h(void) { return 0; }\n\
          __attribute__((sysv_abi)) int s(void);\n\
          MS long (*fp)(long);\n\
          long (MS *gp)(long);\n\
          typedef MS long fn_t(long);\n\
          fn_t *tp;\n\
          void take(MS long (*cb)(long));\n\
          MS long (*ret_ms(void))(long);\n"
            .replace("MS", "__attribute__((ms_abi))"),
        &target,
    )
    .unwrap();
    let find = |name: &str| {
        let id = strings.lookup(name).expect("interned");
        symbols
            .lookup(id, crate::symbol::Namespace::Ordinary)
            .unwrap_or_else(|| panic!("no symbol {name}"))
            .typ
    };
    let conv = |t: TypeId| crate::abi::CallingConv::of_callee(t, &types);
    for (name, want) in [
        ("f", Win64),
        ("g", Win64),
        ("h", C),
        ("s", C),
        ("fp", Win64),
        ("gp", Win64),
        ("tp", Win64),
        // The attribute is the function's, not the pointer it returns.
        ("ret_ms", Win64),
    ] {
        assert_eq!(conv(find(name)), want, "{name}");
    }
    let returned = types.base_type(find("ret_ms")).unwrap();
    assert_eq!(conv(returned), C, "ret_ms returns a System V pointer");
    let take = types
        .fn_type(find("take"))
        .and_then(|f| f.params.clone())
        .unwrap();
    assert_eq!(conv(take[0]), Win64, "parameter");
    assert_eq!(conv(find("take")), C);
    // A definition is compiled under its type's convention.
    let defs: Vec<(String, crate::abi::CallingConv)> = tu
        .items
        .iter()
        .filter_map(|item| match item {
            ExternalDecl::FunctionDef(f) => Some((strings.get(f.name).to_string(), f.calling_conv)),
            _ => None,
        })
        .collect();
    assert_eq!(defs, [("g".to_string(), Win64), ("h".to_string(), C)]);
    // Two types differing only in convention are distinct.
    let ms_fn = types.base_type(find("fp")).unwrap();
    let mut types = types;
    let mut sysv = types.get(ms_fn).clone();
    sysv.fn_type_mut().unwrap().conv = C;
    let sysv_fn = types.intern(sysv);
    assert_ne!(ms_fn, sysv_fn);
    assert!(!types.types_compatible(ms_fn, sysv_fn));
    assert_eq!(
        types.format_type(types.pointer_to(ms_fn).unwrap(), None),
        "long (__attribute__((ms_abi)) *)(long)"
    );
}

/// gcc rejects a redeclaration that changes a function's calling
/// convention, and the two attributes on one declaration, as conflicts; a
/// pointer to a pointer to a function is not a function type, so the
/// attribute warns there and is ignored.
#[test]
fn test_calling_convention_conflicts() {
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    for src in [
        "int f(int a, int b) __attribute__((ms_abi));\nint f(int a, int b) { return a - b; }\n",
        "__attribute__((ms_abi)) int f(int);\n__attribute__((sysv_abi)) int f(int);\n",
        "__attribute__((ms_abi, sysv_abi)) int f(int);\n",
        "__attribute__((ms_abi)) int f(int) __attribute__((sysv_abi));\n",
    ] {
        let before = crate::diag::error_count();
        let _ = parse_tu_for(src, &target);
        assert!(crate::diag::error_count() > before, "{src}: accepted");
    }
    let (_, types, strings, symbols) =
        parse_tu_for("__attribute__((ms_abi)) long (**pp)(long);\n", &target).unwrap();
    let id = strings.lookup("pp").unwrap();
    let pp = symbols
        .lookup(id, crate::symbol::Namespace::Ordinary)
        .unwrap()
        .typ;
    let func = types.base_type(types.base_type(pp).unwrap()).unwrap();
    assert_eq!(
        types.fn_type(func).unwrap().conv,
        crate::abi::CallingConv::C
    );
}

/// `nocf_check` under branch protection is placed as `ms_abi` is: on the
/// declared function, on the function a declared pointer points at, through
/// a typedef of either and `__typeof__`, and not on a pointer to a pointer.
/// Without branch protection it is ignored and no type carries it.
#[test]
fn test_nocf_check_is_a_function_type_attribute() {
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let src = "__attribute__((nocf_check)) void f(void);\n\
               void (*__attribute__((nocf_check)) p)(void);\n\
               typedef void (*np)(void) __attribute__((nocf_check));\n\
               np q;\n\
               __typeof__(f) *r;\n\
               void (**pp)(void) __attribute__((nocf_check));\n\
               void g(void);\n";
    let parse = |branch: bool| {
        let mut strings = StringTable::new();
        let mut tokenizer = Tokenizer::new(src.as_bytes(), 0, &mut strings);
        let tokens = tokenizer.tokenize();
        let mut symbols = SymbolTable::new();
        let mut types = TypeTable::new(&target);
        let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        parser.set_cf_branch(branch);
        parser.parse_translation_unit().unwrap();
        let func_of = |name: &str| {
            let id = strings.lookup(name).unwrap();
            let mut t = symbols
                .lookup(id, crate::symbol::Namespace::Ordinary)
                .unwrap()
                .typ;
            while types.kind(t) != TypeKind::Function {
                t = types.base_type(t).unwrap();
            }
            types.fn_type(t).unwrap().nocf_check
        };
        ["f", "p", "q", "r", "pp", "g"].map(func_of)
    };
    assert_eq!(parse(true), [true, true, true, true, false, false]);
    assert_eq!(parse(false), [false; 6]);
}

/// On aarch64 neither attribute exists, as for gcc there: the type keeps the
/// native convention.
#[test]
fn test_calling_convention_attributes_do_not_exist_on_aarch64() {
    let target = Target::new(crate::target::Arch::Aarch64, crate::target::Os::Linux);
    let (_, types, strings, symbols) = parse_tu_for(
        "__attribute__((ms_abi)) long f(long);\n__attribute__((sysv_abi)) long g(long);\n",
        &target,
    )
    .unwrap();
    for name in ["f", "g"] {
        let id = strings.lookup(name).unwrap();
        let typ = symbols
            .lookup(id, crate::symbol::Namespace::Ordinary)
            .unwrap()
            .typ;
        assert_eq!(
            types.fn_type(typ).unwrap().conv,
            crate::abi::CallingConv::C,
            "{name}"
        );
    }
}

/// Each `va_start` belongs to one convention, and `__builtin_ms_va_list`
/// is a `char *` to everything but `va_arg`: assignable both ways without a
/// diagnostic, and named by its own spelling.
#[test]
fn test_ms_va_builtins() {
    let target = Target::new(crate::target::Arch::X86_64, crate::target::Os::Linux);
    let ok = "__attribute__((ms_abi)) int f(int n, ...) {\n\
              __builtin_ms_va_list ap, ap2; char *p;\n\
              __builtin_ms_va_start(ap, n);\n\
              __builtin_ms_va_copy(ap2, ap);\n\
              p = ap; ap2 = p;\n\
              int r = __builtin_va_arg(ap, int);\n\
              __builtin_ms_va_end(ap);\n\
              return r;\n}\n\
              int g(__builtin_ms_va_list ap) { return __builtin_va_arg(ap, int); }\n";
    let (_, types, _, _) = parse_tu_for(ok, &target).unwrap();
    assert!(types.is_ms_va_list(types.ms_va_list_id));
    assert!(!types.is_ms_va_list(types.char_ptr_id));
    assert!(types.types_compatible(types.ms_va_list_id, types.char_ptr_id));
    assert_eq!(
        types.format_type(types.ms_va_list_id, None),
        "__builtin_ms_va_list"
    );
    for src in [
        // The System V `va_start` in an `ms_abi` function...
        "__attribute__((ms_abi)) int f(int n, ...) { __builtin_va_list ap; \
         __builtin_va_start(ap, n); return 0; }",
        // ...the Microsoft one in a System V function...
        "int f(int n, ...) { __builtin_ms_va_list ap; __builtin_ms_va_start(ap, n); return 0; }",
        // ...and on a list of the wrong type.
        "__attribute__((ms_abi)) int f(int n, ...) { char *ap; \
         __builtin_ms_va_start(ap, n); return 0; }",
    ] {
        let before = crate::diag::error_count();
        let _ = parse_tu_for(src, &target);
        assert!(crate::diag::error_count() > before, "{src}: accepted");
    }
}

/// A floating comparison or a cast to an integer in an integer constant
/// expression is decided exactly, at the operands' common type: through
/// `f64` the first two were false, `0.1f != 0.1` was false, and
/// `(_Bool)0.5` was 0. Each `_Static_assert` is gcc's answer.
#[test]
fn test_constant_expression_floating_folds_are_exact() {
    let src = "\
        _Static_assert(0x1p62L + 1.0L > 0x1p62L, \"order\");\n\
        _Static_assert((long long)(0x1p62L + 1.0L) == 4611686018427387905LL, \"cast\");\n\
        _Static_assert((unsigned long long)(0x1p63L + 3.0L) == 9223372036854775811ULL, \"u\");\n\
        _Static_assert(0.1f != 0.1, \"common type\");\n\
        _Static_assert((1LL << 60) + 1 == 0x1p60, \"integer operand rounds\");\n\
        _Static_assert((int)0.99999999999999999999 == 1, \"literal is a double\");\n\
        _Static_assert((_Bool)0.5 == 1, \"bool\");\n\
        _Static_assert((int)((1 / 2) + 0.5) == 0, \"integer subexpression\");\n\
        _Static_assert(__builtin_nan(\"\") != __builtin_nan(\"\"), \"unordered ne\");\n\
        _Static_assert(!(__builtin_nan(\"\") == __builtin_nan(\"\")), \"unordered eq\");\n\
        _Static_assert(__builtin_constant_p(0x1p62L + 1.0L), \"constant\");\n";
    // `0x1p62L + 1.0L` needs a `long double` wider than `double`: x87 on
    // x86-64, binary128 on aarch64 Linux -- not Apple arm64.
    for target in linux_targets() {
        if let Err(e) = parse_tu_for(src, &target) {
            panic!("{target:?}: should have parsed: {e}");
        }
    }
}

/// A conversion C leaves undefined folds as gcc folds it, saturated and a
/// NaN to 0, wherever gcc takes the value: an enumerator, `_Static_assert`,
/// a `case` label, a bit-field width, `_Alignas`, `__builtin_constant_p`.
/// Each answer is gcc 13's.
#[test]
fn test_out_of_range_float_cast_saturates_in_a_constant_expression() {
    let src = "\
        enum { E = (int)1e300, F = (short)-1e10, G = (unsigned char)300.0 };\n\
        _Static_assert(E == 2147483647 && F == -32768 && G == 255, \"enum\");\n\
        _Static_assert((int)__builtin_nan(\"\") == 0, \"NaN\");\n\
        _Static_assert((unsigned)-1.0 == 0, \"negative to unsigned\");\n\
        _Static_assert((int)2147483648.0f == 2147483647, \"one past\");\n\
        _Static_assert((long long)-__builtin_inf() == -9223372036854775807LL - 1, \"-inf\");\n\
        _Static_assert((unsigned __int128)1e300 == ~(unsigned __int128)0, \"u128\");\n\
        _Static_assert(__builtin_constant_p((int)1e10), \"constant\");\n\
        struct W { unsigned f : (unsigned char)300.0 / 32; };\n\
        struct A { _Alignas((unsigned char)1e10 / 16 + 1) char c; };\n\
        _Static_assert(_Alignof(struct A) == 16, \"align\");\n\
        int f(int x) { switch (x) { case (int)1e10: return 1; case (int)-1e10: return 2; } return 0; }\n";
    if let Err(e) = parse_tu(src) {
        panic!("should have parsed: {e}");
    }
}

/// An array's size alone refuses the saturated value: gcc makes
/// `int a[(int)1e300 > 0];` a VLA, so at file scope it is an error, while an
/// in-range conversion is a constant size. Each is gcc 13's answer on both
/// targets.
#[test]
fn test_out_of_range_float_cast_makes_an_array_variable_length() {
    for src in [
        "int a[(int)1e300 > 0];",
        "int b[(signed char)-1e10 + 200];",
        "int c[(unsigned)1e10 > 0];",
        "int d[(short)1e10 > 0];",
    ] {
        assert!(parse_tu(src).is_err(), "{src} should be a VLA");
    }
    for src in ["int a[(int)1e3 > 0];", "int b[(unsigned char)255.5];"] {
        if let Err(e) = parse_tu(src) {
            panic!("{src} should have a constant size: {e}");
        }
    }
}

/// `==` and `!=` take a complex operand, and fold: both operands convert to
/// the common complex type and compare half by half. Each answer is gcc's.
#[test]
fn test_complex_equality_is_a_constant_expression() {
    let src = "\
        _Static_assert((_Complex float)(0.5) == 0.5, \"real promotes\");\n\
        _Static_assert((1.0f + 2.0fi) == (1.0L + 2.0iL), \"common type\");\n\
        _Static_assert((0.1f + 0i) != 0.1, \"float half widens exactly\");\n\
        _Static_assert(3 == (3 + 0i), \"complex integer\");\n\
        _Static_assert(__builtin_complex(__builtin_nan(\"\"), 0.0) != __builtin_complex(__builtin_nan(\"\"), 0.0), \"NaN half\");\n\
        _Static_assert(__real__ (3 + 4i) == 3 && __imag__ (3 + 4i) == 4, \"halves\");\n\
        _Static_assert(!(0.0 + 0.0i) && (0.0 + 1.0i), \"truth\");\n\
        _Static_assert((_Bool)(0.0 + 1.0i) && (int)(3.75 + 2.5i) == 3, \"conversion\");\n\
        _Static_assert(((0.0 + 1.0i) ? 7 : 8) == 7, \"condition\");\n";
    if let Err(e) = parse_tu(src) {
        panic!("should have parsed: {e}");
    }
}

/// `__builtin_constant_p` of something the parser cannot fold is 0 at once
/// at `-O0`, where no optimizer will run to prove it constant, and deferred
/// once optimizing. A constant operand answers 1 at every level.
#[test]
fn test_constant_p_at_o0_answers_zero() {
    let o0 = super::LibraryCallPolicy {
        optimizing: false,
        math_errno: true,
    };
    let (expr, _, _, _) = parse_expr_under("__builtin_constant_p(n)", &["n"], o0).unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(0)), "{:?}", expr.kind);
    let (expr, _, _, _) = parse_expr_under("__builtin_constant_p(3)", &[], o0).unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(1)), "{:?}", expr.kind);
    let (expr, _, _, _) =
        parse_expr_under("__builtin_constant_p(n)", &["n"], Default::default()).unwrap();
    assert!(
        matches!(expr.kind, ExprKind::ConstantP(_)),
        "{:?}",
        expr.kind
    );
}
