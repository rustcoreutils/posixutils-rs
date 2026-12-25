//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parser unit tests: types, enums, storage, extensions, and atomics
//

#![allow(clippy::approx_constant)]

use super::test_parser::{
    first_statement_of, parse_expr, parse_expr_for, parse_expr_with_vars, parse_tu,
};
use super::test_parser_semantics::linux_targets;
use super::test_parser_stmts::{parse_decl, parse_func};
use crate::parse::ast::{Designator, ExprKind, ExternalDecl, Stmt};
use crate::parse::parser::Parser;
use crate::strings::StringTable;
use crate::symbol::SymbolTable;
use crate::target::Target;
use crate::token::lexer::Tokenizer;
use crate::types::{FloatClass, TypeId, TypeKind, TypeModifiers, TypeTable};

/// The declared variable's enum type, its size and alignment, and the
/// integer type it is compatible with.
fn enum_of_variable(src: &str) -> (u64, u64, Option<TypeId>, TypeTable) {
    let (tu, types, _strings, _symbols) = parse_tu(src).unwrap();
    let ExternalDecl::Declaration(ref decl) = tu.items.last().unwrap() else {
        panic!("{src}: expected a declaration");
    };
    let typ = decl.declarators[0].typ;
    let compat = types.enum_compatible_type(typ);
    (
        types.byte_size(typ).get(),
        types.align(typ).bytes(),
        compat,
        types,
    )
}

/// `packed` makes an enum the smallest integer type holding its members,
/// signed iff a member is negative, as gcc does; without it the search
/// starts at `int`.
#[test]
fn test_packed_enum_underlying_type() {
    use crate::target::IntType;
    for (body, size, int) in [
        ("{ A }", 1, IntType::UChar),
        ("{ A = 255 }", 1, IntType::UChar),
        ("{ A = 256 }", 2, IntType::UShort),
        ("{ A = -128, B = 127 }", 1, IntType::SChar),
        ("{ A = -129 }", 2, IntType::Short),
        ("{ A = 65535 }", 2, IntType::UShort),
        ("{ A = 65536 }", 4, IntType::UInt),
        ("{ A = -32769 }", 4, IntType::Int),
        ("{ A = 0x100000000 }", 8, IntType::ULong),
        ("{ A = -0x100000000 }", 8, IntType::Long),
    ] {
        let src = format!("enum __attribute__((packed)) E {body} x;");
        let (got_size, align, compat, types) = enum_of_variable(&src);
        assert_eq!((got_size, align), (size, size), "{src}");
        assert_eq!(compat, Some(types.int_type_id(int)), "{src}");
        let plain = format!("enum E {body} x;");
        let (plain_size, _, _, _) = enum_of_variable(&plain);
        assert_eq!(plain_size, size.max(4), "{plain}");
    }
}

/// gcc reads an enum's `packed` between `enum` and the tag and after the
/// closing brace, tagged or not; on a declaration that is not a definition
/// it means nothing, and `aligned` on an enum is ignored.
#[test]
fn test_packed_enum_attribute_positions() {
    for (src, size) in [
        ("enum __attribute__((packed)) E { A } x;", 1),
        ("enum __attribute__((__packed__)) { A } x;", 1),
        ("enum E { A } __attribute__((packed)) x;", 1),
        ("enum { A } __attribute__((packed)) x;", 1),
        ("enum E; enum __attribute__((packed)) E { A } x;", 1),
        ("enum __attribute__((packed)) E; enum E { A } x;", 4),
        ("enum __attribute__((aligned(8))) E { A } x;", 4),
        ("enum E { A } __attribute__((aligned(8))) x;", 4),
    ] {
        let (got_size, align, _, _) = enum_of_variable(src);
        assert_eq!((got_size, align), (size, size), "{src}");
    }
}

/// An enumeration constant stays `int` in a `packed` enum narrower than
/// `int`, and takes the enumeration's type in one wider than `int`: gcc's
/// `sizeof(A)` is 4 for the first and 8 for every member of the second.
#[test]
fn test_enumerator_type_follows_enum_width() {
    for (src, size) in [
        ("enum __attribute__((packed)) E { A }; int x[sizeof(A)];", 4),
        ("enum E { B = -1, A = 0x100000000 }; int x[sizeof(B)];", 8),
        (
            "enum __attribute__((packed)) E { B = -1, A = 0x100000000 }; int x[sizeof(B)];",
            8,
        ),
        (
            "enum E { A = 0x80000000u }; int x[sizeof(A) + (A > 0 ? 0 : 99)];",
            4,
        ),
    ] {
        let (got_size, _, _, _) = enum_of_variable(src);
        assert_eq!(got_size, 4 * size, "{src}");
    }
}

// Typedef with trailing qualifiers tests (C99)
// Tests for "typedef_name const" and "typedef_name volatile" syntax

#[test]
fn test_typedef_trailing_const() {
    // Test that "typedef_name const" is parsed correctly
    // This pattern is used in real code like: z_word_t const *ptr
    let (tu, types, _strings, _symbols) =
        parse_tu("typedef unsigned long mytype; mytype const x;").unwrap();
    assert_eq!(tu.items.len(), 2);

    // Second item should be the declaration of x
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let typ = decl.declarators[0].typ;
            // The type should have CONST modifier
            assert!(
                types.modifiers(typ).contains(TypeModifiers::CONST),
                "Type should have CONST modifier"
            );
            // Base type should still be unsigned long
            assert_eq!(types.kind(typ), TypeKind::Long);
            assert!(types.modifiers(typ).contains(TypeModifiers::UNSIGNED));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_typedef_trailing_volatile() {
    // Test that "typedef_name volatile" is parsed correctly
    let (tu, types, _strings, _symbols) = parse_tu("typedef int myint; myint volatile v;").unwrap();
    assert_eq!(tu.items.len(), 2);

    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let typ = decl.declarators[0].typ;
            assert!(
                types.modifiers(typ).contains(TypeModifiers::VOLATILE),
                "Type should have VOLATILE modifier"
            );
            assert_eq!(types.kind(typ), TypeKind::Int);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_typedef_trailing_const_volatile() {
    // Test both const and volatile after typedef name
    let (tu, types, _strings, _symbols) =
        parse_tu("typedef int myint; myint const volatile cv;").unwrap();
    assert_eq!(tu.items.len(), 2);

    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let typ = decl.declarators[0].typ;
            assert!(
                types.modifiers(typ).contains(TypeModifiers::CONST),
                "Type should have CONST modifier"
            );
            assert!(
                types.modifiers(typ).contains(TypeModifiers::VOLATILE),
                "Type should have VOLATILE modifier"
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_typedef_trailing_const_pointer() {
    // Test "typedef_name const *ptr" pattern
    // This is common in real code: z_word_t const *ptr
    let (tu, types, _strings, _symbols) =
        parse_tu("typedef unsigned long word_t; word_t const *ptr;").unwrap();
    assert_eq!(tu.items.len(), 2);

    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let ptr_typ = decl.declarators[0].typ;
            // Should be a pointer
            assert_eq!(types.kind(ptr_typ), TypeKind::Pointer);
            // The base type (what pointer points to) should be const
            if let Some(base) = types.base_type(ptr_typ) {
                assert!(
                    types.modifiers(base).contains(TypeModifiers::CONST),
                    "Pointee type should have CONST modifier"
                );
                assert!(types.modifiers(base).contains(TypeModifiers::UNSIGNED));
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_forward_declared_struct_member_access() {
    // The incomplete struct type should be resolved to the complete type
    // when the member access is performed.
    let (tu, types, _strings, _symbols) =
        parse_tu("struct S { int x; }; void f(struct S *p) { p->x; }").unwrap();
    assert_eq!(tu.items.len(), 2);

    // Verify the function body parsed correctly
    match &tu.items[1] {
        ExternalDecl::FunctionDef(func) => {
            // The function should have parsed successfully
            assert_eq!(types.kind(func.return_type), TypeKind::Void);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_forward_declared_struct_via_pointer_param() {
    // More complex case: struct declared after function, used via pointer
    // The definition completes the type the parameter already named
    let (tu, _types, _strings, _symbols) = parse_tu(
        "struct Node; \
         int get_val(struct Node *n); \
         struct Node { int val; struct Node *next; }; \
         int get_val(struct Node *n) { return n->val; }",
    )
    .unwrap();
    // 4 items: forward decl, prototype, struct def, function def
    assert_eq!(tu.items.len(), 4);
}

#[test]
fn test_function_pointer_call() {
    // Regression test: function pointer calls should return the correct type
    let (tu, types, _strings, _symbols) = parse_tu(
        "int (*fp)(int); \
         int test(void) { return fp(42); }",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 2);

    // Verify the function return type is int (from fp(42) call)
    match &tu.items[1] {
        ExternalDecl::FunctionDef(func) => {
            assert_eq!(types.kind(func.return_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_function_pointer_in_struct_call() {
    // Test calling function pointer stored in struct member
    let (tu, _types, _strings, _symbols) = parse_tu(
        "struct Ops { int (*handler)(int); }; \
         int call_handler(struct Ops *ops, int x) { return ops->handler(x); }",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 2);
}

#[test]
fn test_typedef_function_pointer_call() {
    // Test typedef'd function pointer call
    let (tu, _types, _strings, _symbols) = parse_tu(
        "typedef int (*callback_t)(int); \
         callback_t cb; \
         int test(void) { return cb(10); }",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 3);
}

/// A call's value has its callee's return type, unqualified, however the
/// callee is reached: a function, a pointer to one -- a variable, a typedef,
/// a member, a call returning one -- or the explicit `(*p)` form.
#[test]
fn test_call_type_is_the_callee_return_type() {
    let decls = "const short f(int); \
                 const short (*p)(int); \
                 typedef const short (*F)(int); F q; \
                 struct S { F m; } s; \
                 F get(void);";
    for call in ["f(1)", "p(1)", "(*p)(1)", "q(1)", "s.m(1)", "get()(1)"] {
        let src = format!("{decls} void g(void) {{ {call}; }}");
        let (tu, types, _, _) = parse_tu(&src).unwrap();
        let Stmt::Expr(e) = first_statement_of(&tu, 0) else {
            panic!("{call}: expected an expression statement");
        };
        assert!(matches!(e.kind, ExprKind::Call { .. }), "{call}");
        let typ = e.typ.expect("typed");
        assert_eq!(types.kind(typ), TypeKind::Short, "{call}");
        assert!(
            !types.modifiers(typ).contains(TypeModifiers::CONST),
            "{call}: the value is unqualified"
        );
    }
}

// Designated Initializer Edge Cases

#[test]
fn test_nested_field_designator() {
    // Test .x.y = 1 nested field designator
    let code = "struct Inner { int y; }; struct S { struct Inner x; }; struct S s = {.x.y = 1};";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 3);
}

#[test]
fn test_mixed_array_field_designator() {
    // Test .arr[0].field = 2 mixed designator
    let code = "struct T { int field; }; struct S { struct T arr[10]; }; struct S s = {.arr[0].field = 2};";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 3);
}

#[test]
fn test_out_of_order_array_designator() {
    // Test [5] = 1, [0] = 2 out-of-order designators
    let code = "int arr[] = {[5] = 1, [0] = 2};";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_repeated_designator() {
    // Same index twice - last wins per C99
    let code = "int arr[] = {[0] = 1, [0] = 2};";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

// Complex Declarator Edge Cases

#[test]
fn test_function_returning_ptr_to_array() {
    // int (*foo())[10] - function returning pointer to array
    let code = "int (*foo())[10];";
    let (tu, types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let typ = decl.declarators[0].typ;
            // Should be a function type
            assert_eq!(types.kind(typ), TypeKind::Function);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_array_of_function_pointers() {
    // int (*arr[5])(int) - array of 5 function pointers
    let code = "int (*arr[5])(int);";
    let (tu, types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let typ = decl.declarators[0].typ;
            // Should be an array type
            assert_eq!(types.kind(typ), TypeKind::Array);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_complex_nested_declarator() {
    // int *(*(*fp)(int))[3] - ptr to func returning ptr to array of 3 int*
    let code = "int *(*(*fp)(int))[3];";
    let (tu, types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            let typ = decl.declarators[0].typ;
            // Should be a pointer type
            assert_eq!(types.kind(typ), TypeKind::Pointer);
        }
        _ => panic!("Expected Declaration"),
    }
}

/// C17 6.7.6: `direct-declarator` is `( declarator )` *recursively*, and
/// 5.2.4.1 requires 63 levels of it. Only one level used to parse: the
/// predicate that decides whether a `(` opens a grouped declarator or a
/// parameter list looked for `*` or an identifier, and a nested `(` is
/// neither, so `int ((q));` was rejected as "expected identifier".
#[test]
fn test_nested_parenthesized_declarators() {
    for (code, kind) in [
        ("int ((q));", TypeKind::Int),
        ("int ((*p));", TypeKind::Pointer),
        ("int (((*h)));", TypeKind::Pointer),
        ("int ((((((*deep))))));", TypeKind::Pointer),
    ] {
        let (tu, types, _strings, _symbols) = parse_tu(code).unwrap_or_else(|e| {
            panic!("{code} should parse: {e:?}");
        });
        assert_eq!(tu.items.len(), 1, "{code}");
        match &tu.items[0] {
            ExternalDecl::Declaration(decl) => {
                assert_eq!(decl.declarators.len(), 1, "{code}");
                assert_eq!(
                    types.kind(decl.declarators[0].typ),
                    kind,
                    "{code}: redundant parentheses must not change the type"
                );
            }
            other => panic!("{code}: expected Declaration, got {other:?}"),
        }
    }
}

/// A function declarator wrapped in redundant parentheses is still a function,
/// and the parentheses may nest.
#[test]
fn test_nested_parenthesized_function_declarator() {
    for code in [
        "void (g)(void);",
        "void ((g))(void);",
        "void (((g)))(void);",
    ] {
        let (tu, _types, _strings, _symbols) =
            parse_tu(code).unwrap_or_else(|e| panic!("{code} should parse: {e:?}"));
        assert_eq!(tu.items.len(), 1, "{code}");
    }
}

/// A parameter whose type is a *function* type, spelled without a name:
/// `int (size_t)` is a function taking `size_t`, adjusted to a pointer by
/// 6.7.6.3p8. The old inline predicate treated any identifier after `(` as a
/// grouped declarator, so this was read as a declarator named `size_t`.
#[test]
fn test_function_type_parameter_is_not_a_grouped_declarator() {
    let code = "typedef unsigned long size_t;\nvoid f(int (size_t));";
    let (tu, _types, _strings, _symbols) =
        parse_tu(code).unwrap_or_else(|e| panic!("{code} should parse: {e:?}"));
    assert_eq!(tu.items.len(), 2);
}

/// A type-name's abstract declarator (C17 6.7.7) is the ordinary declarator
/// grammar minus the identifier, so it goes through `parse_declarator`. It
/// used to have a parser of its own that knew one shape, `(*)(params)`, which
/// is why a pointer to an array could be declared but not named.
#[test]
fn test_abstract_declarators_in_type_names() {
    for src in [
        "sizeof(int (*)[3])",
        "sizeof(int (**)(void))",
        "sizeof(int (*[4])(void))",
        "sizeof(int ((*))(void))",
        "sizeof(int (*)(const char *))",
        "sizeof(int[3][4])",
        "_Generic(1, int: 11, double: 22, default: 33)",
    ] {
        let (expr, _types, _strings, _symbols) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} should parse: {e:?}"));
        assert!(
            expr.typ.is_some(),
            "{src} should have produced a typed expression"
        );
    }
}

// Array Parameter Edge Cases

#[test]
fn test_static_array_parameter() {
    // int a[static 10] - minimum size guarantee
    let code = "void foo(int a[static 10]);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_qualified_array_parameter() {
    // int a[const 10] - qualifier in array size
    let code = "void foo(int a[const 10]);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_vla_star_parameter() {
    // int a[*] - unspecified VLA size in prototype
    let code = "void foo(int n, int a[*]);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

// Type Parsing Edge Cases

#[test]
fn test_multiple_type_qualifiers() {
    let code = "const volatile int x;";
    let (tu, types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            let typ = decl.declarators[0].typ;
            assert!(types.modifiers(typ).contains(TypeModifiers::CONST));
            assert!(types.modifiers(typ).contains(TypeModifiers::VOLATILE));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_restrict_pointer() {
    let code = "int * restrict p;";
    let (tu, types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            let typ = decl.declarators[0].typ;
            assert_eq!(types.kind(typ), TypeKind::Pointer);
            assert!(types.modifiers(typ).contains(TypeModifiers::RESTRICT));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_inline_function() {
    let code = "inline int foo(void) { return 0; }";
    let (tu, types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            assert!(func
                .storage_class
                .contains(crate::types::StorageClass::INLINE));
            assert!(types.modifiers(func.return_type).is_empty());
        }
        _ => panic!("Expected FunctionDef"),
    }
}

// Escape Sequence Edge Cases

#[test]
fn test_octal_escape_boundary() {
    // \377 is max valid octal for 8-bit char
    let (expr, _types, _strings, _symbols) = parse_expr("'\\377'").unwrap();
    match expr.kind {
        // The byte the escape denotes. Not `ch` itself: an unprefixed
        // constant takes plain `char`'s signedness, so this is -1 on a
        // signed-`char` host and 255 on an unsigned one, and these tests
        // run on both.
        ExprKind::CharLit(ch) => {
            assert_eq!(ch as u8, 0o377); // 255 in decimal
        }
        _ => panic!("Expected character constant, got {:?}", expr.kind),
    }
}

/// C17 6.4.4.4p10: `'\x80'` has the value of a plain `char` holding 0x80,
/// so it follows the target's `char` signedness -- which is per OS as well as
/// per architecture: Apple arm64 is signed where AAPCS64 is unsigned. A
/// prefixed constant is the code point on every target.
#[test]
fn test_char_constant_value_follows_target_signedness() {
    use crate::target::{Arch, Os};
    for (arch, os, want) in [
        (Arch::X86_64, Os::Linux, -128),
        (Arch::X86_64, Os::MacOS, -128),
        (Arch::Aarch64, Os::Linux, 128),
        (Arch::Aarch64, Os::MacOS, -128),
    ] {
        for (src, expected) in [("'\\x80'", want), ("L'\\x80'", 128)] {
            let mut strings = StringTable::new();
            let mut tokenizer = Tokenizer::new(src.as_bytes(), 0, &mut strings);
            let tokens = tokenizer.tokenize();
            let mut symbols = SymbolTable::new();
            let mut types = TypeTable::new(&Target::new(arch, os));
            let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
            parser.skip_stream_tokens();
            let expr = parser.parse_expression().unwrap();
            let value = match expr.kind {
                ExprKind::CharLit(v) => v,
                ExprKind::IntLit(v) => v,
                other => panic!("{src}: expected a character constant, got {other:?}"),
            };
            assert_eq!(value, expected, "{src} on {arch}-{os}");
        }
    }
}

#[test]
fn test_hex_escape_single_digit() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\x0'").unwrap();
    match expr.kind {
        ExprKind::CharLit(ch) => {
            assert_eq!(ch as u8, 0);
        }
        _ => panic!("Expected character constant, got {:?}", expr.kind),
    }
}

#[test]
fn test_hex_escape_max() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\xff'").unwrap();
    match expr.kind {
        ExprKind::CharLit(ch) => {
            assert_eq!(ch as u8, 0xff);
        }
        _ => panic!("Expected character constant, got {:?}", expr.kind),
    }
}

#[test]
fn test_escape_sequences_comprehensive() {
    // Test all standard escape sequences in a string
    let (expr, _types, _strings, _symbols) = parse_expr(r#""\a\b\f\n\r\t\v\\\'\"" "#).unwrap();
    match expr.kind {
        ExprKind::StringLit(_) => {
            // Successfully parsed string with all escape sequences
        }
        _ => panic!("Expected string constant"),
    }
}

// Expression Edge Cases

#[test]
fn test_comma_expression_in_parens() {
    // Comma expression inside parentheses
    let (expr, _types, _strings, _symbols) = parse_expr("(1, 2, 3)").unwrap();
    match &expr.kind {
        ExprKind::Comma(exprs) => {
            assert_eq!(exprs.len(), 3);
        }
        _ => panic!("Expected comma expression"),
    }
}

#[test]
fn test_ternary_expression_nesting() {
    // Nested ternary expressions
    let (expr, _types, _strings, _symbols) = parse_expr("a ? b ? c : d : e").unwrap();
    match &expr.kind {
        ExprKind::Conditional { then_expr, .. } => {
            // The middle expression should also be ternary
            match &then_expr.kind {
                ExprKind::Conditional { .. } => {}
                _ => panic!("Expected nested ternary"),
            }
        }
        _ => panic!("Expected ternary expression"),
    }
}

#[test]
fn test_cast_expression_chain() {
    // Multiple cast expressions
    let (expr, types, _strings, _symbols) = parse_expr("(int)(char)(short)x").unwrap();
    match &expr.kind {
        ExprKind::Cast {
            cast_type,
            expr: inner,
        } => {
            assert_eq!(types.kind(*cast_type), TypeKind::Int);
            match &inner.kind {
                ExprKind::Cast {
                    cast_type: typ2,
                    expr: inner2,
                } => {
                    assert_eq!(types.kind(*typ2), TypeKind::Char);
                    match &inner2.kind {
                        ExprKind::Cast {
                            cast_type: typ3, ..
                        } => {
                            assert_eq!(types.kind(*typ3), TypeKind::Short);
                        }
                        _ => panic!("Expected cast expression"),
                    }
                }
                _ => panic!("Expected cast expression"),
            }
        }
        _ => panic!("Expected cast expression"),
    }
}

#[test]
fn test_sizeof_expression_vs_type() {
    // sizeof applied to expression
    let (expr1, _types, _strings, _symbols) = parse_expr("sizeof x").unwrap();
    match &expr1.kind {
        ExprKind::SizeofExpr(_) => {}
        _ => panic!("Expected sizeof expression"),
    }

    // sizeof applied to type in parentheses
    let (expr2, _types, _strings, _symbols) = parse_expr("sizeof(int)").unwrap();
    match &expr2.kind {
        ExprKind::SizeofType(..) => {}
        _ => panic!("Expected sizeof type"),
    }
}

#[test]
fn test_compound_literal_in_expression() {
    // Compound literal used in expression
    let (expr, _types, _strings, _symbols) = parse_expr("(struct { int x; }){.x = 5}.x").unwrap();
    match &expr.kind {
        ExprKind::Member { .. } => {}
        _ => panic!("Expected member access on compound literal"),
    }
}

/// A GNU cast to union is the compound literal `(U){ .member = operand }`
/// for the member whose type the operand has, inside a cast to `U` that
/// keeps the result an rvalue. Converting the operand to the union's width
/// stored a `double` operand as integer bits.
#[test]
fn test_cast_to_union_initializes_the_matching_member() {
    let (expr, types, strings, _symbols) = parse_expr("(union { long l; double d; })1.5").unwrap();
    let ExprKind::Cast { cast_type, expr } = &expr.kind else {
        panic!("expected a cast, got {:?}", expr.kind);
    };
    assert_eq!(types.kind(*cast_type), TypeKind::Union);
    let ExprKind::CompoundLiteral { typ, elements } = &expr.kind else {
        panic!("expected a compound literal, got {:?}", expr.kind);
    };
    assert_eq!(typ, cast_type);
    assert_eq!(elements.len(), 1);
    match elements[0].designators.as_slice() {
        [Designator::Field(name)] => assert_eq!(strings.get(*name), "d"),
        other => panic!("expected .d, got {other:?}"),
    }
    assert_eq!(elements[0].value.typ, Some(types.double_id));
}

// __builtin_offsetof tests

#[test]
fn test_offsetof_basic() {
    // Simple __builtin_offsetof(type, member)
    let code = "struct S { int a; int b; }; unsigned long x = __builtin_offsetof(struct S, b);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 2);
}

#[test]
fn test_offsetof_nested_member() {
    // __builtin_offsetof with nested member path
    let code = "struct Inner { int x; }; struct Outer { struct Inner i; }; \
         unsigned long x = __builtin_offsetof(struct Outer, i.x);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 3);
}

#[test]
fn test_offsetof_array_index() {
    // __builtin_offsetof with array index
    let code = "struct S { int arr[10]; }; unsigned long x = __builtin_offsetof(struct S, arr[5]);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 2);
}

#[test]
fn test_offsetof_macro_style() {
    // offsetof (macro-compatible spelling)
    let code = "struct S { int a; int b; }; unsigned long x = offsetof(struct S, b);";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 2);
}

// Statement expression tests (GNU extension)

#[test]
fn test_stmt_expr_basic() {
    // Basic statement expression
    let code = "int x = ({ int a = 5; a + 3; });";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_stmt_expr_with_declarations() {
    // Statement expression with multiple declarations
    let code = "int result = ({ int a = 1; int b = 2; a + b; });";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_stmt_expr_nested() {
    // Nested statement expressions
    let code = "int x = ({ int a = ({ int inner = 10; inner * 2; }); a + 5; });";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_stmt_expr_in_function() {
    // Statement expression inside a function
    let code = "int foo(void) { return ({ int x = 1; x + 1; }); }";
    let (tu, _types, _strings, _symbols) = parse_tu(code).unwrap();
    assert_eq!(tu.items.len(), 1);
}

// Integer literal type promotion tests (C99 6.4.4.1)

#[test]
fn test_hex_literal_type_promotion() {
    // 0x7FFFFFFF fits in int (signed)
    let (expr, types, _, _) = parse_expr("0x7FFFFFFF").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    // 0x80000000 doesn't fit in int, should be unsigned int
    let (expr, types, _, _) = parse_expr("0x80000000").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // 0xFFFFFFFF is max u32, should be unsigned int
    let (expr, types, _, _) = parse_expr("0xFFFFFFFF").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // 0x100000000 doesn't fit in u32, should be long (signed)
    let (expr, types, _, _) = parse_expr("0x100000000").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(!types.is_unsigned(expr.typ.unwrap()));
}

#[test]
fn test_octal_literal_type_promotion() {
    // 017777777777 = 0x7FFFFFFF = 2147483647 (fits in int)
    let (expr, types, _, _) = parse_expr("017777777777").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    // 020000000000 = 0x80000000 = 2147483648 (doesn't fit in int, use uint)
    let (expr, types, _, _) = parse_expr("020000000000").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(types.is_unsigned(expr.typ.unwrap()));
}

#[test]
fn test_decimal_literal_stays_signed() {
    // 2147483647 (INT_MAX) fits in int
    let (expr, types, _, _) = parse_expr("2147483647").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    // 2147483648 (INT_MAX + 1) doesn't fit in int, should be long (NOT uint)
    let (expr, types, _, _) = parse_expr("2147483648").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(
        !types.is_unsigned(expr.typ.unwrap()),
        "Decimal literal should remain signed"
    );

    // 9223372036854775807 (i64::MAX) fits in long on 64-bit systems
    // On 64-bit systems, long is 64 bits, so this fits in long (not long long)
    let (expr, types, _, _) = parse_expr("9223372036854775807").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(!types.is_unsigned(expr.typ.unwrap()));
}

// Incomplete array size from string literal tests

#[test]
fn test_incomplete_array_string_literal_size() {
    // char arr[] = "abc"; should infer size 4 (3 chars + null)
    let (tu, types, _, _) = parse_tu("char arr[] = \"abc\";").unwrap();
    assert_eq!(tu.items.len(), 1);

    // Get the declarator and check its type
    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Array);
        assert_eq!(
            types.array_extent(typ).known().map(|n| n.get()),
            Some(4),
            "Array size should be 4 (3 chars + null terminator)"
        );
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_incomplete_array_empty_string() {
    // char arr[] = ""; should infer size 1 (just null terminator)
    let (tu, types, _, _) = parse_tu("char arr[] = \"\";").unwrap();

    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Array);
        assert_eq!(
            types.array_extent(typ).known().map(|n| n.get()),
            Some(1),
            "Array size should be 1 (just null terminator)"
        );
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_incomplete_array_designator_size() {
    // int arr[] = {[10] = 1}; should infer size 11
    let (tu, types, _, _) = parse_tu("int arr[] = {[10] = 1};").unwrap();
    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Array);
        assert_eq!(
            types.array_extent(typ).known().map(|n| n.get()),
            Some(11),
            "Array size should be 11 for {{[10] = 1}}"
        );
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_incomplete_array_designator_sequence_size() {
    // int arr[] = {1, 2, [5] = 5, 6}; should infer size 7
    let (tu, types, _, _) = parse_tu("int arr[] = {1, 2, [5] = 5, 6};").unwrap();
    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Array);
        assert_eq!(
            types.array_extent(typ).known().map(|n| n.get()),
            Some(7),
            "Array size should be 7 for {{1,2,[5]=5,6}}"
        );
    } else {
        panic!("Expected Declaration");
    }
}

// typeof operator tests (GCC extension)

#[test]
fn test_typeof_with_type() {
    // typeof(int) should be int
    let (tu, types, _, _) = parse_tu("typeof(int) x;").unwrap();
    assert_eq!(tu.items.len(), 1);
    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Int);
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_typeof_with_expression() {
    // typeof(42) should be int (type of the expression)
    let (tu, types, _, _) = parse_tu("int n = 42; typeof(n) x;").unwrap();
    assert_eq!(tu.items.len(), 2);
    if let ExternalDecl::Declaration(decl) = &tu.items[1] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Int);
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_typeof_pointer() {
    // typeof(int) * should be pointer to int
    let (tu, types, _, _) = parse_tu("typeof(int) *p;").unwrap();
    assert_eq!(tu.items.len(), 1);
    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Pointer);
        let pointee = types.base_type(typ).unwrap();
        assert_eq!(types.kind(pointee), TypeKind::Int);
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_dunder_typeof() {
    // __typeof__ is an alias for typeof
    let (tu, types, _, _) = parse_tu("__typeof__(long) x;").unwrap();
    assert_eq!(tu.items.len(), 1);
    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Long);
    } else {
        panic!("Expected Declaration");
    }
}

// Anonymous struct/union member tests (C11)

#[test]
fn test_anonymous_union_in_struct() {
    // Anonymous union inside struct - this should parse without error
    // The key test is that "union { ... };" without a name is accepted
    let result = parse_tu("struct foo { int x; union { int a; float b; }; int y; } s;");
    assert!(result.is_ok(), "Anonymous union in struct should parse");
}

#[test]
fn test_anonymous_struct_in_union() {
    // Anonymous struct inside union - this should parse without error
    let result = parse_tu("union bar { int i; struct { short x; short y; }; } u;");
    assert!(result.is_ok(), "Anonymous struct in union should parse");
}

// Statement expression void type tests

#[test]
fn test_stmt_expr_void_when_last_is_if() {
    // When last statement is if (not expression), result is void
    let (expr, types, _, _) = parse_expr("({ if (1) ; })").unwrap();
    match expr.kind {
        ExprKind::StmtExpr { .. } => {
            // The expression should have void type
            assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Void);
        }
        _ => panic!("Expected StmtExpr"),
    }
}

#[test]
fn test_stmt_expr_empty_is_void() {
    // Empty statement expression ({ }) has void type
    let (expr, types, _, _) = parse_expr("({ })").unwrap();
    match expr.kind {
        ExprKind::StmtExpr { .. } => {
            assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Void);
        }
        _ => panic!("Expected StmtExpr"),
    }
}

// Wide string literal tests

#[test]
fn test_wide_string_literal_basic() {
    // L"hello" should parse as WideStringLit
    let (expr, types, _, _) = parse_expr("L\"hello\"").unwrap();
    match &expr.kind {
        ExprKind::WideStringLit(s) => {
            assert_eq!(s, &"hello".chars().map(u32::from).collect::<Vec<_>>());
        }
        _ => panic!("Expected WideStringLit, got {:?}", expr.kind),
    }
    // Type should be wchar_t[N], not wchar_t*
    // C11 6.4.5: "wide string literal has type wchar_t[N]"
    let typ = expr.typ.unwrap();
    assert_eq!(types.kind(typ), TypeKind::Array);
    let elem_type = types.base_type(typ).unwrap();
    assert_eq!(elem_type, types.wchar_id);
    // Array size should be 6 (5 chars + null terminator)
    assert_eq!(types.array_extent(typ).known().map(|n| n.get()), Some(6));
}

#[test]
fn test_wide_string_literal_concatenation() {
    // Adjacent wide string literals should concatenate
    let (expr, _, _, _) = parse_expr("L\"hello\" L\" world\"").unwrap();
    match &expr.kind {
        ExprKind::WideStringLit(s) => {
            assert_eq!(s, &"hello world".chars().map(u32::from).collect::<Vec<_>>());
        }
        _ => panic!("Expected WideStringLit, got {:?}", expr.kind),
    }
}

#[test]
fn test_wide_string_array_size_inference() {
    // int arr[] = L"abc"; should infer size 4 (3 chars + null)
    let (tu, types, _, _) = parse_tu("int arr[] = L\"abc\";").unwrap();
    assert_eq!(tu.items.len(), 1);

    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let typ = decl.declarators[0].typ;
        assert_eq!(types.kind(typ), TypeKind::Array);
        assert_eq!(
            types.array_extent(typ).known().map(|n| n.get()),
            Some(4),
            "Wide string array size should be 4 (3 chars + null terminator)"
        );
    } else {
        panic!("Expected Declaration");
    }
}

// Function parameter adjustment tests

#[test]
fn test_function_param_adjusted_to_pointer() {
    // Function parameters with function type should be adjusted to pointers
    // void foo(int fn(int)) should become void foo(int (*fn)(int))
    let (tu, types, _, _) = parse_tu("void foo(int fn(int));").unwrap();

    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let func_typ = decl.declarators[0].typ;
        assert_eq!(types.kind(func_typ), TypeKind::Function);

        // Get function parameters
        if let Some(params) = types.fn_type(func_typ).and_then(|f| f.params.as_ref()) {
            assert_eq!(params.len(), 1);
            let param_typ = params[0];
            // The parameter should be a pointer to function, not function itself
            assert_eq!(
                types.kind(param_typ),
                TypeKind::Pointer,
                "Function parameter should be adjusted to pointer"
            );
            // The pointee should be a function type
            let pointee = types.base_type(param_typ).unwrap();
            assert_eq!(types.kind(pointee), TypeKind::Function);
        } else {
            panic!("Expected function type with params");
        }
    } else {
        panic!("Expected Declaration");
    }
}

#[test]
fn test_function_param_array_adjusted_to_pointer() {
    // Array parameters are adjusted to pointers (existing behavior, ensure not broken)
    let (tu, types, _, _) = parse_tu("void foo(int arr[]);").unwrap();

    if let ExternalDecl::Declaration(decl) = &tu.items[0] {
        let func_typ = decl.declarators[0].typ;
        assert_eq!(types.kind(func_typ), TypeKind::Function);

        if let Some(params) = types.fn_type(func_typ).and_then(|f| f.params.as_ref()) {
            let param_typ = params[0];
            assert_eq!(
                types.kind(param_typ),
                TypeKind::Pointer,
                "Array parameter should be adjusted to pointer"
            );
        }
    } else {
        panic!("Expected Declaration");
    }
}

// __FUNCTION__ and __PRETTY_FUNCTION__ parsing tests

#[test]
fn test_gcc_function_identifier_parsing() {
    // __FUNCTION__ is `__func__` in C: a `const char` array, here outside any
    // function and so holding only the terminator.
    let (expr, types, _, _) = parse_expr("__FUNCTION__").unwrap();
    match &expr.kind {
        ExprKind::FuncName => {}
        _ => panic!("Expected FuncName, got {:?}", expr.kind),
    }
    let typ = expr.typ.unwrap();
    assert_eq!(types.kind(typ), TypeKind::Array);
    assert_eq!(types.byte_size(typ).get(), 1);
}

#[test]
fn test_gcc_pretty_function_identifier_parsing() {
    // __PRETTY_FUNCTION__ is `__func__` in C: a `const char` array, here outside any
    // function and so holding only the terminator.
    let (expr, types, _, _) = parse_expr("__PRETTY_FUNCTION__").unwrap();
    match &expr.kind {
        ExprKind::FuncName => {}
        _ => panic!("Expected FuncName, got {:?}", expr.kind),
    }
    let typ = expr.typ.unwrap();
    assert_eq!(types.kind(typ), TypeKind::Array);
    assert_eq!(types.byte_size(typ).get(), 1);
}

// Long double type parsing tests

#[test]
fn test_long_double_type() {
    // Test "long double x;"
    let (decl, types, _, _) = parse_decl("long double x;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::LongDouble);
}

#[test]
fn test_double_long_type() {
    // Test "double long x;" - alternative ordering per C standard
    let (decl, types, _, _) = parse_decl("double long x;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::LongDouble);
}

#[test]
fn test_long_double_function_return() {
    // Test function returning long double
    let (func, types, _, _) = parse_func("long double foo(void) { return 1.0L; }").unwrap();
    assert_eq!(types.kind(func.return_type), TypeKind::LongDouble);
}

#[test]
fn test_long_double_function_param() {
    // Test function with long double parameter
    let (func, types, _, _) = parse_func("void foo(long double x) {}").unwrap();
    let param_type = func.params[0].typ;
    assert_eq!(types.kind(param_type), TypeKind::LongDouble);
}

// C11 _Atomic qualifier tests

#[test]
fn test_atomic_type_qualifier() {
    // _Atomic as type qualifier: _Atomic int x;
    let (decl, types, _, _) = parse_decl("_Atomic int x;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Int);
    assert!(types.get(typ).modifiers.contains(TypeModifiers::ATOMIC));
}

#[test]
fn test_atomic_type_specifier() {
    // _Atomic as type specifier: _Atomic(int) x;
    let (decl, types, _, _) = parse_decl("_Atomic(int) x;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Int);
    assert!(types.get(typ).modifiers.contains(TypeModifiers::ATOMIC));
}

#[test]
fn test_atomic_pointer_to_atomic() {
    // Pointer to atomic: _Atomic int *p;
    let (decl, types, _, _) = parse_decl("_Atomic int *p;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Pointer);
    // The base type should be atomic int
    let base = types.base_type(typ).unwrap();
    assert_eq!(types.kind(base), TypeKind::Int);
    assert!(types.get(base).modifiers.contains(TypeModifiers::ATOMIC));
}

#[test]
fn test_atomic_pointer_qualifier() {
    // Atomic pointer: int * _Atomic p;
    let (decl, types, _, _) = parse_decl("int * _Atomic p;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Pointer);
    assert!(types.get(typ).modifiers.contains(TypeModifiers::ATOMIC));
}

#[test]
fn test_atomic_with_const() {
    // Combined qualifiers: const _Atomic int x;
    let (decl, types, _, _) = parse_decl("const _Atomic int x;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Int);
    assert!(types.get(typ).modifiers.contains(TypeModifiers::ATOMIC));
    assert!(types.get(typ).modifiers.contains(TypeModifiers::CONST));
}

#[test]
fn test_atomic_specifier_with_pointer() {
    // _Atomic(int *) - atomic pointer type
    let (decl, types, _, _) = parse_decl("_Atomic(int *) p;").unwrap();
    let typ = decl.declarators[0].typ;
    assert_eq!(types.kind(typ), TypeKind::Pointer);
    assert!(types.get(typ).modifiers.contains(TypeModifiers::ATOMIC));
}

#[test]
fn test_atomic_function_param() {
    // Function with atomic parameter
    let (func, types, _, _) = parse_func("void foo(_Atomic int x) {}").unwrap();
    let param_type = func.params[0].typ;
    assert_eq!(types.kind(param_type), TypeKind::Int);
    assert!(types
        .get(param_type)
        .modifiers
        .contains(TypeModifiers::ATOMIC));
}

#[test]
fn test_atomic_local_variable() {
    // Local atomic variable
    let (tu, types, _, _symbols) =
        parse_tu("int main(void) { _Atomic int counter = 0; return 0; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            // Check function body is a block
            if let crate::parse::ast::Stmt::Block(items) = &func.body {
                // Find the counter variable in locals
                let found = items.iter().any(|item| {
                    if let crate::parse::ast::BlockItem::Declaration(decl) = item {
                        let typ = decl.declarators[0].typ;
                        types.get(typ).modifiers.contains(TypeModifiers::ATOMIC)
                    } else {
                        false
                    }
                });
                assert!(found, "Expected to find atomic local variable");
            } else {
                panic!("Expected Block statement for function body");
            }
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_in_cast() {
    // _Atomic in cast expression: (_Atomic int)value
    let (tu, types, _, _) =
        parse_tu("int main(void) { int x = 42; return (_Atomic int)x; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            // Verify the function parsed successfully
            assert_eq!(types.kind(func.return_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_specifier_in_cast() {
    // _Atomic(type) specifier form in cast: (_Atomic(int))value
    let (tu, types, _, _) =
        parse_tu("int main(void) { int x = 42; return (_Atomic(int))x; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            assert_eq!(types.kind(func.return_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_in_sizeof() {
    // sizeof(_Atomic int)
    let (tu, _types, _, _) = parse_tu("int main(void) { return sizeof(_Atomic int); }").unwrap();
    assert_eq!(tu.items.len(), 1);
}

#[test]
fn test_atomic_specifier_in_sizeof() {
    // sizeof(_Atomic(int))
    let (tu, _types, _, _) = parse_tu("int main(void) { return sizeof(_Atomic(int)); }").unwrap();
    assert_eq!(tu.items.len(), 1);
}

// Atomic builtin tests

#[test]
fn test_atomic_load_n() {
    // __atomic_load_n(ptr, order)
    let (tu, types, _, _) =
        parse_tu("int foo(int *p) { return __atomic_load_n(p, __ATOMIC_SEQ_CST); }").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            let ret_type = func.return_type;
            assert_eq!(types.kind(ret_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_store_n() {
    // __atomic_store_n(ptr, val, order)
    let (tu, _, _, _) =
        parse_tu("void foo(int *p, int v) { __atomic_store_n(p, v, __ATOMIC_RELEASE); }").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(&tu.items[0], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_atomic_exchange_n() {
    // __atomic_exchange_n(ptr, val, order)
    let (tu, types, _, _) =
        parse_tu("int foo(int *p, int v) { return __atomic_exchange_n(p, v, __ATOMIC_ACQ_REL); }")
            .unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            let ret_type = func.return_type;
            assert_eq!(types.kind(ret_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_compare_exchange_n() {
    // __atomic_compare_exchange_n(ptr, expected, desired, weak, succ, fail)
    let (tu, types, _, _) = parse_tu(
        "int foo(int *p, int *exp, int des) { return __atomic_compare_exchange_n(p, exp, des, 0, __ATOMIC_SEQ_CST, __ATOMIC_RELAXED); }",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            // CAS returns bool
            let ret_type = func.return_type;
            assert_eq!(types.kind(ret_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_fetch_add() {
    // __atomic_fetch_add(ptr, val, order)
    let (tu, types, _, _) =
        parse_tu("int foo(int *p) { return __atomic_fetch_add(p, 1, __ATOMIC_RELAXED); }").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            let ret_type = func.return_type;
            assert_eq!(types.kind(ret_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_fetch_sub() {
    // __atomic_fetch_sub(ptr, val, order)
    let (tu, types, _, _) =
        parse_tu("int foo(int *p) { return __atomic_fetch_sub(p, 1, __ATOMIC_ACQUIRE); }").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            let ret_type = func.return_type;
            assert_eq!(types.kind(ret_type), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_atomic_fetch_bitwise() {
    // __atomic_fetch_and, __atomic_fetch_or, __atomic_fetch_xor
    let (tu, _, _, _) = parse_tu(
        r#"
        int foo(int *p) {
            __atomic_fetch_and(p, 0xFF, __ATOMIC_RELAXED);
            __atomic_fetch_or(p, 0x80, __ATOMIC_RELAXED);
            return __atomic_fetch_xor(p, 0x01, __ATOMIC_RELAXED);
        }
        "#,
    )
    .unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(&tu.items[0], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_atomic_thread_fence() {
    // __atomic_thread_fence(order)
    let (tu, _, _, _) =
        parse_tu("void foo(void) { __atomic_thread_fence(__ATOMIC_SEQ_CST); }").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(&tu.items[0], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_atomic_signal_fence() {
    // __atomic_signal_fence(order)
    let (tu, _, _, _) =
        parse_tu("void foo(void) { __atomic_signal_fence(__ATOMIC_ACQUIRE); }").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(&tu.items[0], ExternalDecl::FunctionDef(_)));
}

// C23 _Float* type tests (TS 18661-3)

#[test]
fn test_float16_type_decl() {
    let (tu, types, _, _) = parse_tu("_Float16 x;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Float16);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_float32_type_decl() {
    // _Float32 is alias for float
    let (tu, types, _, _) = parse_tu("_Float32 x;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Float);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_float64_type_decl() {
    // _Float64 is alias for double
    let (tu, types, _, _) = parse_tu("_Float64 x;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Double);
        }
        _ => panic!("Expected Declaration"),
    }
}

// C23 _Float* literal suffix tests (f16, f32, f64)

#[test]
fn test_float16_literal_suffix() {
    let (expr, types, _, _) = parse_expr("1.0f16").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => assert!((v.to_f64() - 1.0).abs() < 0.001),
        _ => panic!("Expected FloatLit"),
    }
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Float16);
}

#[test]
fn test_float16_literal_suffix_upper() {
    let (expr, types, _, _) = parse_expr("3.14F16").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => assert!((v.to_f64() - 3.14).abs() < 0.001),
        _ => panic!("Expected FloatLit"),
    }
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Float16);
}

#[test]
fn test_float32_literal_suffix() {
    // f32 is alias for float
    let (expr, types, _, _) = parse_expr("2.5f32").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => assert!((v.to_f64() - 2.5).abs() < 0.001),
        _ => panic!("Expected FloatLit"),
    }
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Float);
}

#[test]
fn test_float64_literal_suffix() {
    // f64 is alias for double
    let (expr, types, _, _) = parse_expr("2.5f64").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => assert!((v.to_f64() - 2.5).abs() < 0.001),
        _ => panic!("Expected FloatLit"),
    }
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Double);
}

/// A `_FloatN` suffix is a *floating* suffix (TS 18661-3): it does not make
/// an integer constant floating. gcc rejects `42f16` with "invalid suffix on
/// integer constant"; c17 took it for a `_Float16` 42.
#[test]
fn test_int_with_float_suffix_is_rejected() {
    for src in ["42f16", "42f32", "42f64", "42f128", "42f", "42q", "42lf"] {
        assert!(parse_expr(src).is_err(), "{src} should be rejected");
    }
}

/// A `_FloatN` suffix on a hex floating constant, after the `p` exponent.
///
/// Suffixes were found by `ends_with` on the whole spelling and the `fN` ones
/// were only looked for on decimal constants, since before a `p` they are
/// hex digits; so `0x1p0f16` was rejected outright.
#[test]
fn test_hex_float_with_float_n_suffix() {
    for (src, want) in [
        ("0x1p0f16", TypeKind::Float16),
        ("0x1.8p1F16", TypeKind::Float16),
        ("0x1p0f32", TypeKind::Float),
        ("0x1p0f64", TypeKind::Double),
    ] {
        let (expr, types, _, _) =
            parse_expr(src).unwrap_or_else(|e| panic!("{src} did not parse: {e:?}"));
        assert!(matches!(expr.kind, ExprKind::FloatLit(_)), "{src}");
        assert_eq!(types.kind(expr.typ.unwrap()), want, "{src}");
    }
}

/// Malformed suffixes are rejected rather than trimmed until something
/// parses: `1.0lf` was a `long double` and `1f` the integer 1.
#[test]
fn test_malformed_number_suffixes_are_rejected() {
    for src in [
        "1.0lf", "1.0fl", "1f", "1lL", "1uu", "1lul", "1.0ff", "2.0f32xx", "2.0f16x", "1.5e+",
    ] {
        assert!(parse_expr(src).is_err(), "{src} should be rejected");
    }
}

// _Alignof expression tests (C11)

#[test]
fn test_alignof_type_int() {
    let (expr, types, _, _) = parse_expr("_Alignof(int)").unwrap();
    match expr.kind {
        ExprKind::AlignofType(tid) => assert_eq!(tid, types.int_id),
        _ => panic!("Expected AlignofType, got {:?}", expr.kind),
    }
}

#[test]
fn test_alignof_type_char() {
    let (expr, types, _, _) = parse_expr("_Alignof(char)").unwrap();
    match expr.kind {
        ExprKind::AlignofType(tid) => assert_eq!(tid, types.char_id),
        _ => panic!("Expected AlignofType, got {:?}", expr.kind),
    }
}

#[test]
fn test_alignof_type_double() {
    let (expr, types, _, _) = parse_expr("_Alignof(double)").unwrap();
    match expr.kind {
        ExprKind::AlignofType(tid) => assert_eq!(tid, types.double_id),
        _ => panic!("Expected AlignofType, got {:?}", expr.kind),
    }
}

#[test]
fn test_alignof_alias_alignof() {
    // C23 alignof keyword
    let (expr, _, _, _) = parse_expr("alignof(char)").unwrap();
    assert!(
        matches!(expr.kind, ExprKind::AlignofType(_)),
        "Expected AlignofType"
    );
}

#[test]
fn test_alignof_alias_gcc_double_underscore() {
    // GCC __alignof__
    let (expr, _, _, _) = parse_expr("__alignof__(int)").unwrap();
    assert!(
        matches!(expr.kind, ExprKind::AlignofType(_)),
        "Expected AlignofType"
    );
}

#[test]
fn test_alignof_alias_gcc_single_underscore() {
    // GCC __alignof
    let (expr, _, _, _) = parse_expr("__alignof(long)").unwrap();
    assert!(
        matches!(expr.kind, ExprKind::AlignofType(_)),
        "Expected AlignofType"
    );
}

#[test]
fn test_alignof_expr_variable() {
    // _Alignof on an expression (variable)
    let (expr, _, _, _) = parse_expr_with_vars("_Alignof(x)", &["x"]).unwrap();
    assert!(
        matches!(expr.kind, ExprKind::AlignofExpr(_)),
        "Expected AlignofExpr"
    );
}

#[test]
fn test_alignof_returns_size_t_type() {
    // _Alignof should return size_t (unsigned long on 64-bit)
    let (expr, types, _, _) = parse_expr("_Alignof(int)").unwrap();
    assert_eq!(expr.typ, Some(types.ulong_id));
}

// __builtin_nan/nanf/nanl tests

#[test]
fn test_builtin_nan() {
    let (expr, types, _, _) = parse_expr("__builtin_nan(\"\")").unwrap();
    assert!(matches!(expr.kind, ExprKind::FloatLit(v) if v.is_nan()));
    assert_eq!(expr.typ, Some(types.double_id));
}

#[test]
fn test_builtin_nanf() {
    let (expr, types, _, _) = parse_expr("__builtin_nanf(\"\")").unwrap();
    assert!(matches!(expr.kind, ExprKind::FloatLit(v) if v.is_nan()));
    assert_eq!(expr.typ, Some(types.float_id));
}

#[test]
fn test_builtin_nanl() {
    let (expr, types, _, _) = parse_expr("__builtin_nanl(\"\")").unwrap();
    assert!(matches!(expr.kind, ExprKind::FloatLit(v) if v.is_nan()));
    assert_eq!(expr.typ, Some(types.longdouble_id));
}

#[test]
fn test_builtin_nans() {
    let (expr, types, _, _) = parse_expr("__builtin_nans(\"\")").unwrap();
    assert!(matches!(expr.kind, ExprKind::FloatLit(v) if v.is_nan()));
    assert_eq!(expr.typ, Some(types.double_id));
}

/// The encoding of the floating constant `src` parses to, at `fmt`.
fn nan_bits(src: &str, fmt: crate::float::FpFormat) -> u128 {
    let (expr, _, _, _) = parse_expr(src).unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => v.to_bits(fmt),
        other => panic!("{src} parsed to {other:?}"),
    }
}

/// The string is parsed as gcc parses it -- `strtoull` with base 0 -- and
/// its value is the payload: every expectation is gcc's emitted constant.
#[test]
fn test_builtin_nan_payload_parsing() {
    use crate::float::FpFormat::{Binary32, Binary64};
    let cases = [
        // Empty, and the spellings of zero.
        ("__builtin_nan(\"\")", 0x7ff8_0000_0000_0000),
        ("__builtin_nan(\"0\")", 0x7ff8_0000_0000_0000),
        ("__builtin_nan(\"0x\")", 0x7ff8_0000_0000_0000),
        // Hexadecimal, either case of the prefix.
        ("__builtin_nan(\"0x1234\")", 0x7ff8_0000_0000_1234),
        ("__builtin_nan(\"0X10\")", 0x7ff8_0000_0000_0010),
        // Decimal.
        ("__builtin_nan(\"4660\")", 0x7ff8_0000_0000_1234),
        // Octal, from a leading zero.
        ("__builtin_nan(\"010\")", 0x7ff8_0000_0000_0008),
        // Leading white space and a sign are skipped; the sign is ignored.
        ("__builtin_nan(\" 5\")", 0x7ff8_0000_0000_0005),
        ("__builtin_nan(\"-1\")", 0x7ff8_0000_0000_0001),
        // Wider than the payload: the low bits are kept.
        (
            "__builtin_nan(\"0xffffffffffffffff\")",
            0x7fff_ffff_ffff_ffff,
        ),
        (
            "__builtin_nan(\"18446744073709551616\")",
            0x7ff8_0000_0000_0000,
        ),
        // A C string ends at its first NUL.
        ("__builtin_nan(\"12\\0abc\")", 0x7ff8_0000_0000_000c),
        // Signalling: the quiet bit clear, and an empty payload made
        // non-empty so the result is not an infinity.
        ("__builtin_nans(\"0x1234\")", 0x7ff0_0000_0000_1234),
        ("__builtin_nans(\"\")", 0x7ff4_0000_0000_0000),
    ];
    for (src, want) in cases {
        assert_eq!(nan_bits(src, Binary64), want, "{src}");
    }
    assert_eq!(nan_bits("__builtin_nanf(\"0x123\")", Binary32), 0x7fc0_0123);
    assert_eq!(
        nan_bits("__builtin_nansf(\"0x123\")", Binary32),
        0x7f80_0123
    );
    assert_eq!(nan_bits("__builtin_nansf(\"\")", Binary32), 0x7fa0_0000);
}

/// `long double` puts the payload in its own format's significand.
#[test]
fn test_builtin_nanl_payload() {
    let (expr, types, _, _) = parse_expr("__builtin_nanl(\"0x1234\")").unwrap();
    let fmt = types.fp_format(types.longdouble_id).unwrap();
    let want = match fmt {
        crate::float::FpFormat::X87Extended => 0x7fff_c000_0000_0000_1234,
        crate::float::FpFormat::Binary128 => 0x7fff_8000_0000_0000_0000_0000_0000_1234,
        _ => 0x7ff8_0000_0000_1234,
    };
    assert!(matches!(expr.kind, ExprKind::FloatLit(v) if v.to_bits(fmt) == want));
}

/// The `_FloatN` forms of the infinity and NaN builtins: each is a constant
/// of the type its suffix names -- `_Float32` and `_Float64` being `float`
/// and `double` here -- whose encoding is gcc's, payload and all.
#[test]
fn test_builtin_float_n_constants() {
    use crate::float::FpFormat::{Binary128, Binary16, Binary32, Binary64};
    type Want = fn(&TypeTable) -> crate::types::TypeId;
    let cases: &[(&str, Want, crate::float::FpFormat, u128)] = &[
        ("__builtin_inff16()", |t| t.float16_id, Binary16, 0x7c00),
        (
            "__builtin_huge_valf16()",
            |t| t.float16_id,
            Binary16,
            0x7c00,
        ),
        ("__builtin_nanf16(\"\")", |t| t.float16_id, Binary16, 0x7e00),
        (
            "__builtin_nanf16(\"0x12\")",
            |t| t.float16_id,
            Binary16,
            0x7e12,
        ),
        (
            "__builtin_nanf16(\"0xfff\")",
            |t| t.float16_id,
            Binary16,
            0x7fff,
        ),
        (
            "__builtin_nansf16(\"\")",
            |t| t.float16_id,
            Binary16,
            0x7d00,
        ),
        (
            "__builtin_nansf16(\"0x12\")",
            |t| t.float16_id,
            Binary16,
            0x7c12,
        ),
        (
            "__builtin_inff32()",
            |t| t.floating(TypeKind::Float, FloatClass::Interchange),
            Binary32,
            0x7f80_0000,
        ),
        (
            "__builtin_huge_valf32()",
            |t| t.floating(TypeKind::Float, FloatClass::Interchange),
            Binary32,
            0x7f80_0000,
        ),
        (
            "__builtin_nanf32(\"0x5\")",
            |t| t.floating(TypeKind::Float, FloatClass::Interchange),
            Binary32,
            0x7fc0_0005,
        ),
        (
            "__builtin_nansf32(\"\")",
            |t| t.floating(TypeKind::Float, FloatClass::Interchange),
            Binary32,
            0x7fa0_0000,
        ),
        (
            "__builtin_inff64()",
            |t| t.floating(TypeKind::Double, FloatClass::Interchange),
            Binary64,
            0x7ff0 << 48,
        ),
        (
            "__builtin_huge_valf64()",
            |t| t.floating(TypeKind::Double, FloatClass::Interchange),
            Binary64,
            0x7ff0 << 48,
        ),
        (
            "__builtin_nanf64(\"0x5\")",
            |t| t.floating(TypeKind::Double, FloatClass::Interchange),
            Binary64,
            0x7ff8_0000_0000_0005,
        ),
        (
            "__builtin_nansf64(\"\")",
            |t| t.floating(TypeKind::Double, FloatClass::Interchange),
            Binary64,
            0x7ff4 << 48,
        ),
    ];
    let binary128: &[(&str, u128)] = &[
        ("__builtin_inff128()", 0x7fff << 112),
        ("__builtin_huge_valf128()", 0x7fff << 112),
        ("__builtin_nanf128(\"0x1234\")", 0x7fff8 << 108 | 0x1234),
        ("__builtin_nansf128(\"\")", 0x7fff4 << 108),
        ("__builtin_nansf128(\"0x1234\")", 0x7fff << 112 | 0x1234),
    ];
    for &(src, want, fmt, bits) in cases {
        let (expr, types, _, _) = parse_expr(src).unwrap();
        assert_eq!(expr.typ, Some(want(&types)), "{src}");
        assert_eq!(nan_bits(src, fmt), bits, "{src}");
    }
    // The `f128` forms exist where `__float128` does -- not on Apple arm64,
    // which test_builtin_float128_constant_follows_the_target covers -- so
    // they are checked on the Linux targets, not the host.
    for target in linux_targets() {
        for &(src, bits) in binary128 {
            let (expr, types, _, _) = parse_expr_for(src, &target).unwrap();
            assert_eq!(expr.typ, Some(types.float128_id), "{src}");
            let ExprKind::FloatLit(v) = expr.kind else {
                panic!("{src} parsed to {:?}", expr.kind);
            };
            assert_eq!(v.to_bits(Binary128), bits, "{src}");
        }
    }
}

/// A `_FloatN` NaN whose string is not a payload calls the library function
/// gcc calls, `nanf16` and so on, whose type is the builtin's.
#[test]
fn test_builtin_nan_float_n_of_a_malformed_string_is_a_call() {
    for (src, float16) in [
        ("__builtin_nanf16(\"abc\")", true),
        ("__builtin_nanf32(\"abc\")", false),
    ] {
        let (expr, types, _, _) = parse_expr(src).unwrap();
        assert!(matches!(expr.kind, ExprKind::Call { .. }), "{src}");
        let want = if float16 {
            types.float16_id
        } else {
            types.floating(TypeKind::Float, FloatClass::Interchange)
        };
        assert_eq!(expr.typ, Some(want), "{src}");
    }
}

/// `__builtin_nanf128` is a `_Float128` wherever the target has one -- on
/// aarch64 Linux too, where `long double` has the same format but is another
/// type -- and an error where it has none.
#[test]
fn test_builtin_float128_constant_follows_the_target() {
    use crate::target::{Arch, Os};
    for (arch, os, supported) in [
        (Arch::X86_64, Os::Linux, true),
        (Arch::Aarch64, Os::Linux, true),
        (Arch::Aarch64, Os::MacOS, false),
    ] {
        let src = "__builtin_nanf128(\"0x1\")";
        let mut strings = StringTable::new();
        let mut tokenizer = Tokenizer::new(src.as_bytes(), 0, &mut strings);
        let tokens = tokenizer.tokenize();
        let mut symbols = SymbolTable::new();
        let mut types = TypeTable::new(&Target::new(arch, os));
        let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        parser.skip_stream_tokens();
        let result = parser.parse_expression();
        match (result, supported) {
            (Ok(expr), true) => {
                assert_eq!(expr.typ, Some(types.float128_id), "{arch}-{os}");
                let ExprKind::FloatLit(v) = expr.kind else {
                    panic!("{arch}-{os}: {:?}", expr.kind);
                };
                assert_eq!(
                    v.to_bits(crate::float::FpFormat::Binary128),
                    0x7fff8 << 108 | 1
                );
            }
            (Err(e), false) => assert!(e.to_string().contains("not supported"), "{e}"),
            (other, _) => panic!("{arch}-{os}: {other:?}"),
        }
    }
}

/// A string gcc does not fold is left to the library, as gcc leaves it:
/// `__builtin_nan` becomes a call to `nan`.
#[test]
fn test_builtin_nan_of_a_malformed_string_is_a_call() {
    for src in [
        "__builtin_nan(\"abc\")",
        "__builtin_nan(\"08\")",
        "__builtin_nan(\"12x\")",
    ] {
        let (expr, types, _, _) = parse_expr(src).unwrap();
        assert!(
            matches!(expr.kind, ExprKind::Call { .. }),
            "{src}: {:?}",
            expr.kind
        );
        assert_eq!(expr.typ, Some(types.double_id), "{src}");
    }
}
