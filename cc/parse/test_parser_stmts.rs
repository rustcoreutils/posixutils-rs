//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parser unit tests: statements, declarations, and declarators
//

#![allow(clippy::approx_constant)]

use super::test_parser::{check_name, parse_tu};
use crate::parse::ast::{
    BinaryOp, BlockItem, Declaration, ExprKind, ExternalDecl, ForInit, FunctionDef, Label,
    LabelScope, Stmt,
};
use crate::parse::parser::{ParseResult, Parser};
use crate::strings::StringTable;
use crate::symbol::{Symbol, SymbolTable};
use crate::target::Target;
use crate::token::lexer::Tokenizer;
use crate::types::{TypeKind, TypeModifiers, TypeTable};

// Statement tests

fn parse_stmt(input: &str) -> ParseResult<(Stmt, StringTable)> {
    parse_stmt_with_vars(input, &[])
}

/// Parse statement with pre-declared variables
fn parse_stmt_with_vars(input: &str, vars: &[&str]) -> ParseResult<(Stmt, StringTable)> {
    let mut strings = StringTable::new();
    let mut tokenizer = Tokenizer::new(input.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(&Target::host());

    // Pre-declare variables
    for var_name in vars {
        let name_id = strings.intern(var_name);
        let sym = Symbol::variable(name_id, types.int_id, 0);
        let _ = symbols.declare(sym);
    }

    let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
    parser.skip_stream_tokens();
    let stmt = parser.parse_statement()?;
    Ok((stmt, strings))
}

#[test]
fn test_empty_stmt() {
    let (stmt, _strings) = parse_stmt(";").unwrap();
    assert!(matches!(stmt, Stmt::Empty));
}

#[test]
fn test_expr_stmt() {
    let (stmt, _strings) = parse_stmt("x = 5;").unwrap();
    assert!(matches!(stmt, Stmt::Expr(_)));
}

#[test]
fn test_if_stmt() {
    let (stmt, _strings) = parse_stmt_with_vars("if (x) y = 1;", &["x", "y"]).unwrap();
    match stmt {
        Stmt::If {
            cond,
            then_stmt,
            else_stmt,
        } => {
            assert!(matches!(cond.kind, ExprKind::Ident(_)));
            assert!(matches!(*then_stmt, Stmt::Expr(_)));
            assert!(else_stmt.is_none());
        }
        _ => panic!("Expected If"),
    }
}

#[test]
fn test_if_else_stmt() {
    let (stmt, _strings) = parse_stmt("if (x) y = 1; else y = 2;").unwrap();
    match stmt {
        Stmt::If { else_stmt, .. } => {
            assert!(else_stmt.is_some());
        }
        _ => panic!("Expected If"),
    }
}

#[test]
fn test_while_stmt() {
    let (stmt, _strings) = parse_stmt_with_vars("while (x) x--;", &["x"]).unwrap();
    match stmt {
        Stmt::While { cond, body } => {
            assert!(matches!(cond.kind, ExprKind::Ident(_)));
            assert!(matches!(*body, Stmt::Expr(_)));
        }
        _ => panic!("Expected While"),
    }
}

#[test]
fn test_do_while_stmt() {
    let (stmt, _strings) = parse_stmt("do x++; while (x < 10);").unwrap();
    match stmt {
        Stmt::DoWhile { body, cond } => {
            assert!(matches!(*body, Stmt::Expr(_)));
            assert!(matches!(
                cond.kind,
                ExprKind::Binary {
                    op: BinaryOp::Lt,
                    ..
                }
            ));
        }
        _ => panic!("Expected DoWhile"),
    }
}

#[test]
fn test_for_stmt_basic() {
    let (stmt, _strings) = parse_stmt("for (i = 0; i < 10; i++) x++;").unwrap();
    match stmt {
        Stmt::For {
            init,
            cond,
            post,
            body,
        } => {
            assert!(init.is_some());
            assert!(cond.is_some());
            assert!(post.is_some());
            assert!(matches!(*body, Stmt::Expr(_)));
        }
        _ => panic!("Expected For"),
    }
}

#[test]
fn test_for_stmt_with_decl() {
    let (stmt, _strings) = parse_stmt("for (int i = 0; i < 10; i++) x++;").unwrap();
    match stmt {
        Stmt::For { init, .. } => {
            assert!(matches!(init, Some(ForInit::Declaration(_))));
        }
        _ => panic!("Expected For"),
    }
}

#[test]
fn test_for_stmt_empty() {
    let (stmt, _strings) = parse_stmt("for (;;) ;").unwrap();
    match stmt {
        Stmt::For {
            init,
            cond,
            post,
            body,
        } => {
            assert!(init.is_none());
            assert!(cond.is_none());
            assert!(post.is_none());
            assert!(matches!(*body, Stmt::Empty));
        }
        _ => panic!("Expected For"),
    }
}

#[test]
fn test_for_stmt_static_error() {
    // C99: storage class specifiers are not allowed in for-loop init declarations
    let result = parse_stmt("for (static int i = 0; i < 10; i++) x++;");
    assert!(result.is_err(), "static in for-init should be an error");
    let err_msg = result.unwrap_err().to_string();
    assert!(
        err_msg.contains("static"),
        "error message should mention static"
    );
}

#[test]
fn test_for_stmt_extern_error() {
    // C99: storage class specifiers are not allowed in for-loop init declarations
    let result = parse_stmt("for (extern int i; i < 10; i++) x++;");
    assert!(result.is_err(), "extern in for-init should be an error");
    let err_msg = result.unwrap_err().to_string();
    assert!(
        err_msg.contains("extern"),
        "error message should mention extern"
    );
}

#[test]
fn test_return_void() {
    let (stmt, _strings) = parse_stmt("return;").unwrap();
    match stmt {
        Stmt::Return(None) => {}
        _ => panic!("Expected Return(None)"),
    }
}

#[test]
fn test_return_value() {
    let (stmt, _strings) = parse_stmt("return 42;").unwrap();
    match stmt {
        Stmt::Return(Some(ref e)) => {
            assert!(matches!(e.kind, ExprKind::IntLit(42)));
        }
        _ => panic!("Expected Return(Some(42))"),
    }
}

#[test]
fn test_break_stmt() {
    let (stmt, _strings) = parse_stmt("break;").unwrap();
    assert!(matches!(stmt, Stmt::Break(_)));
}

#[test]
fn test_continue_stmt() {
    let (stmt, _strings) = parse_stmt("continue;").unwrap();
    assert!(matches!(stmt, Stmt::Continue(_)));
}

#[test]
fn test_goto_stmt() {
    let (stmt, strings) = parse_stmt("goto label;").unwrap();
    match stmt {
        Stmt::Goto { label, .. } => {
            check_name(&strings, label.name, "label");
            assert_eq!(label.scope, LabelScope::Function);
        }
        _ => panic!("Expected Goto"),
    }
}

/// Basic asm is emitted verbatim, so every `%` in it is escaped for the
/// substitution extended asm shares; extended asm, even with no operands,
/// keeps its template as written.
#[test]
fn test_asm_basic_template_escapes_percent() {
    let template = |src| match parse_stmt(src).unwrap().0 {
        Stmt::Asm { template, .. } => template,
        other => panic!("expected asm: {other:?}"),
    };
    assert_eq!(
        template("__asm__(\"mov %eax, %%ebx\");"),
        "mov %%eax, %%%%ebx"
    );
    assert_eq!(
        template("__asm__(\"mov %eax, %%ebx\" ::);"),
        "mov %eax, %%ebx"
    );
    assert_eq!(
        template("__asm__(\"mov %0, %%ebx\" :: \"r\"(1));"),
        "mov %0, %%ebx"
    );
    // Where `{|}` are dialect alternatives (x86), a basic asm's are escaped
    // too; elsewhere they are plain text in every template.
    let braces = template("__asm__(\"x{a|b}\");");
    if cfg!(target_arch = "x86_64") {
        assert_eq!(braces, "x%{a%|b%}");
    } else {
        assert_eq!(braces, "x{a|b}");
    }
}

/// A template is text decoded from the literal's bytes, so a UTF-8 `é` in
/// it is one character, not one per byte; and adjacent literals join.
#[test]
fn test_asm_template_is_decoded_text() {
    let template = |src| match parse_stmt(src).unwrap().0 {
        Stmt::Asm { template, .. } => template,
        other => panic!("expected asm: {other:?}"),
    };
    assert_eq!(
        template("__asm__(\"# caf\u{e9}\" \" \\x41\");"),
        "# caf\u{e9} A"
    );
}

#[test]
fn test_labeled_stmt() {
    let (stmt, strings) = parse_stmt("label: x = 1;").unwrap();
    match stmt {
        Stmt::Labeled { labels, stmt } => {
            let [Label::Named { label, .. }] = labels.as_slice() else {
                panic!("expected one goto label: {labels:?}");
            };
            check_name(&strings, label.name, "label");
            assert!(matches!(*stmt, Stmt::Expr(_)));
        }
        _ => panic!("Expected Label"),
    }
}

/// A run of labels is one labeled statement holding every label in source
/// order, not a chain of statements each labelling the next.
#[test]
fn test_consecutive_labels_are_one_list() {
    let (stmt, strings) =
        parse_stmt_with_vars("case 1: a: default: case 2 ... 3: b: x = 1;", &["x"]).unwrap();
    let Stmt::Labeled { labels, stmt } = stmt else {
        panic!("expected a labeled statement: {stmt:?}");
    };
    let [Label::Case(_, None), Label::Named { label: a, .. }, Label::Default(_), Label::Case(_, Some(_)), Label::Named { label: b, .. }] =
        labels.as_slice()
    else {
        panic!("labels out of order: {labels:?}");
    };
    check_name(&strings, a.name, "a");
    check_name(&strings, b.name, "b");
    assert!(matches!(*stmt, Stmt::Expr(_)), "{stmt:?}");
}

/// A statement keyword is not a goto label: `else:` is an error, not a label
/// named `else`.
#[test]
fn test_statement_keyword_is_not_a_label() {
    assert!(parse_stmt("else: x = 1;").is_err());
}

#[test]
fn test_block_stmt() {
    let (stmt, _strings) = parse_stmt("{ x = 1; y = 2; }").unwrap();
    match stmt {
        Stmt::Block(items) => {
            assert_eq!(items.len(), 2);
            assert!(
                matches!(&items[0], BlockItem::Statement(s) if matches!(s.as_ref(), Stmt::Expr(_)))
            );
            assert!(
                matches!(&items[1], BlockItem::Statement(s) if matches!(s.as_ref(), Stmt::Expr(_)))
            );
        }
        _ => panic!("Expected Block"),
    }
}

#[test]
fn test_block_with_decl() {
    let (stmt, _strings) = parse_stmt("{ int x = 1; x++; }").unwrap();
    match stmt {
        Stmt::Block(items) => {
            assert_eq!(items.len(), 2);
            assert!(matches!(items[0], BlockItem::Declaration(_)));
            assert!(matches!(items[1], BlockItem::Statement(_)));
        }
        _ => panic!("Expected Block"),
    }
}

// Declaration tests

pub(super) fn parse_decl(
    input: &str,
) -> ParseResult<(Declaration, TypeTable, StringTable, SymbolTable)> {
    let mut strings = StringTable::new();
    let mut tokenizer = Tokenizer::new(input.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(&Target::host());
    let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
    parser.skip_stream_tokens();
    // The production entry point, not a copy of it: `parse_declaration` and
    // `parse_function_def` were `#[cfg(test)]` duplicates of this and had
    // drifted from it, so these tests were checking a parser that no
    // translation unit ever ran through (#C133).
    match parser.parse_external_decl()? {
        ExternalDecl::Declaration(decl) => Ok((decl, types, strings, symbols)),
        other => panic!("expected a declaration, parsed {other:?}: {input}"),
    }
}

#[test]
fn test_simple_decl() {
    let (decl, types, strings, symbols) = parse_decl("int x;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int);
}

#[test]
fn test_decl_with_init() {
    let (decl, _types, _strings, _symbols) = parse_decl("int x = 5;").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    assert!(decl.declarators[0].init.is_some());
}

#[test]
fn test_multiple_declarators() {
    let (decl, _types, strings, symbols) = parse_decl("int x, y, z;").unwrap();
    assert_eq!(decl.declarators.len(), 3);
    check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
    check_name(&strings, symbols.get(decl.declarators[1].symbol).name, "y");
    check_name(&strings, symbols.get(decl.declarators[2].symbol).name, "z");
}

#[test]
fn test_pointer_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("int *p;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
}

#[test]
fn test_array_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("int arr[10];").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Array);
    assert_eq!(
        types
            .array_extent(decl.declarators[0].typ)
            .known()
            .map(|n| n.get()),
        Some(10)
    );
}

#[test]
fn test_const_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("const int x = 5;").unwrap();
    assert!(types
        .get(decl.declarators[0].typ)
        .modifiers
        .contains(TypeModifiers::CONST));
}

#[test]
fn test_unsigned_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("unsigned int x;").unwrap();
    assert!(types
        .get(decl.declarators[0].typ)
        .modifiers
        .contains(TypeModifiers::UNSIGNED));
}

#[test]
fn test_long_long_decl() {
    let (decl, types, _strings, _symbols) = parse_decl("long long x;").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::LongLong);
}

/// An object of static storage duration is declared with its storage class
/// in `storage_class` and its type without one, at every level: `extern int
/// *p` is a `extern` declaration of an `int *`.
#[test]
fn test_extern_pointer_storage_class_is_not_its_type() {
    let (decl, types, _strings, _symbols) = parse_decl("extern int *p;").unwrap();
    let d = &decl.declarators[0];
    assert_eq!(types.kind(d.typ), TypeKind::Pointer);
    assert!(d.storage_class.contains(crate::types::StorageClass::EXTERN));
    assert!(types.modifiers(d.typ).is_empty());
    let pointee = types.base_type(d.typ).expect("pointee");
    assert!(types.modifiers(pointee).is_empty());
}

/// An object of static storage duration is declared with its storage class
/// in `storage_class` and its type without one, at every level: `static int
/// *p` is a `static` declaration of an `int *`.
#[test]
fn test_static_pointer_storage_class_is_not_its_type() {
    let (decl, types, _strings, _symbols) = parse_decl("static int *p;").unwrap();
    let d = &decl.declarators[0];
    assert_eq!(types.kind(d.typ), TypeKind::Pointer);
    assert!(d.storage_class.contains(crate::types::StorageClass::STATIC));
    assert!(types.modifiers(d.typ).is_empty());
    let pointee = types.base_type(d.typ).expect("pointee");
    assert!(types.modifiers(pointee).is_empty());
}

#[test]
fn test_typedef_array_storage_class_not_on_type() {
    let (decl, types, _strings, symbols) = parse_decl("typedef int arr[10];").unwrap();
    let d = &decl.declarators[0];
    assert_eq!(types.kind(d.typ), TypeKind::Array);
    assert!(d
        .storage_class
        .contains(crate::types::StorageClass::TYPEDEF));
    assert!(symbols.get(d.symbol).is_typedef());
    assert!(types.modifiers(d.typ).is_empty());
}

// Function parsing tests

pub(super) fn parse_func(
    input: &str,
) -> ParseResult<(FunctionDef, TypeTable, StringTable, SymbolTable)> {
    let mut strings = StringTable::new();
    let mut tokenizer = Tokenizer::new(input.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(&Target::host());
    let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
    parser.skip_stream_tokens();
    // See `parse_decl`: the production entry point.
    match parser.parse_external_decl()? {
        ExternalDecl::FunctionDef(func) => Ok((func, types, strings, symbols)),
        other => panic!("expected a function definition, parsed {other:?}: {input}"),
    }
}

#[test]
fn test_simple_function() {
    let (func, types, strings, _symbols) = parse_func("int main() { return 0; }").unwrap();
    check_name(&strings, func.name, "main");
    assert_eq!(types.kind(func.return_type), TypeKind::Int);
    assert!(func.params.is_empty());
}

#[test]
fn test_function_with_params() {
    let (func, _types, strings, _symbols) =
        parse_func("int add(int a, int b) { return a + b; }").unwrap();
    check_name(&strings, func.name, "add");
    assert_eq!(func.params.len(), 2);
}

#[test]
fn test_void_function() {
    let (func, types, _strings, _symbols) = parse_func("void foo(void) { }").unwrap();
    assert_eq!(types.kind(func.return_type), TypeKind::Void);
    assert!(func.params.is_empty());
}

#[test]
fn test_variadic_function() {
    // Variadic functions are parsed but variadic info is not tracked in FunctionDef
    let (func, _types, strings, _symbols) =
        parse_func("int printf(char *fmt, ...) { return 0; }").unwrap();
    check_name(&strings, func.name, "printf");
}

#[test]
fn test_pointer_return() {
    let (func, types, _strings, _symbols) = parse_func("int *getptr() { return 0; }").unwrap();
    assert_eq!(types.kind(func.return_type), TypeKind::Pointer);
}

/// A grouped declarator before a pointer run -- `void (*fp)(int)` -- and after
/// one -- `char *(*fp)(int)`. They were once two near-identical 140-line
/// blocks; these pin the shapes each one owned.
#[test]
fn test_grouped_declarator_before_and_after_pointers() {
    // Before the pointer loop: the declarator starts from the specifier type.
    let (decl, types, strings, symbols) = parse_decl("void (*fp)(int);").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);

    // After it: the declarator starts from the pointer-derived type.
    let (decl, types, strings, symbols) = parse_decl("char *(*fp)(int);").unwrap();
    assert_eq!(decl.declarators.len(), 1);
    check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);

    // An array through a grouped declarator, and a grouped function typedef.
    let (decl, types, _strings, _symbols) = parse_decl("int (*arr)[10];").unwrap();
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
    let (decl, _types, strings, symbols) = parse_decl("typedef int (cmp)(int, int);").unwrap();
    check_name(
        &strings,
        symbols.get(decl.declarators[0].symbol).name,
        "cmp",
    );
}

/// A grouped declarator that turns out to be a function *definition* still
/// takes the definition path: `int (*get_op(int which))(int, int) { .. }`
/// returns a pointer to function and has a body.
#[test]
fn test_grouped_declarator_function_definition() {
    let (func, types, strings, _symbols) =
        parse_func("int (*get_op(int which))(int, int) { return 0; }").unwrap();
    check_name(&strings, func.name, "get_op");
    assert_eq!(types.kind(func.return_type), TypeKind::Pointer);
    assert_eq!(func.params.len(), 1);
}

/// A plain file-scope declaration must not be routed down the
/// function-declarator path just because that block moved into a helper: the
/// `(` guard travels with it.
#[test]
fn test_plain_declaration_is_not_a_function_declarator() {
    let (decl, types, strings, symbols) = parse_decl("int x;").unwrap();
    check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
    assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int);
}

// Translation unit tests

#[test]
fn test_simple_program() {
    let (tu, _types, _strings, _symbols) = parse_tu("int main() { return 0; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(tu.items[0], ExternalDecl::FunctionDef(_)));
}

/// C17 6.7.6.2p2 confines a variably modified ordinary identifier to block
/// scope, and 6.7.6.2p1 requires an array size to be greater than zero.
#[test]
fn test_file_scope_array_size_constraints() {
    for src in [
        "int n; int bad[n];",
        "int n; static int bad[n];",
        "int n; int bad[n][2];",
        "int n; int bad[2][n];",
        "int n; int ok[2], bad[n];",
    ] {
        match parse_tu(src) {
            Err(e) => assert!(
                e.to_string().contains("file scope"),
                "{src}: wrong message: {e}"
            ),
            Ok(_) => panic!("{src} should have been rejected"),
        }
    }

    for src in [
        "int bad[-1];",
        // Block scope reaches the same check through `parse_declarator`.
        "int main(void){ int bad[-1]; return 0; }",
    ] {
        match parse_tu(src) {
            Err(e) => assert!(e.to_string().contains("negative"), "{src}: {e}"),
            Ok(_) => panic!("{src} should have been rejected"),
        }
    }

    // The forms that must keep parsing: a constant bound, an incomplete array
    // (a tentative definition), the GNU zero-length array, and a VLA where it
    // is legal.
    for src in [
        "int ok[3];",
        "int ok[];",
        "extern int ok[];",
        "int ok[0];",
        "enum { N = 4 }; int ok[N];",
        "int ok[sizeof(int)];",
        "int f(int n, int a[n]);",
        "int main(void){ int n = 4; int ok[n]; return ok[0]; }",
    ] {
        assert!(parse_tu(src).is_ok(), "{src} should parse");
    }
}

#[test]
fn test_global_var() {
    let (tu, _types, _strings, _symbols) = parse_tu("int x = 5;").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(tu.items[0], ExternalDecl::Declaration(_)));
}

#[test]
fn test_multiple_items() {
    let (tu, _types, _strings, _symbols) = parse_tu("int x; int main() { return x; }").unwrap();
    assert_eq!(tu.items.len(), 2);
    assert!(matches!(tu.items[0], ExternalDecl::Declaration(_)));
    assert!(matches!(tu.items[1], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_function_declaration() {
    let (tu, types, strings, symbols) = parse_tu("int foo(int x);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "foo",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_struct_only_declaration() {
    // Struct definition without a variable declarator
    let (tu, _types, _strings, _symbols) = parse_tu("struct point { int x; int y; };").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            // No declarators for struct-only definition
            assert!(decl.declarators.is_empty());
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_struct_with_variable_declaration() {
    // Struct definition with a variable declarator
    let (tu, types, strings, symbols) = parse_tu("struct point { int x; int y; } p;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "p");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Struct);
        }
        _ => panic!("Expected Declaration"),
    }
}

// Typedef tests

#[test]
fn test_typedef_basic() {
    // Basic typedef declaration
    let (tu, types, strings, symbols) = parse_tu("typedef int myint;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "myint",
            );
            assert!(decl.declarators[0]
                .storage_class
                .contains(crate::types::StorageClass::TYPEDEF));
            assert!(symbols.get(decl.declarators[0].symbol).is_typedef());
            assert!(types.modifiers(decl.declarators[0].typ).is_empty());
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_typedef_usage() {
    // Typedef declaration followed by usage
    let (tu, types, strings, symbols) = parse_tu("typedef int myint; myint x;").unwrap();
    assert_eq!(tu.items.len(), 2);

    // First item: typedef declaration
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "myint",
            );
        }
        _ => panic!("Expected typedef Declaration"),
    }

    // Second item: variable using typedef
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
            // The variable should have int type (resolved from typedef)
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int);
        }
        _ => panic!("Expected variable Declaration"),
    }
}

#[test]
fn test_typedef_pointer() {
    // Typedef for pointer type
    let (tu, types, strings, symbols) = parse_tu("typedef int *intptr; intptr p;").unwrap();
    assert_eq!(tu.items.len(), 2);

    // Variable should have pointer type
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "p");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
        }
        _ => panic!("Expected variable Declaration"),
    }
}

#[test]
fn test_typedef_struct() {
    // Typedef for anonymous struct
    let (tu, types, strings, symbols) =
        parse_tu("typedef struct { int x; int y; } Point; Point p;").unwrap();
    assert_eq!(tu.items.len(), 2);

    // Variable should have struct type
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "p");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Struct);
        }
        _ => panic!("Expected variable Declaration"),
    }
}

#[test]
fn test_typedef_chained() {
    // Chained typedef: typedef of typedef
    let (tu, types, strings, symbols) =
        parse_tu("typedef int myint; typedef myint myint2; myint2 x;").unwrap();
    assert_eq!(tu.items.len(), 3);

    // Final variable should resolve to int
    match &tu.items[2] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Int);
        }
        _ => panic!("Expected variable Declaration"),
    }
}

#[test]
fn test_typedef_multiple() {
    // Multiple typedefs in one declaration
    let (tu, types, strings, symbols) = parse_tu("typedef int INT, *INTPTR;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 2);
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "INT",
            );
            check_name(
                &strings,
                symbols.get(decl.declarators[1].symbol).name,
                "INTPTR",
            );
            // INTPTR should be a pointer type
            assert_eq!(types.kind(decl.declarators[1].typ), TypeKind::Pointer);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_typedef_in_function() {
    // Typedef used in function parameter and return type
    let (tu, types, strings, _symbols) =
        parse_tu("typedef int myint; myint add(myint a, myint b) { return a + b; }").unwrap();
    assert_eq!(tu.items.len(), 2);

    match &tu.items[1] {
        ExternalDecl::FunctionDef(func) => {
            check_name(&strings, func.name, "add");
            // Return type should resolve to int
            assert_eq!(types.kind(func.return_type), TypeKind::Int);
            // Parameters should also resolve to int
            assert_eq!(func.params.len(), 2);
            assert_eq!(types.kind(func.params[0].typ), TypeKind::Int);
            assert_eq!(types.kind(func.params[1].typ), TypeKind::Int);
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_typedef_local_variable() {
    // Typedef used as local variable type inside function body
    let (tu, _types, strings, _symbols) =
        parse_tu("typedef int myint; int main(void) { myint x; x = 42; return 0; }").unwrap();
    assert_eq!(tu.items.len(), 2);

    match &tu.items[1] {
        ExternalDecl::FunctionDef(func) => {
            check_name(&strings, func.name, "main");
            // Check that the body parsed correctly
            match &func.body {
                Stmt::Block(items) => {
                    assert!(items.len() >= 2, "Expected at least 2 block items");
                }
                _ => panic!("Expected Block statement"),
            }
        }
        _ => panic!("Expected FunctionDef"),
    }
}

// Restrict qualifier tests

#[test]
fn test_restrict_pointer_decl() {
    // Local variable with restrict qualifier
    let (tu, _types, _strings, _symbols) =
        parse_tu("int main(void) { int * restrict p; return 0; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    // Just verify it parses without error
}

#[test]
fn test_restrict_function_param() {
    // Function with restrict-qualified pointer parameters
    let (tu, types, strings, _symbols) =
        parse_tu("void copy(int * restrict dest, int * restrict src) { *dest = *src; }").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            check_name(&strings, func.name, "copy");
            assert_eq!(func.params.len(), 2);
            // Both params should be restrict-qualified pointers
            assert_eq!(types.kind(func.params[0].typ), TypeKind::Pointer);
            assert!(types
                .get(func.params[0].typ)
                .modifiers
                .contains(TypeModifiers::RESTRICT));
            assert_eq!(types.kind(func.params[1].typ), TypeKind::Pointer);
            assert!(types
                .get(func.params[1].typ)
                .modifiers
                .contains(TypeModifiers::RESTRICT));
        }
        _ => panic!("Expected FunctionDef"),
    }
}

#[test]
fn test_restrict_with_const() {
    // Pointer with both const and restrict qualifiers
    let (tu, _types, _strings, _symbols) =
        parse_tu("int main(void) { int * const restrict p = 0; return 0; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    // Just verify it parses without error - both qualifiers should be accepted
}

#[test]
fn test_restrict_global_pointer() {
    // Global pointer with restrict qualifier
    let (tu, types, strings, symbols) = parse_tu("int * restrict global_ptr;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "global_ptr",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            assert!(types
                .get(decl.declarators[0].typ)
                .modifiers
                .contains(TypeModifiers::RESTRICT));
        }
        _ => panic!("Expected Declaration"),
    }
}

// Volatile qualifier tests

#[test]
fn test_volatile_basic() {
    // Basic volatile variable
    let (tu, types, strings, symbols) = parse_tu("volatile int x;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
            assert!(types
                .get(decl.declarators[0].typ)
                .modifiers
                .contains(TypeModifiers::VOLATILE));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_volatile_pointer() {
    // Pointer to volatile int
    let (tu, types, strings, symbols) = parse_tu("volatile int *p;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "p");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            // The base type should be volatile
            let base_id = types.base_type(decl.declarators[0].typ).unwrap();
            assert!(types
                .get(base_id)
                .modifiers
                .contains(TypeModifiers::VOLATILE));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_volatile_pointer_itself() {
    // Volatile pointer to int (pointer itself is volatile)
    let (tu, types, strings, symbols) = parse_tu("int * volatile p;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "p");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            // The pointer type itself should be volatile
            assert!(types
                .get(decl.declarators[0].typ)
                .modifiers
                .contains(TypeModifiers::VOLATILE));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_volatile_const_combined() {
    // Both const and volatile
    let (tu, types, strings, symbols) = parse_tu("const volatile int x;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
            assert!(types
                .get(decl.declarators[0].typ)
                .modifiers
                .contains(TypeModifiers::VOLATILE));
            assert!(types
                .get(decl.declarators[0].typ)
                .modifiers
                .contains(TypeModifiers::CONST));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_volatile_function_param() {
    // Function with volatile pointer parameter
    let (tu, types, strings, _symbols) = parse_tu("void foo(volatile int *p) { *p = 1; }").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::FunctionDef(func) => {
            check_name(&strings, func.name, "foo");
            assert_eq!(func.params.len(), 1);
            // Parameter is pointer to volatile int
            assert_eq!(types.kind(func.params[0].typ), TypeKind::Pointer);
            let base_id = types.base_type(func.params[0].typ).unwrap();
            assert!(types
                .get(base_id)
                .modifiers
                .contains(TypeModifiers::VOLATILE));
        }
        _ => panic!("Expected FunctionDef"),
    }
}

// __attribute__ tests

#[test]
fn test_attribute_on_function_declaration() {
    // Attribute on function declaration
    let (tu, _types, strings, symbols) =
        parse_tu("void foo(void) __attribute__((noreturn));").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "foo",
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_on_struct() {
    // Attribute between struct keyword and name (with variable)
    let (tu, types, strings, symbols) =
        parse_tu("struct __attribute__((packed)) foo { int x; } s;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "s");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Struct);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_after_struct() {
    // Attribute after struct closing brace (with variable)
    let (tu, types, strings, symbols) =
        parse_tu("struct foo { int x; } __attribute__((aligned(16))) s;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "s");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Struct);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_on_struct_only() {
    // Attribute on struct-only definition (no variable)
    let (tu, _types, _strings, _symbols) =
        parse_tu("struct __attribute__((packed)) foo { int x; };").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            // No variable declared, just the struct definition
            assert_eq!(decl.declarators.len(), 0);
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_on_variable() {
    // Attribute on variable declaration
    let (tu, _types, strings, symbols) = parse_tu("int x __attribute__((aligned(8)));").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "x");
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_multiple() {
    // Multiple attributes in one list
    let (tu, _types, strings, symbols) =
        parse_tu("void foo(void) __attribute__((noreturn, cold));").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "foo",
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_with_args() {
    // Attribute with multiple arguments
    let (tu, _types, strings, symbols) =
        parse_tu("void foo(const char *fmt, ...) __attribute__((__format__(__printf__, 1, 2)));")
            .unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "foo",
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_before_declaration() {
    // Attribute before declaration
    let (tu, _types, strings, symbols) =
        parse_tu("__attribute__((visibility(\"default\"))) int exported_var;").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "exported_var",
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_attribute_underscore_variant() {
    // __attribute variant (single underscore pair)
    let (tu, _types, strings, symbols) =
        parse_tu("void foo(void) __attribute((noreturn));").unwrap();
    assert_eq!(tu.items.len(), 1);

    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "foo",
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

// ========================================================================
// Const enforcement tests
// ========================================================================
// Note: Error detection is tested via integration tests, not unit tests,
// because the error counter is global state shared across parallel tests.
// These tests verify that const parsing works and code with const violations
// still produces a valid AST (parsing continues after reporting errors).

#[test]
fn test_const_assignment_parses() {
    // Assignment to const variable should still parse (errors are reported but parsing continues)
    let (tu, _types, _strings, _symbols) =
        parse_tu("int main(void) { const int x = 42; x = 10; return 0; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    // Verify we got a function definition
    assert!(matches!(tu.items[0], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_const_pointer_deref_parses() {
    // Assignment through pointer to const should still parse
    let (tu, _types, _strings, _symbols) =
        parse_tu("int main(void) { int v = 1; const int *p = &v; *p = 2; return 0; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(tu.items[0], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_const_usage_valid() {
    // Valid const usage - reading const values
    let (tu, _types, _strings, _symbols) =
        parse_tu("int main(void) { const int x = 42; int y = x + 1; return y; }").unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(tu.items[0], ExternalDecl::FunctionDef(_)));
}

#[test]
fn test_const_pointer_types() {
    // Different const pointer combinations
    let (tu, _types, _strings, _symbols) = parse_tu(
        "int main(void) { int v = 1; const int *a = &v; int * const b = &v; const int * const c = &v; return 0; }",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 1);
    assert!(matches!(tu.items[0], ExternalDecl::FunctionDef(_)));
}

// Function declaration tests (prototypes)

#[test]
fn test_function_decl_no_params() {
    let (tu, types, strings, symbols) = parse_tu("int foo(void);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "foo",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            assert!(!types.is_variadic(decl.declarators[0].typ));
            // Check return type
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Int);
            }
            // Check params (void means empty)
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert!(params.is_empty());
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_one_param() {
    let (tu, types, strings, symbols) = parse_tu("int square(int x);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "square",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            assert!(!types.is_variadic(decl.declarators[0].typ));
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert_eq!(params.len(), 1);
                assert_eq!(types.kind(params[0]), TypeKind::Int);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_multiple_params() {
    let (tu, types, strings, symbols) = parse_tu("int add(int a, int b, int c);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "add",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            assert!(!types.is_variadic(decl.declarators[0].typ));
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert_eq!(params.len(), 3);
                for p in params {
                    assert_eq!(types.kind(*p), TypeKind::Int);
                }
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_void_return() {
    let (tu, types, strings, symbols) = parse_tu("void do_something(int x);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "do_something",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Void);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_pointer_return() {
    let (tu, types, strings, symbols) = parse_tu("char *get_string(void);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "get_string",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Pointer);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_pointer_param() {
    let (tu, types, strings, symbols) = parse_tu("void process(int *data, int count);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "process",
            );
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert_eq!(params.len(), 2);
                assert_eq!(types.kind(params[0]), TypeKind::Pointer);
                assert_eq!(types.kind(params[1]), TypeKind::Int);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

// Variadic function declaration tests

#[test]
fn test_function_decl_variadic_printf() {
    // Classic printf prototype
    let (tu, types, strings, symbols) = parse_tu("int printf(const char *fmt, ...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "printf",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            // Should be marked as variadic
            assert!(
                types.is_variadic(decl.declarators[0].typ),
                "printf should be marked as variadic"
            );
            if let Some(params) = types.params(decl.declarators[0].typ) {
                // Only the fixed parameter (fmt) should be in params
                assert_eq!(params.len(), 1);
                assert_eq!(types.kind(params[0]), TypeKind::Pointer);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_variadic_sprintf() {
    let (tu, types, strings, symbols) =
        parse_tu("int sprintf(char *buf, const char *fmt, ...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "sprintf",
            );
            assert!(
                types.is_variadic(decl.declarators[0].typ),
                "sprintf should be marked as variadic"
            );
            if let Some(params) = types.params(decl.declarators[0].typ) {
                // Two fixed parameters: buf and fmt
                assert_eq!(params.len(), 2);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_variadic_custom() {
    // Custom variadic function with int first param
    let (tu, types, strings, symbols) = parse_tu("int sum_ints(int count, ...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "sum_ints",
            );
            assert!(
                types.is_variadic(decl.declarators[0].typ),
                "sum_ints should be marked as variadic"
            );
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert_eq!(params.len(), 1);
                assert_eq!(types.kind(params[0]), TypeKind::Int);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_variadic_multiple_fixed() {
    // Variadic function with multiple fixed parameters
    let (tu, types, strings, symbols) =
        parse_tu("int variadic_func(int a, double b, char *c, ...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "variadic_func",
            );
            assert!(
                types.is_variadic(decl.declarators[0].typ),
                "variadic_func should be marked as variadic"
            );
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert_eq!(params.len(), 3);
                assert_eq!(types.kind(params[0]), TypeKind::Int);
                assert_eq!(types.kind(params[1]), TypeKind::Double);
                assert_eq!(types.kind(params[2]), TypeKind::Pointer);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_variadic_void_return() {
    // Variadic function with void return type
    let (tu, types, strings, symbols) =
        parse_tu("void log_message(const char *fmt, ...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "log_message",
            );
            assert!(
                types.is_variadic(decl.declarators[0].typ),
                "log_message should be marked as variadic"
            );
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Void);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_not_variadic() {
    // Make sure non-variadic functions are NOT marked as variadic
    let (tu, types, strings, symbols) = parse_tu("int regular_func(int a, int b);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "regular_func",
            );
            assert!(
                !types.is_variadic(decl.declarators[0].typ),
                "regular_func should NOT be marked as variadic"
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_variadic_function_definition() {
    // Variadic function definition (not just declaration)
    let (func, _types, strings, _symbols) =
        parse_func("int my_printf(char *fmt, ...) { return 0; }").unwrap();
    check_name(&strings, func.name, "my_printf");
    // Note: FunctionDef doesn't directly expose variadic, but the function
    // body can use va_start etc. This test just ensures parsing succeeds.
    assert_eq!(func.params.len(), 1);
}

#[test]
fn test_variadic_without_named_param_warning() {
    // Variadic function without named parameter - ISO C violation
    // This should parse successfully (warning is emitted, but parsing continues)
    // The warning can be observed in stderr during the test
    let (tu, types, strings, symbols) = parse_tu("void varargs_only(...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "varargs_only",
            );
            // Function should be marked as variadic
            assert!(types.is_variadic(decl.declarators[0].typ));
            // No named parameters
            let params = types.params(decl.declarators[0].typ);
            assert!(
                params.is_none_or(|p| p.is_empty()),
                "should have no named params"
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_multiple_function_decls_mixed() {
    // Mix of variadic and non-variadic declarations
    let (tu, types, strings, symbols) = parse_tu(
        "int printf(const char *fmt, ...); int puts(const char *s); int sprintf(char *buf, const char *fmt, ...);",
    )
    .unwrap();
    assert_eq!(tu.items.len(), 3);

    // printf - variadic
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "printf",
            );
            assert!(types.is_variadic(decl.declarators[0].typ));
        }
        _ => panic!("Expected Declaration"),
    }

    // puts - not variadic
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "puts",
            );
            assert!(!types.is_variadic(decl.declarators[0].typ));
        }
        _ => panic!("Expected Declaration"),
    }

    // sprintf - variadic
    match &tu.items[2] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "sprintf",
            );
            assert!(types.is_variadic(decl.declarators[0].typ));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_with_struct_param() {
    // Function declaration with struct parameter
    let (tu, types, strings, symbols) =
        parse_tu("struct point { int x; int y; }; void move_point(struct point p);").unwrap();
    assert_eq!(tu.items.len(), 2);
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "move_point",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            assert!(!types.is_variadic(decl.declarators[0].typ));
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_decl_array_decay() {
    // Array parameters decay to pointers in function declarations
    let (tu, types, strings, symbols) = parse_tu("void process_array(int arr[]);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "process_array",
            );
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Function);
            // The array parameter should decay to pointer
            if let Some(params) = types.params(decl.declarators[0].typ) {
                assert_eq!(params.len(), 1);
                // Array params in function declarations become pointers
                let p_kind = types.kind(params[0]);
                assert!(p_kind == TypeKind::Pointer || p_kind == TypeKind::Array);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

// Function pointer tests

#[test]
fn test_function_pointer_declaration() {
    // Basic function pointer: void (*fp)(int)
    let (tu, types, strings, symbols) = parse_tu("void (*fp)(int);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
            // fp should be a pointer to a function
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            // The base type of the pointer should be a function
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Function);
                // Function returns void
                if let Some(ret_id) = types.base_type(base_id) {
                    assert_eq!(types.kind(ret_id), TypeKind::Void);
                }
                // Function takes one int parameter
                if let Some(params) = types.params(base_id) {
                    assert_eq!(params.len(), 1);
                    assert_eq!(types.kind(params[0]), TypeKind::Int);
                }
            } else {
                panic!("Expected function pointer base type");
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_pointer_no_params() {
    // Function pointer with no parameters: int (*fp)(void)
    let (tu, types, strings, symbols) = parse_tu("int (*fp)(void);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Function);
                // (void) means no parameters
                if let Some(params) = types.params(base_id) {
                    assert!(params.is_empty());
                }
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_pointer_multiple_params() {
    // Function pointer with multiple parameters: int (*fp)(int, char, double)
    let (tu, types, strings, symbols) = parse_tu("int (*fp)(int, char, double);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Function);
                if let Some(params) = types.params(base_id) {
                    assert_eq!(params.len(), 3);
                    assert_eq!(types.kind(params[0]), TypeKind::Int);
                    assert_eq!(types.kind(params[1]), TypeKind::Char);
                    assert_eq!(types.kind(params[2]), TypeKind::Double);
                }
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_pointer_returning_pointer() {
    // Function pointer returning a pointer: char *(*fp)(int)
    let (tu, types, strings, symbols) = parse_tu("char *(*fp)(int);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Function);
                // Return type is char*
                if let Some(ret_id) = types.base_type(base_id) {
                    assert_eq!(types.kind(ret_id), TypeKind::Pointer);
                    if let Some(char_id) = types.base_type(ret_id) {
                        assert_eq!(types.kind(char_id), TypeKind::Char);
                    }
                }
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_pointer_variadic() {
    // Variadic function pointer: int (*fp)(const char *, ...)
    let (tu, types, strings, symbols) = parse_tu("int (*fp)(const char *, ...);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "fp");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);
            if let Some(base_id) = types.base_type(decl.declarators[0].typ) {
                assert_eq!(types.kind(base_id), TypeKind::Function);
                assert!(types.is_variadic(base_id), "Function should be variadic");
                if let Some(params) = types.params(base_id) {
                    assert_eq!(params.len(), 1);
                    assert_eq!(types.kind(params[0]), TypeKind::Pointer);
                }
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_returning_function_pointer() {
    // Function returning function pointer: int (*get_op(int which))(int, int)
    // This declares get_op as a function taking int and returning a pointer to
    // a function (int, int) -> int
    let (tu, types, strings, symbols) = parse_tu("int (*get_op(int which))(int, int);").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(
                &strings,
                symbols.get(decl.declarators[0].symbol).name,
                "get_op",
            );

            // get_op should be a Function type
            let get_op_type = decl.declarators[0].typ;
            assert_eq!(types.kind(get_op_type), TypeKind::Function);

            // get_op takes one int parameter
            if let Some(params) = types.params(get_op_type) {
                assert_eq!(params.len(), 1);
                assert_eq!(types.kind(params[0]), TypeKind::Int);
            } else {
                panic!("Expected function parameters");
            }

            // Return type should be a pointer to a function
            if let Some(ret_id) = types.base_type(get_op_type) {
                assert_eq!(types.kind(ret_id), TypeKind::Pointer);

                // The pointer's base should be a function
                if let Some(func_id) = types.base_type(ret_id) {
                    assert_eq!(types.kind(func_id), TypeKind::Function);

                    // The inner function returns int
                    if let Some(inner_ret_id) = types.base_type(func_id) {
                        assert_eq!(types.kind(inner_ret_id), TypeKind::Int);
                    } else {
                        panic!("Expected inner function return type");
                    }

                    // The inner function takes (int, int)
                    if let Some(inner_params) = types.params(func_id) {
                        assert_eq!(inner_params.len(), 2);
                        assert_eq!(types.kind(inner_params[0]), TypeKind::Int);
                        assert_eq!(types.kind(inner_params[1]), TypeKind::Int);
                    } else {
                        panic!("Expected inner function parameters");
                    }
                } else {
                    panic!("Expected function pointer base type");
                }
            } else {
                panic!("Expected return type");
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_function_pointer_returning_struct_pointer() {
    // Function pointer returning a struct pointer: struct node *(*fp)(int)
    // This declares fp as a pointer to a function (int) -> struct node*
    let (tu, types, _strings, _symbols) =
        parse_tu("struct node { int value; }; struct node *(*fp)(int);").unwrap();
    assert_eq!(tu.items.len(), 2);
    match &tu.items[1] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            // fp should be Pointer -> Function -> Pointer -> struct node
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);

            // Base type of fp should be Function (not Pointer!)
            let func_id = types.base_type(decl.declarators[0].typ).unwrap();
            assert_eq!(
                types.kind(func_id),
                TypeKind::Function,
                "Function pointer base type should be Function, not Pointer"
            );

            // Function return type should be Pointer
            let ret_id = types.base_type(func_id).unwrap();
            assert_eq!(
                types.kind(ret_id),
                TypeKind::Pointer,
                "Function return type should be Pointer"
            );

            // Pointer base type should be Struct
            let struct_id = types.base_type(ret_id).unwrap();
            assert_eq!(
                types.kind(struct_id),
                TypeKind::Struct,
                "Pointer base type should be Struct"
            );

            // Function should take one int parameter
            if let Some(params) = types.params(func_id) {
                assert_eq!(params.len(), 1);
                assert_eq!(types.kind(params[0]), TypeKind::Int);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_pointer_to_array_of_pointers() {
    // Pointer to array of pointers: int *(*p)[3]
    // This declares p as a pointer to an array of 3 int pointers
    let (tu, types, _strings, _symbols) = parse_tu("int *(*p)[3];").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            // p should be Pointer -> Array -> Pointer -> int
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Pointer);

            // Base type of p should be Array
            let array_id = types.base_type(decl.declarators[0].typ).unwrap();
            assert_eq!(
                types.kind(array_id),
                TypeKind::Array,
                "Pointer base type should be Array"
            );

            // Array element type should be Pointer
            let elem_id = types.base_type(array_id).unwrap();
            assert_eq!(
                types.kind(elem_id),
                TypeKind::Pointer,
                "Array element type should be Pointer"
            );

            // Pointer base type should be Int
            let int_id = types.base_type(elem_id).unwrap();
            assert_eq!(
                types.kind(int_id),
                TypeKind::Int,
                "Pointer base type should be Int"
            );
        }
        _ => panic!("Expected Declaration"),
    }
}

// Bitfield tests

#[test]
fn test_bitfield_basic() {
    // Basic bitfield parsing - include a variable declarator
    let (tu, types, strings, symbols) =
        parse_tu("struct flags { unsigned int a : 4; unsigned int b : 4; } f;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            check_name(&strings, symbols.get(decl.declarators[0].symbol).name, "f");
            assert_eq!(types.kind(decl.declarators[0].typ), TypeKind::Struct);
            if let Some(composite) = types.composite(decl.declarators[0].typ) {
                assert_eq!(composite.members.len(), 2);
                // First bitfield
                check_name(&strings, composite.members[0].name, "a");
                assert_eq!(composite.members[0].bit_width(), Some(4));
                assert_eq!(
                    composite.members[0].bitfield().map(|bf| bf.bit_offset),
                    Some(0)
                );
                // Second bitfield
                check_name(&strings, composite.members[1].name, "b");
                assert_eq!(composite.members[1].bit_width(), Some(4));
                assert_eq!(
                    composite.members[1].bitfield().map(|bf| bf.bit_offset),
                    Some(4)
                );
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_bitfield_unnamed() {
    // Unnamed bitfield for padding
    let (tu, types, strings, _symbols) =
        parse_tu("struct padded { unsigned int a : 4; unsigned int : 4; unsigned int b : 8; } p;")
            .unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            if let Some(composite) = types.composite(decl.declarators[0].typ) {
                assert_eq!(composite.members.len(), 3);
                // First named bitfield
                check_name(&strings, composite.members[0].name, "a");
                assert_eq!(composite.members[0].bit_width(), Some(4));
                // Unnamed padding bitfield
                check_name(&strings, composite.members[1].name, "");
                assert_eq!(composite.members[1].bit_width(), Some(4));
                // Second named bitfield
                check_name(&strings, composite.members[2].name, "b");
                assert_eq!(composite.members[2].bit_width(), Some(8));
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_bitfield_zero_width() {
    // Zero-width bitfield forces alignment
    let (tu, types, strings, _symbols) =
        parse_tu("struct aligned { unsigned int a : 4; unsigned int : 0; unsigned int b : 4; } x;")
            .unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            if let Some(composite) = types.composite(decl.declarators[0].typ) {
                assert_eq!(composite.members.len(), 3);
                // After zero-width bitfield, b should start at new storage unit
                check_name(&strings, composite.members[2].name, "b");
                assert_eq!(composite.members[2].bit_width(), Some(4));
                // b should be at offset 0 within its storage unit
                assert_eq!(
                    composite.members[2].bitfield().map(|bf| bf.bit_offset),
                    Some(0)
                );
                // b's byte offset should be different from a's
                assert!(composite.members[2].offset > composite.members[0].offset);
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_bitfield_mixed_with_regular() {
    // Bitfield mixed with regular member
    let (tu, types, strings, _symbols) =
        parse_tu("struct mixed { int x; unsigned int bits : 8; int y; } m;").unwrap();
    assert_eq!(tu.items.len(), 1);
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            if let Some(composite) = types.composite(decl.declarators[0].typ) {
                assert_eq!(composite.members.len(), 3);
                // x is regular member
                check_name(&strings, composite.members[0].name, "x");
                assert!(!composite.members[0].is_bitfield());
                // bits is a bitfield
                check_name(&strings, composite.members[1].name, "bits");
                assert_eq!(composite.members[1].bit_width(), Some(8));
                // y is regular member
                check_name(&strings, composite.members[2].name, "y");
                assert!(!composite.members[2].is_bitfield());
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_bitfield_struct_size() {
    // Verify struct size calculation with bitfields
    let (tu, types, _strings, _symbols) =
        parse_tu("struct small { unsigned int a : 1; unsigned int b : 1; unsigned int c : 1; } s;")
            .unwrap();
    match &tu.items[0] {
        ExternalDecl::Declaration(decl) => {
            assert_eq!(decl.declarators.len(), 1);
            if let Some(composite) = types.composite(decl.declarators[0].typ) {
                // Three 1-bit fields should fit in one 4-byte int
                assert_eq!(composite.size, crate::units::ByteSize::new(4));
            }
        }
        _ => panic!("Expected Declaration"),
    }
}

#[test]
fn test_bitfield_zero_width_named_error() {
    // Zero-width bitfield with a name is an error
    let result = parse_tu("struct S { int x : 0; } s;");
    match result {
        Err(e) => {
            let err_msg = e.to_string();
            assert!(
                err_msg.contains("zero width"),
                "error message should mention zero width, got: {}",
                err_msg
            );
        }
        Ok(_) => panic!("named zero-width bitfield should be an error"),
    }
}

#[test]
fn test_bitfield_too_wide_error() {
    // Bitfield width exceeding type size is an error
    let result = parse_tu("struct S { int x : 64; } s;");
    match result {
        Err(e) => {
            let err_msg = e.to_string();
            assert!(
                err_msg.contains("exceeds"),
                "error message should mention exceeds, got: {}",
                err_msg
            );
        }
        Ok(_) => panic!("bitfield width exceeding type should be an error"),
    }
}

// Enum tests

/// An empty enumerator list is an error, as in gcc and clang: C17
/// 6.7.2.2p1 does not make the list optional.
#[test]
fn test_empty_enum_is_an_error() {
    for src in ["enum E {};", "enum __attribute__((packed)) E {};"] {
        let before = crate::diag::error_count();
        let (_tu, _types, _strings, _symbols) = parse_tu(src).unwrap();
        // The count is process-wide and only grows, so a concurrent test can
        // add to it but never hide this one's error.
        assert!(crate::diag::error_count() > before, "{src}: accepted");
    }
}
