//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parser unit tests
//

#![allow(clippy::approx_constant)]

use crate::parse::ast::{
    AssignOp, BinaryOp, BlockItem, Expr, ExprKind, ExternalDecl, Stmt, TranslationUnit, UnaryOp,
};
use crate::parse::parser::{ParseResult, Parser};
use crate::strings::{StringId, StringTable};
use crate::symbol::{Symbol, SymbolTable};
use crate::target::Target;
use crate::token::lexer::Tokenizer;
use crate::types::{TypeKind, TypeModifiers, TypeTable};

pub(super) fn parse_expr(input: &str) -> ParseResult<(Expr, TypeTable, StringTable, SymbolTable)> {
    parse_expr_with_vars(input, &[])
}

/// Parse expression with pre-declared variables
pub(super) fn parse_expr_with_vars(
    input: &str,
    vars: &[&str],
) -> ParseResult<(Expr, TypeTable, StringTable, SymbolTable)> {
    parse_expr_under(input, vars, Default::default())
}

/// [`parse_expr_with_vars`], with library builtins evaluated as `policy`
/// says.
pub(super) fn parse_expr_under(
    input: &str,
    vars: &[&str],
    policy: super::LibraryCallPolicy,
) -> ParseResult<(Expr, TypeTable, StringTable, SymbolTable)> {
    parse_expr_on(input, vars, policy, &Target::host())
}

/// An expression parsed for `target`. A test about a property one target
/// family has -- x87 or binary128 `long double`, `__float128` -- names that
/// target instead of taking the host's: on an arm64 Mac `long double` is
/// `double` and there is no `__float128`.
pub(super) fn parse_expr_for(
    input: &str,
    target: &Target,
) -> ParseResult<(Expr, TypeTable, StringTable, SymbolTable)> {
    parse_expr_on(input, &[], Default::default(), target)
}

pub(super) fn parse_expr_on(
    input: &str,
    vars: &[&str],
    policy: super::LibraryCallPolicy,
    target: &Target,
) -> ParseResult<(Expr, TypeTable, StringTable, SymbolTable)> {
    let mut strings = StringTable::new();
    let mut tokenizer = Tokenizer::new(input.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(target);

    // Pre-declare variables
    for var_name in vars {
        let name_id = strings.intern(var_name);
        let sym = Symbol::variable(name_id, types.int_id, 0);
        let _ = symbols.declare(sym);
    }

    let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
    parser.set_library_call_policy(policy);
    parser.skip_stream_tokens();
    let expr = parser.parse_expression()?;
    Ok((expr, types, strings, symbols))
}

/// Helper to compare a StringId with a string literal
pub(super) fn check_name(strings: &StringTable, id: StringId, expected: &str) {
    assert_eq!(strings.get(id), expected);
}

// Literal tests

#[test]
fn test_int_literal() {
    let (expr, _types, _strings, _symbols) = parse_expr("42").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(42)));
}

#[test]
fn test_hex_literal() {
    let (expr, _types, _strings, _symbols) = parse_expr("0xFF").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(255)));
}

#[test]
fn test_octal_literal() {
    let (expr, _types, _strings, _symbols) = parse_expr("0777").unwrap();
    assert!(matches!(expr.kind, ExprKind::IntLit(511)));
}

#[test]
fn test_float_literal() {
    let (expr, _types, _strings, _symbols) = parse_expr("3.14").unwrap();
    match expr.kind {
        ExprKind::FloatLit(v) => assert!((v.to_f64() - 3.14).abs() < 0.001),
        _ => panic!("Expected FloatLit"),
    }
}

#[test]
fn test_char_literal() {
    let (expr, _types, _strings, _symbols) = parse_expr("'a'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(97)));
}

#[test]
fn test_char_escape() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\n'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(10)));
}

#[test]
fn test_string_literal() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "hello"),
        _ => panic!("Expected StringLit"),
    }
}

// Character literal escape sequence tests

#[test]
fn test_char_escape_newline() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\n'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(10)));
}

#[test]
fn test_char_escape_tab() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\t'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(9)));
}

#[test]
fn test_char_escape_carriage_return() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\r'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(13)));
}

#[test]
fn test_char_escape_backslash() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\\\'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(92)));
}

#[test]
fn test_char_escape_single_quote() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\''").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(39)));
}

#[test]
fn test_char_escape_double_quote() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\\"'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(34)));
}

#[test]
fn test_char_escape_bell() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\a'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(7)));
}

#[test]
fn test_char_escape_backspace() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\b'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(8)));
}

#[test]
fn test_char_escape_formfeed() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\f'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(12)));
}

#[test]
fn test_char_escape_vertical_tab() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\v'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(11)));
}

#[test]
fn test_char_escape_null() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\0'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(0)));
}

#[test]
fn test_char_escape_hex() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\x41'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(65)));
}

#[test]
fn test_char_escape_hex_lowercase() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\x0a'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(10)));
}

#[test]
fn test_char_escape_octal() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\101'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(65))); // octal 101 = 65 = 'A'
}

#[test]
fn test_char_escape_octal_012() {
    let (expr, _types, _strings, _symbols) = parse_expr("'\\012'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(10))); // octal 012 = 10 = '\n'
}

// UCN (Universal Character Name) escape sequence tests - C99 6.4.3

#[test]
fn test_char_escape_ucn_short() {
    // \u00E9 is 'é' (U+00E9)
    let (expr, _types, _strings, _symbols) = parse_expr("'\\u00E9'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(233)));
}

#[test]
fn test_char_escape_ucn_short_lowercase() {
    // \u00e9 is 'é' (U+00E9) - lowercase hex
    let (expr, _types, _strings, _symbols) = parse_expr("'\\u00e9'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(233)));
}

#[test]
fn test_char_escape_ucn_long() {
    // \U00000041 is 'A' (U+0041)
    let (expr, _types, _strings, _symbols) = parse_expr("'\\U00000041'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(65)));
}

#[test]
fn test_char_escape_ucn_long_emoji() {
    // \U0001F600 is '😀' (U+1F600)
    let (expr, _types, _strings, _symbols) = parse_expr("'\\U0001F600'").unwrap();
    assert!(matches!(expr.kind, ExprKind::CharLit(128512)));
}

#[test]
fn test_string_ucn() {
    // A narrow literal holds *bytes*, one per `char`, and a UCN names a code
    // point that the execution character set encodes -- UTF-8 here. So
    // `"caf\u00E9"` is five bytes, the last two being 0xC3 0xA9.
    let (expr, _types, _strings, _symbols) = parse_expr("\"caf\\u00E9\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => {
            let bytes: Vec<u8> = s.chars().map(|c| c as u32 as u8).collect();
            assert_eq!(bytes, b"caf\xc3\xa9");
        }
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_ucn_long() {
    // Likewise for a code point outside the BMP: four UTF-8 bytes, not one
    // truncated to a byte.
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\U0001F600world\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => {
            let bytes: Vec<u8> = s.chars().map(|c| c as u32 as u8).collect();
            assert_eq!(bytes, "hello\u{1F600}world".as_bytes());
        }
        _ => panic!("Expected StringLit"),
    }
}

// String literal escape sequence tests

#[test]
fn test_string_escape_newline() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\nworld\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "hello\nworld"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_tab() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\tworld\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "hello\tworld"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_carriage_return() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\rworld\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "hello\rworld"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_backslash() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\\\world\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "hello\\world"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_double_quote() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\\"world\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "hello\"world"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_bell() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\a\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "\x07"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_backspace() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\b\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "\x08"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_formfeed() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\f\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "\x0C"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_vertical_tab() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\v\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "\x0B"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_null() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"hello\\0world\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => {
            assert_eq!(s.len(), 11);
            assert_eq!(s.as_bytes()[5], 0);
        }
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_hex() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\x41\\x42\\x43\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "ABC"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_octal() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\101\\102\\103\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "ABC"), // octal 101,102,103 = A,B,C
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_escape_octal_012() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"line1\\012line2\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "line1\nline2"), // octal 012 = newline
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_multiple_escapes() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\\t\\n\\r\\\\\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "\t\n\r\\"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_mixed_content() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"Name:\\tJohn\\nAge:\\t30\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, "Name:\tJohn\nAge:\t30"),
        _ => panic!("Expected StringLit"),
    }
}

#[test]
fn test_string_empty() {
    let (expr, _types, _strings, _symbols) = parse_expr("\"\"").unwrap();
    match expr.kind {
        ExprKind::StringLit(s) => assert_eq!(s, ""),
        _ => panic!("Expected StringLit"),
    }
}

/// C17 6.3.1.8p1 runs the integer promotions on both operands before ranking
/// them, so no operand narrower than `int` can reach the "either operand is
/// unsigned" fallback. Without the promotion, `(unsigned char) - (unsigned
/// char)` was typed `unsigned int` and the arithmetic that followed was done
/// unsigned.
#[test]
fn test_usual_arithmetic_conversions_promote_first() {
    // Every sub-int pair yields plain signed int, whatever its own signedness.
    for src in [
        "(unsigned char)1 - (unsigned char)2",
        "(unsigned short)1 - (unsigned short)2",
        "(signed char)1 - (signed char)2",
        "(char)1 - (char)2",
        "(_Bool)0 - (_Bool)1",
        "(unsigned char)1 - (signed char)2",
        "(unsigned char)1 * (unsigned short)2",
    ] {
        let (expr, types, _strings, _symbols) = parse_expr(src).unwrap();
        let typ = expr.typ.unwrap();
        assert_eq!(types.kind(typ), TypeKind::Int, "{src} should be int");
        assert!(!types.is_unsigned(typ), "{src} should be signed");
    }

    // A genuinely unsigned operand of rank int or above still wins.
    for (src, kind) in [
        ("(unsigned char)1 - 2u", TypeKind::Int),
        ("(unsigned char)1 - (unsigned long)2", TypeKind::Long),
        ("(_Bool)1 - 2u", TypeKind::Int),
    ] {
        let (expr, types, _strings, _symbols) = parse_expr(src).unwrap();
        let typ = expr.typ.unwrap();
        assert_eq!(types.kind(typ), kind, "{src}");
        assert!(types.is_unsigned(typ), "{src} should stay unsigned");
    }

    // And a signed wider operand still wins.
    let (expr, types, _strings, _symbols) = parse_expr("(unsigned char)1 - 2L").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(!types.is_unsigned(expr.typ.unwrap()));
}

#[test]
fn test_integer_literal_suffixes() {
    // Plain int
    let (expr, types, _strings, _symbols) = parse_expr("42").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    // Unsigned int
    let (expr, types, _strings, _symbols) = parse_expr("42U").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // Long
    let (expr, types, _strings, _symbols) = parse_expr("42L").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    // Unsigned long (UL)
    let (expr, types, _strings, _symbols) = parse_expr("42UL").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // Unsigned long (LU)
    let (expr, types, _strings, _symbols) = parse_expr("42LU").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Long);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // Long long
    let (expr, types, _strings, _symbols) = parse_expr("42LL").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::LongLong);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    // Unsigned long long (ULL)
    let (expr, types, _strings, _symbols) = parse_expr("42ULL").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::LongLong);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // Unsigned long long (LLU)
    let (expr, types, _strings, _symbols) = parse_expr("42LLU").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::LongLong);
    assert!(types.is_unsigned(expr.typ.unwrap()));

    // Hex with suffix
    let (expr, types, _strings, _symbols) = parse_expr("0xFFLL").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::LongLong);
    assert!(!types.is_unsigned(expr.typ.unwrap()));

    let (expr, types, _strings, _symbols) = parse_expr("0xFFULL").unwrap();
    assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::LongLong);
    assert!(types.is_unsigned(expr.typ.unwrap()));
}

#[test]
fn test_identifier() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("foo", &["foo"]).unwrap();
    match expr.kind {
        ExprKind::Ident(symbol_id) => check_name(&strings, symbols.get(symbol_id).name, "foo"),
        _ => panic!("Expected Ident"),
    }
}

// Binary operator tests

#[test]
fn test_addition() {
    let (expr, _types, _strings, _symbols) = parse_expr("1 + 2").unwrap();
    match expr.kind {
        ExprKind::Binary { op, left, right } => {
            assert_eq!(op, BinaryOp::Add);
            assert!(matches!(left.kind, ExprKind::IntLit(1)));
            assert!(matches!(right.kind, ExprKind::IntLit(2)));
        }
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_subtraction() {
    let (expr, _types, _strings, _symbols) = parse_expr("5 - 3").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Sub),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_multiplication() {
    let (expr, _types, _strings, _symbols) = parse_expr("2 * 3").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Mul),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_division() {
    let (expr, _types, _strings, _symbols) = parse_expr("10 / 2").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Div),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_modulo() {
    let (expr, _types, _strings, _symbols) = parse_expr("10 % 3").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Mod),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_precedence_mul_add() {
    // 1 + 2 * 3 should be 1 + (2 * 3)
    let (expr, _types, _strings, _symbols) = parse_expr("1 + 2 * 3").unwrap();
    match expr.kind {
        ExprKind::Binary { op, left, right } => {
            assert_eq!(op, BinaryOp::Add);
            assert!(matches!(left.kind, ExprKind::IntLit(1)));
            match right.kind {
                ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Mul),
                _ => panic!("Expected nested Binary"),
            }
        }
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_left_associativity() {
    // 1 - 2 - 3 should be (1 - 2) - 3
    let (expr, _types, _strings, _symbols) = parse_expr("1 - 2 - 3").unwrap();
    match expr.kind {
        ExprKind::Binary { op, left, right } => {
            assert_eq!(op, BinaryOp::Sub);
            assert!(matches!(right.kind, ExprKind::IntLit(3)));
            match left.kind {
                ExprKind::Binary { op, left, right } => {
                    assert_eq!(op, BinaryOp::Sub);
                    assert!(matches!(left.kind, ExprKind::IntLit(1)));
                    assert!(matches!(right.kind, ExprKind::IntLit(2)));
                }
                _ => panic!("Expected nested Binary"),
            }
        }
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_comparison_ops() {
    let (expr, _types, _strings, _symbols) = parse_expr("a < b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Lt),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a > b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Gt),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a <= b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Le),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a >= b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Ge),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_equality_ops() {
    let (expr, _types, _strings, _symbols) = parse_expr("a == b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Eq),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a != b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Ne),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_logical_ops() {
    let (expr, _types, _strings, _symbols) = parse_expr("a && b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::LogAnd),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a || b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::LogOr),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_bitwise_ops() {
    let (expr, _types, _strings, _symbols) = parse_expr("a & b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::BitAnd),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a | b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::BitOr),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a ^ b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::BitXor),
        _ => panic!("Expected Binary"),
    }
}

#[test]
fn test_shift_ops() {
    let (expr, _types, _strings, _symbols) = parse_expr("a << b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Shl),
        _ => panic!("Expected Binary"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("a >> b").unwrap();
    match expr.kind {
        ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Shr),
        _ => panic!("Expected Binary"),
    }
}

// Unary operator tests

#[test]
fn test_unary_neg() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("-x", &["x"]).unwrap();
    match expr.kind {
        ExprKind::Unary { op, operand } => {
            assert_eq!(op, UnaryOp::Neg);
            match operand.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "x")
                }
                _ => panic!("Expected Ident"),
            }
        }
        _ => panic!("Expected Unary"),
    }
}

/// Unary `-` and `~` perform the integer promotions on their operand
/// (C17 6.5.3.3p3, p4), and the conversion has to be in the tree.
///
/// Recording only the promoted *result* type left the operand narrow, and
/// nothing downstream then says how it is widened: `-(signed char)200` was
/// negated as an eight-bit value moved without a sign, giving -200 where C
/// says 56.
#[test]
fn unary_minus_and_bitnot_convert_their_operand() {
    for src in [
        "-(signed char)200",
        "~(signed char)200",
        "-(short)9",
        "-(_Bool)1",
    ] {
        let (expr, types, _strings, _symbols) = parse_expr(src).unwrap();
        match expr.kind {
            ExprKind::Unary { operand, .. } => {
                assert_eq!(operand.typ, Some(types.int_id), "{src}: operand type");
                assert!(
                    matches!(operand.kind, ExprKind::Cast { cast_type, .. } if cast_type == types.int_id),
                    "{src}: the promotion must be a conversion in the tree"
                );
            }
            _ => panic!("Expected Unary for {src}"),
        }
    }
}

/// Unary `+` performs the integer promotions too (C17 6.5.3.3p2), and its
/// result is a value of the promoted type. It used to hand back the operand
/// itself, so `+(signed char)1` was a `signed char` and `+x` an lvalue.
#[test]
fn unary_plus_promotes_and_is_a_value() {
    for (src, want_int) in [
        ("+(signed char)200", true),
        ("+(short)9", true),
        ("+(_Bool)1", true),
        ("+(unsigned char)1", true),
        ("+1L", false),
        ("+1.5f", false),
    ] {
        let (expr, types, _strings, _symbols) = parse_expr(src).unwrap();
        let typ = expr.typ.unwrap();
        assert!(
            matches!(expr.kind, ExprKind::Cast { cast_type, .. } if cast_type == typ),
            "{src}: `+` yields a converted value, never its operand"
        );
        assert_eq!(typ == types.int_id, want_int, "{src}: result type");
        if src == "+1.5f" {
            assert_eq!(typ, types.float_id, "{src}: no default promotion");
        }
    }
}

/// An operand that already has its promoted type gains nothing: the
/// conversion is the promotion, not a wrapper on every unary operator.
///
/// Spelled with literal suffixes rather than casts, because a cast the
/// source wrote is the same node kind as one the promotion adds -- the
/// difference this is checking would be invisible.
#[test]
fn unary_minus_does_not_convert_what_is_already_promoted() {
    for src in ["-1", "-1L", "-1u", "-1.5", "~1", "~1UL"] {
        let (expr, _types, _strings, _symbols) = parse_expr(src).unwrap();
        match expr.kind {
            ExprKind::Unary { operand, .. } => assert!(
                !matches!(operand.kind, ExprKind::Cast { .. }),
                "{src}: no conversion should be added"
            ),
            _ => panic!("Expected Unary for {src}"),
        }
    }
}

#[test]
fn test_unary_not() {
    let (expr, _types, _strings, _symbols) = parse_expr("!x").unwrap();
    match expr.kind {
        ExprKind::Unary { op, .. } => assert_eq!(op, UnaryOp::Not),
        _ => panic!("Expected Unary"),
    }
}

#[test]
fn test_unary_bitnot() {
    let (expr, _types, _strings, _symbols) = parse_expr("~x").unwrap();
    match expr.kind {
        ExprKind::Unary { op, .. } => assert_eq!(op, UnaryOp::BitNot),
        _ => panic!("Expected Unary"),
    }
}

#[test]
fn test_unary_addr() {
    let (expr, _types, _strings, _symbols) = parse_expr("&x").unwrap();
    match expr.kind {
        ExprKind::Unary { op, .. } => assert_eq!(op, UnaryOp::AddrOf),
        _ => panic!("Expected Unary"),
    }
}

#[test]
fn test_unary_deref() {
    let (expr, _types, _strings, _symbols) = parse_expr("*p").unwrap();
    match expr.kind {
        ExprKind::Unary { op, .. } => assert_eq!(op, UnaryOp::Deref),
        _ => panic!("Expected Unary"),
    }
}

#[test]
fn test_pre_increment() {
    let (expr, _types, _strings, _symbols) = parse_expr("++x").unwrap();
    match expr.kind {
        ExprKind::Unary { op, .. } => assert_eq!(op, UnaryOp::PreInc),
        _ => panic!("Expected Unary"),
    }
}

#[test]
fn test_pre_decrement() {
    let (expr, _types, _strings, _symbols) = parse_expr("--x").unwrap();
    match expr.kind {
        ExprKind::Unary { op, .. } => assert_eq!(op, UnaryOp::PreDec),
        _ => panic!("Expected Unary"),
    }
}

// Postfix operator tests

#[test]
fn test_post_increment() {
    let (expr, _types, _strings, _symbols) = parse_expr("x++").unwrap();
    assert!(matches!(expr.kind, ExprKind::PostInc(_)));
}

#[test]
fn test_post_decrement() {
    let (expr, _types, _strings, _symbols) = parse_expr("x--").unwrap();
    assert!(matches!(expr.kind, ExprKind::PostDec(_)));
}

#[test]
fn test_array_subscript() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("arr[5]", &["arr"]).unwrap();
    match expr.kind {
        ExprKind::Index { array, index } => {
            match array.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "arr")
                }
                _ => panic!("Expected Ident"),
            }
            assert!(matches!(index.kind, ExprKind::IntLit(5)));
        }
        _ => panic!("Expected Index"),
    }
}

#[test]
fn test_member_access() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("obj.field", &["obj"]).unwrap();
    match expr.kind {
        ExprKind::Member { expr, member } => {
            match expr.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "obj")
                }
                _ => panic!("Expected Ident"),
            }
            check_name(&strings, member, "field");
        }
        _ => panic!("Expected Member"),
    }
}

#[test]
fn test_arrow_access() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("ptr->field", &["ptr"]).unwrap();
    match expr.kind {
        ExprKind::Arrow { expr, member } => {
            match expr.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "ptr")
                }
                _ => panic!("Expected Ident"),
            }
            check_name(&strings, member, "field");
        }
        _ => panic!("Expected Arrow"),
    }
}

#[test]
fn test_function_call_no_args() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("foo()", &["foo"]).unwrap();
    match expr.kind {
        ExprKind::Call { func, args, .. } => {
            match func.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "foo")
                }
                _ => panic!("Expected Ident"),
            }
            assert!(args.is_empty());
        }
        _ => panic!("Expected Call"),
    }
}

#[test]
fn test_function_call_with_args() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("foo(1, 2, 3)", &["foo"]).unwrap();
    match expr.kind {
        ExprKind::Call { func, args, .. } => {
            match func.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "foo")
                }
                _ => panic!("Expected Ident"),
            }
            assert_eq!(args.len(), 3);
        }
        _ => panic!("Expected Call"),
    }
}

#[test]
fn test_chained_postfix() {
    // obj.arr[0]->next
    let (expr, _types, strings, symbols) = parse_expr_with_vars("obj.arr[0]", &["obj"]).unwrap();
    match expr.kind {
        ExprKind::Index { array, index } => {
            match array.kind {
                ExprKind::Member { expr, member } => {
                    match expr.kind {
                        ExprKind::Ident(symbol_id) => {
                            check_name(&strings, symbols.get(symbol_id).name, "obj")
                        }
                        _ => panic!("Expected Ident"),
                    }
                    check_name(&strings, member, "arr");
                }
                _ => panic!("Expected Member"),
            }
            assert!(matches!(index.kind, ExprKind::IntLit(0)));
        }
        _ => panic!("Expected Index"),
    }
}

// Assignment tests

#[test]
fn test_simple_assignment() {
    let (expr, _types, strings, symbols) = parse_expr_with_vars("x = 5", &["x"]).unwrap();
    match expr.kind {
        ExprKind::Assign { op, target, value } => {
            assert_eq!(op, AssignOp::Assign);
            match target.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "x")
                }
                _ => panic!("Expected Ident"),
            }
            assert!(matches!(value.kind, ExprKind::IntLit(5)));
        }
        _ => panic!("Expected Assign"),
    }
}

#[test]
fn test_compound_assignments() {
    let (expr, _types, _strings, _symbols) = parse_expr("x += 5").unwrap();
    match expr.kind {
        ExprKind::Assign { op, .. } => assert_eq!(op, AssignOp::AddAssign),
        _ => panic!("Expected Assign"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("x -= 5").unwrap();
    match expr.kind {
        ExprKind::Assign { op, .. } => assert_eq!(op, AssignOp::SubAssign),
        _ => panic!("Expected Assign"),
    }

    let (expr, _types, _strings, _symbols) = parse_expr("x *= 5").unwrap();
    match expr.kind {
        ExprKind::Assign { op, .. } => assert_eq!(op, AssignOp::MulAssign),
        _ => panic!("Expected Assign"),
    }
}

#[test]
fn test_assignment_right_associativity() {
    // a = b = c should be a = (b = c)
    let (expr, _types, strings, symbols) =
        parse_expr_with_vars("a = b = c", &["a", "b", "c"]).unwrap();
    match expr.kind {
        ExprKind::Assign { target, value, .. } => {
            match target.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "a")
                }
                _ => panic!("Expected Ident"),
            }
            match value.kind {
                ExprKind::Assign { target, .. } => match target.kind {
                    ExprKind::Ident(symbol_id) => {
                        check_name(&strings, symbols.get(symbol_id).name, "b")
                    }
                    _ => panic!("Expected Ident"),
                },
                _ => panic!("Expected nested Assign"),
            }
        }
        _ => panic!("Expected Assign"),
    }
}

// Ternary expression tests

#[test]
fn test_ternary() {
    let (expr, _types, strings, symbols) =
        parse_expr_with_vars("a ? b : c", &["a", "b", "c"]).unwrap();
    match expr.kind {
        ExprKind::Conditional {
            cond,
            then_expr,
            else_expr,
            ..
        } => {
            match cond.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "a")
                }
                _ => panic!("Expected Ident"),
            }
            match then_expr.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "b")
                }
                _ => panic!("Expected Ident"),
            }
            match else_expr.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "c")
                }
                _ => panic!("Expected Ident"),
            }
        }
        _ => panic!("Expected Conditional"),
    }
}

#[test]
fn test_nested_ternary() {
    // a ? b : c ? d : e should be a ? b : (c ? d : e)
    let (expr, _types, _strings, _symbols) = parse_expr("a ? b : c ? d : e").unwrap();
    match expr.kind {
        ExprKind::Conditional { else_expr, .. } => {
            assert!(matches!(else_expr.kind, ExprKind::Conditional { .. }));
        }
        _ => panic!("Expected Conditional"),
    }
}

// Comma expression tests

#[test]
fn test_comma_expr() {
    let (expr, _types, _strings, _symbols) = parse_expr("a, b, c").unwrap();
    match expr.kind {
        ExprKind::Comma(exprs) => assert_eq!(exprs.len(), 3),
        _ => panic!("Expected Comma"),
    }
}

// sizeof tests

#[test]
fn test_sizeof_expr() {
    let (expr, _types, _strings, _symbols) = parse_expr("sizeof x").unwrap();
    assert!(matches!(expr.kind, ExprKind::SizeofExpr(_)));
}

#[test]
fn test_sizeof_type() {
    let (expr, types, _strings, _symbols) = parse_expr("sizeof(int)").unwrap();
    match expr.kind {
        ExprKind::SizeofType(typ, _) => assert_eq!(types.kind(typ), TypeKind::Int),
        _ => panic!("Expected SizeofType"),
    }
}

/// `sizeof` of a variably-modified type-name carries one size expression per
/// array level whose extent is absent, outermost-first, because the interned
/// type cannot hold them: `int[n]`, `int[m]` and `int[]` are one `TypeId`.
///
/// `sizeof_type_is_runtime` is what every consumer asks, so the pairing rule
/// and its refusals are asserted through it rather than by counting the `Vec`.
#[test]
fn test_sizeof_variably_modified_type_name_carries_its_dimensions() {
    use crate::parse::ast::sizeof_type_is_runtime;

    // One absent extent, one expression.
    let (expr, types, _s, _y) = parse_expr_with_vars("sizeof(int[n])", &["n"]).unwrap();
    match &expr.kind {
        ExprKind::SizeofType(typ, dims) => {
            assert_eq!(dims.len(), 1);
            assert!(sizeof_type_is_runtime(&types, *typ, dims));
        }
        _ => panic!("Expected SizeofType"),
    }

    // A constant outer level contributes no expression; the inner one does.
    for src in ["sizeof(int[3][n])", "sizeof(int[n][3])"] {
        let (expr, types, _s, _y) = parse_expr_with_vars(src, &["n"]).unwrap();
        match &expr.kind {
            ExprKind::SizeofType(typ, dims) => {
                assert_eq!(dims.len(), 1, "{src}");
                assert!(sizeof_type_is_runtime(&types, *typ, dims), "{src}");
            }
            _ => panic!("Expected SizeofType for {src}"),
        }
    }

    // Two absent extents, two expressions, in source order.
    let (expr, types, _s, _y) = parse_expr_with_vars("sizeof(int[n][m])", &["n", "m"]).unwrap();
    match &expr.kind {
        ExprKind::SizeofType(typ, dims) => {
            assert_eq!(dims.len(), 2);
            assert!(sizeof_type_is_runtime(&types, *typ, dims));
        }
        _ => panic!("Expected SizeofType"),
    }

    // Nothing variably modified: no expressions, and not a run-time size.
    for src in ["sizeof(int)", "sizeof(int[4])", "sizeof(int[3][4])"] {
        let (expr, types, _s, _y) = parse_expr(src).unwrap();
        match &expr.kind {
            ExprKind::SizeofType(typ, dims) => {
                assert!(dims.is_empty(), "{src}");
                assert!(!sizeof_type_is_runtime(&types, *typ, dims), "{src}");
            }
            _ => panic!("Expected SizeofType for {src}"),
        }
    }

    // A pointer to a variably-modified array is the pointer's size, and its
    // extent is not evaluated -- gcc agrees.
    let (expr, types, _s, _y) = parse_expr_with_vars("sizeof(int(*)[n])", &["n"]).unwrap();
    match &expr.kind {
        ExprKind::SizeofType(typ, dims) => {
            assert!(
                !sizeof_type_is_runtime(&types, *typ, dims),
                "a pointer to a VLA is not a run-time sizeof"
            );
        }
        _ => panic!("Expected SizeofType"),
    }
}

#[test]
fn test_sizeof_paren_expr() {
    // sizeof(x) where x is not a type
    let (expr, _types, _strings, _symbols) = parse_expr("sizeof(x)").unwrap();
    assert!(matches!(expr.kind, ExprKind::SizeofExpr(_)));
}

// Cast tests

#[test]
fn test_cast() {
    let (expr, types, strings, symbols) = parse_expr_with_vars("(int)x", &["x"]).unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, expr } => {
            assert_eq!(types.kind(cast_type), TypeKind::Int);
            match expr.kind {
                ExprKind::Ident(symbol_id) => {
                    check_name(&strings, symbols.get(symbol_id).name, "x")
                }
                _ => panic!("Expected Ident"),
            }
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_unsigned_char() {
    let (expr, types, _strings, _symbols) = parse_expr("(unsigned char)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Char);
            assert!(types
                .get(cast_type)
                .modifiers
                .contains(TypeModifiers::UNSIGNED));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_signed_int() {
    let (expr, types, _strings, _symbols) = parse_expr("(signed int)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(cast_type, types.int_id);
            assert!(!types.is_unsigned(cast_type));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_unsigned_long() {
    let (expr, types, _strings, _symbols) = parse_expr("(unsigned long)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Long);
            assert!(types
                .get(cast_type)
                .modifiers
                .contains(TypeModifiers::UNSIGNED));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_long_long() {
    let (expr, types, _strings, _symbols) = parse_expr("(long long)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::LongLong);
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_unsigned_long_long() {
    let (expr, types, _strings, _symbols) = parse_expr("(unsigned long long)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::LongLong);
            assert!(types
                .get(cast_type)
                .modifiers
                .contains(TypeModifiers::UNSIGNED));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_pointer() {
    let (expr, types, _strings, _symbols) = parse_expr("(int*)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            let base = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(base), TypeKind::Int);
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_void_pointer() {
    let (expr, types, _strings, _symbols) = parse_expr("(void*)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            let base = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(base), TypeKind::Void);
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_unsigned_char_pointer() {
    let (expr, types, _strings, _symbols) = parse_expr("(unsigned char*)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            let base = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(base), TypeKind::Char);
            assert!(types.get(base).modifiers.contains(TypeModifiers::UNSIGNED));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_const_int() {
    // A cast yields a value, so a cast to `const int` is a cast to `int`
    // (C17 6.5.4p5, footnote 108), and the expression's type says so.
    let (expr, types, _strings, _symbols) = parse_expr("(const int)x").unwrap();
    assert_eq!(expr.typ, Some(types.int_id));
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Int);
            assert!(!types
                .get(cast_type)
                .modifiers
                .contains(TypeModifiers::CONST));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_double_pointer() {
    let (expr, types, _strings, _symbols) = parse_expr("(int**)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            let base = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(base), TypeKind::Pointer);
            let innermost = types.base_type(base).unwrap();
            assert_eq!(types.kind(innermost), TypeKind::Int);
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_const_pointer() {
    // Test pointer qualifiers: (const int *)x
    let (expr, types, _strings, _symbols) = parse_expr("(const int *)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            let base = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(base), TypeKind::Int);
            // const applies to the pointed-to int
            assert!(types.get(base).modifiers.contains(TypeModifiers::CONST));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_pointer_to_const() {
    // Test pointer qualifiers after *: (int * const)x - const pointer to int
    // The `const` qualifies the pointer itself, which a cast drops along
    // with every other top-level qualifier (C17 6.5.4p5).
    let (expr, types, _strings, _symbols) = parse_expr("(int * const)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            assert!(!types
                .get(cast_type)
                .modifiers
                .contains(TypeModifiers::CONST));
            let base = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(base), TypeKind::Int);
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_double_pointer_with_qualifiers() {
    // Test: (const int * const *)x - pointer to const pointer to const int
    let (expr, types, _strings, _symbols) = parse_expr("(const int * const *)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            // Outer is pointer (to const pointer to const int)
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);

            // Middle is const pointer
            let middle = types.base_type(cast_type).unwrap();
            assert_eq!(types.kind(middle), TypeKind::Pointer);
            assert!(types.get(middle).modifiers.contains(TypeModifiers::CONST));

            // Inner is const int
            let inner = types.base_type(middle).unwrap();
            assert_eq!(types.kind(inner), TypeKind::Int);
            assert!(types.get(inner).modifiers.contains(TypeModifiers::CONST));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_volatile_pointer() {
    // Test volatile qualifier: (volatile int *)x
    let (expr, types, _strings, _symbols) = parse_expr("(volatile int *)x").unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Pointer);
            let base = types.base_type(cast_type).unwrap();
            assert!(types.get(base).modifiers.contains(TypeModifiers::VOLATILE));
        }
        _ => panic!("Expected Cast"),
    }
}

#[test]
fn test_cast_int128_constant_folding() {
    // (__int128)42 should fold to Int128Lit(42)
    let (expr, types, _strings, _symbols) = parse_expr("(__int128)42").unwrap();
    match expr.kind {
        ExprKind::Int128Lit(val) => {
            assert_eq!(val, 42);
            assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int128);
        }
        _ => panic!("Expected Int128Lit, got {:?}", expr.kind),
    }
}

#[test]
fn test_cast_int128_constant_folding_negative() {
    // (__int128)(-1) should fold to Int128Lit(-1)
    let (expr, types, _strings, _symbols) = parse_expr("(__int128)(-1)").unwrap();
    match expr.kind {
        ExprKind::Int128Lit(val) => {
            assert_eq!(val, -1);
            assert_eq!(types.kind(expr.typ.unwrap()), TypeKind::Int128);
        }
        _ => panic!("Expected Int128Lit, got {:?}", expr.kind),
    }
}

#[test]
fn test_cast_int128_non_constant_no_fold() {
    // (__int128)x should remain as Cast (non-constant expression)
    let (expr, types, _strings, _symbols) = parse_expr_with_vars("(__int128)x", &["x"]).unwrap();
    match expr.kind {
        ExprKind::Cast { cast_type, .. } => {
            assert_eq!(types.kind(cast_type), TypeKind::Int128);
        }
        _ => panic!("Expected Cast, got {:?}", expr.kind),
    }
}

#[test]
fn test_sizeof_compound_type() {
    let (expr, types, _strings, _symbols) = parse_expr("sizeof(unsigned long long)").unwrap();
    match expr.kind {
        ExprKind::SizeofType(typ, _) => {
            assert_eq!(types.kind(typ), TypeKind::LongLong);
            assert!(types.get(typ).modifiers.contains(TypeModifiers::UNSIGNED));
        }
        _ => panic!("Expected SizeofType"),
    }
}

#[test]
fn test_sizeof_pointer_type() {
    let (expr, types, _strings, _symbols) = parse_expr("sizeof(int*)").unwrap();
    match expr.kind {
        ExprKind::SizeofType(typ, _) => {
            assert_eq!(types.kind(typ), TypeKind::Pointer);
        }
        _ => panic!("Expected SizeofType"),
    }
}

// Parentheses tests

#[test]
fn test_parentheses() {
    let (expr, _types, _strings, _symbols) = parse_expr("(1 + 2) * 3").unwrap();
    match expr.kind {
        ExprKind::Binary { op, left, .. } => {
            assert_eq!(op, BinaryOp::Mul);
            match left.kind {
                ExprKind::Binary { op, .. } => assert_eq!(op, BinaryOp::Add),
                _ => panic!("Expected Binary"),
            }
        }
        _ => panic!("Expected Binary"),
    }
}

// Complex expression tests

#[test]
fn test_complex_expr() {
    // x = a + b * c - d / e
    let (expr, _types, _strings, _symbols) = parse_expr("x = a + b * c - d / e").unwrap();
    assert!(matches!(expr.kind, ExprKind::Assign { .. }));
}

#[test]
fn test_function_call_complex() {
    // foo(a + b, c * d)
    let (expr, _types, _strings, _symbols) = parse_expr("foo(a + b, c * d)").unwrap();
    match expr.kind {
        ExprKind::Call { args, .. } => {
            assert_eq!(args.len(), 2);
            assert!(matches!(
                args[0].kind,
                ExprKind::Binary {
                    op: BinaryOp::Add,
                    ..
                }
            ));
            assert!(matches!(
                args[1].kind,
                ExprKind::Binary {
                    op: BinaryOp::Mul,
                    ..
                }
            ));
        }
        _ => panic!("Expected Call"),
    }
}

#[test]
fn test_pointer_arithmetic() {
    // *p++
    let (expr, _types, _strings, _symbols) = parse_expr("*p++").unwrap();
    match expr.kind {
        ExprKind::Unary {
            op: UnaryOp::Deref,
            operand,
        } => {
            assert!(matches!(operand.kind, ExprKind::PostInc(_)));
        }
        _ => panic!("Expected Unary Deref"),
    }
}

pub(super) fn parse_tu(
    input: &str,
) -> ParseResult<(TranslationUnit, TypeTable, StringTable, SymbolTable)> {
    parse_tu_for(input, &Target::host())
}

/// [`parse_tu`] for `target`; see [`parse_expr_for`] for when a test needs it.
pub(super) fn parse_tu_for(
    input: &str,
    target: &Target,
) -> ParseResult<(TranslationUnit, TypeTable, StringTable, SymbolTable)> {
    let mut strings = StringTable::new();
    let mut tokenizer = Tokenizer::new(input.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(target);
    let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
    let tu = parser.parse_translation_unit()?;
    Ok((tu, types, strings, symbols))
}

/// The first statement of the first function defined in `tu`.
pub(super) fn first_statement(tu: &TranslationUnit) -> &Stmt {
    first_statement_of(tu, 0)
}

/// The first statement of the function defined `n`th (from 0) in `tu`.
pub(super) fn first_statement_of(tu: &TranslationUnit, n: usize) -> &Stmt {
    let func = tu
        .items
        .iter()
        .filter_map(|item| match item {
            ExternalDecl::FunctionDef(f) => Some(f),
            _ => None,
        })
        .nth(n)
        .expect("function definition");
    let Stmt::Block(items) = &func.body else {
        panic!("function body is not a block");
    };
    let Some(BlockItem::Statement(stmt)) = items.first() else {
        panic!("expected a statement");
    };
    stmt
}

/// Parse `decls` and a function `t` whose one statement is `stmt`, then hand
/// that statement's expression to `f` along with the parser that built it.
pub(super) fn with_statement_expr<R>(
    decls: &str,
    stmt: &str,
    f: impl FnOnce(&mut Parser, &Expr) -> R,
) -> R {
    with_statement_expr_for(&Target::host(), decls, stmt, f)
}

/// [`with_statement_expr`] for `target`.
pub(super) fn with_statement_expr_for<R>(
    target: &Target,
    decls: &str,
    stmt: &str,
    f: impl FnOnce(&mut Parser, &Expr) -> R,
) -> R {
    let src = format!("{decls}\nvoid t(void) {{ {stmt}; }}");
    let mut strings = StringTable::new();
    let mut tokenizer = Tokenizer::new(src.as_bytes(), 0, &mut strings);
    let tokens = tokenizer.tokenize();
    let mut symbols = SymbolTable::new();
    let mut types = TypeTable::new(target);
    let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
    let tu = parser.parse_translation_unit().unwrap();
    let Stmt::Expr(expr) = first_statement(&tu) else {
        panic!("{stmt}: expected an expression statement");
    };
    f(&mut parser, expr)
}
