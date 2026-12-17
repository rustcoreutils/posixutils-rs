//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Integration tests for lex

use plib::tmp::TempDir;
use std::fs;
use std::process::Command;

fn run_lex(input: &str) -> (String, bool) {
    let temp_dir = TempDir::new().unwrap();
    let lex_file = temp_dir.path().join("test.l");
    let output_file = temp_dir.path().join("lex.yy.c");

    fs::write(&lex_file, input).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_lex"))
        // Pin the C locale so gettext-routed diagnostics render in English
        // regardless of the host locale / installed message catalogs.
        .env("LC_ALL", "C")
        .args([
            lex_file.to_str().unwrap(),
            "-o",
            output_file.to_str().unwrap(),
        ])
        .output()
        .expect("Failed to execute lex");

    let success = output.status.success();
    let c_code = if success {
        fs::read_to_string(&output_file).unwrap_or_default()
    } else {
        String::from_utf8_lossy(&output.stderr).to_string()
    };

    (c_code, success)
}

fn compile_and_run(c_code: &str, input: &str) -> Result<String, String> {
    let temp_dir = TempDir::new().unwrap();
    let c_file = temp_dir.path().join("lexer.c");
    let exe_file = crate::exe_path(temp_dir.path(), "lexer");
    let input_file = temp_dir.path().join("input.txt");

    fs::write(&c_file, c_code).unwrap();
    fs::write(&input_file, input).unwrap();

    // Compile with strict warnings to catch codegen bugs
    let compile = crate::c_compiler()
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_file.to_str().unwrap(),
            c_file.to_str().unwrap(),
            "-lm",
        ])
        .output()
        .expect("Failed to compile");

    if !compile.status.success() {
        return Err(format!(
            "Compilation failed: {}",
            String::from_utf8_lossy(&compile.stderr)
        ));
    }

    // Run with input
    let run = Command::new(exe_file)
        .stdin(fs::File::open(&input_file).unwrap())
        .output()
        .expect("Failed to run lexer");

    Ok(crate::program_text(&run.stdout))
}

#[test]
fn test_simple_word_lexer() {
    let lex_input = r#"%option noinput nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");
    assert!(c_code.contains("int yylex(void)"));

    let result = compile_and_run(&c_code, "hello world\n").unwrap();
    assert!(result.contains("WORD: hello"));
    assert!(result.contains("WORD: world"));
}

#[test]
fn test_integer_lexer() {
    let lex_input = r#"%option noinput nounput
%%
[0-9]+    printf("INT: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "123 456 789\n").unwrap();
    assert!(result.contains("INT: 123"));
    assert!(result.contains("INT: 456"));
    assert!(result.contains("INT: 789"));
}

#[test]
fn test_keyword_priority() {
    let lex_input = r#"%option noinput nounput
%%
if        printf("KEYWORD: if\n");
[a-z]+    printf("ID: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "if foo iffy\n").unwrap();
    assert!(result.contains("KEYWORD: if"));
    assert!(result.contains("ID: foo"));
    assert!(result.contains("ID: iffy"));
}

#[test]
fn test_alternation() {
    let lex_input = r#"%option noinput nounput
%%
cat|dog   printf("ANIMAL: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "cat dog\n").unwrap();
    assert!(result.contains("ANIMAL: cat"));
    assert!(result.contains("ANIMAL: dog"));
}

#[test]
fn test_character_class() {
    let lex_input = r#"%option noinput nounput
%%
[A-Z][a-z]*   printf("NAME: %s\n", yytext);
[ \t\n]+      /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "Hello World\n").unwrap();
    assert!(result.contains("NAME: Hello"));
    assert!(result.contains("NAME: World"));
}

#[test]
fn test_longest_match() {
    let lex_input = r#"%option noinput nounput
%%
a         printf("A\n");
aa        printf("AA\n");
aaa       printf("AAA\n");
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "a aa aaa\n").unwrap();
    let lines: Vec<&str> = result.trim().lines().collect();
    assert_eq!(lines, vec!["A", "AA", "AAA"]);
}

#[test]
fn test_external_definitions() {
    let lex_input = r#"
%{
#include <string.h>
static int count = 0;
%}
%option noinput nounput
%%
[a-z]+    { count++; printf("WORD %d: %s\n", count, yytext); }
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);
    assert!(c_code.contains("static int count = 0;"));

    let result = compile_and_run(&c_code, "one two three\n").unwrap();
    assert!(result.contains("WORD 1: one"));
    assert!(result.contains("WORD 2: two"));
    assert!(result.contains("WORD 3: three"));
}

#[test]
fn test_return_value() {
    let lex_input = r#"
%{
#define TOK_WORD 1
%}
%option noinput nounput
%%
[a-z]+    return TOK_WORD;
[ \t\n]+  /* skip */
%%

int main() {
    int tok;
    while ((tok = yylex()) != 0) {
        printf("Token: %d, Text: %s\n", tok, yytext);
    }
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "hello world\n").unwrap();
    assert!(result.contains("Token: 1, Text: hello"));
    assert!(result.contains("Token: 1, Text: world"));
}

#[test]
fn test_optional_repetition() {
    let lex_input = r#"
%option noinput nounput
%%
ab?c      printf("MATCH: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "ac abc\n").unwrap();
    assert!(result.contains("MATCH: ac"));
    assert!(result.contains("MATCH: abc"));
}

#[test]
fn test_plus_repetition() {
    let lex_input = r#"
%option noinput nounput
%%
a+        printf("AS: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "a aa aaa\n").unwrap();
    assert!(result.contains("AS: a"));
    assert!(result.contains("AS: aa"));
    assert!(result.contains("AS: aaa"));
}

#[test]
fn test_star_repetition() {
    let lex_input = r#"
%option noinput nounput
%%
ba*       printf("BAS: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success);

    let result = compile_and_run(&c_code, "b ba baa\n").unwrap();
    assert!(result.contains("BAS: b"));
    assert!(result.contains("BAS: ba"));
    assert!(result.contains("BAS: baa"));
}

// Start condition tests

#[test]
fn test_inclusive_start_condition() {
    // Test %s (inclusive) start conditions
    // Rules without explicit start conditions are active in INITIAL and %s conditions
    let lex_input = r#"
%s SPECIAL
%option noinput nounput
%%
[a-z]+        printf("WORD: %s\n", yytext);
<SPECIAL>[0-9]+    printf("SPECIAL_NUM: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    printf("Testing INITIAL state:\n");
    /* Process input in INITIAL state - should only match words */
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Verify start condition defines are generated
    assert!(c_code.contains("#define INITIAL 0"));
    assert!(c_code.contains("#define SPECIAL 1"));
    assert!(c_code.contains("#define BEGIN(x)"));

    // Test that word matching works in INITIAL state
    let result = compile_and_run(&c_code, "hello\n").unwrap();
    assert!(result.contains("WORD: hello"));
}

#[test]
fn test_exclusive_start_condition() {
    // Test %x (exclusive) start conditions
    // Rules without explicit conditions are NOT active in exclusive conditions
    let lex_input = r#"
%x COMMENT
%option noinput nounput
%%
"/*"          { printf("START_COMMENT\n"); BEGIN(COMMENT); }
<COMMENT>"*/" { printf("END_COMMENT\n"); BEGIN(INITIAL); }
<COMMENT>.    /* eat comment chars */
<COMMENT>\n   /* eat newlines in comments */
[a-z]+        printf("WORD: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Verify exclusive condition is defined
    assert!(c_code.contains("#define COMMENT"));

    // Test basic word matching (no comments)
    let result = compile_and_run(&c_code, "hello world\n").unwrap();
    assert!(result.contains("WORD: hello"));
    assert!(result.contains("WORD: world"));
}

#[test]
fn test_multiple_start_conditions_on_rule() {
    // Test rules with multiple start conditions <A,B>pattern
    // Note: This tests that patterns with explicit start conditions generate
    // correct code structure. Due to DFA merging, rules with overlapping patterns
    // may have priority conflicts.
    let lex_input = r#"
%s STATE1
%s STATE2
%option noinput nounput
%%
<STATE1,STATE2>xyz   printf("SPECIAL in STATE1 or STATE2\n");
[a-z]+               printf("WORD: %s\n", yytext);
[ \t\n]+             /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Verify both state defines exist
    assert!(c_code.contains("#define STATE1"));
    assert!(c_code.contains("#define STATE2"));

    // In INITIAL state, words match as WORD
    let result = compile_and_run(&c_code, "hello world\n").unwrap();
    assert!(result.contains("WORD: hello"));
    assert!(result.contains("WORD: world"));
}

#[test]
fn test_begin_macro() {
    // Test that BEGIN macro and yy_start_state are generated correctly
    // Note: This test verifies code generation. Due to DFA merging with
    // overlapping patterns, we use distinct patterns that don't conflict.
    let lex_input = r#"
%x COMMENT
%option noinput nounput
%%
"/*"          { printf("BEGIN_COMMENT\n"); BEGIN(COMMENT); }
<COMMENT>"*/" { printf("END_COMMENT\n"); BEGIN(INITIAL); }
<COMMENT>.    /* eat comment */
<COMMENT>\n   /* eat newline */
[0-9]+        printf("NUMBER: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Verify BEGIN macro and state variable
    assert!(c_code.contains("#define BEGIN(x)"));
    assert!(c_code.contains("yy_start_state"));

    // Test number matching (no comments)
    let result = compile_and_run(&c_code, "123 456\n").unwrap();
    assert!(result.contains("NUMBER: 123"));
    assert!(result.contains("NUMBER: 456"));
}

#[test]
fn test_start_condition_code_generation() {
    // Verify that the correct code structures are generated for start conditions
    let lex_input = r#"
%s INCLUSIVE_STATE
%x EXCLUSIVE_STATE
%option noinput nounput
%%
[a-z]+    printf("WORD\n");
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for start condition defines
    assert!(c_code.contains("#define INITIAL 0"));
    assert!(c_code.contains("#define INCLUSIVE_STATE"));
    assert!(c_code.contains("#define EXCLUSIVE_STATE"));

    // Check for yy_start_state variable
    assert!(c_code.contains("yy_start_state"));

    // Check for BEGIN macro
    assert!(c_code.contains("#define BEGIN(x)"));

    // Check for YY_START macro
    assert!(c_code.contains("#define YY_START"));

    // Start conditions are resolved by which automaton the scanner enters, so
    // there is a per-condition entry dispatch and no accept-time rule/condition
    // table to consult.
    assert!(
        c_code.contains("switch (yy_start_state * 2 + (yy_at_bol ? 1 : 0))"),
        "expected a per-condition entry dispatch: {}",
        c_code
    );
    assert!(
        !c_code.contains("yy_rule_cond"),
        "the accept-time condition filter should be gone"
    );
}

// REJECT tests

#[test]
fn test_reject_basic() {
    // Test basic REJECT functionality - match "xyz" then REJECT to match "xy"
    let lex_input = r#"
%option noinput nounput
%%
xyz       { printf("XYZ\n"); REJECT; }
xy        printf("XY\n");
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Verify REJECT infrastructure is generated
    assert!(c_code.contains("#define REJECT"));
    assert!(c_code.contains("yy_reject_flag"));
    assert!(c_code.contains("yy_accept_list"));
    assert!(c_code.contains("yy_accept_idx"));
}

#[test]
fn test_reject_code_generation() {
    // Verify REJECT-related code is properly generated
    let lex_input = r#"
%option noinput nounput
%%
abc       { printf("ABC\n"); REJECT; }
ab        printf("AB\n");
a         printf("A\n");
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for REJECT macro
    assert!(c_code.contains("#define REJECT"));

    // Check for REJECT support variables (direct-coded uses different tracking)
    assert!(c_code.contains("yy_reject_flag"));
    assert!(c_code.contains("yy_full_match_state"));

    // Check for accepting rules list (for REJECT to find next-best match)
    assert!(c_code.contains("yy_accept_idx"));
    assert!(c_code.contains("yy_accept_list"));

    // Check for the find_next_match label
    assert!(c_code.contains("yy_find_next_match:"));
}

#[test]
fn test_reject_multiple_rules() {
    // Test REJECT with multiple overlapping rules
    let lex_input = r#"
%option noinput nounput
%%
abcd      { printf("ABCD\n"); REJECT; }
abc       { printf("ABC\n"); REJECT; }
ab        { printf("AB\n"); REJECT; }
a         printf("A\n");
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Verify code compiles
    let result = compile_and_run(&c_code, "a\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(output.contains("A"));
}

// yymore, yyless, input, unput tests

#[test]
fn test_yymore_code_generation() {
    // Test that yymore support code is generated
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for yymore support
    assert!(c_code.contains("yy_more_flag"));
    assert!(c_code.contains("yy_more_len"));
    assert!(c_code.contains("#define yymore()"));
}

#[test]
fn test_yymore_basic() {
    // Test basic yymore functionality - accumulate single-char matches
    // Each letter calls yymore(), the dash prints accumulated text
    let lex_input = r#"
%option noinput nounput
%%
[a-z]     { yymore(); }
-         { printf("WORD: %s\n", yytext); }
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test that code compiles and runs
    let result = compile_and_run(&c_code, "abc-def-\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // Each letter is matched individually and yymore() accumulates them
    // When '-' is matched, yytext contains all accumulated letters plus '-'
    assert!(output.contains("WORD: abc-"));
    assert!(output.contains("WORD: def-"));
}

#[test]
fn test_yyless_code_generation() {
    // Test that yyless macro is generated
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for yyless macro
    assert!(c_code.contains("#define yyless(n)"));
}

#[test]
fn test_yyless_basic() {
    // Test yyless - match "hello" but only keep "hel", pushing "lo" back
    let lex_input = r#"
%option noinput nounput
%%
hello     { yyless(3); printf("MATCHED: %s (len=%d)\n", yytext, yyleng); }
lo        printf("REMAINDER: %s\n", yytext);
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "hello\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // Should match "hello", keep only "hel", then "lo" gets matched by second rule
    assert!(output.contains("MATCHED: hel"));
    assert!(output.contains("REMAINDER: lo"));
}

#[test]
fn test_input_code_generation() {
    // Test that input() function is generated
    let lex_input = r#"
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for input function
    assert!(c_code.contains("int input(void)"));
}

#[test]
fn test_input_basic() {
    // Test input() - read characters directly from input
    let lex_input = r#"
%%
"/*"      {
            int c;
            printf("START_COMMENT\n");
            while ((c = input()) != 0) {
                if (c == '*') {
                    int c2 = input();
                    if (c2 == '/') {
                        printf("END_COMMENT\n");
                        break;
                    }
                    if (c2 != 0) unput(c2);
                }
            }
          }
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
.         /* skip other */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "/* comment */ hello\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(output.contains("START_COMMENT"));
    assert!(output.contains("END_COMMENT"));
    assert!(output.contains("WORD: hello"));
}

#[test]
fn test_unput_code_generation() {
    // Test that unput() function is generated
    let lex_input = r#"
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for unput function - now uses direct buffer insertion with memmove
    assert!(c_code.contains("int unput(int c)"));
    assert!(c_code.contains("memmove"));
}

#[test]
fn test_unput_basic() {
    // Test unput() - push characters back to input
    let lex_input = r#"%option noinput
%%
abc       {
            printf("ABC\n");
            unput('x');
            unput('y');
            unput('z');
          }
zyx       printf("ZYX\n");
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "abc\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // After matching "abc", we push "zyx" back (in reverse order)
    // So next match should be "zyx"
    assert!(output.contains("ABC"));
    assert!(output.contains("ZYX"));
}

#[test]
fn test_input_returns_zero_at_eof() {
    // POSIX: input() returns 0 (not EOF/-1) at end of file, and unput(c)
    // returns the character pushed back.
    let lex_input = r#"%option nounput
%%
a   {
        int c = input();          /* consumes the only remaining char (EOF) */
        if (c == 0) printf("EOF_IS_ZERO\n");
        else printf("EOF_IS_%d\n", c);
    }
%%

int main(void) {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Input is just "a" with no trailing newline, so input() after matching
    // 'a' hits EOF and must return 0. Asserted on behavior rather than on the
    // shape of the emitted C, which changed when input() moved to YY_INPUT.
    let result = compile_and_run(&c_code, "a");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("EOF_IS_ZERO"),
        "input() must return 0 at EOF, got: {}",
        output
    );
}

#[test]
fn test_unput_returns_pushed_char() {
    // POSIX prototype is `int unput(int c)`; it returns the pushed-back char.
    let lex_input = r#"%option noinput
%%
a   {
        int r = unput('b');
        printf("UNPUT_RET_%c\n", r);
    }
b   printf("GOT_B\n");
%%

int main(void) {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");
    assert!(
        c_code.contains("int unput(int c)"),
        "unput must be declared `int unput(int c)`: {}",
        c_code
    );

    let result = compile_and_run(&c_code, "a");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("UNPUT_RET_b"),
        "unput(c) must return c: {}",
        output
    );
    assert!(
        output.contains("GOT_B"),
        "pushed-back 'b' must re-match: {}",
        output
    );
}

// Anchoring and trailing context tests

#[test]
fn test_bol_anchor_code_generation() {
    // Test that BOL anchor (^) generates proper code
    let lex_input = r#"
%option noinput nounput
%%
^hello    printf("BOL_HELLO\n");
hello     printf("HELLO\n");
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for BOL tracking variable
    assert!(c_code.contains("yy_at_bol"));
    // '^' is resolved by entering a separate beginning-of-line automaton
    // rather than by consulting a yy_rule_bol[] table after the match.
    assert!(
        c_code.contains("if (yy_at_bol) goto yy_state_"),
        "expected a beginning-of-line entry state: {}",
        c_code
    );
    assert!(
        !c_code.contains("yy_rule_bol"),
        "the accept-time BOL filter should be gone"
    );

    let result = compile_and_run(&c_code, "hello\nhello\n").unwrap();
    assert_eq!(result, "BOL_HELLO\nBOL_HELLO\n");
}

#[test]
fn test_bol_anchor_basic() {
    // Test ^ anchor - match only at beginning of line
    let lex_input = r#"
%option noinput nounput
%%
^start    printf("BOL_START\n");
start     printf("START\n");
[a-z]+    printf("WORD: %s\n", yytext);
[ \t]+    /* skip spaces */
\n        /* newline */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test: "start" at beginning should match ^start
    // "start" after another word should match regular start
    let result = compile_and_run(&c_code, "start foo start\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("BOL_START"),
        "First 'start' should match BOL rule"
    );
    assert!(output.contains("WORD: foo"));
    // Second "start" is not at BOL, so should match regular rule
    assert!(
        output.contains("START"),
        "Second 'start' should match regular rule"
    );
}

#[test]
fn test_eol_anchor_basic() {
    // Test $ anchor (end of line) - converted to trailing context /\n
    let lex_input = r#"
%option noinput nounput
%%
end$      printf("EOL_END\n");
end       printf("END\n");
[a-z]+    printf("WORD: %s\n", yytext);
[ \t]+    /* skip spaces */
\n        /* skip newlines */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test: "end" at end of line should match end$
    // "end" followed by space should match regular end
    let result = compile_and_run(&c_code, "end foo\nbar end\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // First "end" is followed by space, not newline
    assert!(
        output.contains("END"),
        "'end' followed by space should match regular rule"
    );
    // Second "end" is at end of line
    assert!(
        output.contains("EOL_END"),
        "'end' at EOL should match $ rule"
    );
}

#[test]
fn test_trailing_context_basic() {
    // Test trailing context (r/s) - match r only if followed by s
    // Note: This tests the basic case where trailing context works correctly.
    // When the trailing context pattern is followed by its expected context,
    // yytext contains only the main pattern and the trailing part stays in input.
    let lex_input = r#"
%option noinput nounput
%%
ab/cd     printf("AB_BEFORE_CD: '%s'\n", yytext);
cd        printf("CD: '%s'\n", yytext);
[ \t\n]+  /* skip */
.         printf("OTHER: '%c'\n", yytext[0]);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Check for main pattern length table (used for trailing context)
    assert!(c_code.contains("yy_rule_main_len"));

    // Test: "abcd" should match ab/cd, with yytext containing only "ab"
    // Then "cd" should match separately
    let result = compile_and_run(&c_code, "abcd\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // "abcd" - ab matches because followed by cd
    assert!(
        output.contains("AB_BEFORE_CD: 'ab'"),
        "Should match ab/cd with yytext='ab', got: {}",
        output
    );
    assert!(
        output.contains("CD: 'cd'"),
        "cd should be matched separately, got: {}",
        output
    );
}

#[test]
fn test_trailing_context_fixed_length() {
    // Test trailing context with fixed length pattern
    let lex_input = r#"
%option noinput nounput
%%
foo/bar   printf("FOO_BEFORE_BAR: len=%d\n", yyleng);
foo       printf("FOO\n");
bar       printf("BAR\n");
[a-z]+    printf("WORD\n");
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "foobar foobaz\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // foobar: foo matches with trailing context bar
    assert!(
        output.contains("FOO_BEFORE_BAR: len=3"),
        "foo/bar should have yyleng=3"
    );
    assert!(output.contains("BAR"), "bar should be matched after");
    // foobaz: foo is not followed by bar
    assert!(
        output.contains("FOO"),
        "foo not before bar should match regular foo"
    );
}

// Start condition priority tests

#[test]
fn test_start_condition_rule_priority_exclusive() {
    // Test that rules in different exclusive conditions have correct priority
    // When in STATE1, we should match STATE1's rule, not STATE2's
    let lex_input = r#"
%x STATE1
%x STATE2
%option noinput nounput
%%
<STATE1>ab  printf("STATE1_AB\n");
<STATE2>ab  printf("STATE2_AB\n");
[ \t\n]+    /* skip */
%%

int main() {
    BEGIN(STATE1);
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "ab\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("STATE1_AB"),
        "Should match STATE1 rule, got: {}",
        output
    );
    assert!(
        !output.contains("STATE2_AB"),
        "Should NOT match STATE2 rule, got: {}",
        output
    );
}

#[test]
fn test_start_condition_state_switching() {
    // Test state switching between exclusive conditions
    let lex_input = r#"
%x STATE1
%x STATE2
%option noinput nounput
%%
<INITIAL>go1   { printf("TO_STATE1\n"); BEGIN(STATE1); }
<INITIAL>go2   { printf("TO_STATE2\n"); BEGIN(STATE2); }
<STATE1>test   printf("STATE1_TEST\n");
<STATE2>test   printf("STATE2_TEST\n");
<STATE1>back   { printf("STATE1_BACK\n"); BEGIN(INITIAL); }
<STATE2>back   { printf("STATE2_BACK\n"); BEGIN(INITIAL); }
[ \t\n]+       /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test: go to STATE1, match test, go back, go to STATE2, match test
    let result = compile_and_run(&c_code, "go1 test back go2 test back\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    assert!(output.contains("TO_STATE1"), "Should switch to STATE1");
    assert!(output.contains("STATE1_TEST"), "Should match in STATE1");
    assert!(output.contains("STATE1_BACK"), "Should go back from STATE1");
    assert!(output.contains("TO_STATE2"), "Should switch to STATE2");
    assert!(output.contains("STATE2_TEST"), "Should match in STATE2");
    assert!(output.contains("STATE2_BACK"), "Should go back from STATE2");
}

#[test]
fn test_inclusive_vs_exclusive_conditions() {
    // Test that inclusive (%s) and exclusive (%x) conditions behave correctly
    // Inclusive: rules without explicit conditions ARE active
    // Exclusive: rules without explicit conditions are NOT active
    let lex_input = r#"
%s INCL
%x EXCL
%option noinput nounput
%%
<INCL>special_incl   printf("SPECIAL_INCL\n");
<EXCL>special_excl   printf("SPECIAL_EXCL\n");
word                 printf("WORD\n");
[ \t\n]+             /* skip */
%%

int main() {
    printf("=== INITIAL ===\n");
    BEGIN(INITIAL);
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // In INITIAL state, "word" should match
    let result = compile_and_run(&c_code, "word\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("WORD"),
        "Should match 'word' in INITIAL state"
    );
}

#[test]
fn test_exclusive_blocks_unconditional_rules() {
    // When in an exclusive condition, unconditional rules should NOT match
    let lex_input = r#"
%x EXCL
%option noinput nounput
%%
enter_excl    { printf("ENTERING_EXCL\n"); BEGIN(EXCL); }
<EXCL>exit    { printf("EXITING_EXCL\n"); BEGIN(INITIAL); }
<EXCL>.       /* eat chars in EXCL mode */
<EXCL>\n      /* eat newlines in EXCL mode */
hello         printf("HELLO\n");
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // "hello" before enter_excl should match
    // "hello" inside exclusive mode should NOT match (eaten by <EXCL>.)
    // "hello" after exit should match again
    let result = compile_and_run(&c_code, "hello enter_excl hello exit hello\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // Count occurrences of HELLO - should be exactly 2
    let hello_count = output.matches("HELLO").count();
    assert_eq!(
        hello_count, 2,
        "Should have exactly 2 HELLO matches (before and after EXCL), got: {}",
        output
    );
}

// Variable-length trailing context tests

#[test]
fn test_fixed_main_variable_trailing_context() {
    // Test fixed-length main pattern with variable-length trailing context: abc/d+
    // The main pattern "abc" has fixed length 3, trailing context is variable
    // This should work because we can calculate main pattern length at compile time
    let lex_input = r#"
%option noinput nounput
%%
abc/d+      printf("ABC_BEFORE_D: '%s' len=%d\n", yytext, yyleng);
d+          printf("D: '%s'\n", yytext);
[a-z]+      printf("WORD: '%s'\n", yytext);
[ \t\n]+    /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test: "abcddd" - should match "abc" with trailing "ddd"
    let result = compile_and_run(&c_code, "abcddd\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // yytext should be "abc" (the fixed-length main pattern only)
    assert!(
        output.contains("ABC_BEFORE_D: 'abc' len=3"),
        "Should match abc with yytext='abc' len=3, got: {}",
        output
    );
    // Then "ddd" should be matched by the d+ rule
    assert!(
        output.contains("D: 'ddd'"),
        "Trailing context should be re-matched, got: {}",
        output
    );
}

#[test]
fn test_variable_trailing_context() {
    // Test variable-length trailing context: ab+/cd+
    // This matches "ab+" followed by "cd+" but only returns the "ab+" part
    // Uses flex-style state tracking to find main pattern end position
    let lex_input = r#"
%option noinput nounput
%%
ab+/cd+     printf("AB_BEFORE_CD: '%s' len=%d\n", yytext, yyleng);
cd+         printf("CD: '%s'\n", yytext);
[a-z]+      printf("WORD: '%s'\n", yytext);
[ \t\n]+    /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test: "abbcdd" - should match "abb" with trailing "cdd"
    let result = compile_and_run(&c_code, "abbcdd\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // yytext should be "abb" (the main pattern only)
    assert!(
        output.contains("AB_BEFORE_CD: 'abb'"),
        "Should match ab+ with yytext='abb', got: {}",
        output
    );
    // Then "cdd" should be matched by the cd+ rule
    assert!(
        output.contains("CD: 'cdd'"),
        "Trailing context should be re-matched, got: {}",
        output
    );
}

#[test]
fn test_multiple_variable_trailing_context_rules() {
    // Test multiple rules with variable-length trailing context
    // This verifies that each rule correctly tracks its own main pattern end position
    // (regression test for bug where only the first rule's position was tracked)
    let lex_input = r#"
%option noinput nounput
%%
ab+/cd+     printf("RULE0_AB: '%s' len=%d\n", yytext, yyleng);
xy+/z+      printf("RULE1_XY: '%s' len=%d\n", yytext, yyleng);
cd+         printf("CD: '%s'\n", yytext);
z+          printf("Z: '%s'\n", yytext);
[ \t\n]+    /* skip */
.           printf("OTHER: '%c'\n", *yytext);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test both rules with their respective inputs
    // Input: "abbcdd xyyzz" - tests both var-TC rules in sequence
    let result = compile_and_run(&c_code, "abbcdd xyyzz\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // Rule 0: "abb" should be matched (main pattern ab+), followed by "cdd" (trailing context cd+)
    assert!(
        output.contains("RULE0_AB: 'abb' len=3"),
        "Rule 0 should match 'abb' with len=3, got: {}",
        output
    );
    // The trailing context "cdd" should then be matched by the cd+ rule
    assert!(
        output.contains("CD: 'cdd'"),
        "Trailing context 'cdd' should be re-matched by cd+ rule, got: {}",
        output
    );

    // Rule 1: "xyy" should be matched (main pattern xy+), followed by "zz" (trailing context z+)
    assert!(
        output.contains("RULE1_XY: 'xyy' len=3"),
        "Rule 1 should match 'xyy' with len=3, got: {}",
        output
    );
    // The trailing context "zz" should then be matched by the z+ rule
    assert!(
        output.contains("Z: 'zz'"),
        "Trailing context 'zz' should be re-matched by z+ rule, got: {}",
        output
    );
}

#[test]
fn test_reject_with_trailing_context() {
    // Test REJECT with trailing context
    // First rule matches "abc" with trailing context "/def", then REJECT
    // Second rule should then match the full string "abcdef"
    let lex_input = r#"
%option noinput nounput
%%
abc/def     { printf("TC_ABC: '%s' len=%d\n", yytext, yyleng); REJECT; }
abcdef      printf("FULL: '%s' len=%d\n", yytext, yyleng);
[a-z]+      printf("WORD: '%s'\n", yytext);
[ \t\n]+    /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test: "abcdef" - first rule matches abc/def (TC), REJECTs, then second matches abcdef
    let result = compile_and_run(&c_code, "abcdef\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // First rule should see yytext="abc" (len=3) due to trailing context
    assert!(
        output.contains("TC_ABC: 'abc' len=3"),
        "First rule should match with trailing context, got: {}",
        output
    );
    // After REJECT, second rule should see full "abcdef" (len=6)
    assert!(
        output.contains("FULL: 'abcdef' len=6"),
        "After REJECT, second rule should match full string, got: {}",
        output
    );
}

// Escape sequence tests - POSIX compliance

#[test]
fn test_escape_sequences_standard() {
    // Test standard POSIX escape sequences in patterns
    let lex_input = r#"
%option noinput nounput
%%
\t          printf("TAB\n");
\n          printf("NEWLINE\n");
\r          printf("CR\n");
\\          printf("BACKSLASH\n");
.           printf("CHAR: %c\n", yytext[0]);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test tab character
    let result = compile_and_run(&c_code, "\t");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    assert!(result.unwrap().contains("TAB"), "Tab should be recognized");

    // Test backslash character
    let result = compile_and_run(&c_code, "\\");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    assert!(
        result.unwrap().contains("BACKSLASH"),
        "Backslash should be recognized"
    );
}

#[test]
fn test_escape_sequences_in_character_class() {
    // Test escape sequences inside character classes
    let lex_input = r#"
%option noinput nounput
%%
[\t\n\r]+   printf("WHITESPACE: len=%d\n", yyleng);
[^\t\n\r]+  printf("NON_WS: '%s'\n", yytext);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test mixed whitespace and text
    let result = compile_and_run(&c_code, "hello\t\nworld\r\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("NON_WS: 'hello'"),
        "Should match hello, got: {}",
        output
    );
    assert!(
        output.contains("WHITESPACE:"),
        "Should match whitespace, got: {}",
        output
    );
}

#[test]
fn test_escape_sequences_octal() {
    // POSIX lex requires \NNN to be octal escapes (e.g., \101 = 'A').
    // Our lexfile parser translates \NNN octal escapes to \xNN hex escapes
    // before passing patterns to regex_syntax.
    let lex_input = r#"
%option noinput nounput
%%
\101        printf("OCTAL_A\n");
\102        printf("OCTAL_B\n");
\103        printf("OCTAL_C\n");
[A-Z]       printf("UPPERCASE: %s\n", yytext);
.|\n        /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "Lex should succeed with octal escapes");

    // Test that 'A' (octal 101) matches
    let result = compile_and_run(&c_code, "A");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("OCTAL_A"),
        "Should match 'A' with \\101: {}",
        output
    );

    // Test that 'B' (octal 102) matches
    let result = compile_and_run(&c_code, "B");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("OCTAL_B"),
        "Should match 'B' with \\102: {}",
        output
    );

    // Test that 'D' (octal 104, not defined) falls through to UPPERCASE
    let result = compile_and_run(&c_code, "D");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("UPPERCASE"),
        "Should match 'D' with UPPERCASE: {}",
        output
    );
}

#[test]
fn test_escape_sequences_octal_two_digit() {
    // Test 2-digit octal escapes
    // \12 = 10 decimal = newline, \11 = 9 decimal = tab
    let lex_input = r#"
%option noinput nounput
%%
\12         printf("NEWLINE\n");
\11         printf("TAB\n");
.           printf("OTHER: %s\n", yytext);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "Lex should succeed with 2-digit octal escapes");

    // Test that newline matches \12
    let result = compile_and_run(&c_code, "\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("NEWLINE"),
        "Should match newline with \\12: {}",
        output
    );

    // Test that tab matches \11
    let result = compile_and_run(&c_code, "\t");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("TAB"),
        "Should match tab with \\11: {}",
        output
    );
}

#[test]
fn test_escape_sequences_hex() {
    // Test hexadecimal escape sequences
    // \x41 = 'A' (65 in decimal)
    let lex_input = r#"
%option noinput nounput
%%
\x41        printf("HEX_A\n");
[A-Z]       printf("UPPERCASE: %s\n", yytext);
.|\n        /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // \x41 should match 'A'
    let result = compile_and_run(&c_code, "A");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // Either HEX_A or UPPERCASE should match (depending on rule priority)
    assert!(
        output.contains("HEX_A") || output.contains("UPPERCASE: A"),
        "Should match 'A' via hex or uppercase rule, got: {}",
        output
    );
}

#[test]
fn test_interval_expression_exact() {
    // Test {n} exact repetition
    let lex_input = r#"
%option noinput nounput
%%
[a-z]{3}      printf("EXACT3: %s\n", yytext);
[a-z]+        printf("WORD: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "ab abc abcd\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // "ab" doesn't match {3}, matches [a-z]+
    // "abc" matches {3}
    // "abcd" has 4 chars, {3} should take first 3, then 'd' matches [a-z]+
    assert!(
        output.contains("WORD: ab"),
        "Should match 'ab' as WORD: {}",
        output
    );
    assert!(
        output.contains("EXACT3: abc"),
        "Should match 'abc' as EXACT3: {}",
        output
    );
}

#[test]
fn test_interval_expression_range() {
    // Test {m,n} range repetition
    let lex_input = r#"
%option noinput nounput
%%
[a-z]{2,4}    printf("RANGE: %s\n", yytext);
[a-z]+        printf("WORD: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "a ab abc abcd abcde\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // "a" = 1 char, doesn't match {2,4}, matches [a-z]+
    // "ab" = 2 chars, matches {2,4}
    // "abc" = 3 chars, matches {2,4}
    // "abcd" = 4 chars, matches {2,4}
    // "abcde" = 5 chars, {2,4} takes 4, then 'e' matches [a-z]+
    assert!(
        output.contains("WORD: a"),
        "Should match 'a' as WORD: {}",
        output
    );
    assert!(
        output.contains("RANGE: ab"),
        "Should match 'ab' as RANGE: {}",
        output
    );
    assert!(
        output.contains("RANGE: abc"),
        "Should match 'abc' as RANGE: {}",
        output
    );
    assert!(
        output.contains("RANGE: abcd"),
        "Should match 'abcd' as RANGE: {}",
        output
    );
}

#[test]
fn test_interval_expression_unbounded() {
    // Test {m,} unbounded repetition
    let lex_input = r#"
%option noinput nounput
%%
[a-z]{3,}     printf("ATLEAST3: %s\n", yytext);
[a-z]+        printf("WORD: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "a ab abc abcd abcdefg\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    // "a" = 1 char, doesn't match {3,}, matches [a-z]+
    // "ab" = 2 chars, doesn't match {3,}, matches [a-z]+
    // "abc" = 3 chars, matches {3,}
    // "abcd" = 4 chars, matches {3,}
    // "abcdefg" = 7 chars, matches {3,}
    assert!(
        output.contains("WORD: a"),
        "Should match 'a' as WORD: {}",
        output
    );
    assert!(
        output.contains("WORD: ab"),
        "Should match 'ab' as WORD: {}",
        output
    );
    assert!(
        output.contains("ATLEAST3: abc"),
        "Should match 'abc' as ATLEAST3: {}",
        output
    );
    assert!(
        output.contains("ATLEAST3: abcd"),
        "Should match 'abcd' as ATLEAST3: {}",
        output
    );
    assert!(
        output.contains("ATLEAST3: abcdefg"),
        "Should match 'abcdefg' as ATLEAST3: {}",
        output
    );
}

#[test]
fn test_interval_expression_with_substitution() {
    // Test interval expressions combined with substitutions
    let lex_input = r#"
DIGIT    [0-9]
%option noinput nounput
%%
{DIGIT}{3}       printf("3DIGITS: %s\n", yytext);
{DIGIT}{1,2}     printf("1OR2DIGITS: %s\n", yytext);
{DIGIT}+         printf("DIGITS: %s\n", yytext);
[ \t\n]+         /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "1 12 123 1234\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("1OR2DIGITS: 1"),
        "Should match '1': {}",
        output
    );
    assert!(
        output.contains("1OR2DIGITS: 12"),
        "Should match '12': {}",
        output
    );
    assert!(
        output.contains("3DIGITS: 123"),
        "Should match '123': {}",
        output
    );
}

// ============================================================================
// POSIX Compliance Tests - Added for gap coverage
// ============================================================================

#[test]
fn test_default_action_echo() {
    // Test that unmatched characters are copied to output (default ECHO behavior)
    // Per POSIX: "A default rule shall be present that... copies matched input to the output"
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Input has letters (matched by rule) and digits (unmatched, should pass through via ECHO)
    let result = compile_and_run(&c_code, "abc123xyz\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // Words should be matched
    assert!(output.contains("WORD: abc"), "Should match 'abc'");
    assert!(output.contains("WORD: xyz"), "Should match 'xyz'");

    // Digits should pass through to output via default action
    assert!(
        output.contains("123"),
        "Unmatched chars '123' should appear in output via ECHO: {}",
        output
    );
}

#[test]
fn test_period_not_matching_newline() {
    // POSIX: "A <newline> shall not be matched by a period operator"
    let lex_input = r#"
%option noinput nounput
%%
.         printf("DOT: '%s'\n", yytext);
\n        printf("NEWLINE\n");
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Input: "ab\ncd\n" - dots should match 'a', 'b', 'c', 'd' but NOT newlines
    let result = compile_and_run(&c_code, "ab\ncd\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // Count DOT matches - should be exactly 4 (a, b, c, d)
    let dot_count = output.matches("DOT:").count();
    assert_eq!(
        dot_count, 4,
        "Should have exactly 4 DOT matches for 'a', 'b', 'c', 'd': {}",
        output
    );

    // Count NEWLINE matches - should be exactly 2
    let newline_count = output.matches("NEWLINE").count();
    assert_eq!(
        newline_count, 2,
        "Should have exactly 2 NEWLINE matches: {}",
        output
    );
}

#[test]
fn test_multiple_input_files() {
    // Test that multiple input files are concatenated
    let temp_dir = TempDir::new().unwrap();
    let lex_file1 = temp_dir.path().join("test1.l");
    let lex_file2 = temp_dir.path().join("test2.l");
    let output_file = temp_dir.path().join("lex.yy.c");

    // First file: definitions and start of rules
    fs::write(
        &lex_file1,
        r#"%{
#define TOKEN_WORD 1
%}
%option noinput nounput
%%
"#,
    )
    .unwrap();

    // Second file: rest of rules and user code
    fs::write(
        &lex_file2,
        r#"[a-z]+    return TOKEN_WORD;
[ \t\n]+  /* skip */
%%

int main() {
    while (yylex() != 0) {
        printf("TOKEN\n");
    }
    return 0;
}
"#,
    )
    .unwrap();

    // Run lex with both input files
    let output = Command::new(env!("CARGO_BIN_EXE_lex"))
        .args([
            lex_file1.to_str().unwrap(),
            lex_file2.to_str().unwrap(),
            "-o",
            output_file.to_str().unwrap(),
        ])
        .output()
        .expect("Failed to execute lex");

    assert!(
        output.status.success(),
        "lex failed with multiple input files: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Verify the output file was created and contains combined content
    let c_code = fs::read_to_string(&output_file).unwrap();
    assert!(
        c_code.contains("TOKEN_WORD"),
        "Should contain definition from first file"
    );
    assert!(
        c_code.contains("int yylex"),
        "Should contain generated yylex"
    );
}

#[test]
fn test_statistics_output() {
    // Test that -v outputs statistics
    let temp_dir = TempDir::new().unwrap();
    let lex_file = temp_dir.path().join("test.l");
    let output_file = temp_dir.path().join("lex.yy.c");

    fs::write(
        &lex_file,
        r#"%%
[a-z]+    printf("WORD\n");
[ \t\n]+  /* skip */
%%
"#,
    )
    .unwrap();

    // Run lex with -v for statistics
    let output = Command::new(env!("CARGO_BIN_EXE_lex"))
        .args([
            "-v",
            lex_file.to_str().unwrap(),
            "-o",
            output_file.to_str().unwrap(),
        ])
        .output()
        .expect("Failed to execute lex");

    assert!(output.status.success(), "lex failed with -v flag");

    // Statistics should be in stdout or stderr
    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );

    // Should contain some statistics information
    assert!(
        combined.contains("NFA") || combined.contains("DFA") || combined.contains("states"),
        "Statistics output should mention NFA/DFA/states: {}",
        combined
    );
}

/// Run lex with the given extra args and source; return combined stdout+stderr.
fn run_lex_capture(extra_args: &[&str], source: &str) -> (String, bool) {
    let temp_dir = TempDir::new().unwrap();
    let lex_file = temp_dir.path().join("test.l");
    let output_file = temp_dir.path().join("lex.yy.c");
    fs::write(&lex_file, source).unwrap();

    let mut args: Vec<&str> = extra_args.to_vec();
    let lex_path = lex_file.to_str().unwrap().to_string();
    let out_path = output_file.to_str().unwrap().to_string();
    args.extend_from_slice(&[lex_path.as_str(), "-o", out_path.as_str()]);

    let output = Command::new(env!("CARGO_BIN_EXE_lex"))
        // Pin the C locale so gettext-routed diagnostics render in English
        // regardless of the host locale / installed message catalogs.
        .env("LC_ALL", "C")
        .args(&args)
        .output()
        .expect("Failed to execute lex");
    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    (combined, output.status.success())
}

#[test]
fn test_table_size_decl_triggers_stats() {
    // POSIX: statistics may be generated when table sizes are declared with a
    // '%' operator, even without -v (as long as -n is not given).
    let source = "%n 600\n%a 1000\n%%\n[a-z]+    printf(\"W\\n\");\n%%\n";
    let (combined, ok) = run_lex_capture(&[], source);
    assert!(ok, "lex should succeed");
    assert!(
        combined.contains("declared table sizes"),
        "table-size declarations must trigger stats without -v: {}",
        combined
    );
    assert!(
        combined.contains("advisory only"),
        "stats must document that table sizes are advisory (dynamic allocation): {}",
        combined
    );
}

#[test]
fn test_table_size_stats_suppressed_by_n() {
    // -n suppresses the statistics even when table sizes are declared.
    let source = "%n 600\n%%\n[a-z]+    printf(\"W\\n\");\n%%\n";
    let (combined, ok) = run_lex_capture(&["-n"], source);
    assert!(ok, "lex should succeed");
    assert!(
        !combined.contains("declared table sizes"),
        "-n must suppress table-size stats: {}",
        combined
    );
}

#[test]
fn test_n_and_v_are_mutually_exclusive() {
    // POSIX SYNOPSIS `lex [-t] [-n|-v]`: -n and -v cannot be combined.
    let (combined, ok) = run_lex_capture(&["-n", "-v"], "%%\n[a-z]+ ;\n%%\n");
    assert!(!ok, "lex should reject -n together with -v");
    assert!(
        combined.contains("cannot be used with") || combined.to_lowercase().contains("conflict"),
        "combining -n and -v should report a conflict: {}",
        combined
    );
}

#[test]
fn test_no_output_written_chatter() {
    // #L13: lex must not print a non-POSIX "Output written to ..." notice.
    let (combined, ok) = run_lex_capture(&[], "%%\n[a-z]+ ;\n%%\n");
    assert!(ok, "lex should succeed");
    assert!(
        !combined.contains("Output written"),
        "lex must be silent on success (no 'Output written' chatter): {}",
        combined
    );
}

#[test]
fn test_outfile_option_hidden_from_help() {
    // #L8: -o/--outfile is a non-POSIX extension and must not appear in --help,
    // though it remains functional.
    let output = Command::new(env!("CARGO_BIN_EXE_lex"))
        .arg("--help")
        .output()
        .expect("Failed to execute lex");
    let help = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        !help.contains("--outfile") && !help.contains("outfile"),
        "-o/--outfile must be hidden from --help: {}",
        help
    );
}

#[test]
fn test_no_stats_without_verbose_or_table_sizes() {
    // No -v and no table-size declarations => no statistics emitted.
    let source = "%%\n[a-z]+    printf(\"W\\n\");\n%%\n";
    let (combined, ok) = run_lex_capture(&[], source);
    assert!(ok, "lex should succeed");
    assert!(
        !combined.contains("NFA states") && !combined.contains("declared table sizes"),
        "no stats should be emitted without -v or %-declared table sizes: {}",
        combined
    );
}

#[test]
fn test_nul_escape_in_pattern_warns() {
    // POSIX lex, Regular Expressions in lex: a NUL in a pattern is undefined
    // behavior. lex should warn (non-fatally) for \0, \x00, \000, etc.
    for pat in ["\\0", "\\x00", "\\000"] {
        let source = format!("%%\n{}    printf(\"X\\n\");\n%%\n", pat);
        let (combined, _ok) = run_lex_capture(&[], &source);
        assert!(
            combined.contains("NUL"),
            "pattern {:?} should warn about NUL: {}",
            pat,
            combined
        );
    }
}

#[test]
fn test_trigraph_in_code_block_warns() {
    // POSIX lex, EXTENDED DESCRIPTION: C code in the input shall not contain
    // trigraphs.
    let source = "%{\nint x = 1 ??! 2;\n%}\n%%\n[a-z]+ ;\n%%\n";
    let (combined, _ok) = run_lex_capture(&[], source);
    assert!(
        combined.contains("trigraph"),
        "a trigraph in a %{{ %}} block should warn: {}",
        combined
    );
}

#[test]
fn test_clean_program_no_pattern_warnings() {
    // A clean program triggers none of the pattern diagnostics: NUL, trigraph,
    // or non-ASCII. The high-byte escapes are here because they are the
    // false-positive risk for the non-ASCII check -- they name bytes 0x80..0xff
    // and are legal.
    let source = concat!(
        "%{\nint x = 1;\n%}\n%%\n",
        "[a-z]+    printf(\"W\\n\");\n",
        "\\377      printf(\"H\\n\");\n",
        "\\xff      printf(\"I\\n\");\n",
        "\\x80      printf(\"J\\n\");\n",
        "%%\n"
    );
    let (combined, ok) = run_lex_capture(&[], source);
    assert!(ok, "lex should succeed: {combined}");
    assert!(
        !combined.contains("NUL")
            && !combined.contains("trigraph")
            && !combined.contains("non-ASCII"),
        "clean program must not emit pattern warnings: {}",
        combined
    );
}

#[test]
fn test_eof_rule_with_start_condition() {
    // #L10: a <STATE><<EOF>> rule fires only when the scanner is in that start
    // condition; EOF in another condition falls through to yywrap().
    let lex_input = r#"%option noinput nounput
%x S
%%
a            BEGIN(S);
<S><<EOF>>   { printf("EOF_IN_S\n"); return 0; }
.|\n         /* ignore */
%%

int main(void) {
    yylex();
    return 0;
}
"#;
    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Reading 'a' enters state S; EOF there triggers the conditioned rule.
    let in_s = compile_and_run(&c_code, "a").expect("compile/run in S");
    assert!(
        in_s.contains("EOF_IN_S"),
        "<S><<EOF>> should fire at EOF in state S: {}",
        in_s
    );

    // Staying in INITIAL (never reading 'a'), EOF must NOT trigger it.
    let in_initial = compile_and_run(&c_code, "b").expect("compile/run in INITIAL");
    assert!(
        !in_initial.contains("EOF_IN_S"),
        "<S><<EOF>> must not fire in INITIAL: {}",
        in_initial
    );
}

#[test]
fn test_diagnostics_render_under_gettext() {
    // #L5: diagnostics are routed through gettext(); under the C/POSIX locale
    // gettext is the identity function, so the English text renders verbatim.
    let temp_dir = TempDir::new().unwrap();
    let lex_file = temp_dir.path().join("test.l");
    let out = temp_dir.path().join("lex.yy.c");
    fs::write(&lex_file, "%option frobnicate\n%%\n[a-z]+ ;\n%%\n").unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_lex"))
        .env("LC_ALL", "C")
        .args([lex_file.to_str().unwrap(), "-o", out.to_str().unwrap()])
        .output()
        .expect("Failed to execute lex");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("unknown %option"),
        "gettext-routed diagnostic must render verbatim under the C locale: {}",
        stderr
    );
}

#[test]
fn test_echo_macro() {
    // Test explicit ECHO macro usage
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+    ECHO;
[0-9]+    printf("NUM: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // ECHO should write matched text to output
    let result = compile_and_run(&c_code, "hello 123\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // "hello" should be echoed directly
    assert!(
        output.contains("hello"),
        "ECHO should output 'hello': {}",
        output
    );
    // "123" should be printed with NUM prefix
    assert!(
        output.contains("NUM: 123"),
        "Should print NUM: 123: {}",
        output
    );
}

#[test]
fn test_default_main_and_yywrap_are_suppressible() {
    // #L1/#L14: POSIX lex, Actions in lex, says yywrap() and main() belong to
    // the lex library so a conforming application can redefine them. We still
    // emit defaults (the generated yylex() calls yywrap() on every EOF path),
    // but each must be individually suppressible so an application supplying
    // its own definitions in a SEPARATE translation unit does not hit duplicate
    // symbols. Before, `main` was guarded by the misnamed YY_SKIP_YYWRAP and
    // `yywrap` had no escape hatch at all.
    let lex_input = r#"
%%
[a-z]+  { return 1; }
.|\n    { }
%%
"#;
    let (c_code, ok) = run_lex(lex_input);
    assert!(ok, "lex failed: {}", c_code);
    assert!(
        c_code.contains("#ifndef YY_NO_DEFAULT_YYWRAP"),
        "yywrap must be guarded by its own macro"
    );
    assert!(
        c_code.contains("#ifndef YY_NO_DEFAULT_MAIN"),
        "main must be guarded by its own macro"
    );
    assert!(
        !c_code.contains("YY_SKIP_YYWRAP"),
        "the misnamed guard must be gone"
    );

    // Link the scanner against a second TU providing both symbols. Without the
    // macros this fails with duplicate definitions; with them it must link.
    let temp_dir = TempDir::new().unwrap();
    let c_file = temp_dir.path().join("lexer.c");
    let app_file = temp_dir.path().join("app.c");
    let exe_file = crate::exe_path(temp_dir.path(), "app");
    fs::write(&c_file, &c_code).unwrap();
    fs::write(
        &app_file,
        r#"
#include <stdio.h>
int yylex(void);
int yywrap(void) { return 1; }
int main(void) { while (yylex() != 0) {} printf("app-main\n"); return 0; }
"#,
    )
    .unwrap();

    let compile = crate::c_compiler()
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-DYY_NO_DEFAULT_MAIN",
            "-DYY_NO_DEFAULT_YYWRAP",
            "-o",
            exe_file.to_str().unwrap(),
            c_file.to_str().unwrap(),
            app_file.to_str().unwrap(),
            "-lm",
        ])
        .output()
        .expect("Failed to compile");
    assert!(
        compile.status.success(),
        "user-supplied main/yywrap in a separate TU must link cleanly: {}",
        String::from_utf8_lossy(&compile.stderr)
    );

    let run = Command::new(&exe_file)
        .stdin(std::process::Stdio::null())
        .output()
        .expect("Failed to run");
    assert!(
        crate::program_text(&run.stdout).contains("app-main"),
        "the application's main must be the one that runs"
    );
}

#[test]
fn test_yywrap_custom() {
    // Test custom yywrap that processes multiple inputs
    let lex_input = r#"
%{
static int wrap_count = 0;
%}
%option noinput nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int yywrap(void) {
    wrap_count++;
    if (wrap_count == 1) {
        // Simulate switching to new input by returning 0
        // In a real implementation, we'd set yyin to a new file
        return 1;  // For this test, just return 1 to stop
    }
    return 1;
}

int main() {
    yylex();
    printf("WRAP_COUNT: %d\n", wrap_count);
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "hello world\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // Should have processed words
    assert!(output.contains("WORD: hello"), "Should match 'hello'");
    assert!(output.contains("WORD: world"), "Should match 'world'");
    // yywrap should have been called at EOF
    assert!(
        output.contains("WRAP_COUNT: 1"),
        "yywrap should be called once at EOF: {}",
        output
    );
}

#[test]
fn test_yyin_yyout_redirect() {
    // Test setting yyin and yyout to different files
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+    fprintf(yyout, "WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main(int argc, char *argv[]) {
    FILE *out = tmpfile();
    if (out) {
        yyout = out;
        yylex();
        rewind(out);
        // Read and print the temporary output
        char buf[256];
        while (fgets(buf, sizeof(buf), out)) {
            printf("%s", buf);
        }
        fclose(out);
    }
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "hello world\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // Output should contain words that were written to yyout then read back
    assert!(
        output.contains("WORD: hello"),
        "Should output 'hello' via yyout: {}",
        output
    );
    assert!(
        output.contains("WORD: world"),
        "Should output 'world' via yyout: {}",
        output
    );
}

#[test]
fn test_quoted_pattern_with_spaces() {
    // Test patterns with quoted strings containing spaces
    let lex_input = r#"
%option noinput nounput
%%
"hello world"    printf("PHRASE\n");
" "              printf("SPACE\n");
[a-z]+           printf("WORD: %s\n", yytext);
\n               /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test matching "hello world" as a phrase
    let result = compile_and_run(&c_code, "hello world foo\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    assert!(
        output.contains("PHRASE"),
        "Should match 'hello world' as phrase: {}",
        output
    );
    // After matching "hello world", remaining " foo" should have space then word
    assert!(output.contains("SPACE"), "Should match space: {}", output);
    assert!(
        output.contains("WORD: foo"),
        "Should match 'foo': {}",
        output
    );
}

#[test]
fn test_fall_through_action_runtime() {
    // Test | (fall-through) action at runtime
    let lex_input = r#"
%option noinput nounput
%%
abc       |
def       |
ghi       printf("MATCHED: %s\n", yytext);
[a-z]+    printf("OTHER: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "abc def ghi xyz\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // All three patterns should use the same action (MATCHED:)
    assert!(
        output.contains("MATCHED: abc"),
        "abc should fall through: {}",
        output
    );
    assert!(
        output.contains("MATCHED: def"),
        "def should fall through: {}",
        output
    );
    assert!(
        output.contains("MATCHED: ghi"),
        "ghi should use action: {}",
        output
    );
    // xyz doesn't match the fall-through patterns
    assert!(
        output.contains("OTHER: xyz"),
        "xyz should match OTHER: {}",
        output
    );
}

#[test]
fn test_yytext_external_access() {
    // Test that yytext is accessible from external functions
    let lex_input = r#"
%{
extern char *yytext;
void print_word(void) {
    printf("EXTERNAL: %s\n", yytext);
}
%}
%option noinput nounput
%%
[a-z]+    print_word();
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    let result = compile_and_run(&c_code, "hello world\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    // External function should be able to access yytext
    assert!(
        output.contains("EXTERNAL: hello"),
        "External function should access yytext: {}",
        output
    );
    assert!(
        output.contains("EXTERNAL: world"),
        "External function should access yytext: {}",
        output
    );
}

#[test]
fn test_blank_line_in_definitions() {
    // Test that lines beginning with blank in definitions go to external definitions
    let lex_input = r#"
%{
#include <string.h>
%}
%option noinput nounput
 /* This line starts with a space - should go to external defs */
 static int counter = 0;

WORD    [a-z]+
%%
{WORD}    { counter++; printf("WORD %d: %s\n", counter, yytext); }
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // The counter variable should be in the generated code
    assert!(
        c_code.contains("static int counter"),
        "Line with leading blank should be in external defs: {}",
        &c_code[..500]
    );

    let result = compile_and_run(&c_code, "one two three\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();

    assert!(output.contains("WORD 1: one"), "Should count words");
    assert!(output.contains("WORD 2: two"), "Should count words");
    assert!(output.contains("WORD 3: three"), "Should count words");
}

#[test]
fn test_missing_action_error() {
    // Test that missing action produces an error
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);

    // Should fail because first rule has no action
    assert!(
        !success,
        "lex should fail with missing action, but got: {}",
        c_code
    );
    assert!(
        c_code.contains("missing action") || c_code.contains("error"),
        "Error message should mention missing action: {}",
        c_code
    );
}

// ============================================================================
// POSIX Bracket Expression Tests
// ============================================================================

#[test]
fn test_posix_character_class_alpha() {
    // Test POSIX [:alpha:] character class
    let lex_input = r#"
%option noinput nounput
%%
[[:alpha:]]+    printf("ALPHA: %s\n", yytext);
[[:digit:]]+    printf("DIGIT: %s\n", yytext);
[ \t\n]+        /* skip whitespace */
.               printf("OTHER: %s\n", yytext);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed with [[:alpha:]]: {}", c_code);

    let result = compile_and_run(&c_code, "Hello123World\n").unwrap();
    assert!(
        result.contains("ALPHA: Hello"),
        "Should match alpha: {}",
        result
    );
    assert!(
        result.contains("DIGIT: 123"),
        "Should match digits: {}",
        result
    );
    assert!(
        result.contains("ALPHA: World"),
        "Should match alpha: {}",
        result
    );
}

#[test]
fn test_posix_character_class_all() {
    // Test all 12 required POSIX character classes compile correctly
    let test_cases = vec![
        ("[[:alnum:]]", "alphanumeric"),
        ("[[:alpha:]]", "alphabetic"),
        ("[[:blank:]]", "blank"),
        ("[[:cntrl:]]", "control"),
        ("[[:digit:]]", "digit"),
        ("[[:graph:]]", "graphical"),
        ("[[:lower:]]", "lowercase"),
        ("[[:print:]]", "printable"),
        ("[[:punct:]]", "punctuation"),
        ("[[:space:]]", "whitespace"),
        ("[[:upper:]]", "uppercase"),
        ("[[:xdigit:]]", "hex digit"),
    ];

    for (class, desc) in test_cases {
        let lex_input = format!(
            r#"
%%
{}+    printf("MATCH\n", yytext);
.|\n   /* skip */
%%

int main() {{ yylex(); return 0; }}
"#,
            class
        );

        let (c_code, success) = run_lex(&lex_input);
        assert!(success, "lex failed with {} ({}): {}", class, desc, c_code);
    }
}

#[test]
fn test_posix_character_class_mixed() {
    // Test POSIX class mixed with other bracket content (C identifier pattern)
    let lex_input = r#"
%option noinput nounput
%%
[[:alpha:]_][[:alnum:]_]*    printf("IDENT: %s\n", yytext);
[ \t\n]+                     /* skip whitespace */
.                            /* skip other */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed with mixed POSIX class: {}", c_code);

    let result = compile_and_run(&c_code, "_foo bar123 42\n").unwrap();
    assert!(
        result.contains("IDENT: _foo"),
        "Should match _foo: {}",
        result
    );
    assert!(
        result.contains("IDENT: bar123"),
        "Should match bar123: {}",
        result
    );
    // "42" should NOT match since it starts with a digit
    assert!(
        !result.contains("IDENT: 42"),
        "Should not match 42: {}",
        result
    );
}

#[test]
fn test_negated_posix_class() {
    // Test negated POSIX class [^[:alpha:]]
    let lex_input = r#"
%option noinput nounput
%%
[^[:alpha:]\n]+    printf("NON_ALPHA: %s\n", yytext);
[[:alpha:]]+       printf("ALPHA: %s\n", yytext);
\n                 /* skip newline */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed with negated POSIX class: {}", c_code);

    let result = compile_and_run(&c_code, "123abc456\n").unwrap();
    assert!(
        result.contains("NON_ALPHA: 123"),
        "Should match non-alpha: {}",
        result
    );
    assert!(
        result.contains("ALPHA: abc"),
        "Should match alpha: {}",
        result
    );
    assert!(
        result.contains("NON_ALPHA: 456"),
        "Should match non-alpha: {}",
        result
    );
}

#[test]
fn test_equivalence_class_basic() {
    // Test equivalence class [=c=]
    // In POSIX locale, [=a=] is equivalent to just [a]
    let lex_input = r#"
%option noinput nounput
%%
[[=a=]]+    printf("EQUIV_A: %s\n", yytext);
[b-z]+      printf("OTHER: %s\n", yytext);
[ \t\n]+    /* skip whitespace */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed with equivalence class: {}", c_code);

    let result = compile_and_run(&c_code, "aaa bbb\n").unwrap();
    assert!(
        result.contains("EQUIV_A: aaa"),
        "Should match 'aaa': {}",
        result
    );
    assert!(
        result.contains("OTHER: bbb"),
        "Should match 'bbb': {}",
        result
    );
}

#[test]
fn test_equivalence_class_in_mixed_bracket() {
    // Test equivalence class mixed with other bracket content
    let lex_input = r#"
%option noinput nounput
%%
[abc[=d=]ef]+    printf("MATCH: %s\n", yytext);
[g-z]+           printf("OTHER: %s\n", yytext);
[ \t\n]+         /* skip whitespace */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(
        success,
        "lex failed with mixed equivalence class: {}",
        c_code
    );

    let result = compile_and_run(&c_code, "abcdef ghij\n").unwrap();
    assert!(
        result.contains("MATCH: abcdef"),
        "Should match 'abcdef': {}",
        result
    );
    assert!(
        result.contains("OTHER: ghij"),
        "Should match 'ghij': {}",
        result
    );
}

#[test]
fn test_collating_element_basic() {
    // Test single-character collating element [.c.]
    // In POSIX locale, [.a.] is equivalent to just [a]
    let lex_input = r#"
%option noinput nounput
%%
[[.a.]]+    printf("COLLATE_A: %s\n", yytext);
[b-z]+      printf("OTHER: %s\n", yytext);
[ \t\n]+    /* skip whitespace */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed with collating element: {}", c_code);

    let result = compile_and_run(&c_code, "aaa bbb\n").unwrap();
    assert!(
        result.contains("COLLATE_A: aaa"),
        "Should match 'aaa': {}",
        result
    );
    assert!(
        result.contains("OTHER: bbb"),
        "Should match 'bbb': {}",
        result
    );
}

#[test]
fn test_collating_element_special_char() {
    // Test collating element with special character that needs escaping
    // [.^.] should match literal ^
    let lex_input = r#"
%option noinput nounput
%%
[[.^.]]+    printf("CARET: %s\n", yytext);
[a-z]+      printf("WORD: %s\n", yytext);
[ \t\n]+    /* skip whitespace */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(
        success,
        "lex failed with collating element [.^.]: {}",
        c_code
    );

    let result = compile_and_run(&c_code, "^^^ abc\n").unwrap();
    assert!(
        result.contains("CARET: ^^^"),
        "Should match '^^^': {}",
        result
    );
    assert!(
        result.contains("WORD: abc"),
        "Should match 'abc': {}",
        result
    );
}

#[test]
fn test_collating_element_dash() {
    // Test collating element with dash [.-.]
    // Dash is special in bracket expressions (range operator)
    // [a[.-.]z]+ matches 'a', '-', or 'z' (dash via collating element)
    let lex_input = r#"
%option noinput nounput
%%
[a[.-.]z]+    printf("MATCH: %s\n", yytext);
[b-y]+        printf("OTHER: %s\n", yytext);
[ \t\n]+      /* skip whitespace */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(
        success,
        "lex failed with collating element [.-.]: {}",
        c_code
    );

    // Input "a-z" should match as a single token since all chars are in [a-z] (with - from [.-.])
    let result = compile_and_run(&c_code, "a-z bbb\n").unwrap();
    assert!(
        result.contains("MATCH: a-z"),
        "Should match 'a-z': {}",
        result
    );
    assert!(
        result.contains("OTHER: bbb"),
        "Should match 'bbb': {}",
        result
    );
}

#[test]
fn test_escaped_quote_inside_quoted_string() {
    // Test escaped quotes inside quoted strings: \" means literal quote
    // This is the fix for patterns like "\"" to match a literal double-quote character
    let lex_input = r#"
%option noinput nounput
%%
"\""          printf("QUOTE\n");
"say \"hi\""  printf("PHRASE\n");
[a-z]+        printf("WORD: %s\n", yytext);
[ \t\n]+      /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code: {}", c_code);

    // Test matching a single double-quote character
    let result = compile_and_run(&c_code, "\" hello\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(
        output.contains("QUOTE"),
        "Should match literal quote: {}",
        output
    );
    assert!(
        output.contains("WORD: hello"),
        "Should match 'hello': {}",
        output
    );

    // Test matching a phrase with embedded quotes
    let result2 = compile_and_run(&c_code, "say \"hi\"\n");
    assert!(result2.is_ok(), "Failed to compile/run: {:?}", result2);
    let output2 = result2.unwrap();
    assert!(
        output2.contains("PHRASE"),
        "Should match phrase with quotes: {}",
        output2
    );
}

// ============================================================================
// %option noinput nounput Tests (GNU flex compatibility)
// ============================================================================

#[test]
fn test_option_noinput_suppresses_input_function() {
    // Test that %option noinput suppresses generation of input() function
    // Note: This test only verifies code generation, not runtime behavior,
    // because unput() is still generated and unused, causing -Werror failure.
    let lex_input = r#"
%option noinput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code: {}", c_code);

    // Verify that input() function is NOT generated
    assert!(
        !c_code.contains("int input(void)"),
        "input() function should NOT be generated with %option noinput"
    );

    // Verify that unput() function IS still generated (noinput doesn't affect it)
    assert!(
        c_code.contains("int unput(int c)"),
        "unput() function should still be generated"
    );
}

#[test]
fn test_option_nounput_suppresses_unput_function() {
    // Test that %option nounput suppresses generation of unput() function
    // Note: This test only verifies code generation, not runtime behavior,
    // because input() is still generated and unused, causing -Werror failure.
    let lex_input = r#"
%option nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code: {}", c_code);

    // Verify that unput() function is NOT generated
    assert!(
        !c_code.contains("int unput(int c)"),
        "unput() function should NOT be generated with %option nounput"
    );

    // Verify that input() function IS still generated (nounput doesn't affect it)
    assert!(
        c_code.contains("int input(void)"),
        "input() function should still be generated"
    );
}

#[test]
fn test_option_noinput_nounput_combined() {
    // Test that both %option noinput nounput on same line works
    let lex_input = r#"
%option noinput nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code: {}", c_code);

    // Verify that NEITHER function is generated
    assert!(
        !c_code.contains("int input(void)"),
        "input() function should NOT be generated"
    );
    assert!(
        !c_code.contains("int unput(int c)"),
        "unput() function should NOT be generated"
    );

    // Code should still compile and run
    let result = compile_and_run(&c_code, "hello world\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(output.contains("WORD: hello"), "Should match 'hello'");
    assert!(output.contains("WORD: world"), "Should match 'world'");
}

#[test]
fn test_option_noinput_nounput_separate_lines() {
    // Test that %option on separate lines works
    let lex_input = r#"
%option noinput
%option nounput
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code: {}", c_code);

    // Verify that NEITHER function is generated
    assert!(
        !c_code.contains("int input(void)"),
        "input() function should NOT be generated"
    );
    assert!(
        !c_code.contains("int unput(int c)"),
        "unput() function should NOT be generated"
    );

    // Code should still compile and run
    let result = compile_and_run(&c_code, "hello world\n");
    assert!(result.is_ok(), "Failed to compile/run: {:?}", result);
    let output = result.unwrap();
    assert!(output.contains("WORD: hello"), "Should match 'hello'");
}

#[test]
fn test_option_default_generates_both_functions() {
    // Test that by default (no %option), both input() and unput() are generated
    let lex_input = r#"
%%
[a-z]+    printf("WORD: %s\n", yytext);
[ \t\n]+  /* skip */
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code: {}", c_code);

    // Verify that BOTH functions are generated by default
    assert!(
        c_code.contains("int input(void)"),
        "input() function should be generated by default"
    );
    assert!(
        c_code.contains("int unput(int c)"),
        "unput() function should be generated by default"
    );
}

#[test]
fn test_exclusive_start_condition_backtracking() {
    // Test that YYMARKER is NOT updated for rules invalid in exclusive start conditions.
    // Bug: Previously, YYMARKER was set unconditionally at accepting states, causing
    // incorrect backtracking when the accepting rule was invalid for the current
    // start condition.
    //
    // Scenario:
    // 1. In exclusive state STRING, scan input that matches a pattern only valid in INITIAL
    // 2. The DFA should NOT set YYMARKER for that invalid rule
    // 3. Correct behavior: fall through to valid rules or default action
    let lex_input = r#"
%x STRING
%option noinput nounput
%%
\"              { printf("BEGIN_STRING\n"); BEGIN(STRING); }
<STRING>\"      { printf("END_STRING\n"); BEGIN(INITIAL); }
<STRING>[^\"\n]+  printf("STRING_CONTENT: %s\n", yytext);
<STRING>\n      { printf("UNTERMINATED_STRING\n"); BEGIN(INITIAL); }
hello           printf("KEYWORD_HELLO\n");
[a-z]+          printf("WORD: %s\n", yytext);
[ \t\n]+        /* skip */
.               printf("OTHER: %s\n", yytext);
%%

int main() {
    yylex();
    return 0;
}
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed to generate C code");

    // Test 1: Basic string parsing works
    let result = compile_and_run(&c_code, "\"test string\"\n").unwrap();
    assert!(result.contains("BEGIN_STRING"), "Should start string");
    assert!(
        result.contains("STRING_CONTENT: test string"),
        "Should capture content"
    );
    assert!(result.contains("END_STRING"), "Should end string");

    // Test 2: Keywords work outside strings
    let result = compile_and_run(&c_code, "hello world\n").unwrap();
    assert!(
        result.contains("KEYWORD_HELLO"),
        "Should match hello keyword"
    );
    assert!(result.contains("WORD: world"), "Should match word");

    // Test 3: Critical test - input inside string that would match INITIAL-only rules
    // The "hello" inside the string should NOT trigger KEYWORD_HELLO (invalid in STRING)
    // and should be captured as STRING_CONTENT
    let result = compile_and_run(&c_code, "\"hello world\"\n").unwrap();
    assert!(result.contains("BEGIN_STRING"), "Should start string");
    assert!(
        result.contains("STRING_CONTENT: hello world"),
        "Content with 'hello' should be captured as string content, not keyword"
    );
    assert!(
        !result.contains("KEYWORD_HELLO"),
        "hello inside string should NOT match INITIAL-only rule"
    );
    assert!(result.contains("END_STRING"), "Should end string");
}

// ---------------------------------------------------------------------------
// Pattern scanning: byte offsets and bracket-expression context
// ---------------------------------------------------------------------------

// These three began as regression tests for a char-index/byte-offset defect:
// find_ere_end() counted characters while parse_rule() sliced bytes, so any
// non-ASCII byte in a pattern split the rule at a non-char-boundary, panicking
// or emitting the rest of the rule line into lex.yy.c as C. A non-ASCII pattern
// is now refused outright, since the byte-alphabet scanner could never match one
// -- but the refusal happens *after* find_ere_end() and the byte slice, so a
// return of that defect still shows up here as a panic rather than a diagnostic.

#[test]
fn test_multibyte_pattern_is_refused_cleanly() {
    let lex_input = "%option noinput nounput\n%%\n\u{e9}  { printf(\"E\"); }\n.|\\n  { }\n%%\n";

    let (combined, success) = run_lex_capture(&[], lex_input);
    assert!(!success, "a non-ASCII pattern must be refused: {combined}");
    assert!(
        combined.contains("non-ASCII"),
        "the refusal must name the problem, not fail on a byte boundary: {combined}"
    );
}

#[test]
fn test_multibyte_quoted_pattern_is_refused_cleanly() {
    let lex_input =
        "%option noinput nounput\n%%\n\"caf\u{e9}\"  { printf(\"C\"); }\n.|\\n  { }\n%%\n";

    let (combined, success) = run_lex_capture(&[], lex_input);
    assert!(
        !success,
        "a quoted non-ASCII pattern must be refused: {combined}"
    );
    assert!(
        combined.contains("non-ASCII"),
        "the refusal must name the problem: {combined}"
    );
}

#[test]
fn test_multibyte_before_trailing_context_slash_is_refused_cleanly() {
    // find_trailing_context_slash() had the same char-index/byte-index defect.
    let lex_input = "%option noinput nounput\n%%\n\u{e9}/x  { printf(\"T\"); }\n.|\\n  { }\n%%\n";

    let (combined, success) = run_lex_capture(&[], lex_input);
    assert!(
        !success,
        "non-ASCII before a trailing-context slash must be refused: {combined}"
    );
    assert!(
        combined.contains("non-ASCII"),
        "the refusal must name the problem: {combined}"
    );
}

#[test]
fn test_brace_inside_bracket_expression() {
    // translate_ere() tracked quotes and braces but not bracket expressions, so
    // "[{}]" was read as a reference to a substitution named "{}".
    let lex_input = r#"%option noinput nounput
%%
[{}]    { printf("B"); }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex rejected [{{}}]: {}", c_code);

    let result = compile_and_run(&c_code, "{}").unwrap();
    assert_eq!(result, "BB", "both braces should match the class");
}

#[test]
fn test_quote_inside_bracket_expression() {
    // Likewise "[\"]" opened a quoted string, swallowed the ']' and left "[]".
    let lex_input = r#"%option noinput nounput
%%
["]     { printf("Q"); }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex rejected [\"]: {}", c_code);

    let result = compile_and_run(&c_code, "\"").unwrap();
    assert_eq!(result, "Q", "the quote character should match the class");
}

#[test]
fn test_posix_class_inside_brackets_with_interval() {
    // A POSIX class must be copied whole so its closing ']' does not end the
    // enclosing bracket expression and expose a following interval.
    let lex_input = r#"%option noinput nounput
%%
[[:alpha:]]{2}  { printf("A"); }
.|\n            { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex rejected [[:alpha:]]{{2}}: {}", c_code);

    let result = compile_and_run(&c_code, "ab").unwrap();
    assert_eq!(result, "A");
}

// ---------------------------------------------------------------------------
// Fixed-length analysis, equivalence-class counting, NFA size, stats gating
// ---------------------------------------------------------------------------

/// Compile `c_code` and run it against `input`, giving up after `secs`.
///
/// `compile_and_run` waits forever and discards the exit status, so it cannot
/// witness a scanner that hangs or dies. Returns `Err` describing the failure.
fn compile_and_run_bounded(c_code: &str, input: &str, secs: u64) -> Result<String, String> {
    use std::io::Read;
    use std::process::Stdio;

    let temp_dir = TempDir::new().unwrap();
    let c_file = temp_dir.path().join("lexer.c");
    let exe_file = crate::exe_path(temp_dir.path(), "lexer");
    let input_file = temp_dir.path().join("input.txt");
    let out_file = temp_dir.path().join("out.txt");

    fs::write(&c_file, c_code).unwrap();
    fs::write(&input_file, input).unwrap();

    let compile = crate::c_compiler()
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_file.to_str().unwrap(),
            c_file.to_str().unwrap(),
            "-lm",
        ])
        .output()
        .expect("Failed to compile");
    if !compile.status.success() {
        return Err(format!(
            "Compilation failed: {}",
            String::from_utf8_lossy(&compile.stderr)
        ));
    }

    let mut child = Command::new(&exe_file)
        .stdin(Stdio::from(fs::File::open(&input_file).unwrap()))
        .stdout(Stdio::from(fs::File::create(&out_file).unwrap()))
        .stderr(Stdio::null())
        .spawn()
        .expect("Failed to run lexer");

    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(secs);
    loop {
        match child.try_wait().expect("try_wait failed") {
            Some(status) => {
                if !status.success() {
                    return Err(format!("scanner exited with {}", status));
                }
                break;
            }
            None => {
                if std::time::Instant::now() >= deadline {
                    let _ = child.kill();
                    let _ = child.wait();
                    return Err(format!("scanner did not terminate within {}s", secs));
                }
                std::thread::sleep(std::time::Duration::from_millis(20));
            }
        }
    }

    let mut out = String::new();
    fs::File::open(&out_file)
        .unwrap()
        .read_to_string(&mut out)
        .unwrap();
    Ok(out)
}

#[test]
fn test_star_main_pattern_with_trailing_context_terminates() {
    // compute_fixed_length() compared rep.min against rep.max.unwrap_or(0), so
    // an unbounded `x*` (min 0, max None) was reported as a *fixed* length of
    // zero. The scanner then rewound to the token start and made no progress.
    let lex_input = r#"%option noinput nounput
%%
x*/xy   { printf("[%s]", yytext); }
.|\n    { printf("(%s)", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result =
        compile_and_run_bounded(&c_code, "xxxy", 10).expect("scanner must terminate on x*/xy");
    assert!(
        !result.is_empty(),
        "scanner produced no output for x*/xy on xxxy"
    );
}

#[test]
fn test_all_distinct_equivalence_classes_are_counted() {
    // The class counter was a u8 with saturating_add, so 256 distinct classes
    // were reported as 255.
    let mut spec = String::from("%option noinput nounput\n%%\n");
    for b in 1..=255u32 {
        spec.push_str(&format!("\\x{:02x}   {{ }}\n", b));
    }
    spec.push_str("%%\n");

    let (c_code, success) = run_lex(&spec);
    assert!(success, "lex failed: {}", c_code);

    // 255 single-byte rules plus the class holding the unmatched NUL.
    assert!(
        c_code.contains("#define YY_NUM_CLASSES 256"),
        "expected 256 equivalence classes, generated file says otherwise"
    );
}

#[test]
fn test_stats_are_silent_without_verbose() {
    // POSIX gates the statistics summary on -v and requires -n to suppress it;
    // code generation used to log a state/class count to stderr unconditionally.
    let lex_input = "%%\n[a-z]+  { }\n%%\n";

    let (_out, success) = run_lex_capture(&[], lex_input);
    assert!(success);
    let (combined, success) = run_lex_capture(&[], lex_input);
    assert!(success);
    assert!(
        combined.is_empty(),
        "lex chattered without -v: {:?}",
        combined
    );

    let (combined_n, success) = run_lex_capture(&["-n"], lex_input);
    assert!(success);
    assert!(
        combined_n.is_empty(),
        "-n did not suppress statistics: {:?}",
        combined_n
    );

    let (combined_v, success) = run_lex_capture(&["-v"], lex_input);
    assert!(success);
    assert!(
        combined_v.contains("lex statistics:"),
        "-v did not produce statistics: {:?}",
        combined_v
    );
}

// ---------------------------------------------------------------------------
// Scanner buffer safety
// ---------------------------------------------------------------------------

/// Compile `c_code`, run it on `input`, and return (stdout, stderr, exit code).
fn compile_and_run_status(c_code: &str, input: &str) -> (String, String, Option<i32>) {
    use std::process::Stdio;

    let temp_dir = TempDir::new().unwrap();
    let c_file = temp_dir.path().join("lexer.c");
    let exe_file = crate::exe_path(temp_dir.path(), "lexer");
    let input_file = temp_dir.path().join("input.txt");

    fs::write(&c_file, c_code).unwrap();
    fs::write(&input_file, input).unwrap();

    let compile = crate::c_compiler()
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_file.to_str().unwrap(),
            c_file.to_str().unwrap(),
            "-lm",
        ])
        .output()
        .expect("Failed to compile");
    assert!(
        compile.status.success(),
        "Compilation failed: {}",
        String::from_utf8_lossy(&compile.stderr)
    );

    let run = Command::new(&exe_file)
        .stdin(Stdio::from(fs::File::open(&input_file).unwrap()))
        .output()
        .expect("Failed to run lexer");

    (
        crate::program_text(&run.stdout),
        String::from_utf8_lossy(&run.stderr).to_string(),
        run.status.code(),
    )
}

#[test]
fn test_array_mode_rejects_token_larger_than_yylmax() {
    // %array gives yytext a fixed char[YYLMAX] that cannot grow, but the input
    // buffer grows without limit and the token was copied in unchecked, so a
    // long token smashed past the end of yytext.
    let lex_input = r#"%option noinput nounput
%array
%%
[a-z]+  { printf("%d\n", yyleng); }
\n      { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let big = "a".repeat(20000);
    let (_stdout, stderr, code) = compile_and_run_status(&c_code, &big);
    assert_eq!(
        code,
        Some(2),
        "expected a clean fatal error, got exit {:?} (stderr: {})",
        code,
        stderr
    );
    assert!(
        stderr.contains("token too large"),
        "expected a 'token too large' diagnostic, got: {}",
        stderr
    );
}

#[test]
fn test_array_mode_normal_token_unaffected() {
    let lex_input = r#"%option noinput nounput
%array
%%
[a-z]+  { printf("%d\n", yyleng); }
\n      { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "hello\n").unwrap();
    assert_eq!(result.trim(), "5");
}

#[test]
fn test_input_reads_through_yy_input() {
    // input() used to call getc(yyin) directly once the buffer was drained,
    // ignoring a user-supplied YY_INPUT -- the documented way to feed a scanner
    // from something other than a FILE *.
    let lex_input = r#"%option nounput
%{
static const char *yy_src = "AZq";
static int yy_src_pos = 0;
/* One byte per call, so draining with input() must come back to YY_INPUT. */
#define YY_INPUT(buf, result, max_size) \
    do { \
        if ((max_size) > 0 && yy_src[yy_src_pos] != 0) { \
            (buf)[0] = yy_src[yy_src_pos++]; \
            (result) = 1; \
        } else { \
            (result) = 0; \
        } \
    } while (0)
%}
%%
A       { int c; printf("A["); while ((c = input()) != 0) putchar(c); printf("]"); }
.|\n    { printf("(%s)", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // stdin is empty, so every character must come from YY_INPUT. Reading via
    // getc(yyin) instead stopped at the one buffered lookahead character and
    // produced "A[Z](q)".
    let result = compile_and_run(&c_code, "").unwrap();
    assert_eq!(result, "A[Zq]");
}

// ---------------------------------------------------------------------------
// '^' anchoring resolved by the automaton, not by a post-match filter
// ---------------------------------------------------------------------------

#[test]
fn test_bol_rule_does_not_shadow_shorter_match() {
    // The anchored rule used to record the longest match even off a line start.
    // The later BOL check then only looked for another rule accepting at that
    // same longer position, so a valid shorter match was skipped entirely and
    // the scanner fell back to echoing one character.
    let lex_input = r#"%option noinput nounput
%%
^foobar { printf("<foobar>"); }
foo     { printf("<foo>"); }
[a-z]   { printf("<%s>", yytext); }
\n      { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // "xfoobar": ^foobar cannot apply, so foo must win at offset 1.
    let result = compile_and_run(&c_code, "xfoobar\n").unwrap();
    assert_eq!(result, "<x><foo><b><a><r>");

    // At a real line start the anchored rule still wins.
    let result = compile_and_run(&c_code, "foobar\n").unwrap();
    assert_eq!(result, "<foobar>");
}

#[test]
fn test_bol_anchor_after_newline_and_under_start_condition() {
    // The beginning-of-line automaton has to be re-entered after every newline,
    // and start conditions are filtered independently of anchoring.
    let lex_input = r#"%option noinput nounput
%s SC
%%
^begin      { printf("<^begin>"); BEGIN(SC); }
<SC>^begin  { printf("<sc^begin>"); }
begin       { printf("<begin>"); }
[a-z]       { }
\n          { printf("|"); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // Line 1 starts with begin -> anchored rule, switches to SC.
    // Line 2 has begin mid-line -> only the unanchored rule can apply.
    // Line 3 starts with begin -> anchored again, now in SC.
    let result = compile_and_run(&c_code, "begin\nxbegin\nbegin\n").unwrap();
    assert_eq!(result, "<^begin>|<begin>|<^begin>|");
}

#[test]
fn test_no_bol_anchor_keeps_single_entry_state() {
    // With no '^' in the spec the two roots have the same closure and collapse,
    // so the generated scanner keeps a single unconditional entry.
    let lex_input = r#"%option noinput nounput
%%
[a-z]+  { printf("W"); }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);
    assert!(
        !c_code.contains("if (yy_at_bol) goto yy_state_"),
        "an unanchored spec should not pay for a BOL entry state"
    );
}

// ---------------------------------------------------------------------------
// REJECT match history and variable-length trailing context
// ---------------------------------------------------------------------------

#[test]
fn test_reject_does_not_repeat_the_rule_it_left() {
    // The fallback popped the entry for the match that had just run and
    // rescanned its accept list from the start, re-selecting the same rule.
    let lex_input = r#"%option noinput nounput
%%
abc     { printf("<abc>"); REJECT; }
ab      { printf("<ab>"); REJECT; }
a       { printf("<a>"); }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "abc").unwrap();
    assert_eq!(result, "<abc><ab><a>");
}

#[test]
fn test_reject_token_longer_than_the_old_fixed_stack() {
    // The history stack was a fixed 64 entries and overflow was fatal, so any
    // REJECT scanner died on a token of more than 64 characters.
    let lex_input = r#"%option noinput nounput
%%
a+      { printf("%d,", yyleng); REJECT; }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let (stdout, stderr, code) = compile_and_run_status(&c_code, &"a".repeat(80));
    assert_eq!(code, Some(0), "scanner failed: {}", stderr);
    // a+ matches all 80, rejects, then 79, and so on; the old fixed stack made
    // this fatal past 64. Scanning then resumes at the next position, so the
    // run repeats for each remaining prefix.
    assert!(
        stdout.starts_with("80,79,78,"),
        "got: {}",
        &stdout[..40.min(stdout.len())]
    );
    assert!(
        stdout.contains(",65,64,63,"),
        "the run must pass the old 64-entry limit"
    );
    assert!(stdout.ends_with("1,"), "unterminated run");
}

#[test]
fn test_reject_token_spanning_a_buffer_refill() {
    // Entries stored raw pointers that the refill path never adjusted across
    // its memmove and realloc, so a token spanning a refill hung on dangling
    // pointers. Offsets from YYTOKEN survive the shift.
    let lex_input = r#"%option noinput nounput
%%
xa*yb   { printf("L%d", yyleng); REJECT; }
x       { printf("X"); }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let input = format!("x{}yb", "a".repeat(20000));
    let result = compile_and_run_bounded(&c_code, &input, 20)
        .expect("scanner must terminate on a REJECT token spanning a refill");
    assert_eq!(result, "L20003X");
}

#[test]
fn test_variable_trailing_context_picks_the_consistent_split() {
    // The main-pattern end was recorded last-write-wins, so the furthest
    // position won whether or not the trailing context matched from there.
    // For x+/xy on "xxxy" only x+ = "xx" leaves a remainder matching "xy".
    let lex_input = r#"%option noinput nounput
%%
x+/xy   { printf("[%s]", yytext); }
.|\n    { printf("(%s)", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "xxxy").unwrap();
    assert_eq!(result, "[xx](x)(y)");
}

#[test]
fn test_variable_trailing_context_cases_match_flex() {
    // Each expectation here is flex 2.6.4's answer for the same specification.
    let cases: &[(&str, &str, &str)] = &[
        ("x+/xy", "xxxxxy", "[xxxx](x)(y)"),
        ("a+/ab", "aaab", "[aa](a)(b)"),
        ("[a-z]+/,", "abc,d", "[abc](,)(d)"),
        ("a*b/bc", "aabbc", "[aab](b)(c)"),
        ("(ab)+/abc", "ababababc", "[ababab](a)(b)(c)"),
        ("a+/b+", "aaabbb", "[aaa](b)(b)(b)"),
        ("x+/x", "xxxx", "[xxx](x)"),
        // Fixed-length trailing context must be unaffected.
        ("ab/cd", "abcd", "[ab](c)(d)"),
    ];

    for (rule, input, expected) in cases {
        let lex_input = format!(
            "%option noinput nounput\n%%\n{}   {{ printf(\"[%s]\", yytext); }}\n.|\\n    {{ printf(\"(%s)\", yytext); }}\n%%\n",
            rule
        );
        let (c_code, success) = run_lex(&lex_input);
        assert!(success, "lex failed for {}: {}", rule, c_code);

        let result = compile_and_run(&c_code, input).unwrap();
        assert_eq!(result, *expected, "rule {} on {:?}", rule, input);
    }
}

#[test]
fn test_nullable_main_pattern_with_trailing_context_terminates() {
    // x* admits an empty split, which consumes nothing. flex livelocks here,
    // emitting empty matches forever; the scanner must instead step over the
    // position, and lex must say why.
    let lex_input = r#"%%
x*/xy   { printf("[%s]", yytext); }
.|\n    { printf("(%s)", yytext); }
%%
"#;

    let (combined, success) = run_lex_capture(&[], lex_input);
    assert!(success, "lex failed: {}", combined);
    assert!(
        combined.contains("can match the empty string"),
        "expected a warning about the nullable main pattern, got: {:?}",
        combined
    );

    let (c_code, success) = run_lex(lex_input);
    assert!(success);
    compile_and_run_bounded(&c_code, "xxxy", 10).expect("scanner must terminate");
}

// ---------------------------------------------------------------------------
// Input buffer maintenance
// ---------------------------------------------------------------------------

#[test]
fn test_buffer_maintenance_is_centralized() {
    // Growth used to rebase YYCURSOR/YYLIMIT/YYTOKEN/YYMARKER at each site that
    // moved the buffer, and one of those sites forgot. Exactly one routine
    // should reallocate it now.
    let lex_input = r#"%%
[a-z]+  { printf("%d,", yyleng); }
.|\n    { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let reallocs = c_code.matches("realloc(yy_buffer").count();
    assert_eq!(
        reallocs, 1,
        "the input buffer should be reallocated in one place only"
    );
    assert!(c_code.contains("static void yy_buffer_grow(void)"));
    assert!(c_code.contains("static void yy_buffer_compact(void)"));
    assert!(c_code.contains("static int yy_buffer_fill(void)"));
}

#[test]
fn test_token_far_larger_than_the_buffer() {
    // The token has to survive repeated compaction and growth with every saved
    // position still naming its own byte.
    let lex_input = r#"%option noinput nounput
%%
a+      { printf("%d\n", yyleng); }
\n      { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // YY_BUF_SIZE is 16384; this spans several growths.
    let input = format!("{}\n", "a".repeat(100_000));
    let result = compile_and_run_bounded(&c_code, &input, 20).expect("scanner must terminate");
    assert_eq!(result.trim(), "100000");
}

#[test]
fn test_unput_then_rescan_across_the_buffer_front() {
    // unput() at the front of the buffer shifts everything right; every cursor
    // has to move with its data.
    let lex_input = r#"%option noinput
%%
abc     { printf("<abc>"); unput('z'); unput('y'); }
[a-z]   { printf("(%s)", yytext); }
\n      { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // "yz" is pushed back in reverse, so it is rescanned as y then z.
    let result = compile_and_run(&c_code, "abc\n").unwrap();
    assert_eq!(result, "<abc>(y)(z)");
}

// ---------------------------------------------------------------------------
// POSIX bracket expressions: a leading ']' is an ordinary member
// ---------------------------------------------------------------------------

#[test]
fn test_leading_bracket_is_a_literal_member() {
    // In "[]abc]" the first ']' is a member, not the terminator. Treating it as
    // the terminator ends the class early and exposes the rest of the pattern
    // to operator parsing.
    let cases: &[(&str, &str, &str)] = &[
        ("[]]", "]x", "<m:]>(x)"),
        ("[]a]", "a]x", "<m:a><m:]>(x)"),
        // '/' inside such a class must not be read as trailing context.
        ("[]/]+", "/]x", "<m:/]>(x)"),
        // nor '$' as an end-of-line anchor.
        ("[]$]+", "$]x", "<m:$]>(x)"),
        // '^' keeps the class at its start, so ']' after it is a member too.
        ("[^]{}]+", "ab}cd", "<m:ab>(})<m:cd>"),
    ];

    for (pattern, input, expected) in cases {
        let lex_input = format!(
            "%option noinput nounput\n%%\n{}   {{ printf(\"<m:%s>\", yytext); }}\n.|\\n    {{ printf(\"(%s)\", yytext); }}\n%%\n",
            pattern
        );
        let (c_code, success) = run_lex(&lex_input);
        assert!(success, "lex rejected {}: {}", pattern, c_code);

        let result = compile_and_run(&c_code, input).unwrap();
        assert_eq!(result, *expected, "pattern {} on {:?}", pattern, input);
    }
}

#[test]
fn test_negated_class_with_escape_still_terminates() {
    // Regression: clearing the "class start" flag only in some match arms let
    // "[^}\n]" read its ']' as a member and swallow the rest of the line.
    let lex_input = r#"%option noinput nounput
%%
"{"[^}\n]*"}"   { printf("<c>"); }
[a-z]+          { printf("<w:%s>", yytext); }
.|\n            { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "ab {note} cd\n").unwrap();
    assert_eq!(result, "<w:ab><c><w:cd>");
}

#[test]
fn test_escaped_member_does_not_hold_the_class_start() {
    // An escaped character inside a bracket expression is an ordinary member,
    // so it ends the position where a ']' would be literal. Treating "[^\n]"'s
    // ']' as a member left the scanner "inside brackets" for the rest of the
    // pattern, swallowing the '$' anchor, the '/' operator and {substitutions}.
    let lex_input = r#"%option noinput nounput
%%
[^\n]*z$    { printf("M(%s)", yytext); }
.|\n        { printf("%s", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // Only the second line ends in 'z', so only it may match.
    let result = compile_and_run(&c_code, "az b\nxz\n").unwrap();
    assert_eq!(result, "az b\nM(xz)\n");
}

#[test]
fn test_escaped_bracket_member_keeps_trailing_context() {
    let lex_input = r#"%option noinput nounput
%%
[\]]+/b     { printf("M(%s)", yytext); }
.|\n        { printf("%s", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "]]b").unwrap();
    assert_eq!(result, "M(]])b");
}

#[test]
fn test_substitution_after_negated_class_is_expanded() {
    // The same defect left translate_ere() inside brackets, so a {name}
    // reference after such a class was copied through instead of expanded and
    // the rule failed to compile at all.
    let lex_input = r#"%option noinput nounput
ID  [0-9]+
%%
[^\n]*{ID}  { printf("M(%s)", yytext); }
.|\n        { printf("%s", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(
        success,
        "lex rejected a substitution after [^\\n]: {}",
        c_code
    );

    let result = compile_and_run(&c_code, "ab12\n").unwrap();
    assert_eq!(result, "M(ab12)\n");
}

#[test]
fn test_second_caret_in_class_is_an_ordinary_member() {
    // Only a '^' immediately after '[' is the negation; "[^^]" is the class of
    // everything except a caret, and its ']' terminates as usual.
    let lex_input = r#"%option noinput nounput
%%
[^^]+       { printf("M(%s)", yytext); }
.|\n        { printf("%s", yytext); }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex rejected [^^]: {}", c_code);

    let result = compile_and_run(&c_code, "ab^cd").unwrap();
    assert_eq!(result, "M(ab)^M(cd)");
}

#[test]
fn test_refill_at_an_accepting_state_records_one_accept() {
    // A state emits its accept record before the end-of-buffer check, so
    // resuming there after a refill used to re-run it and push a second,
    // identical REJECT entry. The walk-back then handed the same match back
    // twice and the action ran twice for one position.
    let lex_input = r#"%option noinput nounput
%%
abcd        { printf("[abcd]"); REJECT; }
abc         { printf("[abc]"); REJECT; }
ab          { printf("[ab]"); REJECT; }
a           { printf("[a]"); REJECT; }
.|\n        { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    // Sweep the 16 KB buffer boundary so the refill lands on each state of the
    // "abcd" match in turn; one of these offsets is the failing case.
    for pad in 16375..16385 {
        let input = format!("{}abcd", ".".repeat(pad));
        let result = compile_and_run_bounded(&c_code, &input, 20).expect("scanner must terminate");
        assert_eq!(
            result, "[abcd][abc][ab][a]",
            "duplicate match with {} bytes of padding",
            pad
        );
    }
}

#[test]
fn test_action_brace_inside_multiline_comment() {
    // `parse_braces` scanned each action line from a fresh state, so a block
    // comment left open at the end of one line did not hide the next. A `}`
    // on the second line was counted as closing the action, truncating it
    // there and leaving the rest of the C code to be parsed as lex rules.
    let lex_input = r#"%option noinput nounput
%%
[a-z]+    { /* opening a comment
             } and a brace inside it */
            printf("WORD: %s\n", yytext); }
[ \t\n]+  { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "hi\n").unwrap();
    assert_eq!(result, "WORD: hi\n");
}

#[test]
fn test_action_brace_inside_string_literal() {
    // Same rule, the string-literal half: a `}` inside `"..."` is not a brace.
    let lex_input = r#"%option noinput nounput
%%
[a-z]+    { printf("}%s{\n", yytext); }
[ \t\n]+  { }
%%
"#;

    let (c_code, success) = run_lex(lex_input);
    assert!(success, "lex failed: {}", c_code);

    let result = compile_and_run(&c_code, "hi\n").unwrap();
    assert_eq!(result, "}hi{\n");
}

/// Compile `c_code` and feed it raw bytes, so a test can drive the scanner
/// with input that is not valid UTF-8.
fn compile_and_run_raw(c_code: &str, input: &[u8]) -> Result<String, String> {
    let temp_dir = TempDir::new().unwrap();
    let c_file = temp_dir.path().join("lexer.c");
    let exe_file = crate::exe_path(temp_dir.path(), "lexer");
    let input_file = temp_dir.path().join("input.bin");

    fs::write(&c_file, c_code).unwrap();
    fs::write(&input_file, input).unwrap();

    let compile = crate::c_compiler()
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_file.to_str().unwrap(),
            c_file.to_str().unwrap(),
            "-lm",
        ])
        .output()
        .expect("Failed to compile");
    if !compile.status.success() {
        return Err(format!(
            "Compilation failed: {}",
            String::from_utf8_lossy(&compile.stderr)
        ));
    }

    let run = Command::new(exe_file)
        .stdin(fs::File::open(&input_file).unwrap())
        .output()
        .expect("Failed to run lexer");
    Ok(crate::program_text(&run.stdout))
}

#[test]
fn test_non_ascii_pattern_character_is_rejected() {
    // The scanner's alphabet is bytes. A source character above U+007F was
    // accepted silently and produced a rule that could never fire: above
    // U+00FF the transition contributed no bytes at all, and U+0080..=U+00FF
    // was mapped to the *Latin-1* byte, which never appears in the UTF-8 input
    // the .l file is itself written in. Both compiled clean and matched
    // nothing. Silence is the defect; refuse the pattern instead.
    for pattern in [
        "\u{e9}+",       // bare character, U+0080..U+00FF
        "\u{4e2d}+",     // bare character, above U+00FF
        "\"caf\u{e9}\"", // inside a quoted string
        "[\u{e9}a]+",    // inside a bracket expression
    ] {
        let source = format!("%%\n{}    printf(\"X\\n\");\n%%\n", pattern);
        let (combined, ok) = run_lex_capture(&[], &source);
        assert!(
            !ok,
            "pattern {:?} must be refused, not silently accepted: {}",
            pattern, combined
        );
        assert!(
            combined.contains("non-ASCII"),
            "the diagnostic must name the problem for {:?}: {}",
            pattern,
            combined
        );
    }
}

#[test]
fn test_non_ascii_in_definition_body_is_rejected() {
    // A definition body is stored raw and expanded into the pattern later, so
    // it needs the same check or the character arrives by the back door.
    let source = "ACCENT    \u{e9}\n%%\n{ACCENT}+    printf(\"X\\n\");\n%%\n";
    let (combined, ok) = run_lex_capture(&[], source);
    assert!(
        !ok,
        "a non-ASCII definition body must be refused: {combined}"
    );
    assert!(
        combined.contains("non-ASCII"),
        "the diagnostic must name the problem: {combined}"
    );
}

#[test]
fn test_high_byte_escapes_still_compile_and_match() {
    // The false-positive guard, and the reason the check cannot live in the
    // NFA or the DFA: `\377`, `\xff` and `\x80` legitimately name high bytes,
    // and by the time a transition exists a correct `\377` is indistinguishable
    // from an erroneous literal 'ÿ'. Each of these must still match its byte.
    for (pattern, byte) in [("\\377", 0xffu8), ("\\xff", 0xff), ("\\x80", 0x80)] {
        let source = format!(
            "%option noinput nounput\n%%\n{}    printf(\"HIT\\n\");\n.|\\n    {{ }}\n%%\n",
            pattern
        );
        let (c_code, ok) = run_lex(&source);
        assert!(ok, "pattern {:?} must still compile: {}", pattern, c_code);

        let result = compile_and_run_raw(&c_code, &[byte]).unwrap();
        assert_eq!(
            result, "HIT\n",
            "pattern {:?} must still match byte {:#04x}",
            pattern, byte
        );
    }
}

/// `lex` must name the file it could not open.
///
/// `concat_input_files` had `filename` as its loop variable and let a bare `?`
/// discard it, so the diagnostic read `lex: No such file or directory`.
#[test]
fn test_lex_error_names_the_file() {
    let out = std::process::Command::new(plib::testing::get_binary_path("lex"))
        .arg("/nonexistent_lex_probe_zz.l")
        .output()
        .expect("spawn lex");
    let stderr = String::from_utf8_lossy(&out.stderr).to_string();

    assert!(
        stderr.starts_with("lex: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert!(
        stderr.contains("/nonexistent_lex_probe_zz.l"),
        "the diagnostic must name the file it could not open: {stderr:?}"
    );
    assert!(
        !stderr.contains("(os error"),
        "Rust's errno parenthetical must not reach the user: {stderr:?}"
    );
    assert_ne!(out.status.code(), Some(0));
}

// A failed write to standard output is "lex: write error: REASON".
#[cfg(target_os = "linux")]
#[test]
fn write_error_message_on_full_device() {
    let dir = plib::tmp::tempdir().unwrap();
    let spec = dir.path().join("t.l");
    std::fs::write(&spec, "%%\n[a-z]+ ;\n%%\n").unwrap();
    plib::testing::assert_write_error_message_on_full_device(
        "lex",
        &["-t", spec.to_str().unwrap()],
        b"",
        1,
    );
}
