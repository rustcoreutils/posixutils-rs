//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Integration tests for yacc

mod args;

use plib::tmp::TempDir;
use std::fs;
use std::process::Command;

fn run_yacc(args: &[&str], grammar_content: &str) -> std::process::Output {
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar_content).unwrap();

    let mut cmd_args: Vec<&str> = args.to_vec();
    cmd_args.push(grammar_path.to_str().unwrap());

    Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(&cmd_args)
        .output()
        .expect("failed to execute yacc-rs")
}

/// Run yacc in both fast and strict modes, asserting both succeed
fn run_yacc_both_modes(args: &[&str], grammar_content: &str) {
    // Fast mode (default)
    let output_fast = run_yacc(args, grammar_content);
    assert!(
        output_fast.status.success(),
        "yacc (fast mode) should succeed: {}",
        String::from_utf8_lossy(&output_fast.stderr)
    );

    // Strict mode
    let mut strict_args = vec!["--strict"];
    strict_args.extend(args);
    let output_strict = run_yacc(&strict_args, grammar_content);
    assert!(
        output_strict.status.success(),
        "yacc --strict should succeed: {}",
        String::from_utf8_lossy(&output_strict.stderr)
    );
}

/// Run full end-to-end test (yacc + compile + run) in both modes
fn run_end_to_end_both_modes(grammar: &str, test_name: &str) {
    run_end_to_end_with_mode(grammar, test_name, false); // Fast mode
    run_end_to_end_with_mode(grammar, test_name, true); // Strict mode
}

fn run_end_to_end_with_mode(grammar: &str, test_name: &str, strict: bool) {
    let mode_name = if strict { "strict" } else { "fast" };

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    // Run yacc
    let mut yacc_args = vec![];
    if strict {
        yacc_args.push("--strict");
    }
    yacc_args.push(grammar_path.to_str().unwrap());

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(&yacc_args)
        .output()
        .expect("failed to execute yacc");

    assert!(
        output.status.success(),
        "{} ({} mode): yacc should succeed: {}",
        test_name,
        mode_name,
        String::from_utf8_lossy(&output.stderr)
    );

    // Compile
    let code_path = temp_dir.path().join("y.tab.c");
    let exe_path = crate::exe_path(temp_dir.path(), &format!("{}_{}", test_name, mode_name));

    let compile = crate::c_compiler()
        .current_dir(temp_dir.path())
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_path.to_str().unwrap(),
            code_path.to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute cc");

    assert!(
        compile.status.success(),
        "{} ({} mode): cc should compile: {}",
        test_name,
        mode_name,
        String::from_utf8_lossy(&compile.stderr)
    );

    // Run
    let run = Command::new(&exe_path)
        .current_dir(temp_dir.path())
        .output()
        .expect("failed to execute parser");

    assert!(
        run.status.success(),
        "{} ({} mode): parser should succeed: {}",
        test_name,
        mode_name,
        String::from_utf8_lossy(&run.stderr)
    );
}

#[test]
fn test_simple_grammar() {
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_expression_grammar() {
    let grammar = r#"
%{
#include <stdio.h>
%}

%token NUM

%left '+' '-'
%left '*' '/'

%%

expr : expr '+' expr    { $$ = $1 + $3; }
     | expr '-' expr    { $$ = $1 - $3; }
     | expr '*' expr    { $$ = $1 * $3; }
     | expr '/' expr    { $$ = $1 / $3; }
     | NUM              { $$ = $1; }
     ;

%%

int main() {
    return yyparse();
}

void yyerror(const char *s) {
    fprintf(stderr, "%s\n", s);
}
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_with_header_flag() {
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-d", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -d should succeed");

    // Check that header file was created
    let header_path = temp_dir.path().join("y.tab.h");
    assert!(
        header_path.exists(),
        "y.tab.h should be created with -d flag"
    );
}

#[test]
fn test_with_verbose_flag() {
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-v", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -v should succeed");

    // Check that output file was created
    let output_path = temp_dir.path().join("y.output");
    assert!(
        output_path.exists(),
        "y.output should be created with -v flag"
    );
}

#[test]
fn test_file_prefix_option() {
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-b", "myparser", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -b should succeed");

    // Check that file was created with custom prefix
    let code_path = temp_dir.path().join("myparser.tab.c");
    assert!(
        code_path.exists(),
        "myparser.tab.c should be created with -b flag"
    );
}

#[test]
fn test_union_and_types() {
    let grammar = r#"
%{
#include <stdio.h>
%}

%union {
    int ival;
    double dval;
}

%token <ival> INTEGER
%token <dval> FLOAT
%type <dval> expr

%%

expr : INTEGER          { $$ = (double)$1; }
     | FLOAT            { $$ = $1; }
     | expr '+' expr    { $$ = $1 + $3; }
     ;

%%
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_precedence_and_associativity() {
    let grammar = r#"
%token NUM
%token UMINUS

%left '+' '-'
%left '*' '/'
%right UMINUS

%%

expr : expr '+' expr
     | expr '-' expr
     | expr '*' expr
     | expr '/' expr
     | '-' expr %prec UMINUS
     | NUM
     ;

%%
"#;

    // Test both modes
    run_yacc_both_modes(&[], grammar);

    // Additionally check for no conflicts (fast mode is representative)
    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !stderr.contains("conflict"),
        "should have no conflicts with proper precedence"
    );
}

#[test]
fn test_ambiguous_grammar_reports_conflicts() {
    let grammar = r#"
%token NUM
%%
expr : expr '+' expr
     | NUM
     ;
"#;

    // Both modes should handle conflicts
    run_yacc_both_modes(&[], grammar);

    // Check that conflicts are reported (fast mode is representative)
    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("conflict"),
        "should report shift/reduce conflict"
    );
}

#[test]
fn test_error_recovery() {
    let grammar = r#"
%token NUM
%%
stmt_list : stmt_list stmt
          |
          ;

stmt : NUM ';'
     | error ';'
     ;
%%
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_start_symbol() {
    let grammar = r#"
%token NUM
%start program
%%
program : stmt_list
        ;

stmt_list : stmt_list stmt
          |
          ;

stmt : NUM
     ;
%%
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_yyerror_macro_defined() {
    // Test that YYERROR macro is defined in generated code
    let grammar = r#"
%token NUM
%%
expr : NUM { if ($1 < 0) YYERROR; }
     | error { $$ = 0; }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    assert!(
        code.contains("#define YYERROR"),
        "generated code should define YYERROR macro"
    );
}

#[test]
fn test_yyaccept_yyabort_macros_defined() {
    // Test that YYACCEPT and YYABORT macros are defined
    let grammar = r#"
%token NUM DONE
%%
input : expr DONE { YYACCEPT; }
      | error { YYABORT; }
      ;
expr : NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    assert!(
        code.contains("#define YYACCEPT"),
        "generated code should define YYACCEPT macro"
    );
    assert!(
        code.contains("#define YYABORT"),
        "generated code should define YYABORT macro"
    );
}

#[test]
fn test_yyerrok_yyclearin_macros_defined() {
    // Test that yyerrok and yyclearin macros are defined
    let grammar = r#"
%token NUM
%%
stmt_list : stmt_list stmt
          |
          ;

stmt : NUM ';'
     | error ';' { yyerrok; yyclearin; }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    assert!(
        code.contains("#define yyerrok"),
        "generated code should define yyerrok macro"
    );
    assert!(
        code.contains("#define yyclearin"),
        "generated code should define yyclearin macro"
    );
}

#[test]
fn test_yyrecovering_macro_defined() {
    // Test that YYRECOVERING macro is defined
    let grammar = r#"
%token NUM
%%
stmt : NUM { if (YYRECOVERING()) printf("recovering\n"); }
     | error
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    assert!(
        code.contains("#define YYRECOVERING"),
        "generated code should define YYRECOVERING macro"
    );
}

#[test]
fn test_error_recovery_with_yyerrok() {
    // Test a grammar that uses error recovery with yyerrok
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
%}

%token NUM SEMI

%%

program : stmt_list
        ;

stmt_list : stmt_list stmt
          | /* empty */
          ;

stmt : NUM SEMI
     | error SEMI { yyerrok; printf("Error recovered\n"); }
     ;

%%

void yyerror(const char *s) {
    fprintf(stderr, "%s\n", s);
}
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with error recovery grammar"
    );

    // Verify the generated code structure
    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check that error handling labels exist
    assert!(
        code.contains("yyerrlab:") || code.contains("errlab:"),
        "generated code should have error label"
    );
}

#[test]
fn test_sym_prefix_affects_functions() {
    // Test that -p option affects function/variable names but NOT #define macros (per POSIX)
    let grammar = r#"
%token NUM
%%
expr : NUM
     | error { yyerrok; yyclearin; }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-p", "my", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -p should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Per POSIX: -p shall NOT affect #define symbols
    // yyerrok and yyclearin should remain unchanged
    assert!(
        code.contains("#define yyerrok"),
        "generated code should define yyerrok (not affected by -p per POSIX)"
    );
    assert!(
        code.contains("#define yyclearin"),
        "generated code should define yyclearin (not affected by -p per POSIX)"
    );

    // But functions and variables should be prefixed
    assert!(
        code.contains("myparse"),
        "generated code should have myparse function"
    );
    assert!(
        code.contains("mylval"),
        "generated code should have mylval variable"
    );
    assert!(
        code.contains("mychar"),
        "generated code should have mychar variable"
    );
}

#[test]
fn test_debug_tables_generated_with_t_flag() {
    // Test that -t generates debug tables (yytname, yyrule)
    let grammar = r#"
%token NUM PLUS
%%
expr : NUM
     | expr PLUS NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-t", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -t should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check that YYDEBUG is set to 1
    assert!(
        code.contains("#define YYDEBUG 1") || code.contains("# define YYDEBUG 1"),
        "generated code should define YYDEBUG to 1 with -t flag"
    );

    // Check that debug tables are present
    assert!(
        code.contains("yytname"),
        "generated code should have yytname table with -t flag"
    );
    assert!(
        code.contains("yyrule"),
        "generated code should have yyrule table with -t flag"
    );

    // Check for token names in yytname
    assert!(
        code.contains("\"NUM\"") || code.contains("NUM"),
        "yytname should contain token name NUM"
    );
    assert!(
        code.contains("\"PLUS\"") || code.contains("PLUS"),
        "yytname should contain token name PLUS"
    );
}

#[test]
fn test_debug_default_off_but_code_present() {
    // Without -t, YYDEBUG defaults to 0, but per POSIX the debugging code
    // (tables + yydebug + trace) must still be EMITTED, guarded by
    // #if YYDEBUG, so a -DYYDEBUG=1 build can enable it. -t only flips the
    // compile-time default value.
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Default value is 0 without -t.
    assert!(
        code.contains("#define YYDEBUG 0") || code.contains("# define YYDEBUG 0"),
        "generated code should default YYDEBUG to 0 without -t flag"
    );

    // But the debug tables and trace ARE emitted, guarded by #if YYDEBUG.
    assert!(
        code.contains("#if YYDEBUG"),
        "debug code must be present, guarded by #if YYDEBUG"
    );
    assert!(
        code.contains("yytname"),
        "yytname debug table must be emitted even without -t (guarded by #if YYDEBUG)"
    );
}

#[test]
fn test_yydebug_variable_declared_with_t_flag() {
    // Test that yydebug variable is declared with -t
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-t", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -t should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check for yydebug variable
    assert!(
        code.contains("int yydebug"),
        "generated code should declare yydebug variable with -t flag"
    );

    // Check it's initialized to 0 (POSIX requires initial value to be zero)
    assert!(
        code.contains("yydebug = 0"),
        "yydebug should be initialized to 0"
    );
}

#[test]
fn test_debug_output_format() {
    // Test that debug output includes state transitions and reductions
    let grammar = r#"
%token NUM
%%
expr : NUM
     | expr expr
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-t", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -t should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check for debug output messages
    assert!(
        code.contains("Entering state"),
        "debug output should include state entry messages"
    );
    assert!(
        code.contains("Shifting token"),
        "debug output should include shift messages"
    );
    assert!(
        code.contains("Reducing by rule"),
        "debug output should include reduce messages"
    );
    assert!(
        code.contains("Reading token"),
        "debug output should include token read messages"
    );
}

#[test]
fn test_yydebug_enabled_at_compile_without_t_flag() {
    // POSIX yacc, Debugging the Parser: "If YYDEBUG has a non-zero value, the
    // debugging code shall be included." A parser generated WITHOUT -t must
    // still honor a compile-time -DYYDEBUG=1 and emit a runtime trace when
    // yydebug != 0.
    let grammar = r#"
%{
#include <stdio.h>
#include <stdlib.h>

int yylex(void);
void yyerror(const char *s);
%}

%token NUM
%%
input : NUM ;
%%

static int token_returned = 0;
int yylval;

int yylex(void) {
    if (token_returned) return 0;
    token_returned = 1;
    return NUM;
}

void yyerror(const char *s) { fprintf(stderr, "%s\n", s); }

int main(void) {
    yydebug = 1;
    return yyparse();
}
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    // Generate WITHOUT -t.
    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");
    assert!(output.status.success(), "yacc should succeed");

    // Compile with -DYYDEBUG=1 even though -t was not given; the debug code
    // (including the yydebug variable main() references) must be present.
    let code_path = temp_dir.path().join("y.tab.c");
    let exe_path = crate::exe_path(temp_dir.path(), "ydebug_parser");
    let compile = crate::c_compiler()
        .current_dir(temp_dir.path())
        .args([
            "-DYYDEBUG=1",
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_path.to_str().unwrap(),
            code_path.to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute cc");
    assert!(
        compile.status.success(),
        "cc -DYYDEBUG=1 should compile a non-`-t` parser: {}",
        String::from_utf8_lossy(&compile.stderr)
    );

    // Run; with yydebug=1 the trace must appear on stderr.
    let run = Command::new(&exe_path)
        .current_dir(temp_dir.path())
        .output()
        .expect("failed to execute parser");
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(
        stderr.contains("Entering state"),
        "yydebug=1 must produce a runtime trace, got stderr: {}",
        stderr
    );
}

#[test]
fn test_yynerrs_declared() {
    // Test that yynerrs is declared in the generated parser
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    assert!(
        code.contains("yynerrs"),
        "generated code should declare yynerrs"
    );
}

#[test]
fn test_escape_sequences_in_grammar() {
    // Test that escape sequences work in character literals
    let grammar = r#"
%token CHAR
%%
input : CHAR
      | input CHAR
      ;

char : '\n'    { printf("newline\n"); }
     | '\t'    { printf("tab\n"); }
     | '\r'    { printf("carriage return\n"); }
     | '\\'    { printf("backslash\n"); }
     | '\''    { printf("single quote\n"); }
     | '\a'    { printf("alert\n"); }
     | '\b'    { printf("backspace\n"); }
     | '\f'    { printf("form feed\n"); }
     | '\v'    { printf("vertical tab\n"); }
     /* Note: '\0' (NUL) cannot be used as it conflicts with EOF token number 0 */
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with escape sequences: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Verify the generated code contains the escape characters
    let code_path = temp_dir.path().join("y.tab.c");
    assert!(code_path.exists(), "y.tab.c should be created");
}

#[test]
fn test_octal_escape_sequences() {
    // Test octal escape sequences in character literals
    // Note: '\0' cannot be used as it conflicts with EOF token number 0
    let grammar = r#"
%token NUM
%%
expr : '\1'   { $$ = 1; }
     | '\7'   { $$ = 7; }
     | '\77'  { $$ = 63; }
     | '\177' { $$ = 127; }
     | NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with octal escape sequences: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn test_hex_escape_sequences() {
    // Test hex escape sequences in character literals
    // Note: '\x00' cannot be used as it conflicts with EOF token number 0
    let grammar = r#"
%token NUM
%%
expr : '\x01' { $$ = 1; }
     | '\x41' { $$ = 65; }
     | '\x7F' { $$ = 127; }
     | '\xff' { $$ = 255; }
     | NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with hex escape sequences: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn test_generated_code_compiles() {
    let grammar = r#"
%{
#include <stdio.h>
#include <stdlib.h>

int yylex(void);
void yyerror(const char *s);
%}

%token NUM

%%

expr : NUM { printf("Got number\n"); }
     ;

%%

int main(void) {
    return yyparse();
}

void yyerror(const char *s) {
    fprintf(stderr, "Error: %s\n", s);
}

/* Simple lexer for testing */
int yylex(void) {
    static int called = 0;
    if (!called) {
        called = 1;
        yylval = 42;
        return NUM;
    }
    return 0;  /* EOF */
}
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    // Run yacc
    let yacc_output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-d", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(yacc_output.status.success(), "yacc should succeed");

    // Try to compile the generated code (if cc is available)
    let code_path = temp_dir.path().join("y.tab.c");
    assert!(code_path.exists(), "y.tab.c should exist");

    let exe_path = crate::exe_path(temp_dir.path(), "parser");
    let compile_output = crate::c_compiler()
        .current_dir(temp_dir.path())
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_path.to_str().unwrap(),
            code_path.to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute cc");
    assert!(
        compile_output.status.success(),
        "the generated parser must compile: {}",
        String::from_utf8_lossy(&compile_output.stderr)
    );
}

#[test]
fn test_negative_dollar_references() {
    // Test that $0 and negative $ references generate correct code
    // This tests left-context value references per POSIX
    let grammar = r#"
%token A B C
%%
/* Use $0 to access the value before the rule on the stack */
prog : item item item
     ;

item : A    { $$ = 1; }
     | B    { $$ = 2; }
     | C    {
         /* $0 refers to the value preceding this rule on the stack */
         /* When reducing C after A B, $0 would be B's value */
         $$ = $0 + 10;
       }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with $0 reference: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // $0 with rhs_len=1 should generate yyvsp[-1]
    assert!(
        code.contains("yyvsp[-1]"),
        "generated code should contain yyvsp[-1] for $0 with single RHS: {}",
        code
    );
}

#[test]
fn test_negative_dollar_minus_one() {
    // Test $-1 reference
    let grammar = r#"
%token NUM
%%
expr : expr '+' term { $$ = $1 + $3; }
     | term          { $$ = $1; }
     ;

term : NUM           { $$ = $1; }
     | '(' expr ')'  {
         /* $-1 refers to the value two positions before the rule */
         $$ = $2 + $-1;
       }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with $-1 reference: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // $-1 with rhs_len=3 should generate yyvsp[-4]
    assert!(
        code.contains("yyvsp[-4]"),
        "generated code should contain yyvsp[-4] for $-1 with 3-symbol RHS"
    );
}

#[test]
fn test_tagged_dollar_references() {
    // Test $<tag>n and $<tag>$ syntax for explicit type overrides
    let grammar = r#"
%union {
    int ival;
    char *sval;
}

%token <ival> NUM
%token <sval> STR

%type <ival> expr

%%
expr : NUM            { $$ = $1; }
     | STR            {
         /* Use explicit tag to access ival from different position */
         $<ival>$ = 0;
       }
     | expr '+' expr  {
         /* Explicit tags on both LHS and RHS */
         $<ival>$ = $<ival>1 + $<ival>3;
       }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with tagged references: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check for tagged value references
    assert!(
        code.contains("yyval.ival"),
        "generated code should contain yyval.ival for $<ival>$"
    );
    assert!(
        code.contains(".ival)"),
        "generated code should contain .ival for $<ival>n references"
    );
}

#[test]
fn test_tagged_negative_reference() {
    // Test $<tag>0 and $<tag>-1 syntax
    let grammar = r#"
%union {
    int ival;
    double dval;
}

%token <ival> INT
%token <dval> FLOAT

%%
items : item item item
      ;

item : INT    { $$ = $1; }
     | FLOAT  {
         /* Use $<ival>0 to access int value from previous item on stack */
         $<dval>$ = $<ival>0 + $1;
       }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed with tagged negative reference: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // $<ival>0 with rhs_len=1 should generate yyvsp[-1].ival
    assert!(
        code.contains("yyvsp[-1].ival"),
        "generated code should contain yyvsp[-1].ival for $<ival>0"
    );
}

#[test]
fn test_line_directives_with_actual_line_numbers() {
    // Test that #line directives include actual source line numbers
    let grammar = r#"%{
/* This prologue starts on line 1 */
#include <stdio.h>
%}

%token NUM

%%
expr : NUM { $$ = $1; }
     ;
%%

/* Epilogue starts here */
int main() { return yyparse(); }
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check for #line directive with filename
    assert!(
        code.contains("#line") && code.contains("test.y"),
        "generated code should contain #line directives with source filename"
    );

    // Check that line numbers are actual numbers (not placeholder "1")
    // The prologue starts at line 1, the action at line 9, epilogue at line 13
    assert!(
        code.contains("#line 1 \"") || code.contains("#line 2 \""),
        "prologue #line should have line number from source"
    );
}

#[test]
fn test_line_directives_omitted_with_l_flag() {
    // Test that -l flag omits #line directives
    let grammar = r#"%{
#include <stdio.h>
%}
%token NUM
%%
expr : NUM { $$ = $1; }
     ;
%%
int main() { return yyparse(); }
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-l", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc -l should succeed: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // With -l flag, there should be no #line directives pointing to source file
    assert!(
        !code.contains("#line") || !code.contains("test.y"),
        "generated code with -l should NOT contain #line directives with source filename"
    );
}

#[test]
fn test_line_directives_for_semantic_actions() {
    // Test that semantic actions get correct #line directives
    let grammar = r#"%token NUM
%%
expr : NUM { /* action on line 3 */ $$ = $1; }
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("action_test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check that semantic action has #line directive with the grammar filename
    assert!(
        code.contains("#line") && code.contains("action_test.y"),
        "semantic action should have #line directive with source filename"
    );
}

#[test]
fn test_line_directives_for_union() {
    // Test that %union gets correct #line directive
    let grammar = r#"%union {
    int ival;
    double dval;
}

%token <ival> NUM

%%
expr : NUM { $$ = $1; }
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("union_test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-d", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc should succeed: {:?}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Check code file has #line for union
    assert!(
        code.contains("#line") && code.contains("union_test.y"),
        "union in code file should have #line directive"
    );

    // Check header file also has #line for union
    let header_path = temp_dir.path().join("y.tab.h");
    let header = fs::read_to_string(&header_path).expect("should read generated header");

    assert!(
        header.contains("#line") && header.contains("union_test.y"),
        "union in header file should have #line directive"
    );
}

#[test]
fn test_duplicate_token_number_error() {
    // Test that duplicate token numbers are rejected
    let grammar = r#"
%token FOO 300
%token BAR 300
%%
expr : FOO
     | BAR
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        !output.status.success(),
        "yacc should fail with duplicate token numbers"
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("duplicate token number 300"),
        "error message should mention duplicate token number: {}",
        stderr
    );
}

#[test]
fn test_token_number_reassignment_error() {
    // Test that trying to change a token's number is rejected
    let grammar = r#"
%token FOO 300
%left FOO 400
%%
expr : FOO
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        !output.status.success(),
        "yacc should fail when trying to reassign token number"
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("already has number"),
        "error message should mention token already has number: {}",
        stderr
    );
}

#[test]
fn test_nul_char_literal_rejected() {
    // The '\0' character literal (codepoint 0) is reserved for end-of-input
    // and is rejected as out of the single-byte 1..=255 range.
    let grammar = r#"
%token NUM
%%
expr : '\0'
     | NUM
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        !output.status.success(),
        "yacc should fail when '\\0' is used as a character literal"
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("out of range"),
        "error message should reject the NUL character literal: {}",
        stderr
    );
}

#[test]
fn test_sym_prefix_affects_semantic_actions() {
    // Test that -p option affects semantic action code ($$ and $n references)
    let grammar = r#"
%token NUM
%%
expr : expr '+' expr { $$ = $1 + $3; }
     | NUM           { $$ = $1; }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-p", "foo", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -p should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Semantic actions should use prefixed names
    // $$ should become (fooval) and $n should become (foovsp[...])
    assert!(
        code.contains("(fooval)"),
        "semantic action should use (fooval) for $$ with -p foo"
    );
    assert!(
        code.contains("foovsp["),
        "semantic action should use foovsp for $n with -p foo"
    );

    // Should NOT contain yyvsp or yyval in semantic actions
    // (Note: they may appear in parser infrastructure code, so we check within case statements)
    let case_section = code
        .split("switch (foon)")
        .nth(1)
        .map(|s| s.split("default:").next().unwrap_or(""))
        .unwrap_or("");

    assert!(
        !case_section.contains("yyvsp["),
        "semantic actions should NOT use yyvsp with -p foo"
    );
    assert!(
        !case_section.contains("(yyval)"),
        "semantic actions should NOT use (yyval) with -p foo"
    );
}

#[test]
fn test_description_file_shows_conflicts() {
    // Test that -v generates description file that includes conflict information
    let grammar = r#"
%token NUM
%%
expr : expr '+' expr
     | NUM
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-v", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -v should succeed");

    // Check that description file was created
    let desc_path = temp_dir.path().join("y.output");
    assert!(
        desc_path.exists(),
        "y.output should be created with -v flag"
    );

    // Check that description file contains grammar and state information
    let desc = fs::read_to_string(&desc_path).expect("should read description file");

    assert!(
        desc.contains("Grammar"),
        "description file should contain Grammar section"
    );
    assert!(
        desc.contains("State"),
        "description file should contain State sections"
    );

    // For ambiguous grammar, should mention conflicts
    assert!(
        desc.contains("conflict") || desc.contains("Conflict"),
        "description file should mention conflicts for ambiguous grammar"
    );
}

#[test]
fn test_sym_prefix_affects_tagged_references() {
    // Test that -p option affects tagged semantic action code ($<tag>n and $<tag>$)
    let grammar = r#"
%union {
    int ival;
    double dval;
}

%token <ival> NUM
%type <ival> expr

%%
expr : expr '+' expr { $<ival>$ = $<ival>1 + $<ival>3; }
     | NUM           { $$ = $1; }
     ;
%%
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-p", "bar", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(output.status.success(), "yacc -p should succeed");

    let code_path = temp_dir.path().join("y.tab.c");
    let code = fs::read_to_string(&code_path).expect("should read generated code");

    // Tagged references should use prefixed names
    // $<ival>$ should become (barval.ival) and $<ival>n should become (barvsp[...].ival)
    assert!(
        code.contains("(barval.ival)"),
        "semantic action should use (barval.ival) for $<ival>$ with -p bar"
    );
    assert!(
        code.contains("barvsp[") && code.contains(".ival)"),
        "semantic action should use barvsp[...].ival for $<ival>n with -p bar"
    );
}

#[test]
fn test_undefined_nonterminal_error() {
    // POSIX: yacc shall report an error for any non-terminal symbol that does not
    // appear on the left side of at least one grammar rule
    let grammar = r#"
%token A
%%
start : A undefined_symbol ;
%%
"#;

    let output = run_yacc(&[], grammar);

    assert!(
        !output.status.success(),
        "yacc should fail with undefined non-terminal"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("undefined_symbol") && stderr.contains("no rules"),
        "error message should mention the undefined non-terminal: {}",
        stderr
    );
}

#[test]
fn test_yy_prefix_warning() {
    // POSIX: "Conforming applications shall not use names beginning in yy or YY"
    let grammar = r#"
%token YYtoken yytoken NORMAL
%%
yystart : YYtoken yytoken NORMAL ;
%%
"#;

    let output = run_yacc(&[], grammar);

    // Should succeed (warning, not error)
    assert!(
        output.status.success(),
        "yacc should succeed with yy/YY names (warning only)"
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("YYtoken") && stderr.contains("reserved"),
        "should warn about YYtoken: {}",
        stderr
    );
    assert!(
        stderr.contains("yytoken") && stderr.contains("reserved"),
        "should warn about yytoken: {}",
        stderr
    );
    assert!(
        stderr.contains("yystart") && stderr.contains("reserved"),
        "should warn about yystart: {}",
        stderr
    );
}

#[test]
fn test_compile_and_run_simple_parser() {
    // End-to-end test: generate parser, compile with cc, and run
    // Tests both fast and strict modes
    let grammar = r#"
%{
#include <stdio.h>
#include <stdlib.h>

int yylex(void);
void yyerror(const char *s);

static int result = 0;
%}

%token NUM

%%
input : NUM { result = $1; }
      ;
%%

/* Simple lexer that returns a single NUM token with value 42 */
static int token_returned = 0;
int yylval;

int yylex(void) {
    if (token_returned) return 0;  /* EOF */
    token_returned = 1;
    yylval = 42;
    return NUM;
}

void yyerror(const char *s) {
    fprintf(stderr, "%s\n", s);
}

int main(void) {
    if (yyparse() != 0) {
        return 1;
    }
    return (result == 42) ? 0 : 1;
}
"#;

    run_end_to_end_both_modes(grammar, "simple_parser");
}

#[test]
fn test_compile_and_run_calculator() {
    // Full calculator grammar with operators
    // Tests both fast and strict modes
    let grammar = r#"
%{
#include <stdio.h>
#include <stdlib.h>
#include <ctype.h>

int yylex(void);
void yyerror(const char *s);

static int result = 0;
static const char *input_str;
static int input_pos;
%}

%token NUM
%left '+' '-'
%left '*' '/'

%%
input : expr { result = $1; }
      ;

expr : expr '+' expr { $$ = $1 + $3; }
     | expr '-' expr { $$ = $1 - $3; }
     | expr '*' expr { $$ = $1 * $3; }
     | expr '/' expr { $$ = $1 / $3; }
     | NUM           { $$ = $1; }
     ;
%%

int yylval;

int yylex(void) {
    while (input_str[input_pos] == ' ') input_pos++;
    if (input_str[input_pos] == '\0') return 0;

    if (isdigit((unsigned char)input_str[input_pos])) {
        yylval = 0;
        while (isdigit((unsigned char)input_str[input_pos])) {
            yylval = yylval * 10 + (input_str[input_pos] - '0');
            input_pos++;
        }
        return NUM;
    }

    return input_str[input_pos++];
}

void yyerror(const char *s) {
    fprintf(stderr, "%s\n", s);
}

int main(void) {
    /* Test: 2 + 3 * 4 = 14 (due to precedence) */
    input_str = "2 + 3 * 4";
    input_pos = 0;

    if (yyparse() != 0) {
        fprintf(stderr, "Parse failed\n");
        return 1;
    }

    if (result != 14) {
        fprintf(stderr, "Expected 14, got %d\n", result);
        return 1;
    }

    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "calculator");
}

#[test]
fn test_error_recovery_basic() {
    // Test error token in grammar
    // Tests both fast and strict modes
    let grammar = r#"
%{
#include <stdio.h>
#include <stdlib.h>

int yylex(void);
void yyerror(const char *s);

static int recovered = 0;
static int error_count = 0;
%}

%token NUM SEMI

%%
input : stmts
      ;

stmts : stmts stmt
      |
      ;

stmt : NUM SEMI         { /* normal statement */ }
     | error SEMI       { recovered = 1; yyerrok; }
     ;
%%

static int tokens[] = { NUM, NUM, NUM, SEMI, 0 };  /* invalid: NUM NUM NUM before SEMI */
static int token_pos = 0;
int yylval;

int yylex(void) {
    return tokens[token_pos++];
}

void yyerror(const char *s) {
    error_count++;
    fprintf(stderr, "%s\n", s);
}

int main(void) {
    int result = yyparse();
    (void)result;
    /* Should recover from error */
    if (!recovered) {
        fprintf(stderr, "Error recovery failed\n");
        return 1;
    }
    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "error_recovery");
}

#[test]
fn test_empty_rule() {
    // Test epsilon production
    // Note: Uses tokens A and B to avoid shift/reduce conflict
    // The input "B" forces opt_a to match the empty rule
    // Tests both fast and strict modes
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int empty_matched = 0;
%}

%token A B

%%
start : opt_a B { if (empty_matched) return 0; else return 1; }
      ;

opt_a :   /* empty */ { empty_matched = 1; }
      | A
      ;
%%

static int call_count = 0;

int yylex(void) {
    call_count++;
    if (call_count == 1) return B;  /* B forces empty opt_a to match */
    return 0;
}

void yyerror(const char *s) { fprintf(stderr, "%s\n", s); }

int main(void) {
    return yyparse();
}
"#;

    run_end_to_end_both_modes(grammar, "empty_rule");
}

#[test]
fn test_mid_rule_action() {
    // Test mid-rule semantic actions
    // The mid-rule action sets $$ = 100, which becomes accessible as $2 in the final action
    // Tests both fast and strict modes
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int mid_value = 0;
%}

%token A B

%%
start : A { mid_value = 100; $$ = 100; } B { (void)mid_value; if ($2 != 100) return 1; return 0; }
      ;
%%

static int call_count = 0;
int yylval;

int yylex(void) {
    call_count++;
    if (call_count == 1) { yylval = 1; return A; }
    if (call_count == 2) { yylval = 2; return B; }
    return 0;
}

void yyerror(const char *s) { fprintf(stderr, "%s\n", s); }

int main(void) {
    return yyparse();
}
"#;

    run_end_to_end_both_modes(grammar, "mid_rule_action");
}

#[test]
fn test_prec_override() {
    // Test %prec directive for unary minus
    // Tests both fast and strict modes
    let grammar = r#"
%{
#include <stdio.h>
#include <stdlib.h>
#include <ctype.h>

int yylex(void);
void yyerror(const char *s);

static int result = 0;
static const char *input_str;
static int input_pos;
%}

%token NUM
%left '+' '-'
%left '*'
%right UMINUS

%%
input : expr { result = $1; }
      ;

expr : expr '+' expr { $$ = $1 + $3; }
     | expr '-' expr { $$ = $1 - $3; }
     | expr '*' expr { $$ = $1 * $3; }
     | '-' expr %prec UMINUS { $$ = -$2; }
     | NUM           { $$ = $1; }
     ;
%%

int yylval;

int yylex(void) {
    while (input_str[input_pos] == ' ') input_pos++;
    if (input_str[input_pos] == '\0') return 0;

    if (isdigit((unsigned char)input_str[input_pos])) {
        yylval = 0;
        while (isdigit((unsigned char)input_str[input_pos])) {
            yylval = yylval * 10 + (input_str[input_pos] - '0');
            input_pos++;
        }
        return NUM;
    }

    return input_str[input_pos++];
}

void yyerror(const char *s) {
    fprintf(stderr, "%s\n", s);
}

int main(void) {
    /* Test: -3 * 2 = -6 (unary minus has higher precedence than *) */
    input_str = "-3 * 2";
    input_pos = 0;

    if (yyparse() != 0) {
        fprintf(stderr, "Parse failed\n");
        return 1;
    }

    if (result != -6) {
        fprintf(stderr, "Expected -6, got %d\n", result);
        return 1;
    }

    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "prec_override");
}

/// Test that error token value can be overridden per POSIX
#[test]
fn test_error_token_value_override() {
    let grammar = r#"
%token error 512
%token NUM
%%
expr : NUM
     | error
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("error_override.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-d", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc");

    assert!(
        output.status.success(),
        "yacc should accept %token error 512: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Check that the header file doesn't contain error=256 (the default)
    let header_path = temp_dir.path().join("y.tab.h");
    let header_content = fs::read_to_string(&header_path).unwrap();

    // The error token shouldn't be #defined (it's a reserved token),
    // but the grammar should accept the override without error
    assert!(
        !header_content.contains("error 256"),
        "error token should be overridden, not using default 256"
    );
}

/// Test that default semantic value propagation works ($$ = $1)
#[test]
fn test_default_value_propagation() {
    let grammar = r#"
%{
#include <stdio.h>

int result = 0;
const char *input_str;
int input_pos;
%}

%token NUM

%%

goal : expr         /* No action - should get $$ = $1 implicitly */
     ;

expr : NUM          { $$ = $1; }
     ;

%%

int yylex(void) {
    extern int yylval;
    while (input_str[input_pos] == ' ') input_pos++;
    if (input_str[input_pos] == '\0') return 0;
    if (input_str[input_pos] >= '0' && input_str[input_pos] <= '9') {
        yylval = input_str[input_pos++] - '0';
        return NUM;
    }
    return input_str[input_pos++];
}

void yyerror(const char *s) {
    fprintf(stderr, "%s\n", s);
}

int main(void) {
    extern int yyparse(void);
    input_str = "7";
    input_pos = 0;

    if (yyparse() != 0) {
        fprintf(stderr, "Parse failed\n");
        return 1;
    }

    /* The goal rule should have $$ = $1 implicitly,
       which means result should be the value from expr */
    return 0;
}
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("default_val.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg(grammar_path.to_str().unwrap())
        .output()
        .expect("failed to execute yacc");

    assert!(
        output.status.success(),
        "yacc should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Check that the generated code contains the implicit $$ = $1 assignment
    let code_path = temp_dir.path().join("y.tab.c");
    let code_content = fs::read_to_string(&code_path).unwrap();

    // The goal rule (production 1) should have implicit $$ = $1
    assert!(
        code_content.contains("$$ = $1 (default)"),
        "Should have implicit $$ = $1 for rules without actions"
    );

    // Compile and run to verify it works
    let exe_path = crate::exe_path(temp_dir.path(), "default_val_test");
    let compile = crate::c_compiler()
        .current_dir(temp_dir.path())
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe_path.to_str().unwrap(),
            code_path.to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute cc");

    assert!(
        compile.status.success(),
        "cc should compile default value test: {}",
        String::from_utf8_lossy(&compile.stderr)
    );

    let run = Command::new(exe_path)
        .current_dir(temp_dir.path())
        .output()
        .expect("failed to execute default value test");

    assert!(
        run.status.success(),
        "Default value propagation should work: {}",
        String::from_utf8_lossy(&run.stderr)
    );
}

/// Test that POSIX single-reduce optimization generates consistent table
#[test]
fn test_consistent_state_optimization() {
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("consistent.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg(grammar_path.to_str().unwrap())
        .output()
        .expect("failed to execute yacc");

    assert!(
        output.status.success(),
        "yacc should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Check that the generated code contains the consistent table and optimization
    let code_path = temp_dir.path().join("y.tab.c");
    let code_content = fs::read_to_string(&code_path).unwrap();

    // Should have the consistent table (may have size constant in brackets)
    assert!(
        code_content.contains("yyconsistent["),
        "Should have consistent state table for POSIX optimization"
    );

    // Should have the optimization check
    assert!(
        code_content.contains("POSIX: skip lookahead"),
        "Should have POSIX lookahead skip optimization"
    );
}

// ============================================================================
// --strict mode tests
// ============================================================================

/// Test that --strict flag is recognized
#[test]
fn test_strict_mode_flag_recognized() {
    let grammar = r#"
%token NUM
%%
expr : NUM
     ;
"#;

    let output = run_yacc(&["--strict"], grammar);
    assert!(
        output.status.success(),
        "yacc --strict should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// Test that --strict mode disables consistent state optimization
#[test]
fn test_strict_mode_disables_consistent_optimization() {
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");

    // Grammar with consistent states (single reduce)
    let grammar = r#"
%token A B
%%
s : A B { $$ = 1; }
  | A   { $$ = 2; }
  ;
"#;

    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg("--strict")
        .arg(grammar_path.to_str().unwrap())
        .output()
        .expect("failed to execute yacc");

    assert!(
        output.status.success(),
        "yacc --strict should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Check that consistent[] contains all zeros
    let code_path = temp_dir.path().join("y.tab.c");
    let code_content = fs::read_to_string(&code_path).unwrap();

    // Extract consistent table values (table may have size constant in brackets)
    if let Some(start) = code_content.find("yyconsistent[") {
        let subset = &code_content[start..];
        if let Some(eq_pos) = subset.find('=') {
            let after_eq = &subset[eq_pos..];
            if let Some(end) = after_eq.find("};") {
                let table_def = &after_eq[..end];
                // In strict mode, all values should be 0
                let has_nonzero = table_def
                    .chars()
                    .filter(|c| c.is_ascii_digit())
                    .any(|c| c != '0');
                assert!(
                    !has_nonzero,
                    "In strict mode, yyconsistent[] should contain all zeros"
                );
            }
        }
    }
}

/// Test that fast mode (default) enables consistent state optimization
#[test]
fn test_fast_mode_enables_consistent_optimization() {
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");

    // Grammar that will have consistent states (reduce-only states)
    let grammar = r#"
%token NUM
%%
expr : term
     ;
term : NUM
     ;
"#;

    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg(grammar_path.to_str().unwrap())
        .output()
        .expect("failed to execute yacc");

    assert!(
        output.status.success(),
        "yacc should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // In fast mode, there should be at least one consistent state
    let code_path = temp_dir.path().join("y.tab.c");
    let code_content = fs::read_to_string(&code_path).unwrap();

    // Look for the consistent table (may have size constant in brackets)
    assert!(
        code_content.contains("yyconsistent["),
        "Should have consistent state table"
    );
}

/// Test that both strict and fast modes produce working parsers
#[test]
fn test_strict_and_fast_both_compile() {
    let temp_dir = TempDir::new().unwrap();

    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
%}
%token NUM
%%
expr : NUM { printf("parsed\n"); }
     ;
%%
int yylex(void) { static int done = 0; if (done) return 0; done = 1; return NUM; }
void yyerror(const char *s) { fprintf(stderr, "%s\n", s); }
int main(void) { return yyparse(); }
"#;

    // Test fast mode (default)
    let grammar_path_fast = temp_dir.path().join("fast.y");
    fs::write(&grammar_path_fast, grammar).unwrap();

    let output_fast = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg("-b")
        .arg("fast")
        .arg(grammar_path_fast.to_str().unwrap())
        .output()
        .expect("failed to execute yacc");

    assert!(
        output_fast.status.success(),
        "yacc (fast mode) should succeed: {}",
        String::from_utf8_lossy(&output_fast.stderr)
    );

    // Test strict mode
    let grammar_path_strict = temp_dir.path().join("strict.y");
    fs::write(&grammar_path_strict, grammar).unwrap();

    let output_strict = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg("--strict")
        .arg("-b")
        .arg("strict")
        .arg(grammar_path_strict.to_str().unwrap())
        .output()
        .expect("failed to execute yacc");

    assert!(
        output_strict.status.success(),
        "yacc --strict should succeed: {}",
        String::from_utf8_lossy(&output_strict.stderr)
    );

    // Both should generate valid C code
    let fast_code = temp_dir.path().join("fast.tab.c");
    let strict_code = temp_dir.path().join("strict.tab.c");

    assert!(fast_code.exists(), "fast.tab.c should exist");
    assert!(strict_code.exists(), "strict.tab.c should exist");
}

/// Test verification runs on grammars with conflicts (implicit via all other tests passing)
#[test]
fn test_verification_on_grammar_with_conflicts() {
    let grammar = r#"
%token NUM
%%
expr : expr '+' expr
     | NUM
     ;
"#;

    // This grammar has shift/reduce conflicts
    // Verification should still pass (it's not a bug, just a conflict)
    let output = run_yacc(&[], grammar);
    assert!(
        output.status.success(),
        "yacc should succeed on grammar with conflicts: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Also test with --strict
    let output_strict = run_yacc(&["--strict"], grammar);
    assert!(
        output_strict.status.success(),
        "yacc --strict should succeed on grammar with conflicts: {}",
        String::from_utf8_lossy(&output_strict.stderr)
    );
}

// ============================================================================
// Python 3.9 Parser Integration Test
// ============================================================================
//
// This comprehensive test demonstrates the yacc implementation by parsing
// a maximal subset of Python 3.9 syntax. It exercises all POSIX yacc features:
// - %token with explicit numbers
// - %left, %right, %nonassoc for operator precedence
// - %union and %type for semantic values
// - %start for explicit start symbol
// - %prec for precedence override
// - error token for syntax error recovery
// - Semantic actions
//
// The grammar handles Python's significant whitespace via a custom C lexer
// that tracks indentation levels and emits INDENT/DEDENT tokens.
// ============================================================================

use std::path::PathBuf;
use std::sync::OnceLock;

/// Path to Python 3.9 fixture files
fn python39_fixture_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures")
}

/// Build directory for generated files
fn python39_build_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join("python39_parser")
}

/// Built parser executable path
fn python39_parser_exe() -> PathBuf {
    crate::exe_path(&python39_build_dir(), "parser")
}

/// Build the Python parser once (lazy initialization)
static PYTHON39_PARSER_BUILT: OnceLock<Result<(), String>> = OnceLock::new();

fn ensure_python39_parser_built() -> Result<(), String> {
    PYTHON39_PARSER_BUILT
        .get_or_init(build_python39_parser)
        .clone()
}

fn build_python39_parser() -> Result<(), String> {
    let fixtures = python39_fixture_dir();
    let build_dir = python39_build_dir();

    // Create build directory
    fs::create_dir_all(&build_dir).map_err(|e| format!("mkdir: {}", e))?;

    let grammar_path = fixtures.join("python39.y");
    let lex_path = fixtures.join("python39.l");

    // Run yacc on fixture file directly
    let yacc_output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(&build_dir)
        .args(["-d", grammar_path.to_str().unwrap()])
        .output()
        .map_err(|e| format!("yacc exec: {}", e))?;

    if !yacc_output.status.success() {
        return Err(format!(
            "yacc failed: {}",
            String::from_utf8_lossy(&yacc_output.stderr)
        ));
    }

    // Run lex on fixture file directly
    let lex_output = Command::new(env!("CARGO_BIN_EXE_lex"))
        .current_dir(&build_dir)
        .arg(lex_path.to_str().unwrap())
        .output()
        .map_err(|e| format!("lex exec: {}", e))?;

    if !lex_output.status.success() {
        return Err(format!(
            "lex failed: {}",
            String::from_utf8_lossy(&lex_output.stderr)
        ));
    }

    // Compile parser
    let compile = crate::c_compiler()
        .current_dir(&build_dir)
        .args([
            "-Wall", "-O2", "-Werror", "-o", "parser", "y.tab.c", "lex.yy.c",
        ])
        .output()
        .map_err(|e| format!("cc exec: {}", e))?;

    if !compile.status.success() {
        return Err(format!(
            "cc failed: {}",
            String::from_utf8_lossy(&compile.stderr)
        ));
    }

    Ok(())
}

/// Run a single Python source through the pre-built parser
fn run_python_parser_test(python_source: &str, should_pass: bool, desc: &str) {
    // Ensure parser is built (once)
    if let Err(e) = ensure_python39_parser_built() {
        panic!("Failed to build Python parser: {}", e);
    }

    let parser_exe = python39_parser_exe();

    // Run parser with the Python source as stdin
    let mut child = Command::new(&parser_exe)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("failed to spawn parser");

    use std::io::Write;
    if let Some(ref mut stdin) = child.stdin {
        stdin.write_all(python_source.as_bytes()).unwrap();
    }

    let output = child.wait_with_output().expect("failed to wait for parser");

    if should_pass {
        assert!(
            output.status.success(),
            "{}: parser should accept valid Python:\n{}\nstderr: {}",
            desc,
            python_source,
            String::from_utf8_lossy(&output.stderr)
        );
    } else {
        assert!(
            !output.status.success(),
            "{}: parser should reject invalid Python:\n{}",
            desc,
            python_source
        );
    }
}

// ============================================================================
// Python 3.9 Parser Test Cases
// ============================================================================

#[test]
fn test_python39_grammar_compiles() {
    // Build parser from fixtures - this tests yacc, lex, and cc all succeed
    if let Err(e) = ensure_python39_parser_built() {
        panic!("Failed to build Python parser: {}", e);
    }
}

#[test]
fn test_python39_expressions() {
    let samples = [
        // Arithmetic with precedence
        ("x = 1 + 2 * 3\n", true, "arithmetic precedence"),
        ("x = (1 + 2) * 3\n", true, "parenthesized expression"),
        ("x = 2 ** 3 ** 2\n", true, "right-associative power"),
        ("x = -5 ** 2\n", true, "unary minus with power"),
        ("x = 10 // 3\n", true, "floor division"),
        ("x = 10 % 3\n", true, "modulo"),
        // Comparison chaining
        ("x = 1 < 2 < 3\n", true, "comparison chaining"),
        ("x = a == b != c\n", true, "equality chaining"),
        ("x = a <= b >= c\n", true, "inequality chaining"),
        // Boolean operators
        ("x = a and b or c\n", true, "boolean operators"),
        ("x = not a and not b\n", true, "not operator"),
        ("x = not (a or b)\n", true, "not with parens"),
        // Bitwise operators
        ("x = a | b ^ c & d\n", true, "bitwise precedence"),
        ("x = a << 2 | b >> 1\n", true, "shift operators"),
        ("x = ~a\n", true, "bitwise not"),
        // Conditional expression
        ("x = a if b else c\n", true, "conditional expression"),
        (
            "x = a if b else c if d else e\n",
            true,
            "nested conditional",
        ),
        // Lambda
        ("f = lambda x: x + 1\n", true, "simple lambda"),
        ("f = lambda x, y: x + y\n", true, "multi-arg lambda"),
        ("f = lambda: 42\n", true, "no-arg lambda"),
        // Membership and identity
        ("x = a in b\n", true, "in operator"),
        ("x = a not in b\n", true, "not in operator"),
        ("x = a is b\n", true, "is operator"),
        ("x = a is not b\n", true, "is not operator"),
        // Await (syntax only)
        ("x = await foo()\n", true, "await expression"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_statements() {
    let samples = [
        // If/elif/else
        ("if x:\n    pass\n", true, "simple if"),
        ("if x:\n    pass\nelif y:\n    pass\n", true, "if-elif"),
        ("if x:\n    pass\nelse:\n    pass\n", true, "if-else"),
        (
            "if x:\n    pass\nelif y:\n    pass\nelse:\n    pass\n",
            true,
            "if-elif-else",
        ),
        // While
        ("while True:\n    break\n", true, "while with break"),
        ("while x:\n    continue\n", true, "while with continue"),
        ("while x:\n    pass\nelse:\n    pass\n", true, "while-else"),
        // For
        ("for i in items:\n    pass\n", true, "for loop"),
        ("for x, y in items:\n    pass\n", true, "for with unpacking"),
        (
            "for i in items:\n    pass\nelse:\n    pass\n",
            true,
            "for-else",
        ),
        // Try/except
        ("try:\n    pass\nexcept:\n    pass\n", true, "try-except"),
        (
            "try:\n    pass\nexcept E as e:\n    pass\n",
            true,
            "try-except-as",
        ),
        ("try:\n    pass\nfinally:\n    pass\n", true, "try-finally"),
        (
            "try:\n    pass\nexcept:\n    pass\nfinally:\n    pass\n",
            true,
            "try-except-finally",
        ),
        (
            "try:\n    pass\nexcept:\n    pass\nelse:\n    pass\n",
            true,
            "try-except-else",
        ),
        // With
        ("with open(f):\n    pass\n", true, "with statement"),
        ("with open(f) as fp:\n    pass\n", true, "with statement as"),
        (
            "with a as x, b as y:\n    pass\n",
            true,
            "multiple with items",
        ),
        // Import
        ("import os\n", true, "simple import"),
        ("import os.path\n", true, "dotted import"),
        ("import os as o\n", true, "import as"),
        ("from os import path\n", true, "from import"),
        ("from os import path as p\n", true, "from import as"),
        ("from os import *\n", true, "from import star"),
        ("from . import module\n", true, "relative import"),
        ("from .. import module\n", true, "parent relative import"),
        ("from .pkg import module\n", true, "relative dotted import"),
        // Simple statements
        ("pass\n", true, "pass statement"),
        ("break\n", true, "break statement"),
        ("continue\n", true, "continue statement"),
        ("return\n", true, "return without value"),
        ("return x\n", true, "return with value"),
        ("return x, y\n", true, "return tuple"),
        ("raise\n", true, "bare raise"),
        ("raise ValueError\n", true, "raise exception"),
        ("raise ValueError from e\n", true, "raise from"),
        ("assert x\n", true, "simple assert"),
        ("assert x, 'message'\n", true, "assert with message"),
        ("del x\n", true, "del statement"),
        ("del x, y\n", true, "del multiple"),
        ("global x\n", true, "global"),
        ("global x, y\n", true, "global multiple"),
        ("nonlocal x\n", true, "nonlocal"),
        // Yield
        ("yield\n", true, "bare yield"),
        ("yield x\n", true, "yield value"),
        ("yield from items\n", true, "yield from"),
        // Multiple statements on one line
        ("x = 1; y = 2\n", true, "semicolon statements"),
        ("pass; pass; pass\n", true, "multiple pass"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_assignments() {
    let samples = [
        // Simple assignment
        ("x = 1\n", true, "simple assignment"),
        ("x = y = 1\n", true, "chained assignment"),
        ("x = y = z = 1\n", true, "triple chained"),
        // Tuple unpacking
        ("x, y = 1, 2\n", true, "tuple unpacking"),
        ("x, y, z = items\n", true, "triple unpacking"),
        ("(x, y) = pair\n", true, "parenthesized unpacking"),
        ("[x, y] = pair\n", true, "list unpacking"),
        // Star unpacking
        ("*x, = items\n", true, "star unpack only"),
        ("x, *y = items\n", true, "star at end"),
        ("*x, y = items\n", true, "star at start"),
        ("x, *y, z = items\n", true, "star in middle"),
        // Augmented assignment
        ("x += 1\n", true, "plus equals"),
        ("x -= 1\n", true, "minus equals"),
        ("x *= 2\n", true, "times equals"),
        ("x /= 2\n", true, "divide equals"),
        ("x //= 2\n", true, "floor divide equals"),
        ("x %= 2\n", true, "mod equals"),
        ("x **= 2\n", true, "power equals"),
        ("x &= mask\n", true, "and equals"),
        ("x |= mask\n", true, "or equals"),
        ("x ^= mask\n", true, "xor equals"),
        ("x <<= 1\n", true, "lshift equals"),
        ("x >>= 1\n", true, "rshift equals"),
        ("x @= mat\n", true, "matmul equals"),
        // Annotated assignment
        ("x: int\n", true, "type annotation"),
        ("x: int = 1\n", true, "annotated assignment"),
        // Walrus operator
        ("(x := 10)\n", true, "walrus in parens"),
        // Attribute and subscript assignment
        ("obj.attr = 1\n", true, "attribute assignment"),
        ("obj[0] = 1\n", true, "subscript assignment"),
        ("obj[0:2] = items\n", true, "slice assignment"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_functions() {
    let samples = [
        // Basic definitions
        ("def f():\n    pass\n", true, "simple function"),
        ("def f(x):\n    return x\n", true, "function with arg"),
        ("def f(x, y, z):\n    pass\n", true, "multiple args"),
        ("def f(x, y=1):\n    pass\n", true, "default arg"),
        ("def f(x=1, y=2):\n    pass\n", true, "multiple defaults"),
        ("def f(*args):\n    pass\n", true, "varargs"),
        ("def f(**kwargs):\n    pass\n", true, "keyword args"),
        (
            "def f(*args, **kwargs):\n    pass\n",
            true,
            "args and kwargs",
        ),
        ("def f(x, *args):\n    pass\n", true, "arg and varargs"),
        ("def f(x, **kwargs):\n    pass\n", true, "arg and kwargs"),
        (
            "def f(x, *args, **kwargs):\n    pass\n",
            true,
            "all arg types",
        ),
        // Keyword-only args
        ("def f(*, x):\n    pass\n", true, "keyword-only"),
        (
            "def f(*args, x):\n    pass\n",
            true,
            "keyword-only after star",
        ),
        (
            "def f(*, x=1):\n    pass\n",
            true,
            "keyword-only with default",
        ),
        // Type hints
        ("def f(x: int):\n    pass\n", true, "param type hint"),
        ("def f(x: int = 1):\n    pass\n", true, "typed default"),
        ("def f() -> int:\n    return 1\n", true, "return type"),
        (
            "def f(x: int) -> int:\n    return x\n",
            true,
            "full type hints",
        ),
        // Function body
        (
            "def f():\n    x = 1\n    return x\n",
            true,
            "multi-line body",
        ),
        (
            "def f():\n    if True:\n        return 1\n    return 0\n",
            true,
            "nested if",
        ),
        // Async
        ("async def f():\n    pass\n", true, "async function"),
        ("async def f():\n    await x\n", true, "async with await"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_classes() {
    let samples = [
        ("class C:\n    pass\n", true, "simple class"),
        ("class C():\n    pass\n", true, "class with parens"),
        ("class C(Base):\n    pass\n", true, "class with inheritance"),
        ("class C(A, B):\n    pass\n", true, "multiple inheritance"),
        ("class C(A, B, C):\n    pass\n", true, "triple inheritance"),
        ("class C(metaclass=M):\n    pass\n", true, "metaclass"),
        (
            "class C(Base, metaclass=M):\n    pass\n",
            true,
            "base and meta",
        ),
        // Class body
        ("class C:\n    x = 1\n", true, "class with attribute"),
        (
            "class C:\n    def __init__(self):\n        pass\n",
            true,
            "class with method",
        ),
        (
            "class C:\n    def f(self):\n        pass\n    def g(self):\n        pass\n",
            true,
            "class with two methods",
        ),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_decorators() {
    let samples = [
        ("@decorator\ndef f():\n    pass\n", true, "single decorator"),
        (
            "@decorator()\ndef f():\n    pass\n",
            true,
            "decorator with parens",
        ),
        (
            "@decorator(arg)\ndef f():\n    pass\n",
            true,
            "decorator with arg",
        ),
        (
            "@decorator(a, b)\ndef f():\n    pass\n",
            true,
            "decorator with args",
        ),
        (
            "@decorator(x=1)\ndef f():\n    pass\n",
            true,
            "decorator with kwarg",
        ),
        (
            "@d1\n@d2\ndef f():\n    pass\n",
            true,
            "multiple decorators",
        ),
        (
            "@d1\n@d2\n@d3\ndef f():\n    pass\n",
            true,
            "triple decorators",
        ),
        (
            "@module.decorator\ndef f():\n    pass\n",
            true,
            "dotted decorator",
        ),
        ("@decorator\nclass C:\n    pass\n", true, "decorated class"),
        (
            "@d1\n@d2\nclass C:\n    pass\n",
            true,
            "multi-decorated class",
        ),
        // Complex decorator expressions
        ("@d[0]\ndef f():\n    pass\n", true, "subscript decorator"),
        ("@d.attr\ndef f():\n    pass\n", true, "attribute decorator"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_comprehensions() {
    let samples = [
        // List comprehensions
        ("x = [i for i in items]\n", true, "list comprehension"),
        (
            "x = [i for i in items if i > 0]\n",
            true,
            "list comp with if",
        ),
        (
            "x = [i*j for i in a for j in b]\n",
            true,
            "nested list comp",
        ),
        (
            "x = [i for i in items if i > 0 if i < 10]\n",
            true,
            "double filter",
        ),
        // Dict comprehensions
        ("x = {k: v for k, v in items}\n", true, "dict comprehension"),
        (
            "x = {k: v for k, v in items if v}\n",
            true,
            "dict comp with if",
        ),
        // Set comprehensions
        ("x = {i for i in items}\n", true, "set comprehension"),
        ("x = {i for i in items if i}\n", true, "set comp with if"),
        // Generator expressions
        ("x = (i for i in items)\n", true, "generator expression"),
        ("x = (i for i in items if i)\n", true, "generator with if"),
        (
            "sum(i for i in items)\n",
            true,
            "generator in function call",
        ),
        // Async comprehension
        ("x = [i async for i in items]\n", true, "async list comp"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_literals() {
    let samples = [
        // Numbers
        ("x = 42\n", true, "integer"),
        ("x = 0\n", true, "zero"),
        ("x = 1_000_000\n", true, "underscore int"),
        ("x = 3.14\n", true, "float"),
        ("x = .5\n", true, "float without leading zero"),
        ("x = 1.\n", true, "float without trailing zero"),
        ("x = 1e10\n", true, "scientific notation"),
        ("x = 1E10\n", true, "scientific uppercase"),
        ("x = 1e+10\n", true, "scientific positive"),
        ("x = 1e-10\n", true, "scientific negative"),
        ("x = 3.14e10\n", true, "float scientific"),
        ("x = 0xff\n", true, "hex lowercase"),
        ("x = 0xFF\n", true, "hex uppercase"),
        ("x = 0o77\n", true, "octal"),
        ("x = 0b1010\n", true, "binary"),
        ("x = 1j\n", true, "imaginary"),
        ("x = 3.14j\n", true, "complex"),
        // Strings
        ("x = 'hello'\n", true, "single quoted"),
        ("x = \"hello\"\n", true, "double quoted"),
        ("x = 'hello' 'world'\n", true, "string concat"),
        ("x = \"hello\" \"world\"\n", true, "double concat"),
        ("x = '''multi\nline'''\n", true, "triple single"),
        ("x = \"\"\"multi\nline\"\"\"\n", true, "triple double"),
        ("x = r'raw\\string'\n", true, "raw string"),
        ("x = R'raw\\string'\n", true, "raw uppercase"),
        ("x = b'bytes'\n", true, "bytes literal"),
        ("x = B'bytes'\n", true, "bytes uppercase"),
        ("x = f'hello'\n", true, "f-string simple"),
        ("x = f'hello {name}'\n", true, "f-string with expr"),
        ("x = F'hello'\n", true, "f-string uppercase"),
        ("x = rb'raw bytes'\n", true, "raw bytes"),
        ("x = br'raw bytes'\n", true, "bytes raw"),
        ("x = rf'raw fstring'\n", true, "raw f-string"),
        ("x = fr'raw fstring'\n", true, "f-string raw"),
        // Escape sequences
        ("x = 'hello\\nworld'\n", true, "newline escape"),
        ("x = 'hello\\tworld'\n", true, "tab escape"),
        ("x = 'it\\'s'\n", true, "quote escape"),
        ("x = \"it\\\"s\"\n", true, "double quote escape"),
        // Collections
        ("x = [1, 2, 3]\n", true, "list"),
        ("x = [1]\n", true, "single element list"),
        ("x = [1,]\n", true, "list trailing comma"),
        ("x = (1, 2, 3)\n", true, "tuple"),
        ("x = (1,)\n", true, "single element tuple"),
        ("x = 1, 2, 3\n", true, "tuple without parens"),
        ("x = {1, 2, 3}\n", true, "set"),
        ("x = {1}\n", true, "single element set"),
        ("x = {'a': 1, 'b': 2}\n", true, "dict"),
        ("x = {'a': 1}\n", true, "single element dict"),
        ("x = {'a': 1,}\n", true, "dict trailing comma"),
        ("x = {**other}\n", true, "dict unpacking"),
        ("x = []\n", true, "empty list"),
        ("x = ()\n", true, "empty tuple"),
        ("x = {}\n", true, "empty dict"),
        // Special
        ("x = None\n", true, "None"),
        ("x = True\n", true, "True"),
        ("x = False\n", true, "False"),
        ("x = ...\n", true, "Ellipsis"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_subscripts() {
    let samples = [
        ("x = a[0]\n", true, "simple subscript"),
        ("x = a[-1]\n", true, "negative subscript"),
        ("x = a[0:1]\n", true, "slice"),
        ("x = a[:1]\n", true, "slice from start"),
        ("x = a[0:]\n", true, "slice to end"),
        ("x = a[:]\n", true, "full slice"),
        ("x = a[::2]\n", true, "slice with step"),
        ("x = a[0:10:2]\n", true, "full slice with step"),
        ("x = a[0][1]\n", true, "chained subscript"),
        ("x = a[0, 1]\n", true, "tuple subscript"),
        ("x = a[0:1, 2:3]\n", true, "multi-dim slice"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_function_calls() {
    let samples = [
        ("f()\n", true, "no args"),
        ("f(1)\n", true, "single arg"),
        ("f(1, 2)\n", true, "two args"),
        ("f(1, 2, 3)\n", true, "three args"),
        ("f(x=1)\n", true, "keyword arg"),
        ("f(x=1, y=2)\n", true, "two keyword args"),
        ("f(1, x=2)\n", true, "positional and keyword"),
        ("f(*args)\n", true, "star args"),
        ("f(**kwargs)\n", true, "double star kwargs"),
        ("f(*args, **kwargs)\n", true, "both stars"),
        ("f(1, *args)\n", true, "arg and star"),
        ("f(1, **kwargs)\n", true, "arg and double star"),
        ("f(1, *args, **kwargs)\n", true, "all types"),
        ("f(1, x=2, *args, **kwargs)\n", true, "everything"),
        // Chained calls
        ("f()()\n", true, "chained calls"),
        ("f().g()\n", true, "method chain"),
        ("f()[0]\n", true, "call then subscript"),
        ("f().attr\n", true, "call then attr"),
        // Generator in call
        ("f(x for x in items)\n", true, "generator arg"),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

#[test]
fn test_python39_complex_programs() {
    let samples = [
        // Fibonacci function
        (
            r#"def fib(n):
    if n <= 1:
        return n
    return fib(n - 1) + fib(n - 2)
"#,
            true,
            "fibonacci function",
        ),
        // Class with methods
        (
            r#"class Counter:
    def __init__(self):
        self.count = 0

    def increment(self):
        self.count += 1

    def get(self):
        return self.count
"#,
            true,
            "class with methods",
        ),
        // Context manager usage
        (
            r#"with open('file.txt') as f:
    for line in f:
        print(line)
"#,
            true,
            "context manager",
        ),
        // Exception handling
        (
            r#"try:
    result = risky_operation()
except ValueError as e:
    handle_error(e)
except Exception:
    raise
finally:
    cleanup()
"#,
            true,
            "exception handling",
        ),
        // Nested functions
        (
            r#"def outer():
    def inner():
        return 42
    return inner()
"#,
            true,
            "nested functions",
        ),
        // Decorator with argument
        (
            r#"@decorator(verbose=True)
def f():
    pass
"#,
            true,
            "decorator with kwarg",
        ),
        // Lambda in expression
        (
            r#"items = sorted(items, key=lambda x: x.value)
"#,
            true,
            "lambda in sorted",
        ),
        // Multiple decorators
        (
            r#"@staticmethod
@property
def value():
    return 42
"#,
            true,
            "multiple decorators on method",
        ),
        // Async function
        (
            r#"async def fetch():
    result = await get_data()
    return result
"#,
            true,
            "async function",
        ),
        // Complex comprehension
        (
            r#"matrix = [[i * j for j in range(5)] for i in range(5)]
"#,
            true,
            "nested comprehension",
        ),
    ];

    for (source, should_pass, desc) in samples {
        run_python_parser_test(source, should_pass, desc);
    }
}

// =============================================================================
// %expect and %expect-rr directive tests
// =============================================================================

#[test]
fn test_expect_suppresses_warning_when_correct() {
    // This grammar has exactly 1 shift/reduce conflict (dangling else style)
    let grammar = r#"
%token NUM
%expect 1
%%
expr : expr '+' expr
     | NUM
     ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should succeed
    assert!(
        output.status.success(),
        "yacc should succeed with correct %expect: {}",
        stderr
    );

    // Should NOT report the conflict warning (it's suppressed)
    assert!(
        !stderr.contains("shift/reduce conflict"),
        "conflict warning should be suppressed with correct %expect, got: {}",
        stderr
    );
}

#[test]
fn test_expect_fails_when_mismatch() {
    // This grammar has 1 shift/reduce conflict, but we claim 0
    let grammar = r#"
%token NUM
%expect 0
%%
expr : expr '+' expr
     | NUM
     ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should fail due to mismatch
    assert!(
        !output.status.success(),
        "yacc should fail when %expect doesn't match actual conflicts"
    );

    // Should report the mismatch
    assert!(
        stderr.contains("expected 0 shift/reduce conflict"),
        "should report expected vs actual mismatch, got: {}",
        stderr
    );
}

#[test]
fn test_expect_fails_when_too_high() {
    // This grammar has 1 shift/reduce conflict, but we claim 5
    let grammar = r#"
%token NUM
%expect 5
%%
expr : expr '+' expr
     | NUM
     ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should fail due to mismatch
    assert!(
        !output.status.success(),
        "yacc should fail when %expect is higher than actual conflicts"
    );

    // Should report the mismatch
    assert!(
        stderr.contains("expected 5 shift/reduce conflict"),
        "should report expected vs actual mismatch, got: {}",
        stderr
    );
}

#[test]
fn test_expect_zero_on_conflict_free_grammar() {
    // This grammar has no conflicts
    let grammar = r#"
%token NUM
%expect 0
%%
expr : NUM
     ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should succeed
    assert!(
        output.status.success(),
        "yacc should succeed with %expect 0 on conflict-free grammar: {}",
        stderr
    );
}

#[test]
fn test_no_expect_still_warns() {
    // Without %expect, conflicts should be warned but not error
    let grammar = r#"
%token NUM
%%
expr : expr '+' expr
     | NUM
     ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should succeed (warnings don't cause failure)
    assert!(
        output.status.success(),
        "yacc should succeed without %expect (just warn): {}",
        stderr
    );

    // Should report the conflict as a warning
    assert!(
        stderr.contains("shift/reduce conflict"),
        "should warn about conflicts without %expect, got: {}",
        stderr
    );
}

#[test]
fn test_expect_with_precedence_resolved_conflicts() {
    // This grammar would have conflicts but precedence resolves them
    let grammar = r#"
%token NUM
%left '+'
%left '*'
%expect 0
%%
expr : expr '+' expr
     | expr '*' expr
     | NUM
     ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should succeed - precedence resolves all conflicts
    assert!(
        output.status.success(),
        "yacc should succeed when precedence resolves conflicts: {}",
        stderr
    );
}

#[test]
fn test_expect_rr_suppresses_warning_when_correct() {
    // This grammar has a reduce/reduce conflict (both A and B can reduce to empty)
    let grammar = r#"
%token X
%expect-rr 1
%%
start : A X | B X ;
A : /* empty */ ;
B : /* empty */ ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should succeed
    assert!(
        output.status.success(),
        "yacc should succeed with correct %expect-rr: {}",
        stderr
    );

    // Should NOT report the conflict warning (it's suppressed)
    assert!(
        !stderr.contains("reduce/reduce conflict"),
        "conflict warning should be suppressed with correct %expect-rr, got: {}",
        stderr
    );
}

#[test]
fn test_expect_rr_fails_when_mismatch() {
    // This grammar has 1 reduce/reduce conflict, but we claim 0
    let grammar = r#"
%token X
%expect-rr 0
%%
start : A X | B X ;
A : /* empty */ ;
B : /* empty */ ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Should fail due to mismatch
    assert!(
        !output.status.success(),
        "yacc should fail when %expect-rr doesn't match actual conflicts"
    );

    // Should report the mismatch
    assert!(
        stderr.contains("reduce/reduce conflict"),
        "should report expected vs actual mismatch, got: {}",
        stderr
    );
}

/// Run yacc and return the text of a generated file in the working dir.
fn gen_and_read(args: &[&str], grammar: &str, filename: &str) -> String {
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let mut cmd_args: Vec<&str> = args.to_vec();
    cmd_args.push(grammar_path.to_str().unwrap());

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(&cmd_args)
        .output()
        .expect("failed to execute yacc-rs");
    assert!(
        output.status.success(),
        "yacc should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    fs::read_to_string(temp_dir.path().join(filename))
        .unwrap_or_else(|e| panic!("should read generated {}: {}", filename, e))
}

// --- POSIX code-file boilerplate (Austin Group Defects 1269 & 1388) ---

#[test]
fn test_code_file_defines_yyempty_yyeof() {
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains("define YYEMPTY"),
        "code file must #define YYEMPTY (Austin Group Defect 1269): {}",
        code
    );
    assert!(
        code.contains("define YYEOF 0"),
        "code file must #define YYEOF as 0 (Austin Group Defect 1269): {}",
        code
    );
}

#[test]
fn test_yyempty_matches_parser_empty_sentinel() {
    // YYEMPTY must equal the value the generated parser actually uses for the
    // "empty lookahead" state (yyclearin / init set yychar to it). The parser
    // uses -1, so YYEMPTY must be -1 and the parser must reference the macro,
    // otherwise `yychar == YYEMPTY` after yyclearin would be false.
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains("define YYEMPTY (-1)"),
        "YYEMPTY must be -1 to match the parser's empty-lookahead sentinel: {}",
        code
    );
    assert!(
        code.contains("#define yyclearin (yychar = YYEMPTY)"),
        "yyclearin must clear the lookahead via YYEMPTY, not a bare literal: {}",
        code
    );

    // Compile-time proof that the macro value is the sentinel value.
    let probe = format!(
        "{}\n_Static_assert(YYEMPTY == -1, \"YYEMPTY must match parser sentinel\");\nint use_it(void){{return YYEMPTY;}}\n",
        code
    );
    let temp_dir = TempDir::new().unwrap();
    let c_path = temp_dir.path().join("probe.c");
    fs::write(&c_path, probe).unwrap();
    let compile = crate::c_compiler()
        .args([
            "-Wall",
            "-Werror",
            "-c",
            "-o",
            temp_dir.path().join("probe.o").to_str().unwrap(),
            c_path.to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute cc");
    assert!(
        compile.status.success(),
        "_Static_assert(YYEMPTY == -1) must hold: {}",
        String::from_utf8_lossy(&compile.stderr)
    );
}

#[test]
fn test_code_file_yyparse_prototype() {
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains("int yyparse(void);"),
        "code file must declare yyparse prototype (Austin Group Defect 1388): {}",
        code
    );
}

#[test]
fn test_code_file_yyerror_yylex_ifndef_guarded() {
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains("#ifndef yylex"),
        "yylex prototype must be #ifndef-guarded: {}",
        code
    );
    assert!(
        code.contains("#ifndef yyerror"),
        "yyerror prototype must be #ifndef-guarded: {}",
        code
    );
}

#[test]
fn test_code_file_prototype_guards_honor_p_prefix() {
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let code = gen_and_read(&["-p", "foo"], grammar, "y.tab.c");

    assert!(
        code.contains("#ifndef foolex") && code.contains("#ifndef fooerror"),
        "prototype guards must use the -p sym_prefix: {}",
        code
    );
    assert!(
        code.contains("int fooparse(void);"),
        "yyparse prototype must honor -p sym_prefix: {}",
        code
    );
}

// --- -v description file: always produced + table-limits report ---

#[test]
fn test_description_file_produced_on_error() {
    // POSIX CONSEQUENCES OF ERRORS: y.output shall always be produced when -v
    // is set, even if generation aborts before the tables are built (here the
    // grammar references a non-terminal that has no rules).
    let grammar = r#"
%token NUM
%%
expr : undefined_nt ;
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-v", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        !output.status.success(),
        "yacc should fail on an undefined non-terminal"
    );

    let out_path = temp_dir.path().join("y.output");
    assert!(
        out_path.exists(),
        "y.output must be produced even when a -v run aborts with an error"
    );
}

#[test]
fn test_description_file_reports_table_limits() {
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let desc = gen_and_read(&["-v"], grammar, "y.output");

    assert!(
        desc.contains("Internal table limits"),
        "description file must report internal table limits (POSIX yacc, Description File): {}",
        desc
    );
}

#[test]
fn test_description_stub_write_failure_warns() {
    // If the mandated -v stub cannot be written (here the -b prefix points
    // into a non-existent directory), the user must get a diagnostic rather
    // than a silent failure.
    let grammar = "%token NUM\n%%\nexpr : undefined_nt ;\n";
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    // <prefix>.output lands in a subdirectory that does not exist.
    let bad_prefix = temp_dir.path().join("nope").join("y");

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args([
            "-v",
            "-b",
            bad_prefix.to_str().unwrap(),
            grammar_path.to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        !output.status.success(),
        "run should fail (undefined non-terminal)"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("cannot write"),
        "a stub-write failure must be reported on stderr: {}",
        stderr
    );
}

// --- -p must not mangle user token names; reject multi-byte char literals ---

#[test]
fn test_p_prefix_leaves_token_names_unmangled() {
    // POSIX yacc, OPTIONS: -p renames only the external names yacc produces,
    // not user-declared token names (the lexer in another TU still says NUM).
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let code = gen_and_read(&["-p", "foo"], grammar, "y.tab.c");

    assert!(
        code.contains("#define NUM "),
        "user token NUM must be defined unprefixed under -p: {}",
        code
    );
    assert!(
        !code.contains("#define FOO_NUM"),
        "user token NUM must NOT be mangled to FOO_NUM under -p: {}",
        code
    );
}

#[test]
fn test_multibyte_char_literal_rejected() {
    // POSIX yacc, RATIONALE: multi-byte characters must not be returned as
    // character literals. A char literal's token number is its byte value, so
    // a codepoint > 255 (here U+20AC '€') cannot be represented and is an error.
    let grammar = "%token NUM\n%%\nexpr : '\u{20ac}' | NUM ;\n";

    let output = run_yacc(&[], grammar);
    assert!(
        !output.status.success(),
        "yacc should reject a multi-byte character literal"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("out of range"),
        "diagnostic should explain the char literal is out of range: {}",
        stderr
    );
}

// --- "--" end-of-options marker (XBD 12.2) ---

#[test]
fn test_double_dash_end_of_options() {
    // "--" terminates options; the following argument is the grammar operand.
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";

    let output = run_yacc(&["--"], grammar);
    assert!(
        output.status.success(),
        "yacc -- <grammar> should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    // Options before "--" still apply.
    let header = gen_and_read(&["-d", "--"], grammar, "y.tab.h");
    assert!(
        header.contains("#define NUM"),
        "options before -- must still take effect: {}",
        header
    );
}

#[test]
fn test_double_dash_allows_dash_prefixed_filename() {
    // After "--", a grammar file literally named "-dash.y" must be accepted
    // as an operand rather than parsed as options.
    let grammar = "%token NUM\n%%\nexpr : NUM ;\n";
    let temp_dir = TempDir::new().unwrap();
    fs::write(temp_dir.path().join("-dash.y"), grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["--", "-dash.y"])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(
        output.status.success(),
        "yacc -- -dash.y should treat the dash-prefixed name as the grammar: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        temp_dir.path().join("y.tab.c").exists(),
        "y.tab.c should be generated from the dash-prefixed grammar file"
    );

    // Control: without "--", the same name is misparsed as options and fails.
    let bad = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-dash.y"])
        .output()
        .expect("failed to execute yacc-rs");
    assert!(
        !bad.status.success(),
        "without --, a dash-prefixed name is parsed as options and must fail"
    );
}

// --- i18n: diagnostics routed through gettext render verbatim (C locale) ---

#[test]
fn test_diagnostics_render_under_gettext() {
    // Diagnostic strings are wrapped in gettext(); under the C/POSIX locale
    // gettext is the identity function, so the English text must be unchanged.
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, "%token NUM\n%%\nexpr : NUM ;\n").unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .env("LC_ALL", "C")
        .args(["-Z", grammar_path.to_str().unwrap()]) // -Z is not a valid option
        .output()
        .expect("failed to execute yacc-rs");

    assert!(!output.status.success(), "unknown option must fail");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("unknown option: -Z"),
        "gettext-routed usage diagnostic must render verbatim: {}",
        stderr
    );
}

// --- i18n: LC_MESSAGES actually selects a translation (#7, #8) ---

/// Build a minimal `.mo` catalog holding a single translation.
///
/// The shipped `.po` catalogs are ~99.5% empty `msgstr ""`, and `.mo` files are
/// only produced by `make locale`, so setting `LC_MESSAGES` on this workspace
/// changes nothing observable. Synthesizing a catalog is the only way to prove
/// the diagnostic path is genuinely translatable rather than merely wrapped in
/// `gettext()`.
fn write_mo(path: &std::path::Path, msgid: &str, msgstr: &str) {
    let (msgid, msgstr) = (msgid.as_bytes(), msgstr.as_bytes());
    let n: u32 = 1;
    let header = 28u32;
    let orig_tab = header;
    let trans_tab = orig_tab + n * 8;
    let strings = trans_tab + n * 8;

    let mut out: Vec<u8> = Vec::new();
    let w = |v: u32, out: &mut Vec<u8>| out.extend_from_slice(&v.to_le_bytes());
    w(0x950412de, &mut out); // magic, little-endian
    w(0, &mut out); // revision
    w(n, &mut out); // number of strings
    w(orig_tab, &mut out);
    w(trans_tab, &mut out);
    w(0, &mut out); // hash table size
    w(
        strings + msgid.len() as u32 + 1 + msgstr.len() as u32 + 1,
        &mut out,
    );

    // Descriptor tables: (length, offset) per string, originals then
    // translations, each NUL-terminated in the string area.
    let msgid_off = strings;
    let msgstr_off = strings + msgid.len() as u32 + 1;
    w(msgid.len() as u32, &mut out);
    w(msgid_off, &mut out);
    w(msgstr.len() as u32, &mut out);
    w(msgstr_off, &mut out);

    out.extend_from_slice(msgid);
    out.push(0);
    out.extend_from_slice(msgstr);
    out.push(0);

    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, out).unwrap();
}

#[test]
fn test_lc_messages_selects_a_translated_diagnostic() {
    // The domain is the workspace's, bound by `plib::diag::init_locale`.
    const DOMAIN: &str = "posixutils-rs";
    // A locale name that need not exist on the host: the catalog lookup is
    // driven by the environment, not by whether setlocale can honour it.
    const LOCALE: &str = "xx_XX";
    const MSGID: &str = "no grammar file specified";
    const MSGSTR: &str = "TRANSLATED-no-grammar-file";

    let temp_dir = TempDir::new().unwrap();
    let catalog = temp_dir
        .path()
        .join(LOCALE)
        .join("LC_MESSAGES")
        .join(format!("{DOMAIN}.mo"));
    write_mo(&catalog, MSGID, MSGSTR);

    // With the catalog in view, the diagnostic must come out translated.
    let translated = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .env("TEXTDOMAINDIR", temp_dir.path())
        .env("LC_ALL", LOCALE)
        .output()
        .expect("failed to execute yacc-rs");
    assert!(!translated.status.success(), "no operand must fail");
    let stderr = String::from_utf8_lossy(&translated.stderr);
    assert!(
        stderr.contains(MSGSTR),
        "LC_MESSAGES must select the catalog's text, got {stderr:?}"
    );

    // ...and under C it must be the original, since POSIX requires the C locale
    // to produce untranslated messages.
    let untranslated = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .env("TEXTDOMAINDIR", temp_dir.path())
        .env("LC_ALL", "C")
        .output()
        .expect("failed to execute yacc-rs");
    let stderr = String::from_utf8_lossy(&untranslated.stderr);
    assert!(
        stderr.contains(MSGID) && !stderr.contains(MSGSTR),
        "the C locale must produce the untranslated message, got {stderr:?}"
    );
}

// --- -v description file: the abort stages not already covered (#5) ---

#[test]
fn test_description_file_produced_on_lexer_error() {
    // The existing coverage injects the failure at the grammar-build stage.
    // An unterminated `%{ ... %}` block fails in the lexer, well before that,
    // and `-v` must still leave a description file behind.
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("lex.y");
    fs::write(&grammar_path, "%{\nunterminated prologue\n%%\n").unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-v", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(!output.status.success(), "an unterminated %{{ must fail");
    assert!(
        temp_dir.path().join("y.output").exists(),
        "-v must write a description file even when the lexer aborts; \
         stderr={:?}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn test_description_stub_does_not_clobber_a_real_output_file() {
    // On the success path codegen writes the full description, so the abort
    // stub must never overwrite one that is already there.
    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("bad.y");
    fs::write(&grammar_path, "%%\nexpr : UNDEFINED_NONTERMINAL ;\n").unwrap();

    let existing = temp_dir.path().join("y.output");
    fs::write(&existing, "PRE-EXISTING DESCRIPTION\n").unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-v", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc-rs");

    assert!(!output.status.success(), "this grammar must fail");
    assert_eq!(
        fs::read_to_string(&existing).unwrap(),
        "PRE-EXISTING DESCRIPTION\n",
        "the abort stub must not overwrite an existing description file"
    );
}

// ---------------------------------------------------------------------------
// LALR lookahead-closure termination and conflict counting
// ---------------------------------------------------------------------------

#[test]
fn test_mutually_recursive_nonterminals_warn_and_do_not_hang() {
    // `x` and `y` derive only each other, so neither derives a string of
    // tokens. This used to wedge the phase-1 lookahead closure: two items whose
    // lookahead sets stay empty re-pushed each other forever, and yacc never
    // terminated. The start symbol still has a live alternative, so -- as in
    // bison -- the dead rules are a warning and the parser is still generated.
    let grammar = r#"
%token A
%%
s : A | x b ;
x : y ;
y : x ;
b : b ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "`s : A` still derives a sentence, so this must generate: {}",
        stderr
    );
    for name in ["'x'", "'y'", "'b'"] {
        assert!(
            stderr.contains("derives no string of tokens") && stderr.contains(name),
            "should warn about {}, got: {}",
            name,
            stderr
        );
    }
}

#[test]
fn test_unreachable_nonproductive_nonterminal_is_only_a_warning() {
    // `unused` is non-productive but never reachable from the start symbol, so
    // it never entered the lookahead closure and grammars like this generated
    // fine before the productivity check existed. Diagnosing it must not break
    // them. bison 3.8 warns here and exits 0.
    let grammar = r#"
%token A B
%%
s : A ;
unused : unused B ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "a useless non-terminal must not reject an otherwise valid grammar: {}",
        stderr
    );
    assert!(
        stderr.contains("'unused'") && stderr.contains("derives no string of tokens"),
        "should still warn, got: {}",
        stderr
    );
}

#[test]
fn test_nonproductive_start_symbol_is_fatal() {
    // When the offender drags the start symbol down with it the grammar accepts
    // nothing at all, so there is no parser to generate. bison reports the same
    // thing: "start symbol s does not derive any sentence".
    let grammar = r#"
%token A
%%
s : A b ;
b : b A ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        !output.status.success(),
        "a grammar that accepts nothing must be an error"
    );
    assert!(
        stderr.contains("start symbol") && stderr.contains("does not derive any sentence"),
        "should name the start symbol, got: {}",
        stderr
    );
    assert!(
        stderr.contains("'b'"),
        "should also warn about 'b', the cause, got: {}",
        stderr
    );
}

#[test]
fn test_dead_rules_do_not_break_the_generated_parser() {
    // Keeping the unusable rules in the tables (rather than deleting them as
    // bison does) must still yield a working parser for the live alternative.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int reported;
%}

%token A NEVER

%%
s : A | x b ;
x : y ;
y : x ;
b : b NEVER ;
%%

int yylval;
static int n;

int yylex(void) { if (n++ == 0) return A; return 0; }

void yyerror(const char *s) { reported++; (void)s; }

int main(void) {
    if (yyparse() != 0) return 1;
    if (reported != 0) return 2;
    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "dead_rules_still_parse");
}

#[test]
fn test_productive_via_indirect_recursion_accepted() {
    // Guard the other direction: mutual recursion is fine as long as some
    // alternative bottoms out in terminals.
    let grammar = r#"
%token A B
%%
s : x ;
x : y B | A ;
y : x ;
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_three_way_reduce_reduce_counts_two_conflicts() {
    // Three empty rules collide on the same lookahead. yacc counts N-way
    // reduce/reduce as N-1 conflicts; this used to report a flat 1 regardless
    // of how many reductions collided.
    let grammar = r#"
%token X
%%
start : A X | B X | C X ;
A : /* empty */ ;
B : /* empty */ ;
C : /* empty */ ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(output.status.success(), "grammar should still generate");
    assert!(
        stderr.contains("2 reduce/reduce conflicts"),
        "three colliding reductions are 2 conflicts, got: {}",
        stderr
    );
}

#[test]
fn test_expect_rr_matches_three_way_conflict_count() {
    // The counting fix has to agree with %expect-rr, or the declaration is
    // unsatisfiable for any collision wider than two.
    let grammar = r#"
%token X
%expect-rr 2
%%
start : A X | B X | C X ;
A : /* empty */ ;
B : /* empty */ ;
C : /* empty */ ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "%expect-rr 2 should be satisfied: {}",
        stderr
    );
    assert!(
        !stderr.contains("reduce/reduce conflict"),
        "a matching %expect-rr should suppress the warning, got: {}",
        stderr
    );
}

// ---------------------------------------------------------------------------
// %nonassoc conflict resolution
// ---------------------------------------------------------------------------

/// Grammar body shared by the %nonassoc tests: a comparison operator declared
/// %nonassoc, so `1 < 2` parses and `1 < 2 < 3` must be a syntax error.
/// `$PRECS` is substituted with the precedence declarations under test.
const NONASSOC_DRIVER: &str = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static const char *in;
static int pos;
static int errs;
%}

%token NUM
$PRECS

%%
line : e ;
e : e '<' e | e '+' e | NUM ;
%%

int yylval;

int yylex(void) {
    while (in[pos] == ' ') pos++;
    if (in[pos] == '\0') return 0;
    if (in[pos] >= '0' && in[pos] <= '9') { yylval = in[pos++] - '0'; return NUM; }
    return in[pos++];
}

void yyerror(const char *s) { errs++; (void)s; }

static int run(const char *s) { in = s; pos = 0; errs = 0; return yyparse(); }

int main(void) {
    /* A single comparison is associative use of nothing: it must parse. */
    if (run("1 < 2") != 0 || errs != 0) return 1;
    /* Chained non-associative use must be rejected. */
    if (run("1 < 2 < 3") == 0 || errs == 0) return 2;
    /* A left-associative operator in the same grammar still chains. */
    if (run("1 + 2 + 3") != 0 || errs != 0) return 3;
    return 0;
}
"#;

#[test]
fn test_nonassoc_operator_rejects_chained_use() {
    // A state holding one reduce plus the %nonassoc error entry used to be
    // marked "consistent", i.e. reduce-without-reading-the-lookahead. The
    // internal table verifier caught the divergence and yacc died with a
    // panic (rc=101) before writing a usable y.tab.c.
    let grammar = NONASSOC_DRIVER.replace("$PRECS", "%nonassoc '<'\n%left '+'");
    run_end_to_end_both_modes(&grammar, "nonassoc_chained");
}

#[test]
fn test_nonassoc_as_highest_precedence_operator() {
    // Same defect, reached with the %nonassoc operator declared last (highest
    // precedence) rather than first.
    let grammar = NONASSOC_DRIVER.replace("$PRECS", "%left '+'\n%nonassoc '<'");
    run_end_to_end_both_modes(&grammar, "nonassoc_highest");
}

#[test]
fn test_nonassoc_alone_generates_without_internal_error() {
    // The smallest reproducer, generate-only: no other precedence declaration
    // at all. Asserts yacc exits cleanly rather than panicking out of
    // verify.rs, which would leave a truncated y.tab.c behind.
    let grammar = r#"
%token NUM
%nonassoc '<'
%%
e : e '<' e | NUM ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "%nonassoc alone must generate cleanly, got: {}",
        stderr
    );
    assert!(
        !stderr.contains("INTERNAL ERROR") && !stderr.contains("panicked"),
        "table verification must not fire, got: {}",
        stderr
    );
}

#[test]
fn test_nonassoc_error_entry_widens_action_table() {
    // The generated parser routes explicit error entries with `yyn ==
    // INT16_MIN`. That test is unreachable if the action table narrows to
    // int8_t, so the sentinel must keep the table at int16_t or wider.
    let grammar = r#"
%token NUM
%nonassoc '<'
%%
e : e '<' e | NUM ;
"#;

    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains("typedef int16_t yyaction_t;")
            || code.contains("typedef int32_t yyaction_t;"),
        "an INT16_MIN error entry must widen the action table, got typedef line: {:?}",
        code.lines().find(|l| l.contains("yyaction_t"))
    );
}

// ---------------------------------------------------------------------------
// `$` substitution respects C lexical context
// ---------------------------------------------------------------------------

#[test]
fn test_dollar_in_string_literal_is_not_substituted() {
    // `transform_action` scanned the raw action text with no lexical state, so
    // every `$` was a candidate wherever it sat: `printf("costs $1")` came out
    // as `printf("costs (yyvsp[0])")`. bison leaves both a string literal and a
    // comment alone. The `$1` outside them must still be substituted.
    let grammar = r#"
%token A
%%
s : A { printf("costs $1 and $$\n"); /* $1 */ x = $1; }
  ;
"#;

    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains(r#"printf("costs $1 and $$\n");"#),
        "a `$` inside a string literal must be copied through: {:?}",
        code.lines().find(|l| l.contains("costs"))
    );
    assert!(
        code.contains("/* $1 */"),
        "a `$` inside a comment must be copied through: {:?}",
        code.lines().find(|l| l.contains("costs"))
    );
    assert!(
        code.contains("x = (yyvsp[0]);"),
        "a `$` in code must still be substituted: {:?}",
        code.lines().find(|l| l.contains("costs"))
    );
}

#[test]
fn test_dollar_in_line_comment_and_char_literal_is_not_substituted() {
    let grammar = r#"
%token A
%%
s : A { c = '$'; // $1 in a line comment
        y = $1; }
  ;
"#;

    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains("c = '$';"),
        "a `$` char literal must be copied through: {:?}",
        code.lines().find(|l| l.contains("c = "))
    );
    assert!(
        code.contains("// $1 in a line comment"),
        "a `$` in a `//` comment must be copied through: {:?}",
        code.lines().find(|l| l.contains("line comment"))
    );
    assert!(
        code.contains("y = (yyvsp[0]);"),
        "a `$` in code after a line comment must still be substituted: {:?}",
        code.lines().find(|l| l.contains("y = "))
    );
}

#[test]
fn test_dollar_in_string_survives_to_runtime() {
    // The generated parser must actually print the literal text, so this fails
    // at run time rather than only in a text comparison.
    let grammar = r#"
%{
#include <stdio.h>
#include <string.h>
int yylex(void);
void yyerror(const char *s);
static char seen[64];
static int value;
%}

%token A

%%
s : A { snprintf(seen, sizeof seen, "costs $1"); value = $1; }
  ;
%%

static int done;
int yylex(void) { if (done) return 0; done = 1; yylval = 7; return A; }
void yyerror(const char *s) { (void)s; }

int main(void)
{
    if (yyparse() != 0)
        return 1;
    if (strcmp(seen, "costs $1") != 0)
        return 2;
    if (value != 7)
        return 3;
    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "dollar_in_string");
}

#[test]
fn test_escaped_quote_does_not_end_the_string() {
    // A `\"` inside a string literal must not be read as closing it, or the
    // `$1` after it falls back into code context and gets rewritten.
    let grammar = r#"
%token A
%%
s : A { printf("a\" $1 b"); z = $1; }
  ;
"#;

    let code = gen_and_read(&[], grammar, "y.tab.c");

    assert!(
        code.contains(r#"printf("a\" $1 b");"#),
        "an escaped quote must not end the string: {:?}",
        code.lines().find(|l| l.contains("printf"))
    );
    assert!(
        code.contains("z = (yyvsp[0]);"),
        "code after the string must still be substituted: {:?}",
        code.lines().find(|l| l.contains("z = "))
    );
}

// ---------------------------------------------------------------------------
// Semantic value of a reduction
// ---------------------------------------------------------------------------

#[test]
fn test_default_value_applies_to_rules_that_have_an_action() {
    // POSIX yacc, Grammar Rules in yacc: "By default, the value of a rule shall
    // be the value of the first element in it." That default is not conditional
    // on the rule having no action -- an action that never assigns $$ still
    // gets it. Emitting the assignment only in the action-less branch left
    // `yyval` holding the *previous* reduction's value, so `b` below came out
    // as 100 (a's value) instead of 9.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int noted;
%}

%token NUM

%%
line : a b   { if ($1 != 100) return 1;
               if ($2 != 9) return 2;
               return 0; }
     ;
a    : NUM   { $$ = 100; }
     ;
b    : NUM   { noted++; }
     ;
%%

int yylval;
static const int toks[] = { 7, 9 };
static int pos;

int yylex(void) {
    if (pos >= 2) return 0;
    yylval = toks[pos++];
    return NUM;
}

void yyerror(const char *s) { (void)s; }

int main(void) { (void)noted; return yyparse(); }
"#;

    run_end_to_end_both_modes(grammar, "default_value_with_action");
}

#[test]
fn test_default_value_is_the_first_element_even_when_it_is_a_literal() {
    // "the first element" is positional, not "the first non-terminal": for
    // `e : '(' NUM ')'` the default is the value of '(', not of NUM.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
%}

%token NUM

%%
line : e     { if ($1 != -999) return 1; return 0; }
     ;
e    : '(' NUM ')'
     ;
%%

int yylval;
static const char *in = "(7)";
static int pos;

int yylex(void) {
    char c = in[pos];
    if (c == '\0') return 0;
    pos++;
    if (c >= '0' && c <= '9') { yylval = c - '0'; return NUM; }
    yylval = -999;
    return c;
}

void yyerror(const char *s) { (void)s; }

int main(void) { return yyparse(); }
"#;

    run_end_to_end_both_modes(grammar, "default_value_literal_first");
}

#[test]
fn test_error_token_value_slot_is_initialized() {
    // The error-recovery shift bumped yyvsp without storing, so `$1` of the
    // error symbol read whatever the popped slot happened to hold. Here that
    // is the NUM already on the stack (5); a correct shift stores yylval at
    // the point of error (4242). Reading uninitialized memory is the real
    // defect -- the two distinct values are just what makes it observable.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int seen;
%}

%token NUM

%%
input : stmts ;
stmts : stmts stmt | stmt ;
stmt  : NUM NUM ';'
      | error ';'    { seen = $1; yyerrok; }
      ;
%%

int yylval;
static const char *in = "5@;";
static int pos;

int yylex(void) {
    char c = in[pos];
    if (c == '\0') return 0;
    pos++;
    if (c >= '0' && c <= '9') { yylval = c - '0'; return NUM; }
    yylval = 4242;
    return c;
}

void yyerror(const char *s) { (void)s; }

int main(void) {
    if (yyparse() != 0) return 1;
    if (seen != 4242) return 2;
    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "error_token_value_slot");
}

// ---------------------------------------------------------------------------
// Mid-rule actions
// ---------------------------------------------------------------------------

#[test]
fn test_mid_rule_action_reads_values_to_its_left() {
    // A mid-rule action is lowered to an empty production for a synthetic
    // non-terminal, and transform_action was handed *that* production's RHS
    // length (0) to resolve $n against. Every reference therefore landed past
    // the top of the value stack: `$1` emitted `yyvsp[1]` instead of
    // `yyvsp[0]`, reading whatever was above the stack. POSIX yacc, Grammar
    // Rules in yacc, requires the action to reach values to its left.
    //
    // Positions in the rule below, counting mid-rule actions as elements:
    //   $1 = A, $2 = the first mid-rule action, $3 = B,
    //   $4 = the second mid-rule action, $5 = C.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int saw_a, saw_mid, saw_b, saw_c;
%}

%token A B C

%%
s : A       { saw_a = $1; $$ = 99; }
    B       { saw_mid = $2; saw_b = $3; }
    C       { saw_c = $5; }
  ;
%%

int yylval;
static int n;

int yylex(void) {
    switch (n++) {
    case 0: yylval = 11; return A;
    case 1: yylval = 22; return B;
    case 2: yylval = 33; return C;
    }
    return 0;
}

void yyerror(const char *s) { (void)s; }

int main(void) {
    if (yyparse() != 0) return 1;
    if (saw_a != 11) return 2;    /* $1 in the first mid-rule action  */
    if (saw_mid != 99) return 3;  /* $2 = that action's own value     */
    if (saw_b != 22) return 4;    /* $3 in the second mid-rule action */
    if (saw_c != 33) return 5;    /* $5 in the final action           */
    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "mid_rule_reads_left");
}

#[test]
fn test_mid_rule_action_infers_union_tag_from_enclosing_rule() {
    // Type inference for $n used the lowered production's RHS too, so inside a
    // mid-rule action it always came up empty: the reference was emitted
    // untagged and, under %union, assigning the whole union to an int did not
    // compile at all.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
static int got;
%}

%union { int ival; char *sval; }

%token <ival> NUM
%token <sval> STR
%type <ival> s

%%
s : NUM   { got = $1; }
    STR   { $$ = $1; }
  ;
%%

YYSTYPE yylval;
static int n;

int yylex(void) {
    if (n == 0) { n++; yylval.ival = 55; return NUM; }
    if (n == 1) { n++; yylval.sval = "x"; return STR; }
    return 0;
}

void yyerror(const char *s) { (void)s; }

int main(void) {
    if (yyparse() != 0) return 1;
    if (got != 55) return 2;
    return 0;
}
"#;

    run_end_to_end_both_modes(grammar, "mid_rule_union_tag");
}

// ---------------------------------------------------------------------------
// Grammar-level diagnostics
// ---------------------------------------------------------------------------

#[test]
fn test_rule_for_a_declared_token_is_rejected() {
    // The LHS pass only registered a name it had not seen, so a name declared
    // with %token stayed a terminal. The LR closure never expands terminals,
    // so the rule was built and then silently dropped from the parser.
    let grammar = r#"
%token FOO
%%
s : FOO ;
FOO : 'a' ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        !output.status.success(),
        "a rule whose LHS is a token must be diagnosed, not silently dropped"
    );
    assert!(
        stderr.contains("which is a token") && stderr.contains("FOO"),
        "should name the token, got: {}",
        stderr
    );
}

#[test]
fn test_repeated_nonterminal_on_lhs_still_accepted() {
    // The same check must not trip on the ordinary case of one non-terminal
    // defined by several rules.
    let grammar = r#"
%token A
%%
s : x ;
x : A ;
x : A A ;
"#;

    run_yacc_both_modes(&[], grammar);
}

#[test]
fn test_rule_precedence_comes_from_the_last_terminal() {
    // POSIX yacc, Conflicts: a rule's precedence is that of "the last token or
    // literal in the body of the rule". Taking the last terminal that *has* a
    // precedence instead let `e : e '+' FOO e` inherit '+' and silently
    // resolve a shift/reduce conflict. bison 3.8 reports 1 conflict here.
    let grammar = r#"
%token NUM FOO
%left '+'
%%
e : e '+' FOO e
  | NUM
  ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        stderr.contains("1 shift/reduce conflict"),
        "FOO has no precedence, so the rule has none and the conflict stands; got: {}",
        stderr
    );
}

#[test]
fn test_rule_precedence_still_found_through_a_trailing_nonterminal() {
    // Non-terminals are neither tokens nor literals, so they must not clear
    // the precedence an earlier operator contributed -- otherwise every
    // ordinary `e : e '+' e` rule would start reporting conflicts.
    let grammar = r#"
%token NUM
%left '+'
%left '*'
%%
e : e '+' e
  | e '*' e
  | NUM
  ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(output.status.success(), "should generate: {}", stderr);
    assert!(
        !stderr.contains("conflict"),
        "operator precedence must still resolve these, got: {}",
        stderr
    );
}

#[test]
fn test_prec_still_overrides_the_last_terminal() {
    // %prec must win over whatever the last terminal says, including the new
    // "no precedence" answer.
    let grammar = r#"
%token NUM FOO
%left '+'
%%
e : e '+' FOO e %prec '+'
  | NUM
  ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(output.status.success(), "should generate: {}", stderr);
    assert!(
        !stderr.contains("conflict"),
        "%prec '+' must restore the resolution, got: {}",
        stderr
    );
}

#[test]
fn test_unary_minus_grammar_has_no_conflicts() {
    // The canonical %prec UMINUS shape, as a guard that the precedence change
    // did not disturb the usual calculator idiom.
    let grammar = r#"
%token NUM
%left '+' '-'
%left '*' '/'
%right UMINUS
%%
e : e '+' e | e '-' e | e '*' e | e '/' e
  | '-' e %prec UMINUS
  | NUM
  ;
"#;

    let output = run_yacc(&[], grammar);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(output.status.success(), "should generate: {}", stderr);
    assert!(
        !stderr.contains("conflict"),
        "the unary-minus idiom must stay conflict-free, got: {}",
        stderr
    );
}

// ---------------------------------------------------------------------------
// Token numbers with no declared terminal
// ---------------------------------------------------------------------------

/// Grammar shared by the $undefined tests: a line-oriented parser with an
/// `error` recovery rule, fed a token number that was never declared.
/// `$INPUT` is substituted with the C string literal the lexer walks.
const UNDECLARED_TOKEN_DRIVER: &str = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
extern int yynerrs;
static int recovered;
static int reported;
%}

%token NUM

%%
input : lines ;
lines : lines line | line ;
line  : NUM '\n'
      | error '\n'  { recovered++; yyerrok; }
      ;
%%

int yylval;
static const char *in = $INPUT;
static int pos;

int yylex(void) {
    char c = in[pos];
    if (c == '\0') return 0;
    pos++;
    if (c >= '0' && c <= '9') { yylval = c - '0'; return NUM; }
    if (c == '!') return 30000;   /* far above YYTRANSLATE_SIZE */
    return c;
}

void yyerror(const char *s) { reported++; (void)s; }

int main(void) {
    if (yyparse() != 0) return 1;
    /* Recovery must have happened *through* the error path: yyerror called
       once and yynerrs bumped, not a silent shift of the error token. */
    if (recovered != 1) return 2;
    if (reported != 1) return 3;
    if (yynerrs != 1) return 4;
    return 0;
}
"#;

#[test]
fn test_undeclared_token_number_is_a_syntax_error() {
    // yytranslate filled every unassigned token number with the *error*
    // token's dense index. In a state that can shift `error` -- which is any
    // grammar with a recovery rule -- an undeclared token was therefore
    // shifted as the error token: no yyerror() call, no yynerrs increment,
    // yyerrflag never set. '@' below is never declared.
    let grammar = UNDECLARED_TOKEN_DRIVER.replace("$INPUT", "\"@\\n1\\n\"");
    run_end_to_end_both_modes(&grammar, "undeclared_token");
}

#[test]
fn test_token_number_past_the_translate_table_is_a_syntax_error() {
    // Same path for a token number too large to index yytranslate at all,
    // which took the out-of-range fallback rather than the default fill.
    let grammar = UNDECLARED_TOKEN_DRIVER.replace("$INPUT", "\"!\\n1\\n\"");
    run_end_to_end_both_modes(&grammar, "out_of_range_token");
}

#[test]
fn test_undefined_placeholder_is_not_emitted_as_a_token_define() {
    // $undefined and the other internal symbols must stay out of y.tab.h --
    // their names are not C identifiers and the lexer must never name them.
    let grammar = r#"
%token NUM
%%
line : NUM '\n' | error '\n' ;
"#;

    let header = gen_and_read(&["-d"], grammar, "y.tab.h");

    assert!(
        !header.contains("undefined"),
        "y.tab.h must not define the internal placeholder, got: {}",
        header
    );
    assert!(
        header.contains("#define NUM"),
        "the user's token must still be defined, got: {}",
        header
    );
}

#[test]
fn test_description_file_lists_undefined_without_a_token_number() {
    // $undefined has no token number; the description file used to print a
    // placeholder 0, which reads as $end's number.
    let grammar = r#"
%token NUM
%%
line : NUM ;
"#;

    let output = gen_and_read(&["-v"], grammar, "y.output");

    assert!(
        output.contains("$undefined\n"),
        "expected a bare $undefined entry, got:\n{}",
        output
    );
    assert!(
        !output.contains("$undefined ("),
        "$undefined has no token number to print, got:\n{}",
        output
    );
}

// ---------------------------------------------------------------------------
// Debug symbol names and character-literal ranges
// ---------------------------------------------------------------------------

#[test]
fn test_debug_trace_names_symbols_correctly() {
    // yytname was emitted in raw symbol-id order, with non-terminals in among
    // the terminals, but every debug site indexes it with the dense terminal
    // index yytranslate yields. Reading NUM printed "$accept" and reading '+'
    // printed "NUM". This runs a parser with yydebug=1 and reads the trace --
    // the existing -t tests only grep the generated source, which is why the
    // mis-indexing survived them.
    let grammar = r#"
%{
#include <stdio.h>
int yylex(void);
void yyerror(const char *s);
extern int yydebug;
%}

%token NUM

%%
line : e ;
e : e '+' NUM | NUM ;
%%

int yylval;
static const char *in = "1+2";
static int pos;

int yylex(void) {
    char c = in[pos];
    if (c == '\0') return 0;
    pos++;
    if (c >= '0' && c <= '9') { yylval = c - '0'; return NUM; }
    return c;
}

void yyerror(const char *s) { (void)s; }

int main(void) { yydebug = 1; return yyparse(); }
"#;

    let temp_dir = TempDir::new().unwrap();
    let grammar_path = temp_dir.path().join("test.y");
    fs::write(&grammar_path, grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .args(["-t", grammar_path.to_str().unwrap()])
        .output()
        .expect("failed to execute yacc");
    assert!(
        output.status.success(),
        "yacc -t should succeed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let exe = crate::exe_path(temp_dir.path(), "trace");
    let compile = crate::c_compiler()
        .current_dir(temp_dir.path())
        .args([
            "-Wall",
            "-O2",
            "-Werror",
            "-o",
            exe.to_str().unwrap(),
            temp_dir.path().join("y.tab.c").to_str().unwrap(),
        ])
        .output()
        .expect("failed to execute cc");
    assert!(
        compile.status.success(),
        "cc should compile: {}",
        String::from_utf8_lossy(&compile.stderr)
    );

    let run = Command::new(&exe).output().expect("failed to run parser");
    assert!(run.status.success(), "parser should accept \"1+2\"");
    let trace = String::from_utf8_lossy(&run.stderr);

    assert!(
        trace.contains("Reading token NUM"),
        "NUM must be named NUM in the trace, got:\n{}",
        trace
    );
    assert!(
        trace.contains("Reading token '+'"),
        "'+' must be named '+' in the trace, got:\n{}",
        trace
    );
    assert!(
        !trace.contains("Reading token $accept"),
        "$accept is a non-terminal and can never be a lookahead, got:\n{}",
        trace
    );
}

#[test]
fn test_yytname_is_emitted_in_internal_symbol_order() {
    // The table's order is the contract the debug sites rely on: all terminals
    // in dense terminal-index order first, then the non-terminals -- which is
    // also the numbering yyr1 stores, so yytname[yyr1[n]] names the LHS.
    let grammar = r#"
%token NUM
%%
line : e ;
e : e '+' NUM | NUM ;
"#;

    let code = gen_and_read(&["-t"], grammar, "y.tab.c");
    let table = code
        .split("yytname[] =")
        .nth(1)
        .and_then(|rest| rest.split("};").next())
        .expect("y.tab.c should contain a yytname table");

    let names: Vec<&str> = table
        .lines()
        .filter_map(|l| l.trim().trim_end_matches(',').strip_prefix('"'))
        .filter_map(|l| l.strip_suffix('"'))
        .collect();

    assert_eq!(
        names,
        vec![
            // terminals, in dense terminal-index order
            "$end",
            "error",
            "$undefined",
            "NUM",
            "'+'",
            // then non-terminals
            "$accept",
            "line",
            "e",
        ],
        "yytname must be in internal symbol order"
    );
}

#[test]
fn test_multibyte_char_literal_rejected_in_a_declaration() {
    // get_or_add_symbol applied the 1..=255 range check to literals in rule
    // bodies, but a literal declared with %token/%left/... reached the symbol
    // table by name and skipped it. `%left '\u{20AC}'` was accepted with token
    // number 8364, inflating yytranslate to 8365 entries keyed on a value a
    // byte-oriented yylex can never return.
    for decl in ["%token", "%left", "%right", "%nonassoc"] {
        let grammar = format!("%token NUM\n{} '\u{20AC}'\n%%\ne : NUM ;\n", decl);
        let output = run_yacc(&[], &grammar);
        let stderr = String::from_utf8_lossy(&output.stderr);

        assert!(
            !output.status.success(),
            "{} '\u{20AC}' must be rejected",
            decl
        );
        assert!(
            stderr.contains("out of range") && stderr.contains("U+20AC"),
            "{} should report the offending codepoint, got: {}",
            decl,
            stderr
        );
    }
}

#[test]
fn test_ascii_char_literal_still_accepted_in_a_declaration() {
    // The check must not disturb the ordinary case, including the token number
    // a declared literal derives from its codepoint.
    let grammar = r#"
%token NUM
%left '+'
%%
e : e '+' e | NUM ;
"#;

    run_yacc_both_modes(&[], grammar);

    let code = gen_and_read(&[], grammar, "y.tab.c");
    assert!(
        code.contains("#define YYTRANSLATE_SIZE 258"),
        "a byte-range literal must not inflate yytranslate, got: {:?}",
        code.lines().find(|l| l.contains("YYTRANSLATE_SIZE"))
    );
}

/// The grammar file's name goes into `#line` as a C string literal, so a `\`
/// or `"` in it must be escaped -- every Windows path has backslashes.
#[test]
fn test_line_directive_escapes_the_file_name() {
    let grammar = r#"
%{
int x;
%}
%token NUM
%%
expr : NUM { $$ = $1; }
     ;
"#;
    let temp_dir = TempDir::new().unwrap();
    // A name with both characters where the file system allows them, and a
    // backslash-separated relative path on Windows.
    #[cfg(unix)]
    let name = "we\\ird\"name.y";
    #[cfg(windows)]
    let name = "sub\\name.y";
    if let Some(parent) = std::path::Path::new(name).parent() {
        fs::create_dir_all(temp_dir.path().join(parent)).unwrap();
    }
    fs::write(temp_dir.path().join(name), grammar).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_yacc"))
        .current_dir(temp_dir.path())
        .arg(name)
        .output()
        .expect("failed to execute yacc");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let code = fs::read_to_string(temp_dir.path().join("y.tab.c")).unwrap();
    let escaped = name.replace('\\', "\\\\").replace('"', "\\\"");
    let lines: Vec<&str> = code.lines().filter(|l| l.starts_with("#line")).collect();
    assert!(!lines.is_empty(), "no #line directives in:\n{code}");
    for line in lines {
        assert!(
            line.ends_with(&format!(" \"{escaped}\"")),
            "unescaped file name in {line:?}"
        );
    }
}

/// An output file that cannot be created is reported with the system's text
/// for the error, without Rust's "(os error N)" suffix.
#[test]
fn yacc_uncreatable_output_names_the_system_error() {
    let dir = plib::tmp::tempdir().unwrap();
    let grammar = dir.path().join("g.y");
    std::fs::write(&grammar, "%%\ns: 'a';\n").unwrap();
    let prefix = "/nonexistent/yacc-out";
    let target = format!("{prefix}.tab.c");
    let create_error = plib::diag::io_error_text(&std::fs::File::create(&target).unwrap_err());
    let out = plib::testing::run_test_base(
        "yacc",
        &["-b".into(), prefix.into(), grammar.to_str().unwrap().into()],
        b"",
    );
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(
        String::from_utf8_lossy(&out.stderr),
        format!("yacc: cannot create '{target}': {create_error}\n")
    );
}
