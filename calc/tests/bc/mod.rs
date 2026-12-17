//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use plib::testing::{run_test, TestPlan};

fn test_bc(program: &str, expected_output: &str) {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: program.to_string(),
        expected_out: String::from(expected_output),
        expected_err: String::from(""),
        expected_exit_code: 0,
    });
}

fn test_bc_with_math_library(program: &str, expected_output: &str) {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec!["-l".to_string()],
        stdin_data: program.to_string(),
        expected_out: String::from(expected_output),
        expected_err: String::from(""),
        expected_exit_code: 0,
    });
}

/// Write `contents` to a program file in `dir`, and return its path as an
/// operand.
fn program_file(dir: &plib::tmp::TempDir, contents: &[u8]) -> String {
    let path = dir.path().join("program.bc");
    std::fs::write(&path, contents).unwrap();
    path.to_string_lossy().into_owned()
}

/// Run `program` on standard input and again as a file operand, and expect
/// the same output, no diagnostics and success from both.
fn test_bc_stdin_and_file(program: &str, expected_output: &str) {
    test_bc(program, expected_output);
    let dir = plib::tmp::tempdir().unwrap();
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![program_file(&dir, program.as_bytes())],
        stdin_data: String::new(),
        expected_out: String::from(expected_output),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

macro_rules! test_bc {
    ($test_name:ident) => {
        test_bc(
            include_str!(concat!("./", stringify!($test_name), ".bc")),
            include_str!(concat!("./", stringify!($test_name), ".out")),
        )
    };
}

macro_rules! test_bc_l {
    ($test_name:ident) => {
        test_bc_with_math_library(
            include_str!(concat!("./", stringify!($test_name), ".bc")),
            include_str!(concat!("./", stringify!($test_name), ".out")),
        )
    };
}

#[test]
fn test_bc_add() {
    test_bc!(add)
}

// Diagnostics go to stderr, not stdout (audit #B2), prefixed with the utility
// name. Standard input here is a pipe, not a terminal, so the run is not
// interactive and the failure is reported in the exit status -- the same way a
// file operand reports it.
#[test]
fn test_bc_error_to_stderr() {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: String::from("1/0\nquit\n"),
        expected_out: String::new(),
        expected_err: String::from("bc: runtime error (line 1): division by zero\n"),
        expected_exit_code: 1,
    });
}

// A file operand that cannot be read: diagnostic to stderr, terminate with a
// non-zero exit status (audit #B11).
#[test]
fn test_bc_missing_file() {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec!["/nonexistent-bc-file.bc".to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: format!(
            "bc: /nonexistent-bc-file.bc: {}\n",
            crate::open_error("/nonexistent-bc-file.bc")
        ),
        expected_exit_code: 1,
    });
}

// POSIX limit maxima are enforced so pathological inputs cannot drive
// unbounded allocation (audit #B3 scale, #B4 obase, #B5 array index).
/// Assert that the program fails with a diagnostic containing `needle`.
fn bc_runtime_error_contains(program: &str, needle: &str) {
    let output = plib::testing::run_test_base("bc", &[], format!("{}\nquit\n", program).as_bytes());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains(needle),
        "expected stderr to contain {:?}, got {:?}",
        needle,
        stderr
    );
}

fn bc_runtime_error(program: &str, expected_err: &str) {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: format!("{program}\nquit\n"),
        expected_out: String::new(),
        expected_err: format!("bc: {expected_err}\n"),
        expected_exit_code: 1,
    });
}

#[test]
fn test_bc_scale_too_large() {
    bc_runtime_error(
        "scale=2147483648",
        "runtime error (line 1): scale is too large",
    );
}

#[test]
fn test_bc_obase_too_large() {
    bc_runtime_error(
        "obase=2147483648",
        "runtime error (line 1): obase is too large",
    );
}

#[test]
fn test_bc_array_index_out_of_bounds() {
    // POSIX: an array holds up to {BC_DIM_MAX} elements and is indexed from 0
    // to {BC_DIM_MAX}-1, so the last valid subscript is one below the limit.
    test_bc("a[16777215]=1\nquit\n", "");
    bc_runtime_error(
        "a[16777216]=1",
        "runtime error (line 1): array index out of bounds",
    );
    bc_runtime_error(
        "a[-1]=1",
        "runtime error (line 1): array index cannot be negative",
    );
}

/// POSIX bc, DESCRIPTION: bc "shall implement an arbitrary precision
/// calculator". Nothing asserted that at a size a machine word cannot hold,
/// which let `NONPOSIX.md` spend two years claiming bc used 128-bit fixed-width
/// integers.
#[test]
fn test_bc_arbitrary_precision_past_any_machine_word() {
    test_bc(
        "2^200\nquit\n",
        "1606938044258990275541962092341162602522202993782792835301376\n",
    );
    test_bc("2^64+1\nquit\n", "18446744073709551617\n");
}

/// The one real bound on precision, and the only reason bc appears in
/// `NONPOSIX.md` at all: a single operation may not build more than
/// `MAX_WORKING_DIGITS` (1e6) decimal digits. POSIX names `{BC_SCALE_MAX}`,
/// `{BC_BASE_MAX}`, `{BC_DIM_MAX}` and `{BC_STRING_MAX}` as the limits an
/// implementation may impose; a ceiling on a value's digit count is not one of
/// them, so this is a deviation rather than a permitted limit.
#[test]
fn test_bc_working_digit_cap() {
    // The guard is `exponent * digits(base) > 1e6`, so base 10 (two digits)
    // bites at 500000 and base 2 (one digit) at 1000000. Assert both sides of
    // each boundary, or the test would pass against any cap at all.
    test_bc("length(10^500000)\nquit\n", "500001\n");
    bc_runtime_error("10^500001", "runtime error (line 1): exponent is too large");
    test_bc("length(2^999999)\nquit\n", "301030\n");
    bc_runtime_error("2^1000001", "runtime error (line 1): exponent is too large");

    // The same cap reached through scale rather than an exponent reports the
    // other of the two messages `NONPOSIX.md` now quotes.
    bc_runtime_error(
        "scale=1000001; 1/3",
        "runtime error (line 1): number too large",
    );
}

/// The working-digit cap holds for multiplication and for literals too. A
/// product past it printed as 0, and a long literal was an "invalid digit".
#[test]
fn test_bc_working_digit_cap_for_products_and_literals() {
    let dir = plib::tmp::tempdir().unwrap();
    let path = program_file(&dir, b"scale=400000\nx=1/3\nscale=2000000\nx*x*x\n");
    let output = plib::testing::run_test_base("bc", &[path], b"");
    assert_eq!(output.stdout, b"");
    assert_eq!(
        String::from_utf8_lossy(&output.stderr),
        format!(
            "bc: runtime error ({} - line 4): number too large\n",
            dir.path().join("program.bc").display()
        )
    );

    // A literal of a million fractional digits is read, quickly; one more
    // digit is too large. (Standard input would be paced by the test
    // harness, so these are file operands.)
    let path = program_file(
        &dir,
        format!("x=.{}\nscale(x)\n", "7".repeat(1_000_000)).as_bytes(),
    );
    let start = std::time::Instant::now();
    let output = plib::testing::run_test_base("bc", &[path], b"");
    assert_eq!(output.stdout, b"1000000\n");
    assert!(start.elapsed().as_secs() < 30, "took {:?}", start.elapsed());
    let path = program_file(&dir, format!("x=.{}\n", "7".repeat(1_000_001)).as_bytes());
    let output = plib::testing::run_test_base("bc", &[path], b"");
    assert!(String::from_utf8_lossy(&output.stderr).ends_with("number too large\n"));

    // A quotient is held to the cap too, whatever the scale of its dividend.
    let path = program_file(&dir, b"scale=1000000\nx=1/3\nscale=2000000\nx/1\n");
    let output = plib::testing::run_test_base("bc", &[path], b"");
    assert_eq!(output.stdout, b"");
    assert!(String::from_utf8_lossy(&output.stderr).ends_with("number too large\n"));
}

/// A runtime error inside a function lists the calls that led to it, one
/// per line, with no trailing blanks or blank line.
#[test]
fn test_bc_call_trace_format() {
    let program = "define f(x) {\nreturn (x/0)\n}\nf(1)\n";
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: String::from(program),
        expected_out: String::new(),
        expected_err: String::from(
            "bc: runtime error: division by zero\ncall trace:\n=> 'f' at line 2\n=> <global scope> at line 4\n",
        ),
        expected_exit_code: 1,
    });
    let dir = plib::tmp::tempdir().unwrap();
    let path = program_file(&dir, program.as_bytes());
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![path.clone()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: format!(
            "bc: runtime error: division by zero\ncall trace:\n=> 'f' ({path}) at line 2\n=> <global scope> ({path}) at line 4\n"
        ),
        expected_exit_code: 1,
    });
}

/// POSIX: "references to any of these names from other functions that are
/// called from this function also refer to the new value". A callee saw the
/// global instead of the caller's parameter or auto.
#[test]
fn test_bc_dynamic_scoping() {
    test_bc(
        "define g(){\nreturn(a)\n}\ndefine f(a){\nreturn(g())\n}\na=1\nf(9)\nquit\n",
        "9\n",
    );
    test_bc(
        "define g(){\nreturn(x)\n}\ndefine f(){\nauto x\nx=5\nreturn(g())\n}\nx=1\nf()\nquit\n",
        "5\n",
    );
    // The caller's value must come back afterwards.
    test_bc("define f(a){\nreturn(a)\n}\na=1\nf(9)\na\nquit\n", "9\n1\n");
}

/// An array argument was always read from the global of that name, so passing
/// a local array on to another function passed the wrong array.
#[test]
fn test_bc_array_argument_uses_the_active_binding() {
    test_bc(
        "define g(x[]){\nreturn(x[0])\n}\ndefine f(x[]){\nreturn(g(x[]))\n}\nx[0]=99\nq[0]=7\nf(q[])\nquit\n",
        "7\n",
    );
    test_bc(
        "define g(x[]){\nreturn(x[0])\n}\ndefine f(){\nauto y[]\ny[0]=42\nreturn(g(y[]))\n}\nf()\nquit\n",
        "42\n",
    );
}

/// POSIX: `x op= v` is `x = x op v` "except that the named-expression shall
/// be evaluated only once". A subscript with a side effect ran twice, so
/// the sum was read from one element and stored in the next.
#[test]
fn test_bc_compound_assignment_evaluates_the_target_once() {
    test_bc("i=0\na[i++] += 5\ni\na[0]\na[1]\nquit\n", "1\n5\n0\n");
    test_bc(
        "define f(){\nx+=1\nreturn(0)\n}\nb[f()] += 7\nx\nb[0]\nquit\n",
        "1\n7\n",
    );
    // The target's value is read before the right side runs, as in GNU bc,
    // so a right side that changes the target does not feed into the sum.
    test_bc("a=1\na += (a=5)\na\nquit\n", "6\n");
    test_bc(
        "x=1\ndefine f(){\nx=10\nreturn(1)\n}\nx += f()\nx\nquit\n",
        "2\n",
    );
    // Every operator takes the same path.
    test_bc(
        "i=0\nc[0]=7\nc[i++] -= 2\nc[0]\ni=0\nc[i++] *= 3\nc[0]\ni=0\nc[i++] /= 5\nc[0]\ni=0\nc[i++] %= 2\nc[0]\ni=0\nc[i++] ^= 3\nc[0]\ni\nquit\n",
        "5\n15\n3\n1\n1\n1\n",
    );
}

/// `a[i] = v` picks its element before `v` runs, as GNU bc does and as
/// `a[i] op= v` does, so a value that changes `i` does not move the store.
#[test]
fn test_bc_assignment_resolves_its_target_first() {
    test_bc("i=0\nb[i] = (i=2)\nb[0]\nb[2]\nquit\n", "2\n0\n");
}

/// GNU bc accepts a newline between the `)` of an `if`, `while` or `for`
/// and its body, so `{` may open on the next line. Rejecting it on standard
/// input left the body to run on its own, unconditionally.
#[test]
fn test_bc_newline_before_a_body() {
    test_bc_stdin_and_file("x = 0\nif (x == 1)\n  x = 99\nx\n", "0\n");
    test_bc_stdin_and_file("if (1)\n  5\n", "5\n");
    test_bc_stdin_and_file("for (i=0; i<2; i++)\n{\ni\n}\n", "0\n1\n");
    test_bc_stdin_and_file("i = 0\nwhile (i < 2)\n{\ni += 1\ni\n}\n", "1\n2\n");
    // One newline, as in GNU bc: a blank line ends the statement, so an
    // abandoned `if (x)` at a terminal is reported instead of waiting.
    let output = plib::testing::run_test_base("bc", &[], b"if (1)\n\n5\n");
    assert!(String::from_utf8_lossy(&output.stderr).contains("expected an expression"));
    assert_eq!(output.status.code(), Some(1));
    // The body may still follow on the same line.
    test_bc_stdin_and_file("if (1) 5\nwhile (0) 6\n", "5\n");
}

/// GNU bc forms of a function definition: a newline before `{`, a body
/// starting on the `{` line, and `return` without parentheses.
#[test]
fn test_bc_gnu_function_forms() {
    test_bc_stdin_and_file("define f(x)\n{\nreturn (x)\n}\nf(3)\n", "3\n");
    test_bc_stdin_and_file("define f(x) { return (x*2) }\nf(3)\n", "6\n");
    test_bc_stdin_and_file("define f(x) { auto y; y = x; return (y) }\nf(4)\n", "4\n");
    test_bc_stdin_and_file("define f(x) {\nreturn x\n}\nf(3)\n", "3\n");
    test_bc_stdin_and_file("define f(x) {\nreturn x + 1\n}\nf(3)\n", "4\n");
    // `return (x) + 1` is the expression `(x) + 1`.
    test_bc_stdin_and_file("define f(x) {\nreturn (x) + 1\n}\nf(3)\n", "4\n");
    test_bc_stdin_and_file("define f(x) {\nreturn\n}\nf(3)\n", "0\n");
    test_bc_stdin_and_file("define f(x) {\nreturn ()\n}\nf(3)\n", "0\n");
    test_bc_stdin_and_file(
        "define f(x) { if (x) return; return (7) }\nf(0)\nf(1)\n",
        "7\n0\n",
    );
}

/// A mismatch used to bind the missing parameter to the global of the same
/// name, and silently drop extra arguments without evaluating them.
#[test]
fn test_bc_argument_count_mismatch_is_an_error() {
    bc_runtime_error(
        "define f(a,b){\nreturn(b)\n}\nb=5\nf(1)",
        "runtime error (line 5): wrong number of arguments",
    );
    bc_runtime_error(
        "define f(a){\nreturn(a)\n}\nf(1,2)",
        "runtime error (line 4): wrong number of arguments",
    );
}

/// POSIX makes scale, ibase and obase named expressions, so they increment.
#[test]
fn test_bc_register_increment() {
    // Postfix yields the old value, prefix the new one.
    test_bc("scale=1\nscale++\nscale\nquit\n", "1\n2\n");
    test_bc("scale=1\n++scale\nscale\nquit\n", "2\n2\n");
    test_bc("ibase=9\nibase--\nibase\nquit\n", "9\n8\n");
    // Stepping obase changes the base the result is then printed in: the old
    // value 16 and the new value 15 are both rendered in base 15. Verified
    // against GNU bc.
    test_bc("obase=16\nobase--\nobase\nquit\n", "11\n10\n");
    // The bounds still apply.
    bc_runtime_error(
        "ibase=16\nibase++",
        "runtime error (line 2): ibase must be between 2 and 16",
    );
    bc_runtime_error(
        "obase=2\nobase--",
        "runtime error (line 2): obase must be greater than 1",
    );
}

/// A negative value is out of range in the other direction; reporting it as
/// "too large" was simply wrong.
#[test]
fn test_bc_negative_register_diagnostics() {
    bc_runtime_error(
        "scale=-1",
        "runtime error (line 1): scale cannot be negative",
    );
    bc_runtime_error(
        "obase=-5",
        "runtime error (line 1): obase must be greater than 1",
    );
}

/// Recursion must report a limit rather than abort on a guard page.
#[test]
fn test_bc_runaway_recursion_is_diagnosed() {
    bc_runtime_error_contains(
        "define f(x){\nreturn(f(x))\n}\nf(1)",
        "evaluation nested too deeply",
    );
}

/// A sparse write must not allocate every element below it.
#[test]
fn test_bc_sparse_array() {
    test_bc("a[16777215]=7\na[16777215]\na[5]\nquit\n", "7\n0\n");
}

/// A file that exists but is not text is not an access failure.
#[test]
fn test_bc_non_text_file() {
    // Like standard input, a file runs as it is read, up to where it stops
    // being text; the rest of it is not read. The next operand still runs.
    let dir = plib::tmp::tempdir().unwrap();
    let path = program_file(&dir, b"1+1\n\xff\xfe\n3\n");
    let output = plib::testing::run_test_base("bc", std::slice::from_ref(&path), b"4\n");
    assert_eq!(output.stdout, b"2\n4\n");
    assert_eq!(
        String::from_utf8_lossy(&output.stderr),
        format!("bc: {path}: not a text file\n")
    );
    assert_eq!(output.status.code(), Some(1));
}

/// Input that stops in the middle of a construct must say so rather than exit
/// as though it had run.
#[test]
fn test_bc_incomplete_input_at_eof() {
    for program in ["define f(x) {\n", "\"abc\n", "/* abc\n", "{\n"] {
        let output = plib::testing::run_test_base("bc", &[], program.as_bytes());
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !stderr.is_empty(),
            "truncated input {program:?} produced no diagnostic"
        );
        assert_eq!(
            output.status.code(),
            Some(1),
            "truncated input {program:?} exited 0"
        );
    }
    // Complete input is still fine.
    let output = plib::testing::run_test_base("bc", &[], b"1+1\n");
    assert_eq!(output.status.code(), Some(0));
}

/// A program behaves the same as a file operand and on standard input.
///
/// POSIX: input "shall be executed as [it is] read". A runtime error ends
/// only the input item it occurs in, as in GNU bc. A syntax error in a
/// non-interactive run ends that input, so nothing after it runs out of
/// context; what came before it has already run.
#[test]
fn test_bc_file_and_stdin_agree() {
    let dir = plib::tmp::tempdir().unwrap();
    for (program, stdout, status) in [
        ("1/0\n", "", 1),
        ("1+\n", "", 1),
        ("1\n1/0\n2\n", "1\n2\n", 1),
        ("1\n2 +\n3\n", "1\n", 1),
        ("1\nquit\n@\n", "1\n", 0),
        ("if (1)\n\n5\n", "", 1),
        ("1\n@\n2\n", "1\n", 1),
        // A runtime error earlier in the item does not skip its `quit`.
        ("1/0; quit\n2\n", "", 1),
        ("define f() {\nreturn (1/0)\n}\nf(); quit\n2\n", "", 1),
    ] {
        let path = program_file(&dir, program.as_bytes());
        let as_file = plib::testing::run_test_base("bc", &[path], b"");
        let as_stdin = plib::testing::run_test_base("bc", &[], program.as_bytes());
        for (how, output) in [("file", &as_file), ("stdin", &as_stdin)] {
            assert_eq!(
                String::from_utf8_lossy(&output.stdout),
                stdout,
                "{program:?} as {how}"
            );
            assert_eq!(output.status.code(), Some(status), "{program:?} as {how}");
        }
    }
}

/// Diagnostics for standard input give the line in the whole input, not in
/// the input item being parsed.
#[test]
fn test_bc_stdin_diagnostics_count_input_lines() {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: String::from("1\n2\n3 +\n"),
        expected_out: String::from("1\n2\n"),
        expected_err: String::from(
            "bc: (standard_in):3:4: error: expected an expression, found newline\n",
        ),
        expected_exit_code: 1,
    });
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: String::from("1\n2\n3\n4/0\n"),
        expected_out: String::from("1\n2\n3\n"),
        expected_err: String::from("bc: runtime error (line 4): division by zero\n"),
        expected_exit_code: 1,
    });
    let output =
        plib::testing::run_test_base("bc", &[], b"define f(x) {\nreturn (x/0)\n}\n\n\nf(1)\n");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("'f' at line 2"), "{stderr:?}");
    assert!(stderr.contains("<global scope> at line 6"), "{stderr:?}");
}

/// Standard input is program text, read as it is: no line editing applies
/// to it, and it is held to the same rules as a file operand.
#[test]
fn test_bc_stdin_is_read_verbatim() {
    // A backspace inside a string is an ordinary character.
    let output = plib::testing::run_test_base("bc", &[], b"\"ab\x08c\"\n");
    assert_eq!(output.stdout, b"ab\x08c");
    assert_eq!(output.status.code(), Some(0));
    // Outside one it is an illegal character, as in a file.
    let output = plib::testing::run_test_base("bc", &[], b"12\x083\n");
    assert!(String::from_utf8_lossy(&output.stderr).contains("illegal character"));
    assert_eq!(output.status.code(), Some(1));
    // So is a carriage return.
    let output = plib::testing::run_test_base("bc", &[], b"1+1\r\n");
    assert!(String::from_utf8_lossy(&output.stderr).contains("illegal character '\\r'"));
    assert_eq!(output.status.code(), Some(1));
    // A long grapheme cluster followed by a backspace once panicked.
    let mut program = String::from("\"a");
    program.push_str(&"\u{301}".repeat(200));
    program.push_str("\u{8}\"\n");
    let output = plib::testing::run_test_base("bc", &[], program.as_bytes());
    assert_eq!(output.status.code(), Some(0));
    // Long output is continued across lines; take that back out.
    let stdout = String::from_utf8(output.stdout)
        .unwrap()
        .replace("\\\n", "");
    assert_eq!(stdout, program[1..program.len() - 2]);
}

/// Standard input that is not text is reported where it stops being text.
#[test]
fn test_bc_stdin_that_is_not_text() {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
    let output = plib::testing::run_test_base("bc", &[], b"1\n\xff\n2\n");
    assert_eq!(output.stdout, b"1\n");
    assert_eq!(
        String::from_utf8_lossy(&output.stderr),
        "bc: (standard_in): not a text file\n"
    );
    assert_eq!(output.status.code(), Some(1));
}

/// A long construct on standard input is parsed once, not once per line:
/// a 20,000-line function took 90 seconds.
#[test]
fn test_bc_long_construct_on_stdin_is_linear() {
    let mut program = String::from("define f() {\n");
    for _ in 0..20_000 {
        program.push_str("x = x + 1\n");
    }
    program.push_str("}\nf()\nx\n");
    // Standard input from a file: the test harness paces piped input.
    let dir = plib::tmp::tempdir().unwrap();
    let path = program_file(&dir, program.as_bytes());
    let start = std::time::Instant::now();
    let output = std::process::Command::new(plib::testing::get_binary_path("bc"))
        .stdin(std::fs::File::open(&path).unwrap())
        .output()
        .unwrap();
    let elapsed = start.elapsed();
    assert_eq!(output.stdout, b"0\n20000\n");
    // A generous bound: it was 90 seconds, and is milliseconds. The unit
    // test `a_long_body_is_parsed_once` pins the cause deterministically.
    assert!(elapsed.as_secs() < 30, "took {elapsed:?}");
}

/// A failed write is reported, not ignored and not a panic. Writing to
/// /dev/full always fails with ENOSPC.
#[test]
fn test_bc_write_error_is_reported() {
    let full = match std::fs::OpenOptions::new().write(true).open("/dev/full") {
        Ok(file) => file,
        Err(_) => return, // no /dev/full on this host
    };
    let dir = plib::tmp::tempdir().unwrap();
    let path = dir.path().join("program.bc");
    // Enough output to leave the buffer and reach the device.
    std::fs::write(&path, "for(i=0;i<5000;++i) i\n").unwrap();

    let output = std::process::Command::new(plib::testing::get_binary_path("bc"))
        .arg(&path)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::from(full))
        .stderr(std::process::Stdio::piped())
        .spawn()
        .and_then(|child| child.wait_with_output())
        .expect("failed to run bc");

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_ne!(
        output.status.code(),
        Some(101),
        "bc panicked on a write failure: {stderr}"
    );
    assert_eq!(
        output.status.code(),
        Some(1),
        "expected a failure status, got {:?} ({stderr})",
        output.status.code()
    );
    assert!(
        stderr.contains(&crate::full_device_error()),
        "expected the write failure to be named, got {stderr:?}"
    );
    assert!(
        !stderr.contains("(os error"),
        "Rust's errno parenthetical must not reach the user: {stderr:?}"
    );
}

/// The math library carries guard digits through its argument reductions, so
/// results are correct to the scale asked for. Without them e() and l() were
/// wrong in their leading digits for a large argument: e(10) at scale 2 gave
/// 19656.33 against a true 22026.46. Every value here matches GNU bc.
#[test]
fn test_bc_math_library_accuracy() {
    let cases = [
        ("scale=20\ne(1)\n", "2.71828182845904523536\n"),
        ("scale=20\nl(2)\n", "0.69314718055994530941\n"),
        ("scale=20\ns(1)\n", "0.84147098480789650665\n"),
        ("scale=20\ne(-2)\n", "0.13533528323661269189\n"),
        // 4*a(1) multiplies the truncated a(1), as bc arithmetic requires.
        ("scale=20\n4*a(1)\n", "3.14159265358979323844\n"),
        // The cases that used to be wrong in their leading digits.
        ("scale=2\ne(10)\n", "22026.46\n"),
        ("scale=5\ne(10)\n", "22026.46579\n"),
        ("scale=5\nl(100)\n", "4.60517\n"),
        // Large arguments to e() need guard digits proportional to log10(e^x),
        // not just log2(x), and a() must reduce iteratively so large inputs
        // converge quickly rather than stalling near 1.
        (
            "scale=20\ne(50)\n",
            "5184705528587072464087.45332293348538482746\n",
        ),
        (
            "scale=20\ne(100)\n",
            "26881171418161354484126255515800135873611118.77374192241519160861\n",
        ),
        ("scale=2\ne(50)\n", "5184705528587072464087.45\n"),
        (
            "scale=5\ne(100)\n",
            "26881171418161354484126255515800135873611118.77374\n",
        ),
        ("scale=20\na(10^15)\n", "1.57079632679489561923\n"),
        ("scale=20\na(-10^15)\n", "-1.57079632679489561923\n"),
    ];
    for (program, expected) in cases {
        test_bc_with_math_library(&format!("{program}quit\n"), expected);
    }
}

// x^0 is 1 with scale 0, regardless of the scale register (audit #B8).
#[test]
fn test_bc_pow_zero_scale() {
    test_bc("scale=5\n2.5^0\nquit\n", "1\n");
}

// Trivial bases (0, 1, -1) stay O(1) in size for arbitrarily large exponents
// and must not trip the working-digit exponent cap.
#[test]
fn test_bc_pow_trivial_bases_large_exponent() {
    test_bc(
        "1^10000000\n0^10000000\n(-1)^10000000\n(-1)^10000001\n1^100000000000000000000\n(-1)^100000000000000000001\nscale=3\n1.00^10000000\n(-1)^-10000001\nscale(0.00^10000000)\nquit\n",
        "1\n0\n1\n-1\n1\n-1\n1.000\n-1.000\n3\n",
    );
    bc_runtime_error("0^-10000000", "runtime error (line 1): division by zero");
}

// Regression: `quit` inside a `for` body within a function definition must not
// panic. Per bc semantics quit takes effect when the definition is read, so
// the statements after the definition are never executed (matches GNU bc).
#[test]
fn test_bc_quit_in_for_in_function() {
    test_bc(
        "1\ndefine f(x){\nfor(i=0;i<5;i++){\nif(i==3)quit\n}\n}\n2\nf(0)\n3\n",
        "1\n",
    );
}

/// POSIX: quit stops bc "at the point where the statement occurs in the
/// input". A runtime error earlier in the same input item abandoned the item
/// before its quit was seen, and bc read on.
#[test]
fn test_bc_quit_after_a_runtime_error() {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec![],
        stdin_data: String::from("1/0; quit\n2\n"),
        expected_out: String::new(),
        expected_err: String::from("bc: runtime error (line 1): division by zero\n"),
        expected_exit_code: 1,
    });
}

/// POSIX: `quit` stops execution at the point it is read, even inside an
/// `if`, `for`, or `while` statement — so a `while (1)` loop containing an
/// unexecuted `if (0) quit` must terminate immediately rather than looping
/// forever, and statements inside the enclosing construct must not execute.
#[test]
fn test_bc_quit_in_nested_control_flow() {
    test_bc("if (1) { 1; if (0) quit; 2 }\n3\n", "");
    test_bc("for (i = 0; i < 3; i++) { i; if (0) quit }\n3\n", "");
    test_bc("while (1) { 1; if (0) quit }\n3\n", "");
    test_bc("{ 1; if (0) quit; 2 }\n3\n", "1\n");
}

/// POSIX NUMBER requires at least one digit, so a bare `.` is a lexical error
/// rather than zero, while `.5`, `5.`, and `.\<newline>5` remain valid.
#[test]
fn test_bc_bare_dot_is_rejected() {
    for program in [".\n", "1 + .\n"] {
        let output = plib::testing::run_test_base("bc", &[], program.as_bytes());
        assert_eq!(output.status.code(), Some(1), "{program:?} should fail");
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("illegal character '.'"),
            "unexpected stderr for {program:?}: {:?}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
    test_bc(".5\n5.\n.\\\n5\n", "0.5\n5\n0.5\n");
}

/// Duplicate parameter or auto names of the same kind (scalar or array) are
/// rejected at definition time, while a scalar and array of the same letter
/// belong to distinct namespaces and remain allowed.
#[test]
fn test_bc_duplicate_function_variables_rejected() {
    for program in [
        "define f(a, a) {\nreturn(a)\n}\n",
        "define f(a[], a[]) {\nreturn(0)\n}\n",
        "define f() {\nauto a, a\nreturn(a)\n}\n",
        "define f() {\nauto a[], a[]\nreturn(0)\n}\n",
        "define f(a) {\nauto a\nreturn(a)\n}\n",
        "define f(a[]) {\nauto a[]\nreturn(0)\n}\n",
    ] {
        let output = plib::testing::run_test_base("bc", &[], program.as_bytes());
        assert_eq!(output.status.code(), Some(1), "{program:?} should fail");
        assert!(
            !output.stderr.is_empty(),
            "{program:?} should report a diagnostic"
        );
    }
    test_bc(
        "define f(a, a[]) {\nreturn(a + a[0])\n}\nb[0] = 10\nf(5, b[])\n",
        "15\n",
    );
    test_bc(
        "define f(a) {\nauto a[]\na[0] = 10\nreturn(a + a[0])\n}\nf(5)\n",
        "15\n",
    );
    test_bc(
        "define f() {\nauto a, a[]\na = 5\na[0] = 10\nreturn(a + a[0])\n}\nf()\n",
        "15\n",
    );
}

/// Repeating `-l` on the command line is accepted like standard getopt flags.
#[test]
fn test_bc_repeated_math_library_flag() {
    run_test(TestPlan {
        cmd: String::from("bc"),
        args: vec!["-l".to_string(), "-l".to_string()],
        stdin_data: String::from("scale\nquit\n"),
        expected_out: String::from("20\n"),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

#[test]
fn test_bc_arrays_are_passed_to_function_by_value() {
    test_bc!(arrays_are_passed_to_function_by_value)
}

#[test]
fn test_bc_assignment_of_a_single_value_to_base_register_is_hexadecimal() {
    test_bc!(assignment_of_a_single_value_to_base_register_is_hexadecimal)
}

#[test]
fn test_bc_assign_to_array_item() {
    test_bc!(assign_to_array_item)
}

#[test]
fn test_bc_assign_to_function_local_does_not_change_global() {
    test_bc!(assign_to_function_local_does_not_change_global)
}

#[test]
fn test_bc_assign_to_variable() {
    test_bc!(assign_to_variable)
}

#[test]
fn test_bc_break_out_of_loop() {
    test_bc!(break_out_of_loop)
}

#[test]
fn test_bc_comments() {
    test_bc!(comments)
}

#[test]
fn test_bc_compound_assignment() {
    test_bc!(compound_assignment)
}

#[test]
fn test_bc_define_empty_function() {
    test_bc!(define_empty_function)
}

#[test]
fn test_bc_define_function_with_locals() {
    test_bc!(define_function_with_locals)
}

#[test]
fn test_bc_define_function_with_parameters() {
    test_bc!(define_function_with_parameters)
}

#[test]
fn test_bc_div() {
    test_bc!(div)
}

#[test]
fn test_bc_empty_return_returns_zero() {
    test_bc!(empty_return_returns_zero)
}

#[test]
fn test_bc_for_loop() {
    test_bc!(for_loop)
}

#[test]
fn test_bc_function_returns_correct_value() {
    test_bc!(function_returns_correct_value)
}

#[test]
fn test_bc_function_with_no_return_returns_zero() {
    test_bc!(function_with_no_return_returns_zero)
}

#[test]
fn test_bc_if() {
    test_bc!(if)
}

#[test]
fn test_bc_length() {
    test_bc!(length)
}

#[test]
fn test_bc_mod() {
    test_bc!(mod)
}

#[test]
fn test_bc_mul() {
    test_bc!(mul)
}

#[test]
fn test_bc_multiline_numbers() {
    test_bc!(multiline_numbers)
}

#[test]
fn test_bc_operator_precedence() {
    test_bc!(operator_precedence)
}

// GNU extension: a relational expression anywhere an expression may be, with
// the value 1 or 0. Relational operators bind looser than assignment and
// associate to the left, so `a = 2 > 1` is `(a = 2) > 1` and writes 1.
#[test]
fn test_bc_relational_expressions() {
    test_bc!(relational_expressions)
}

#[test]
fn test_bc_output_base_1097() {
    test_bc!(output_base_1097)
}

#[test]
fn test_bc_output_base_14() {
    test_bc!(output_base_14)
}

#[test]
fn test_bc_output_base_67() {
    test_bc!(output_base_67)
}

#[test]
fn test_bc_output_base_6() {
    test_bc!(output_base_6)
}

// POSIX bc, Operations in bc: a statement that is an expression writes its
// value "unless the main operator is an assignment". The formal Grammar makes
// `'(' expression ')'` a production distinct from
// `named_expression ASSIGN_OP expression`, so a parenthesized assignment's
// main operator is *not* an assignment and its value is written. Both .out
// files are GNU bc's own output.
#[test]
fn test_bc_parenthesized_assignment_prints() {
    test_bc!(parenthesized_assignment_prints)
}

#[test]
fn test_bc_parenthesized_base_register_assignment() {
    test_bc!(parenthesized_base_register_assignment)
}

#[test]
fn test_bc_postfix_decrement() {
    test_bc!(postfix_decrement)
}

#[test]
fn test_bc_postfix_increment() {
    test_bc!(postfix_increment)
}

#[test]
fn test_bc_pow() {
    test_bc!(pow)
}

#[test]
fn test_bc_prefix_decrement() {
    test_bc!(prefix_decrement)
}

#[test]
fn test_bc_prefix_increment() {
    test_bc!(prefix_increment)
}

#[test]
fn test_bc_quit() {
    test_bc!(quit)
}

#[test]
fn test_bc_quit_in_unexecuted_code() {
    test_bc!(quit_in_unexecuted_code)
}

#[test]
fn test_bc_read_base_10() {
    test_bc!(read_base_10)
}

#[test]
fn test_bc_read_base_15() {
    test_bc!(read_base_15)
}

#[test]
fn test_bc_read_base_2() {
    test_bc!(read_base_2)
}

#[test]
fn test_bc_scale() {
    test_bc!(scale)
}

#[test]
fn test_bc_sqrt() {
    test_bc!(sqrt)
}

#[test]
fn test_bc_strings() {
    test_bc!(strings)
}

#[test]
fn test_bc_sub() {
    test_bc!(sub)
}

#[test]
fn test_bc_unary_minus() {
    test_bc!(unary_minus)
}

#[test]
fn test_bc_uninitialized_variables_are_zero() {
    test_bc!(uninitialized_variables_are_zero)
}

#[test]
fn test_bc_while_loop() {
    test_bc!(while_loop)
}

#[test]
fn test_bc_compile_math_library() {
    test_bc_with_math_library("quit\n", "");
}

#[test]
fn test_bc_ln_to_scale_17() {
    test_bc_l!(ln_to_scale_17)
}

#[test]
fn test_bc_atan_to_scale_17() {
    test_bc_l!(atan_to_scale_17)
}

#[test]
fn test_bc_sin_to_scale_18() {
    test_bc_l!(sin_to_scale_18)
}

#[test]
fn test_bc_cos_to_scale_18() {
    test_bc_l!(cos_to_scale_18)
}

/// A failed write is reported once, in the common form, whether it surfaces
/// at the flush after an input item or in the middle of executing one.
#[cfg(target_os = "linux")]
#[test]
fn test_bc_write_error_message() {
    use plib::testing::assert_write_error_message_on_full_device;
    // Output small enough to sit in the buffer until the flush.
    assert_write_error_message_on_full_device("bc", &[], b"1+1\n", 1);
    // Enough output to fill the buffer while the loop runs.
    let dir = plib::tmp::tempdir().unwrap();
    let path = program_file(&dir, b"for(i=0;i<5000;++i) i\n");
    assert_write_error_message_on_full_device("bc", &[&path], b"", 1);
}
