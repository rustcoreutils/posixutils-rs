//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod autotools;

use plib::testing::{get_binary_path, run_test, run_test_with_checker, TestPlan};
use std::fs;
use std::path::Path;
use std::process::{Command, Output, Stdio};

/// Unescape newlines from .out file format
fn unescape_newlines(input: &str) -> String {
    input.replace("\\n", "\n")
}

/// Parse the .out file format (key=value lines).
///
/// Returns only what a test actually compares. The format grew under the
/// `m4/test-manager` crate, which generated these files and read keys back out
/// of them; that crate was deleted when the suite moved to `TestPlan`, and the
/// keys it alone consumed were left parsed into values nothing read.
///
/// `expect_error` and `stdout_regex` survive as recognised keys because they
/// still document a fixture's intent, but the behaviour they once selected is
/// now chosen by *which macro* registers the test -- `m4_test_expect_error!`
/// or `m4_test_regex!`. An unrecognised key is a hard error rather than a
/// shrug: `ignore=true` sat in four of these files claiming those tests were
/// skipped, when the field had no reader and all four had been running, and
/// passing, the whole time.
fn parse_out_file(content: &str) -> (String, String, i32) {
    let mut stdout = String::new();
    let mut stderr = String::new();
    let mut status = 0i32;

    for line in content.lines() {
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        if let Some((key, value)) = line.split_once('=') {
            match key {
                "stdout" => stdout = unescape_newlines(value),
                "stderr" => stderr = unescape_newlines(value),
                "status" => status = value.parse().unwrap_or(0),
                // Recognised, and deliberately not acted on here: the macro
                // that registers the test selects the checker.
                "expect_error" | "stdout_regex" => {}
                other => panic!(
                    "unknown key {other:?} in a .out fixture; \
                     add it to parse_out_file or delete it, do not leave it \
                     to be silently ignored"
                ),
            }
        }
    }

    (stdout, stderr, status)
}

/// Load a fixture and create a TestPlan
fn load_fixture(name: &str) -> TestPlan {
    let base = Path::new("fixtures/integration_tests");

    // Check if this is a .args file (CLI args test) or .m4 file (stdin test)
    let args_path = base.join(format!("{}.args", name));
    let m4_path = base.join(format!("{}.m4", name));
    let out_path = base.join(format!("{}.out", name));

    let out_content = fs::read_to_string(&out_path)
        .unwrap_or_else(|_| panic!("Failed to read {}", out_path.display()));
    let (expected_out, expected_err, expected_exit_code) = parse_out_file(&out_content);

    if args_path.exists() {
        // CLI args test - args are in the file content
        let args_content = fs::read_to_string(&args_path)
            .unwrap_or_else(|_| panic!("Failed to read {}", args_path.display()));
        let args: Vec<String> = args_content.split_whitespace().map(String::from).collect();

        TestPlan {
            cmd: String::from("m4"),
            args,
            stdin_data: String::new(),
            expected_out,
            expected_err,
            expected_exit_code,
        }
    } else {
        // stdin-based test
        let input = fs::read_to_string(&m4_path)
            .unwrap_or_else(|_| panic!("Failed to read {}", m4_path.display()));

        TestPlan {
            cmd: String::from("m4"),
            args: vec![],
            stdin_data: input,
            expected_out,
            expected_err,
            expected_exit_code,
        }
    }
}

/// Checker for expect_error tests - only check that stderr is non-empty if expected
fn expect_error_checker(plan: &TestPlan, output: &Output) {
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(stdout.as_ref(), &plan.expected_out, "stdout mismatch");

    // For expect_error, we only check that stderr is non-empty if expected
    if !plan.expected_err.is_empty() {
        assert!(!output.stderr.is_empty(), "expected stderr to be non-empty");
    }

    assert_eq!(
        output.status.code(),
        Some(plan.expected_exit_code),
        "exit code mismatch"
    );
}

/// Checker for stdout_regex tests
fn stdout_regex_checker(regex_pattern: &str) -> impl Fn(&TestPlan, &Output) + '_ {
    move |plan: &TestPlan, output: &Output| {
        let stdout = String::from_utf8_lossy(&output.stdout);
        let re = regex::Regex::new(regex_pattern).unwrap();
        assert!(
            re.is_match(&stdout),
            "stdout doesn't match regex: {}\nActual stdout: {}",
            regex_pattern,
            stdout
        );

        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(stderr.as_ref(), &plan.expected_err, "stderr mismatch");

        assert_eq!(
            output.status.code(),
            Some(plan.expected_exit_code),
            "exit code mismatch"
        );
    }
}

// Macro for standard fixture tests
macro_rules! m4_test {
    ($name:ident) => {
        #[test]
        fn $name() {
            run_test(load_fixture(stringify!($name)));
        }
    };
}

// Macro for expect_error tests
macro_rules! m4_test_expect_error {
    ($name:ident) => {
        #[test]
        fn $name() {
            run_test_with_checker(load_fixture(stringify!($name)), expect_error_checker);
        }
    };
}

/// Remove the file a `maketemp`/`mkstemp` fixture made: its output is the
/// file's name. Only a name under the fixtures' own `/tmp/m4-` template is
/// touched.
fn remove_made_temp(stdout: &[u8]) {
    let stdout = String::from_utf8_lossy(stdout);
    let name = stdout.trim_end();
    if name.starts_with("/tmp/m4-") && !name.contains("..") {
        let _ = fs::remove_file(name);
    }
}

// Macro for stdout_regex tests. Their fixtures (maketemp, mkstemp) print the
// name of a file m4 just created; it is removed before the output is judged,
// so a failure leaves nothing behind in /tmp either.
macro_rules! m4_test_regex {
    ($name:ident, $regex:expr) => {
        #[test]
        fn $name() {
            let plan = load_fixture(stringify!($name));
            let check = stdout_regex_checker($regex);
            run_test_with_checker(plan, |plan, output| {
                remove_made_temp(&output.stdout);
                check(plan, output);
            });
        }
    };
}

// ============================================================================
// Standard tests
// ============================================================================

m4_test!(bsd);
m4_test!(bsd_math);
m4_test!(changecom);
m4_test!(changequote);
m4_test!(decr);
m4_test!(define);
m4_test!(define_args);
m4_test!(define_eval_order_unquoted);
m4_test!(define_eval_syntax_order_quoted_evaluated);
m4_test!(define_eval_syntax_order_quoted_unevaluated);
m4_test!(define_eval_syntax_order_unquoted);
m4_test!(define_hanging_quotes);
m4_test!(define_invalid_macro_name);
m4_test!(define_iterative);
m4_test!(define_iterative_2);
m4_test!(define_nested);
m4_test!(define_nested_first_arg);
m4_test!(define_order_defined);
m4_test!(define_order_undefined);
m4_test!(define_pushpopdef_undefine);
m4_test!(define_stacked);
m4_test!(define_undefine_order);
m4_test!(define_undefine_operand_order);
m4_test!(defn);
m4_test!(defn_builtin_rename);
m4_test!(dollar_hash_args);
m4_test!(divert);
m4_test!(divert_large);
m4_test!(divert_nested);
m4_test!(divert_nested_2);
m4_test!(divert_nested_3);
m4_test!(divert_nested_4);
m4_test!(dnl);
m4_test!(dnl_nested);
m4_test!(dumpdef);
m4_test!(eval);
m4_test!(eval_base_literals);
m4_test!(eval_radix);
m4_test!(eval_shift_precedence);
m4_test!(evaluation_order);
// file test needs the actual file path (uses __file__ macro), not stdin
#[test]
fn file() {
    run_test(TestPlan {
        cmd: String::from("m4"),
        args: vec![String::from("fixtures/integration_tests/file.m4")],
        stdin_data: String::new(),
        expected_out: String::from(
            "fixtures/integration_tests/file.m4\nfixtures/integration_tests/include/file.m4",
        ),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}
m4_test!(forloop_nested);
m4_test!(forloop_simple);
m4_test!(forward_file_order);
m4_test!(ifdef);
m4_test!(ifelse);
m4_test!(include);
m4_test!(include_divert);
m4_test!(incr);
m4_test!(index);
m4_test!(index_empty_second_arg);
m4_test!(len);
m4_test!(m4exit_error);
m4_test!(m4exit_no_args);
m4_test!(m4exit_success);
m4_test!(m4wrap);
m4_test!(m4wrap_rescan);
m4_test!(macro_errprint_evaluation);
m4_test!(macro_errprint_no_evaluation);
m4_test!(macro_errprint_no_evaluation_quoted);
m4_test!(recurse);
m4_test!(recursive_defines);
m4_test!(redefine_inbuilt);
m4_test!(reverse);
m4_test!(shift);
m4_test!(sinclude);
m4_test!(substr);
m4_test!(synclines_1);
m4_test!(synclines_2);
m4_test!(synclines_divert);
m4_test!(synclines_literals);
m4_test!(synclines_undivert_empty);
m4_test!(syscmd_sysval);
m4_test!(trace);
m4_test!(translit);
m4_test!(translit_single_arg);
m4_test!(changecom_single_arg);
m4_test!(two_files);
m4_test!(undivert);
m4_test!(undivert_2);
m4_test!(undivert_current);
m4_test!(undivert_nested);

// ============================================================================
// Expect error tests (stderr may not match exactly)
// ============================================================================

m4_test_expect_error!(define_number_parsing);
m4_test_expect_error!(define_parse_brackets);
m4_test_expect_error!(define_quoted_number_stacked);
m4_test_expect_error!(define_unquoted_number_arg);
m4_test_expect_error!(dumpdef_notexist);
m4_test_expect_error!(divert_survives_failed_operand);
m4_test_expect_error!(incr_non_numeric);
m4_test_expect_error!(missing_file_operand);
m4_test_expect_error!(eval_divide_by_zero);
m4_test_expect_error!(eval_modulo_by_zero);
m4_test_expect_error!(index_too_few_args);
m4_test_expect_error!(quoted_nested_eof_in_string);

// ============================================================================
// Regex stdout tests (output contains random/variable data)
// ============================================================================

m4_test_regex!(maketemp, r"^/tmp/m4-.{6}$");
m4_test_regex!(mkstemp, r"^/tmp/m4-.{6}$");

// ============================================================================
// Command-line option-argument validation
// ============================================================================

// A -D or -U name that is not a name token is a usage error. Both used to
// `.expect()` on the parse, printing the Debug spelling of a clap::Error and
// aborting with 101; they now render like any other bad option-argument.
#[test]
fn define_option_rejects_a_name_starting_with_a_digit() {
    run_test(TestPlan {
        cmd: String::from("m4"),
        args: vec![String::from("-D9bad=x"), String::from("/dev/null")],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::from("error: invalid value '9bad=x' for '-D <name[=value]>'\n"),
        expected_exit_code: 2,
    });
}

// POSIX m4, EXTENDED DESCRIPTION, leaves an ifelse of fewer than three
// arguments unspecified, so where to warn is a quality call, and GNU m4 draws
// it at exactly two: two comparands with no branch warns, while one argument or
// none is silent. This warned for all three.
#[test]
fn ifelse_warns_at_two_arguments_but_not_fewer() {
    for args in ["ifelse()", "ifelse(a)"] {
        run_test(TestPlan {
            cmd: String::from("m4"),
            args: vec![],
            stdin_data: format!("{}\n", args),
            expected_out: String::from("\n"),
            expected_err: String::new(),
            expected_exit_code: 0,
        });
    }
    run_test_with_checker(
        TestPlan {
            cmd: String::from("m4"),
            args: vec![],
            stdin_data: String::from("ifelse(a,a)\n"),
            expected_out: String::from("\n"),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(
                stderr.contains("too few arguments to builtin `ifelse'"),
                "expected the two-argument warning, got {stderr:?}"
            );
        },
    );
}

#[test]
fn undefine_option_rejects_a_name_starting_with_a_digit() {
    run_test(TestPlan {
        cmd: String::from("m4"),
        args: vec![String::from("-U9bad"), String::from("/dev/null")],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::from("error: invalid value '9bad' for '-U <name>'\n"),
        expected_exit_code: 2,
    });
}

// ============================================================================
// GNU m4 differential gate
// ============================================================================

/// The oldest GNU m4 this gate's expectations have been checked against.
const MIN_GNU_VERSION: (u32, u32, u32) = (1, 4, 19);

/// The reference's self-reported version, if it is a GNU m4 at least
/// [`MIN_GNU_VERSION`].
///
/// The gate used to take any executable at `/usr/bin/m4` and call it GNU m4.
/// That premise is false on macOS, whose `/usr/bin/m4` is a different
/// implementation: it disagrees with us -- and with GNU M4 1.4.19 -- on
/// `eval`'s `!` and `~`, on quote handling in `define_hanging_quotes`, and on
/// `define_nested_first_arg`, while *our* output is byte-identical on both
/// platforms. Comparing against it said nothing about this m4's correctness
/// and turned macOS CI red for an environment difference.
///
/// The version floor matters as much as the name. These fixtures encode one
/// reference implementation's answers, and GNU m4 has changed some of them
/// between releases (`m4wrap` ordering, for one). A gate that silently
/// compared against a different version would report a difference that is not
/// a regression.
fn gnu_m4_version(bin: &std::ffi::OsStr) -> Option<String> {
    let out = Command::new(bin).arg("--version").output().ok()?;
    let text = String::from_utf8_lossy(&out.stdout).into_owned();
    let first = text.lines().next()?.trim().to_string();
    parse_gnu_m4_version(&first)
        .is_some_and(|v| v >= MIN_GNU_VERSION)
        .then_some(first)
}

/// Parse `m4 (GNU M4) 1.4.19` into `(1, 4, 19)`.
///
/// Returns `None` for anything that does not announce itself as GNU M4, which
/// is what a BSD m4 -- or a `--version` it does not understand -- yields.
fn parse_gnu_m4_version(line: &str) -> Option<(u32, u32, u32)> {
    let rest = line.split("GNU M4").nth(1)?;
    // "m4 (GNU M4) 1.4.19" leaves ") 1.4.19": the version is the first run of
    // digits and dots, not the first whitespace-separated token, which is ")".
    let rest = rest.trim_start_matches(|c: char| !c.is_ascii_digit());
    let token: String = rest
        .chars()
        .take_while(|c| c.is_ascii_digit() || *c == '.')
        .collect();
    if token.is_empty() {
        return None;
    }
    let mut parts = token.split('.').map(|p| p.parse::<u32>());
    let major = parts.next()?.ok()?;
    let minor = parts.next().unwrap_or(Ok(0)).ok()?;
    let patch = parts.next().unwrap_or(Ok(0)).ok()?;
    Some((major, minor, patch))
}

#[test]
fn gnu_m4_version_identifies_the_reference() {
    // What GNU m4 actually prints.
    assert_eq!(parse_gnu_m4_version("m4 (GNU M4) 1.4.19"), Some((1, 4, 19)));
    assert_eq!(parse_gnu_m4_version("m4 (GNU M4) 1.4.6"), Some((1, 4, 6)));
    assert_eq!(parse_gnu_m4_version("m4 (GNU M4) 2.0"), Some((2, 0, 0)));

    // Anything that is not GNU m4 -- macOS's BSD m4 prints no such line, and
    // does not accept --version at all.
    assert_eq!(parse_gnu_m4_version(""), None);
    assert_eq!(parse_gnu_m4_version("m4: illegal option -- -"), None);
    assert_eq!(parse_gnu_m4_version("usage: m4 [-gPs] ..."), None);
    assert_eq!(parse_gnu_m4_version("m4 (BSD m4) 1.0"), None);

    // The floor is what keeps a different GNU release from reporting its own
    // changed behaviour as our regression.
    assert!(parse_gnu_m4_version("m4 (GNU M4) 1.4.6").unwrap() < MIN_GNU_VERSION);
    assert!(parse_gnu_m4_version("m4 (GNU M4) 1.4.19").unwrap() >= MIN_GNU_VERSION);
}

#[test]
fn gnu_m4_version_rejects_a_reference_that_is_not_gnu_m4() {
    // A real executable that is not m4 at all must be refused, not compared
    // against: this is the macOS failure in miniature.
    assert_eq!(gnu_m4_version("/bin/cat".as_ref()), None);
    assert_eq!(gnu_m4_version("/nonexistent_m4_zz".as_ref()), None);
}

/// Run every stdin-driven fixture through both this m4 and the system's GNU
/// m4, and require the stdout to agree.
///
/// The 85 committed `.out` files are frozen snapshots: they say what this
/// implementation produced when they were written, not what m4 is supposed to
/// produce. Nothing in the crate had ever compared against a reference, which
/// is how `m4/docs/Compatibility.md` came to assert a breadth-first
/// argument-expansion incompatibility that had stopped being true.
///
/// Skipped, loudly, when GNU m4 is not installed -- CI must stay green without
/// it, but a silent skip would make this gate exactly the kind of claim it
/// exists to check.
///
/// stdout only. stderr wording is deliberately ours (the utility name, and the
/// diagnostics reworded over the last several commits), and diverging there is
/// not a semantic difference. Fixtures whose output is not a function of the
/// input alone are named and excluded.
#[test]
fn gnu_m4_differential() {
    const GNU: &str = "/usr/bin/m4";

    // maketemp/mkstemp generate random filenames by design, so no two runs of
    // any implementation agree, let alone two implementations.
    const NONDETERMINISTIC: &[&str] = &["maketemp", "mkstemp"];

    let Some(version) = gnu_m4_version(GNU.as_ref()) else {
        eprintln!(
            "skipping gnu_m4_differential: {GNU} is absent, or is not a GNU m4 \
             new enough to compare against (this gate's expectations were \
             validated against GNU M4 {MIN_GNU_VERSION:?} and later)"
        );
        return;
    };

    let base = Path::new("fixtures/integration_tests");
    let mut compared = 0usize;
    let mut differing: Vec<String> = Vec::new();

    let mut entries: Vec<_> = fs::read_dir(base)
        .expect("fixture directory")
        .filter_map(Result::ok)
        .map(|e| e.path())
        .filter(|p| p.extension().is_some_and(|e| e == "m4"))
        .collect();
    entries.sort();

    for path in entries {
        let name = path.file_stem().unwrap().to_string_lossy().to_string();
        if NONDETERMINISTIC.iter().any(|n| name.contains(n)) {
            continue;
        }
        // `.args` fixtures drive the CLI, not stdin; their argv lives in a
        // separate file and several reference paths relative to the crate.
        if base.join(format!("{name}.args")).exists() {
            continue;
        }
        let Ok(input) = fs::read_to_string(&path) else {
            continue;
        };

        let run = |bin: &std::ffi::OsStr| -> Option<String> {
            let mut child = Command::new(bin)
                .current_dir(base)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::null())
                .spawn()
                .ok()?;
            use std::io::Write;
            let _ = child.stdin.as_mut()?.write_all(input.as_bytes());
            let out = child.wait_with_output().ok()?;
            Some(String::from_utf8_lossy(&out.stdout).into_owned())
        };

        let (Some(ours), Some(theirs)) =
            (run(get_binary_path("m4").as_os_str()), run(GNU.as_ref()))
        else {
            continue;
        };
        compared += 1;
        if ours != theirs {
            differing.push(format!("{name}:\n  ours: {ours:?}\n  gnu : {theirs:?}"));
        }
    }

    eprintln!("gnu_m4_differential: compared {compared} fixtures against {version:?}");
    assert!(
        compared >= 50,
        "the gate compared only {compared} fixtures; it is not exercising the suite"
    );
    assert!(
        differing.is_empty(),
        "{} of {compared} fixtures disagree with GNU m4:\n{}",
        differing.len(),
        differing.join("\n")
    );
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn m4_option_argument_may_begin_with_hyphen() {
    for opt in ["-D", "-U"] {
        plib::testing::assert_hyphen_option_argument("m4", &[opt, "-zq", "--help"]);
    }
}

// A write error on output that does not end in a <newline> is reported: that
// output sat in stdout's line buffer until exit, where the error was lost.
#[test]
fn m4_reports_write_error_on_final_partial_line() {
    plib::testing::assert_write_error_on_full_device("m4", &[], b"x", 1);
}

#[cfg(target_os = "linux")]
#[test]
fn m4_write_error_on_full_device() {
    // A failed write to standard output is "m4: write error: REASON",
    // with the system's text for the error and exit status 1.
    plib::testing::assert_write_error_message_on_full_device("m4", &[], b"x\n", 1);
}

#[cfg(target_os = "linux")]
#[test]
fn m4_partial_line_write_error_on_full_device() {
    // A failed write to standard output is "m4: write error: REASON",
    // with the system's text for the error and exit status 1.
    plib::testing::assert_write_error_message_on_full_device("m4", &[], b"x", 1);
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("m4", &["--help"], b"", 1);
}

/// A failed read of an input file is reported with the system's text for the
/// error, without Rust's "(os error N)" suffix.
#[cfg(target_os = "linux")]
#[test]
fn m4_read_error_names_the_system_error() {
    let dir = plib::tmp::tempdir().unwrap();
    let path = dir.path().to_str().unwrap().to_string();
    let read_error = plib::diag::io_error_text(&std::fs::read(&path).unwrap_err());
    let out = plib::testing::run_test_base("m4", std::slice::from_ref(&path), b"");
    assert_ne!(out.status.code(), Some(0));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains(&read_error), "{stderr:?}");
    assert!(!stderr.contains("(os error"), "{stderr:?}");
}
