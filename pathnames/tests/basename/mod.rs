//
// Copyright (c) 2024 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use plib::testing::{os_bytes, run_test, run_test_os, TestPlan, TestPlanOs};

#[test]
fn basename_basic() {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: vec![String::from("/usr/bin/env")],
        stdin_data: String::new(),
        expected_out: String::from("env\n"),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

#[test]
fn basename_trailing_slash() {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: vec![String::from("/usr/bin/")],
        stdin_data: String::new(),
        expected_out: String::from("bin\n"),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

#[test]
fn basename_with_suffix() {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: vec![String::from("/usr/bin/env"), String::from("v")],
        stdin_data: String::new(),
        expected_out: String::from("en\n"),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

#[test]
fn basename_current_directory() {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: vec![String::from(".")],
        stdin_data: String::new(),
        expected_out: String::from(".\n"),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

#[test]
fn basename_empty_path() {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: vec![String::from("")],
        stdin_data: String::new(),
        expected_out: String::from("\n"),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

fn basename_case(args: &[&str], out: &str) {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: args.iter().map(|s| String::from(*s)).collect(),
        stdin_data: String::new(),
        expected_out: String::from(out),
        expected_err: String::new(),
        expected_exit_code: 0,
    });
}

// POSIX step 3: a string of all <slash> characters yields a single <slash>.
// Previously these panicked (Path::file_name() == None).
#[test]
fn basename_root() {
    basename_case(&["/"], "/\n");
}

#[test]
fn basename_double_slash() {
    basename_case(&["//"], "/\n");
}

#[test]
fn basename_triple_slash() {
    basename_case(&["///"], "/\n");
}

// Final component "..": no <slash>, so the result is "..". Previously panicked.
#[test]
fn basename_dotdot() {
    basename_case(&[".."], "..\n");
}

#[test]
fn basename_trailing_dotdot() {
    basename_case(&["a/b/.."], "..\n");
}

// POSIX step 6: a suffix identical to the resulting string is NOT removed.
#[test]
fn basename_suffix_identical_to_result() {
    basename_case(&["/usr/bin/env", "env"], "env\n");
}

// The suffix must be applied to the final component, after trailing slashes
// are trimmed -- not to the whole pathname.
#[test]
fn basename_suffix_with_trailing_slash() {
    basename_case(&["src/dir/", "ir"], "d\n");
}

// Unknown leading-hyphen flags before `--` must be rejected as invalid options.
#[test]
fn basename_unknown_option_rejected() {
    for flag in ["-n", "-z", "--unknown"] {
        let out = std::process::Command::new(plib::testing::get_binary_path("basename"))
            .arg(flag)
            .output()
            .unwrap();
        assert_ne!(
            out.status.code(),
            Some(0),
            "expected error for basename {flag}"
        );
        assert!(
            out.stdout.is_empty(),
            "unexpected stdout for basename {flag}: {:?}",
            out.stdout
        );
    }
}

#[test]
fn basename_double_dash_then_hyphen() {
    basename_case(&["--", "-n"], "-n\n");
    basename_case(&["--", "-h"], "-h\n");
    basename_case(&["--", "--help"], "--help\n");
    basename_case(&["--", "-V"], "-V\n");
    basename_case(&["--", "--version"], "--version\n");
    basename_case(&["--", "-a", "-b"], "-a\n");
    basename_case(&["--", "foo-h", "-h"], "foo\n");
}

// Once the pathname operand has been seen, option parsing stops so a suffix
// matching `-h`, `-V`, `--help`, or `--version` is treated as a suffix.
#[test]
fn basename_suffix_resembling_help_or_version() {
    basename_case(&["foo-h", "-h"], "foo\n");
    basename_case(&["foo-V", "-V"], "foo\n");
    basename_case(&["foo--help", "--help"], "foo\n");
    basename_case(&["foo--version", "--version"], "foo\n");
    basename_case(&["-", "-"], "-\n");
    basename_case(&["-"], "-\n");
}

#[test]
fn basename_edge_cases() {
    // Empty suffix leaves component intact.
    basename_case(&["/usr/bin/env", ""], "env\n");
    // Suffix longer than component leaves component intact.
    basename_case(&["a", "abc"], "a\n");
    // Multiple leading/trailing slashes and `.` final component.
    basename_case(&["//foo"], "foo\n");
    basename_case(&["///foo///"], "foo\n");
    basename_case(&["a/b/."], ".\n");
    // Newline in directory prefix only (not in output) is allowed.
    basename_case(&["a\nb/c"], "c\n");
    // Newline removed by suffix stripping (not in output) is allowed.
    basename_case(&["foo\nbar", "\nbar"], "foo\n");

    // Missing operands and extra operands must fail.
    for bad in [&[][..], &["--"], &["a", "b", "c"], &["--", "a", "b", "c"]] {
        let out = std::process::Command::new(plib::testing::get_binary_path("basename"))
            .args(bad)
            .output()
            .unwrap();
        assert_ne!(out.status.code(), Some(0), "expected error for {bad:?}");
        assert!(out.stdout.is_empty(), "unexpected stdout for {bad:?}");
    }

    // --help / -h / --version / -V before the first operand still succeed.
    for flag in ["-h", "--help", "-V", "--version"] {
        let out = std::process::Command::new(plib::testing::get_binary_path("basename"))
            .arg(flag)
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(0), "flag={flag}");
        assert!(!out.stdout.is_empty(), "flag={flag}");
    }
}

// FUTURE DIRECTIONS: an embedded <newline> in the output is treated as an error.
#[test]
fn basename_newline_is_error() {
    run_test(TestPlan {
        cmd: String::from("basename"),
        args: vec![String::from("foo\nbar")],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::from("basename: result contains a newline character\n"),
        expected_exit_code: 1,
    });
}

/// A pathname operand is a byte string, not a character string, so `basename`
/// must pass through bytes that are not valid UTF-8 (#B4).
///
/// `TestPlan::args` is `Vec<String>` and cannot express such an operand, which
/// is why this box sat open as "code path is byte-clean; explicit test
/// deferred". `TestPlanOs` takes `OsString` arguments and compares output
/// byte-exactly — a lossy comparison would mask the very corruption being
/// tested for.
#[test]
fn basename_non_utf8_operand() {
    // 0xFF and 0xFE are not valid UTF-8 in any position.
    run_test_os(TestPlanOs {
        cmd: String::from("basename"),
        args: vec![os_bytes(b"/tmp/\xff\xfename")],
        stdin_data: Vec::new(),
        expected_out: b"\xff\xfename\n".to_vec(),
        expected_err: Vec::new(),
        expected_exit_code: 0,
    });
}

/// The suffix operand must be byte-compared too, not UTF-8-decoded.
#[test]
fn basename_non_utf8_suffix() {
    run_test_os(TestPlanOs {
        cmd: String::from("basename"),
        args: vec![os_bytes(b"/tmp/file\xff\xfe"), os_bytes(b"\xff\xfe")],
        stdin_data: Vec::new(),
        expected_out: b"file\n".to_vec(),
        expected_err: Vec::new(),
        expected_exit_code: 0,
    });
}

#[cfg(target_os = "linux")]
#[test]
fn basename_write_error_on_full_device() {
    // A failed write to standard output is "basename: write error: REASON",
    // with the system's text for the error and exit status 1.
    plib::testing::assert_write_error_message_on_full_device("basename", &["/a/b"], b"", 1);
}
