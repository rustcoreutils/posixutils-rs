//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::fs::{remove_file, File};
use std::io::Write;
use std::process::{Child, Command, Stdio};

use plib::testing::{get_binary_path, run_test, run_test_base, TestPlan};

use posixutils_make::error_code::ErrorCode;

pub fn run_test_not_comparing_error_message(plan: TestPlan) {
    let output = run_test_base(&plan.cmd, &plan.args, plan.stdin_data.as_bytes());

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(stdout, plan.expected_out);

    assert_eq!(output.status.code(), Some(plan.expected_exit_code));
    if plan.expected_exit_code == 0 {
        assert!(output.status.success());
    }
}

fn run_test_helper_without_error_message(
    args: &[&str],
    expected_output: &str,
    expected_exit_code: i32,
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test_not_comparing_error_message(TestPlan {
        cmd: String::from("make"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::from(expected_output),
        expected_err: String::new(),
        expected_exit_code,
    });
}

fn run_test_helper(
    args: &[&str],
    expected_output: &str,
    expected_error: &str,
    expected_exit_code: i32,
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test(TestPlan {
        cmd: String::from("make"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::from(expected_output),
        expected_err: String::from(expected_error),
        expected_exit_code,
    });
}

fn run_test_with_stdin_helper(
    args: &[&str],
    stdin_data: &str,
    expected_output: &str,
    expected_error: &str,
    expected_exit_code: i32,
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test(TestPlan {
        cmd: String::from("make"),
        args: str_args,
        stdin_data: String::from(stdin_data),
        expected_out: String::from(expected_output),
        expected_err: String::from(expected_error),
        expected_exit_code,
    });
}

fn run_test_helper_with_setup_and_destruct(
    args: &[&str],
    expected_output: &str,
    expected_error: &str,
    expected_exit_code: i32,
    setup: impl FnOnce(),
    destruct: impl FnOnce(),
) {
    setup();
    run_test_helper(args, expected_output, expected_error, expected_exit_code);
    destruct();
}

fn manual_test_helper(args: &[&str]) -> Child {
    let test_bin_path = get_binary_path("make");

    // Create and spawn the command
    Command::new(test_bin_path)
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to spawn command")
}

mod arguments {

    use super::*;

    #[test]
    fn dash_cap_c() {
        run_test_helper(
            &["-C", "tests/makefiles/arguments/dash_cap_c"],
            "cat works.txt\nChanged directory\n",
            "",
            0,
        )
    }

    #[test]
    fn dash_cap_s() {
        run_test_helper(
            &["-SC", "tests/makefiles/arguments/dash_cap_s"],
            "OK\n",
            "make: [bar] execution error: 1\n",
            2,
        )
    }

    #[test]
    fn dash_f() {
        run_test_helper(
            &["-f", "tests/makefiles/arguments/dash_f.mk"],
            "echo \"Changed makefile\"\nChanged makefile\n",
            "",
            0,
        )
    }

    #[test]
    fn dash_p() {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(["-p", "-f", "/dev/null"])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        let stdout = String::from_utf8_lossy(&output.stdout);
        // POSIX make, OPTIONS (-p): "the complete set of macro definitions and
        // target descriptions"; the format is unspecified, so this is makefile
        // syntax. POSIX Example 8 runs exactly this to view the built-in rules,
        // so it must succeed on a makefile with no targets.
        assert!(stdout.contains("# macros"), "stdout: {stdout}");
        assert!(stdout.contains("CC = c17"), "stdout: {stdout}");
        assert!(stdout.contains("# inference rules"), "stdout: {stdout}");
        assert!(stdout.contains(".c.o:"), "stdout: {stdout}");
        assert!(stdout.ends_with('\n'), "dump must end with a newline");
        assert_eq!(output.status.code(), Some(0));
    }

    // The dump reports what was actually parsed, not a hand-maintained table:
    // the makefile's own macros and rules appear alongside the built-ins.
    #[test]
    fn dash_p_reports_the_parsed_makefile() {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args([
                "-pn",
                "-f",
                "tests/makefiles/arguments/dash_p/with_phony.mk",
            ])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        let stdout = String::from_utf8_lossy(&output.stdout);
        assert!(stdout.contains("# rules"), "stdout: {stdout}");
        assert!(stdout.contains("clean:"), "stdout: {stdout}");
        assert_eq!(output.status.code(), Some(0));
    }

    // The dump is makefile syntax, so it parses as one.
    #[test]
    fn dash_p_output_is_a_makefile() {
        let bin = get_binary_path("make");
        let dump = Command::new(&bin)
            .args(["-p", "-f", "/dev/null"])
            .output()
            .expect("failed to run make");
        let path = plib::testing::TempFile::new("roundtrip.mk", &dump.stdout);
        let reparsed = Command::new(&bin)
            .arg("-f")
            .arg(&path)
            .arg("-n")
            .arg(".c.o")
            .output()
            .expect("failed to run make");
        // It parses: the failure mode we are excluding is a parse error (4).
        assert_ne!(reparsed.status.code(), Some(4), "dump did not re-parse");
    }

    #[test]
    fn dash_r() {
        run_test_helper(
            &["-r"],
            "",
            "make: no makefile\n",
            ErrorCode::NoMakefile.into(),
        )
    }

    #[test]
    fn dash_i() {
        run_test_helper(
            &["-if", "tests/makefiles/arguments/dash_i.mk"],
            "exit 1\necho Ignored\nIgnored\n",
            "",
            0,
        )
    }

    #[test]
    fn dash_n() {
        run_test_helper(
            &["-nf", "tests/makefiles/arguments/dash_n.mk"],
            "exit 1\n",
            "",
            0,
        );
    }

    #[test]
    fn dash_s() {
        run_test_helper(
            &["-sf", "tests/makefiles/arguments/dash_s.mk"],
            "Silent\n",
            "",
            0,
        )
    }

    #[test]
    fn dash_t() {
        let remove_touches = || {
            let dir = "tests/makefiles/arguments/dash_t";
            for i in 1..=2 {
                let _ = remove_file(format!("{dir}/rule{i}"));
            }
        };

        run_test_helper_with_setup_and_destruct(
            &["-tC", "tests/makefiles/arguments/dash_t/"],
            "touch rule2\ntouch rule1\n",
            "",
            0,
            remove_touches,
            remove_touches,
        )
    }

    #[test]
    fn dash_q() {
        run_test_helper(
            &["-qf", "tests/makefiles/arguments/dash_q/cc_target.mk"],
            "",
            "",
            1,
        );
    }
    #[test]
    fn dash_k() {
        run_test_helper(
            &["-kf", "tests/makefiles/arguments/dash_k.mk"],
            "OK\necho 12\n12\n",
            "make: [bar] execution error: 1\nmake: Target z not remade because of errors\n",
            2,
        );
    }

    // Audit #4: `-k` must not report failure (or exit nonzero) when every
    // target builds successfully.
    #[test]
    fn dash_k_success() {
        run_test_helper(
            &["-kf", "tests/makefiles/arguments/dash_k_success.mk"],
            "a-ok\nb-ok\n",
            "",
            0,
        );
    }

    // Audit #10: multiple `-f` makefiles shall be processed in order.
    #[test]
    fn multiple_dash_f() {
        run_test_helper(
            &[
                "-f",
                "tests/makefiles/arguments/multi_f/a.mk",
                "-f",
                "tests/makefiles/arguments/multi_f/b.mk",
                "b",
            ],
            "from-b\n",
            "",
            0,
        );
    }
}

// Audit #15 (internal macros) and #13 (MAKEFLAGS) exercised end-to-end.
mod internal_macros {
    use super::*;

    // `$^` removes duplicate prerequisites; `$+` keeps them in order.
    #[test]
    fn caret_and_plus() {
        run_test_helper(
            &["-f", "tests/makefiles/macros/internal.mk"],
            "caret a b\nplus a b a\n",
            "",
            0,
        );
    }

    // Audit #36: the recipe shell comes from the `SHELL` macro. It used to be
    // inert because `Make::macros` was always empty, so every recipe ran under
    // /bin/sh no matter what the makefile said. `/bin/echo` as the shell makes
    // the invocation visible instead of running it.
    #[test]
    fn shell_macro_selects_the_recipe_shell() {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(["-f", "tests/makefiles/macros/shell_macro.mk"])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        let stdout = String::from_utf8_lossy(&output.stdout);
        // What /bin/echo prints back is its own argument list, which proves
        // /bin/echo -- not /bin/sh -- ran the recipe. Only the tail is
        // asserted: GNU coreutils echo consumes the leading `-e` as its
        // "enable escapes" flag, while the BSD echo on macOS prints it, so the
        // agreement to assert is the invocation, not the platform's opinion of
        // `-e`.
        assert!(
            stdout.trim_end().ends_with("-c echo hi"),
            "stdout: {stdout}"
        );
        assert_eq!(output.status.code(), Some(0));
    }

    fn run_env_export(extra_env: Option<(&str, &str)>, args: &[&str]) -> String {
        let bin = get_binary_path("make");
        let mut cmd = Command::new(bin);
        cmd.arg("-f")
            .arg("tests/makefiles/macros/env_export.mk")
            .args(args);
        if let Some((k, v)) = extra_env {
            cmd.env(k, v);
        }
        let output = cmd
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        String::from_utf8_lossy(&output.stdout).to_string()
    }

    // POSIX make, Macros: a macro defined in a makefile "shall not be added to
    // the environment of make if they are not already in its environment".
    // Wiring #36 made `Make::macros` non-empty for the first time, which turned
    // `init_env`'s unconditional export into a live leak.
    #[test]
    fn makefile_macro_absent_from_env_is_not_exported() {
        let stdout = run_env_export(None, &[]);
        assert_eq!(stdout, "MYMACRO=[]\n", "stdout: {stdout}");
    }

    // The same section leaves updating an existing variable unspecified; we
    // update it, matching GNU make.
    #[test]
    fn makefile_macro_present_in_env_is_updated() {
        let stdout = run_env_export(Some(("MYMACRO", "fromenv")), &[]);
        assert_eq!(stdout, "MYMACRO=[frommakefile]\n", "stdout: {stdout}");
    }

    // Under -e the environment wins over the makefile.
    #[test]
    fn dash_e_lets_the_environment_win() {
        let stdout = run_env_export(Some(("MYMACRO", "fromenv")), &["-e"]);
        assert_eq!(stdout, "MYMACRO=[fromenv]\n", "stdout: {stdout}");
    }

    // An environment entry that is not valid UTF-8 made make panic while it
    // decided what to export.  The entry is inherited unchanged.
    #[test]
    fn non_utf8_environment_entry() {
        use plib::testing::os_bytes;
        let output = Command::new(get_binary_path("make"))
            .args(["-f", "tests/makefiles/macros/env_export.mk"])
            .env("POSIXUTILS_K", os_bytes(b"eh zero \xa0"))
            .env(os_bytes(b"POSIXUTILS_\xff"), "v")
            .output()
            .expect("failed to run make");
        assert_eq!(output.status.code(), Some(0), "{output:?}");
        assert_eq!(output.stdout, b"MYMACRO=[]\n");
    }

    // Audit #13: the `MAKEFLAGS` environment variable seeds options; `n`
    // behaves as `-n` (print recipe, do not execute).
    #[test]
    fn makeflags_letters_form() {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(["-f", "tests/makefiles/macros/internal.mk"])
            .env("MAKEFLAGS", "n")
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        let stdout = String::from_utf8_lossy(&output.stdout);
        // Under -n the recipes are printed, not run.
        assert!(stdout.contains("echo caret"), "stdout: {stdout}");
        assert_eq!(output.status.code(), Some(0));
    }
}

// Audit #9: parallel execution (`-j`, `.WAIT`, `.NOTPARALLEL`).
mod parallel {
    use super::*;

    fn run_capture(args: &[&str]) -> (String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).into_owned(),
            output.status.code(),
        )
    }

    // `-j` is accepted and builds all independent targets (output order is
    // unspecified under parallelism, so only membership/exit are checked).
    #[test]
    fn dash_j_builds_all_targets() {
        let (out, code) =
            run_capture(&["-j", "2", "-f", "tests/makefiles/parallel/independent.mk"]);
        assert_eq!(code, Some(0), "out: {out}");
        for t in ["a", "b", "c"] {
            assert!(out.contains(t), "missing {t} in: {out}");
        }
    }

    // The last `-j` value wins (POSIX) — `-j 1 -j 2` must not be rejected.
    #[test]
    fn dash_j_last_value_wins() {
        let (_out, code) = run_capture(&[
            "-j",
            "1",
            "-j",
            "2",
            "-f",
            "tests/makefiles/parallel/independent.mk",
        ]);
        assert_eq!(code, Some(0));
    }

    // `.NOTPARALLEL` is recognized (not rejected) and the build succeeds.
    #[test]
    fn notparallel_recognized() {
        let (out, code) =
            run_capture(&["-j", "2", "-f", "tests/makefiles/parallel/notparallel.mk"]);
        assert_eq!(code, Some(0), "out: {out}");
        assert!(out.contains('a') && out.contains('b'), "out: {out}");
    }

    // `.WAIT` as a target has no effect and as a prerequisite is a barrier, not
    // a target to build (so it must not error with "no target '.WAIT'").
    #[test]
    fn wait_barrier_is_not_built() {
        let (out, code) = run_capture(&["-j", "2", "-f", "tests/makefiles/parallel/wait.mk"]);
        assert_eq!(code, Some(0), "out: {out}");
        assert!(out.contains('a') && out.contains('b'), "out: {out}");
    }
}

// Audit #11 (shell -e) and the `$(MAKE)` recursive-make special case.
mod recipe_execution {
    use super::*;

    // Audit #11: with errors not ignored, the shell -e option is in effect, so
    // a recipe line aborts at the first failing command.
    #[test]
    fn shell_e_aborts_on_first_failure() {
        run_test_helper(
            &["-sf", "tests/makefiles/recipe_execution/shell_e.mk"],
            "",
            "make: [all] execution error: 1\n",
            2,
        );
    }

    // The `$(MAKE)` macro expands to the make program and its recipe line runs
    // even under -n (recursive sub-make), while ordinary lines are only printed.
    #[test]
    fn make_macro_runs_under_dry_run() {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args([
                "-n",
                "-f",
                "tests/makefiles/recipe_execution/make_recurse.mk",
            ])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        let stdout = String::from_utf8_lossy(&output.stdout);
        // The plain line is printed (not executed); the $(MAKE) line executes
        // the sub-make, which prints SUBMAKE-RAN.
        assert!(stdout.contains("echo top-line"), "stdout: {stdout}");
        assert!(stdout.contains("SUBMAKE-RAN"), "stdout: {stdout}");
    }
}

// such tests should be moved directly to the package responsible for parsing makefiles
mod parsing {

    use super::*;

    #[test]
    fn empty() {
        run_test_helper(
            &["-f", "tests/makefiles/parsing/empty.mk"],
            "",
            "make: parse error:  *** No targets. Stop.\n\n",
            4,
        );
    }

    #[test]
    fn comments() {
        run_test_helper(
            &["-sf", "tests/makefiles/parsing/comments.mk"],
            "This program should not produce any errors.\n",
            "",
            0,
        );
    }

    // A makefile holding nothing but an inference rule parses cleanly -- it is
    // `no_targets` in target_behavior that covers the parse-time failure -- but
    // POSIX make, OPERANDS, makes the default target the first one that is
    // neither special nor an inference rule, and there is none here. So this
    // fails at run time with exit 6, not at parse time with exit 4.
    #[test]
    fn suffixes_with_no_target() {
        run_test_helper(
            &["-f", "tests/makefiles/parsing/suffixes_with_no_targets.mk"],
            "",
            "make: no targets to execute\n",
            ErrorCode::NoTargets.into(),
        );
    }

    // Audit #1: a recipe line that contains '=' (a shell assignment, an
    // option like --prefix=, or a `test x = y`) must not be mistaken for a
    // macro definition and must not abort the parse.
    #[test]
    fn recipe_line_with_equals() {
        run_test_helper(
            &["-f", "tests/makefiles/parsing/recipe_with_equals.mk"],
            "result=ok\ntesteq_ok\n./configure --prefix=/usr\n",
            "",
            0,
        );
    }

    // Audit #86: `all:: dep` is GNU's double-colon rule. Splitting on the
    // first `:` made the second one a prerequisite literally named `:`, so the
    // makefile failed with `no target ':'`. The rule is implemented now; its
    // behaviour is tested in tests/field/double_colon.rs.
    #[test]
    fn double_colon_rule_is_read() {
        run_test_helper(
            &["-f", "tests/makefiles/parsing/double_colon.mk", "all"],
            "DEP\nDC\n",
            "",
            0,
        );
    }

    // Audit #3: a missing `include` file must produce a graceful error, not
    // an uncontrolled panic (which exits 101).
    #[test]
    fn missing_include_is_graceful_error() {
        run_test_helper_without_error_message(
            &["-f", "tests/makefiles/parsing/missing_include.mk"],
            "",
            ErrorCode::ParserError {
                constraint: posixutils_make::parser::parse::ParseError(vec![]),
            }
            .into(),
        );
    }
}

mod io {
    use std::io;

    use super::*;

    #[test]
    fn file_not_found() {
        run_test_helper(
            &["-f", "tests/makefiles/does_not_exist.mk"],
            "",
            "make: io error: entity not found\n",
            ErrorCode::IoError(io::ErrorKind::NotFound).into(),
        );
    }

    #[test]
    fn stdin() {
        run_test_with_stdin_helper(
            &["-sf", "-"],
            "rule:\n\techo executed\n",
            "executed\n",
            "",
            0,
        )
    }
}

mod macros {
    use std::env;

    use super::*;

    #[test]
    fn substitutes_in_recipes() {
        run_test_helper(
            &["-sf", "tests/makefiles/macros/substitutes_in_recipes.mk"],
            "Macros substitution works.\n",
            "",
            0,
        );
    }

    #[test]
    fn envs_in_recipes() {
        run_test_helper_with_setup_and_destruct(
            &["-esf", "tests/makefiles/macros/envs_in_recipes.mk"],
            "macro is replaced succesfully\n",
            "",
            0,
            set_env_vars,
            clean_env_vars,
        );

        fn set_env_vars() {
            env::set_var("MACRO", "echo");
        }

        fn clean_env_vars() {
            env::remove_var("MACRO");
        }
    }

    // Audit #5: a command-line `macro=value` operand defines a macro and takes
    // precedence over a definition in the makefile.
    #[test]
    fn cmdline_macro_overrides_file() {
        run_test_helper(
            &[
                "-sf",
                "tests/makefiles/macros/cmdline_macro.mk",
                "FOO=override",
                "all",
            ],
            "FOO=override\n",
            "",
            0,
        );
    }

    #[test]
    fn cmdline_macro_defines() {
        run_test_helper(
            &[
                "-sf",
                "tests/makefiles/macros/cmdline_only_macro.mk",
                "BAR=hi",
                "all",
            ],
            "BAR=hi\n",
            "",
            0,
        );
    }
}

mod target_behavior {
    use super::*;
    use libc::{kill, SIGINT};
    use posixutils_make::parser::parse::ParseError;
    use std::{thread, time::Duration};

    #[test]
    fn no_targets() {
        run_test_helper(
            &["-f", "tests/makefiles/target_behavior/no_targets.mk"],
            "",
            "make: parse error:  *** No targets. Stop.\n\n",
            ErrorCode::ParserError {
                constraint: ParseError(vec![]),
            }
            .into(),
        );
    }

    #[test]
    fn makefile_priority() {
        run_test_helper(
            &[
                "-sC",
                "tests/makefiles/target_behavior/makefile_priority/little_makefile",
            ],
            "makefile\n",
            "",
            0,
        );

        run_test_helper(
            &[
                "-sC",
                "tests/makefiles/target_behavior/makefile_priority/big_Makefile",
            ],
            "Makefile\n",
            "",
            0,
        );
    }

    #[test]
    fn basic_chaining() {
        run_test_helper(
            &["-sf", "tests/makefiles/target_behavior/basic_chaining.mk"],
            "rule2\nrule1\n",
            "",
            0,
        );
    }

    #[test]
    fn diamond_chaining_with_touches() {
        let remove_touches = || {
            let dir = "tests/makefiles/target_behavior/diamond_chaining_with_touches";
            for i in 1..=5 {
                let _ = remove_file(format!("{}/rule{}", dir, i));
            }
        };

        run_test_helper_with_setup_and_destruct(
            &[
                "-sC",
                "tests/makefiles/target_behavior/diamond_chaining_with_touches",
            ],
            "rule4\nrule2\nrule3\nrule1\n",
            "",
            0,
            remove_touches,
            remove_touches,
        );
    }

    #[test]
    fn recursive_chaining() {
        run_test_helper(
            &[
                "-sf",
                "tests/makefiles/target_behavior/recursive_chaining.mk",
            ],
            "",
            "make: recursive prerequisite found trying to build 'rule1'\n",
            ErrorCode::RecursivePrerequisite {
                origin: "rule1".into(),
            }
            .into(),
        );
    }

    #[test]
    fn async_events() {
        // Clean up any leftover files from previous test runs
        let _ = remove_file("text.txt");

        let args = [
            "-f",
            "tests/makefiles/target_behavior/async_events/signal.mk",
        ];
        let child = manual_test_helper(&args);
        let pid = child.id() as i32;

        thread::spawn(move || {
            thread::sleep(Duration::from_millis(100));
            unsafe {
                kill(pid, SIGINT);
            }
        });

        let output = child.wait_with_output().expect("failed to wait for child");

        let stdout = String::from_utf8_lossy(&output.stdout);
        assert_eq!(stdout, "echo \"hello\"\nhello\ntouch text.txt\nsleep 1\n");

        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(stderr, "make: Interrupt\nmake: Deleting file 'text.txt'\n");

        // Audit #20: make resets the signal to default and re-raises it, so it
        // dies *from* the signal (no exit code) rather than exiting 128+signo.
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(output.status.code(), None);
        assert_eq!(output.status.signal(), Some(SIGINT));

        // The makefile creates text.txt and the signal handler should delete it,
        // but clean up anyway in case test fails
        let _ = remove_file("text.txt");
    }

    // Audit #17: signals are caught even under -i (ignore errors); -i is not an
    // exemption from registration, so an interrupt still cleans up and the
    // process dies from the re-raised signal.
    #[test]
    fn async_events_registered_under_dash_i() {
        // Uses its own target file so it does not race async_events on text.txt.
        let _ = remove_file("text_i.txt");

        let args = [
            "-i",
            "-f",
            "tests/makefiles/target_behavior/async_events/signal_i.mk",
        ];
        let child = manual_test_helper(&args);
        let pid = child.id() as i32;

        thread::spawn(move || {
            thread::sleep(Duration::from_millis(300));
            unsafe {
                kill(pid, SIGINT);
            }
        });

        let output = child.wait_with_output().expect("failed to wait for child");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("make: Interrupt"), "stderr: {stderr}");

        use std::os::unix::process::ExitStatusExt;
        assert_eq!(output.status.signal(), Some(SIGINT));

        let _ = remove_file("text_i.txt");
    }
}

mod recipes {
    use super::*;

    mod prefixes {
        use super::*;

        #[test]
        fn ignore() {
            run_test_helper(
                &["-f", "tests/makefiles/recipes/prefixes/ignore.mk"],
                "exit 1\necho ignored\nignored\n",
                "",
                0,
            );
        }

        #[test]
        fn silent() {
            run_test_helper(
                &["-f", "tests/makefiles/recipes/prefixes/silent.mk"],
                "silent\n",
                "",
                0,
            );
        }

        mod force_run {
            use super::*;

            #[test]
            fn with_dry_run() {
                run_test_helper(
                    &[
                        "-snf",
                        "tests/makefiles/recipes/prefixes/force_run/with_dry_run.mk",
                    ],
                    "I am NOT skipped\n",
                    "",
                    0,
                );
            }

            #[test]
            fn with_touch() {
                let remove_touches = || {
                    let _ =
                        remove_file("tests/makefiles/recipes/prefixes/force_run/with_touch/rule");
                };

                run_test_helper_with_setup_and_destruct(
                    &[
                        "-stC",
                        "tests/makefiles/recipes/prefixes/force_run/with_touch",
                    ],
                    "I am NOT skipped\n",
                    "",
                    0,
                    remove_touches,
                    remove_touches,
                );
            }
            #[test]
            fn with_dash_q() {
                run_test_helper(
                    &[
                        "-sqf",
                        "tests/makefiles/recipes/prefixes/force_run/with_dry_run.mk",
                    ],
                    "I am NOT skipped\n",
                    "",
                    0,
                );
            }
        }

        #[test]
        fn multiple() {
            run_test_helper(
                &["-f", "tests/makefiles/recipes/prefixes/multiple.mk"],
                "ignored\n",
                "",
                0,
            );
        }
    }
}

mod special_targets {
    use super::*;
    use libc::{kill, SIGINT};
    use posixutils_make::special_target;
    use std::fs::remove_dir;
    use std::{fs, thread, time::Duration};

    // Audit #22: subsequent occurrences of `.PHONY` add to (not replace) the
    // list, observable in the `-p` dump.
    #[test]
    fn phony_accumulates() {
        // Both `a` and `b` are declared phony by separate `.PHONY` lines, so
        // both recipes must run even though files of those names exist. This
        // used to be asserted against the `-p` mirror table; with that gone the
        // behaviour itself is what to check, which is the better test anyway.
        // Distinctive names: these files are created in the crate root, which
        // every test shares. Plain `a`/`b` collided with the parallel fixtures'
        // target names, making those tests see an up-to-date target and fail
        // intermittently depending on interleaving.
        for target in ["phony_probe_a", "phony_probe_b"] {
            let _ = File::create(target);
        }
        let bin = get_binary_path("make");
        for target in ["phony_probe_a", "phony_probe_b"] {
            let output = Command::new(&bin)
                .args([
                    "-f",
                    "tests/makefiles/special_targets/phony_accumulate.mk",
                    target,
                ])
                .output()
                .expect("failed to run make");
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(
                stdout.contains(&format!("PHONY-{target}")),
                "{target} was treated as up to date: {stdout}"
            );
        }
        for target in ["phony_probe_a", "phony_probe_b"] {
            let _ = std::fs::remove_file(target);
        }
    }

    #[test]
    fn default() {
        run_test_helper(
            &[
                "-f",
                "tests/makefiles/special_targets/default.mk",
                "nonexisting_target",
            ],
            "echo Default\nDefault\n",
            "",
            0,
        );
    }

    // Audit #2: `.POSIX` must be accepted (a portable makefile is required to
    // include it), not rejected as an unsupported special target.
    #[test]
    fn posix() {
        run_test_helper(
            &["-f", "tests/makefiles/special_targets/posix.mk"],
            "posix-ok\n",
            "",
            0,
        );
    }

    #[test]
    fn ignore() {
        run_test_helper(
            &["-f", "tests/makefiles/special_targets/ignore.mk"],
            "exit 1\necho \"Ignored\"\nIgnored\n",
            "",
            0,
        );
    }

    #[test]
    fn silent() {
        run_test_helper(
            &["-f", "tests/makefiles/special_targets/silent.mk"],
            "I'm silent\n",
            "",
            0,
        );
    }

    #[test]
    fn phony() {
        run_test_helper_without_error_message(
            &["-f", "tests/makefiles/special_targets/phony/phony_basic.mk"],
            "rm temp\n",
            2,
        );
    }

    #[test]
    fn sccs_get() {
        // `.SCCS_GET` is accepted and validated, but inert: this make performs
        // no SCCS retrieval, so nothing ever runs the recipe (audit #61). It
        // used to be stored in the `-p` mirror table and read by nothing, which
        // made the gap look like a feature. What is testable is that the
        // makefile is still accepted and the ordinary target builds.
        run_test_helper(
            &[
                "-f",
                "tests/makefiles/special_targets/sccs/basic_sccs.mk",
                "target",
            ],
            "something\n",
            "",
            0,
        );
    }

    #[test]
    fn precious() {
        // Clean up any leftover files from previous test runs
        let _ = remove_file("precious_text.txt");
        let _ = remove_file("preciousdir/some.txt");
        let _ = remove_dir("preciousdir");

        let args = [
            "-f",
            "tests/makefiles/special_targets/precious/basic_precious.mk",
        ];
        let child = manual_test_helper(&args);
        let pid = child.id() as i32;

        thread::spawn(move || {
            // Give makefile time to execute through mkdir, touch, and start sleep
            thread::sleep(Duration::from_millis(800));
            unsafe {
                kill(pid, SIGINT);
            }
        });

        let output = child.wait_with_output().expect("failed to wait for child");

        let stdout = String::from_utf8_lossy(&output.stdout);
        assert_eq!(
            stdout,
            "echo hello\nhello\nmkdir preciousdir\ntouch preciousdir/some.txt\nsleep 1\n"
        );
        assert!(fs::exists("preciousdir/some.txt").unwrap());

        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(stderr, "make: Interrupt\n");

        // Audit #20: dies from the re-raised signal rather than exiting 128+signo.
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(output.status.code(), None);
        assert_eq!(output.status.signal(), Some(SIGINT));

        let _ = remove_file("precious_text.txt");
        remove_file("preciousdir/some.txt").unwrap();
        remove_dir("preciousdir").unwrap();
    }

    #[test]
    fn suffixes() {
        run_test_helper_with_setup_and_destruct(
            &[
                "-f",
                "tests/makefiles/special_targets/suffixes/suffixes_basic.mk",
                // The fixture defines only an inference rule, so it has no
                // default target and the target must be named. `make` with no
                // operand used to fall back to the first inference rule and
                // scan the working directory for anything matching; POSIX make,
                // OPERANDS, makes the default the first target that is not
                // special or an inference rule, and GNU agrees.
                "suffixes_test.xfo",
            ],
            "Converting suffixes_test.sfx to suffixes_test.xfo\n",
            "",
            0,
            create_file,
            remove_files,
        );

        fn create_file() {
            File::create("suffixes_test.sfx")
                .unwrap()
                .write_all(b"some content")
                .unwrap();
        }

        fn remove_files() {
            let _ = remove_file("suffixes_test.sfx");
            let _ = remove_file("suffixes_test.xfo");
        }
    }

    // An empty `.SUFFIXES:` clears the suffix list, so a `.txt.out` rule
    // defined afterwards is not an inference rule and `copied.out` cannot be
    // built from `copied.txt`.
    //
    // This needs the control to mean anything. `.txt` and `.out` are not in
    // the default suffix list, so a fixture that merely clears and then
    // defines `.txt.out` behaves identically whether or not the clearing line
    // is there -- an earlier version of this test asserted exactly that, and
    // would have stayed green if `.SUFFIXES:` stopped clearing altogether.
    // Both fixtures therefore add the two suffixes first and differ only in
    // the clearing line; GNU Make 4.3 splits them the same way.
    #[test]
    fn clear_suffixes_disables_the_inference_rule() {
        // The control: the same makefile without the clearing line infers
        // copied.out from copied.txt and runs the recipe.
        run_test_helper_with_setup_and_destruct(
            &[
                "-f",
                "tests/makefiles/special_targets/suffixes/suffixes_control.mk",
            ],
            "Converting copied.txt to copied.out\n",
            "",
            0,
            setup,
            destruct,
        );

        // With the clearing line, the rule is gone and nothing runs:
        // copied.out has no commands, so there is nothing to be done.
        run_test_helper_with_setup_and_destruct(
            &[
                "-f",
                "tests/makefiles/special_targets/suffixes/clear_suffixes.mk",
            ],
            "make: Nothing to be done for 'copied.out'.\n",
            "",
            0,
            setup,
            destruct,
        );

        fn setup() {
            let _ = remove_file("copied.out");
            File::create("copied.txt").unwrap();
        }

        fn destruct() {
            let _ = remove_file("copied.txt");
            let _ = remove_file("copied.out");
        }
    }

    mod validations {
        use super::*;

        #[test]
        fn without_prerequisites() {
            run_test_helper(
                &["-f", "tests/makefiles/special_targets/validations/without_prerequisites.mk"],
                "",
                "make: '.DEFAULT' special target constraint is not fulfilled: the special target must not have prerequisites\n",
                ErrorCode::SpecialTargetConstraintNotFulfilled {
                    target: String::default(),
                    constraint: special_target::Error::MustNotHavePrerequisites,
                }
                .into(),
            );
        }

        #[test]
        fn without_recipes() {
            run_test_helper(
                &["-f", "tests/makefiles/special_targets/validations/without_recipes.mk"],
                "",
                "make: '.SILENT' special target constraint is not fulfilled: the special target must not have recipes\n",
                ErrorCode::SpecialTargetConstraintNotFulfilled {
                    target: String::default(),
                    constraint: special_target::Error::MustNotHaveRecipes,
                }
                .into(),
            );
        }

        // Audit (Phase 9): `.DEFAULT` is specified with commands; an empty
        // `.DEFAULT:` is a constraint violation.
        #[test]
        fn default_without_recipes() {
            run_test_helper(
                &["-f", "tests/makefiles/special_targets/validations/default_without_recipes.mk"],
                "",
                "make: '.DEFAULT' special target constraint is not fulfilled: the special target must have recipes\n",
                ErrorCode::SpecialTargetConstraintNotFulfilled {
                    target: String::default(),
                    constraint: special_target::Error::MustHaveRecipes,
                }
                .into(),
            );
        }
    }

    mod modifiers {
        use super::*;

        #[test]
        fn additive() {
            run_test_helper(
                &[
                    "-f",
                    "tests/makefiles/special_targets/modifiers/additive.mk",
                ],
                "I'm silent\nMe too\n",
                "",
                0,
            );
        }

        #[test]
        fn global() {
            run_test_helper(
                &["-f", "tests/makefiles/special_targets/modifiers/global.mk"],
                "I'm silent\n",
                "",
                0,
            );
        }
    }

    mod behavior {
        use super::*;

        #[test]
        fn ignores_special_targets_as_first_target() {
            run_test_helper(
                &[
                    "-f",
                    "tests/makefiles/special_targets/behavior/ignores_special_targets_as_first_target.mk",
                ],
                "I'm silent\n",
                "",
                0,
            );
        }
    }
}

mod inference_rules {
    use super::*;

    #[test]
    fn dash_r_suffix_classification() {
        // Test that -r flag + user-defined .SUFFIXES + inference rule works correctly.
        // This directly tests the original bug: inference rules must be classified
        // correctly even when -r clears built-in suffixes.
        run_test_helper_with_setup_and_destruct(
            &["-rf", "tests/makefiles/inference_rules/dash_r_suffix.mk"],
            "Converting dash_r_test.txt to dash_r_test.out\n",
            "",
            0,
            || {
                File::create("dash_r_test.txt").expect("failed to create file");
            },
            || {
                let _ = remove_file("dash_r_test.txt");
                let _ = remove_file("dash_r_test.out");
            },
        );
    }

    #[test]
    fn target_no_commands_uses_inference() {
        // Test that a target rule with no commands triggers inference rule lookup.
        // Per POSIX: "When no target rule with commands is found to update a
        // target, the inference rules shall be checked."
        run_test_helper_with_setup_and_destruct(
            &[
                "-sf",
                "tests/makefiles/inference_rules/target_no_commands.mk",
            ],
            "Inference applied: inference_test.src -> inference_test.dst\n",
            "",
            0,
            || {
                File::create("inference_test.src").expect("failed to create file");
            },
            || {
                let _ = remove_file("inference_test.src");
                let _ = remove_file("inference_test.dst");
            },
        );
    }

    #[test]
    fn inference_rule_not_default_target() {
        // Test that inference rules are never selected as the default target.
        // Per POSIX: "the first target that make encounters that is not a
        // special target or an inference rule shall be used."
        run_test_helper(
            &[
                "-sf",
                "tests/makefiles/inference_rules/not_default_target.mk",
            ],
            "CORRECT: real target ran\n",
            "",
            0,
        );
    }

    // Audit #8: a single-suffix inference rule (`.c:`) builds a suffixless
    // target from its `.c` prerequisite.
    #[test]
    fn single_suffix_rule() {
        run_test_helper_with_setup_and_destruct(
            &[
                "-sf",
                "tests/makefiles/inference_rules/single_suffix.mk",
                "ssfx_test",
            ],
            "built ssfx_test from ssfx_test.c\n",
            "",
            0,
            || {
                File::create("ssfx_test.c").expect("failed to create file");
            },
            || {
                let _ = remove_file("ssfx_test.c");
                let _ = remove_file("ssfx_test");
            },
        );
    }

    // Audit #16: an empty `.SUFFIXES:` clears the suffix list; a later
    // `.SUFFIXES:` with prerequisites appends, so inference works on the
    // re-added suffixes.
    #[test]
    fn suffixes_clear_then_readd() {
        run_test_helper_with_setup_and_destruct(
            &[
                "-sf",
                "tests/makefiles/special_targets/suffixes/clear_then_readd.mk",
                "cleartest.p2",
            ],
            "converted cleartest.p1 to cleartest.p2\n",
            "",
            0,
            || {
                File::create("cleartest.p1").expect("failed to create file");
            },
            || {
                let _ = remove_file("cleartest.p1");
                let _ = remove_file("cleartest.p2");
            },
        );
    }
}

// Build-graph state: cycles, rule merging, and single-build under -j.
mod build_graph {
    use super::*;

    fn run(args: &[&str]) -> (String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            output.status.code(),
        )
    }

    // Audit #28: a cycle that does not pass through the root used to recurse
    // until the stack overflowed (exit 134). The visited/stack sets were seeded
    // with the root and never inserted into during the walk.
    #[test]
    fn indirect_cycle_is_diagnosed_not_a_stack_overflow() {
        let (_, code) = run(&["-f", "tests/makefiles/graph/indirect_cycle.mk", "a"]);
        assert_eq!(code, Some(8), "expected a clean cycle diagnostic");
    }

    // Audit #65: a pattern whose prerequisite matches the same pattern makes the
    // target its own prerequisite. The pattern branch skipped the cycle check,
    // and `Edges::prerequisites_of` could not see a pattern-contributed edge, so
    // the build blocked on the ledger condvar forever waiting for itself.
    #[test]
    fn self_referential_pattern_is_a_cycle_not_a_hang() {
        let (_, code) = run(&["-f", "tests/makefiles/graph/pattern_self_cycle.mk", "all"]);
        assert_eq!(code, Some(8), "expected a cycle diagnostic, not a hang");
    }

    // Audit #30: POSIX make, Target Rules, lets several rules name one target,
    // with prerequisites accumulating. Only the first was used, so `b` never
    // built and the recipe never ran -- silently, with exit 0.
    #[test]
    fn prerequisites_accumulate_across_rules() {
        let (stdout, code) = run(&["-f", "tests/makefiles/graph/split_rules.mk", "all"]);
        assert!(stdout.contains("BUILT-A"), "stdout: {stdout}");
        assert!(stdout.contains("BUILT-B"), "stdout: {stdout}");
        assert!(stdout.contains("done"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
    }

    // Audit #31: a target reachable by two paths was built once per path.
    #[test]
    fn a_shared_prerequisite_builds_once() {
        let (stdout, code) = run(&["-f", "tests/makefiles/graph/diamond.mk", "all"]);
        assert_eq!(stdout.matches("SHARED").count(), 1, "stdout: {stdout}");
        assert_eq!(code, Some(0));
    }

    // Audit #29: and under -j two shells ran that recipe *concurrently*, which
    // is a data race on whatever the recipe writes.
    #[test]
    fn a_shared_prerequisite_builds_once_under_dash_j() {
        let (stdout, code) = run(&["-f", "tests/makefiles/graph/diamond.mk", "-j4", "all"]);
        assert_eq!(stdout.matches("SHARED").count(), 1, "stdout: {stdout}");
        assert_eq!(code, Some(0));
    }

    // Audit #80: `.c.o:` and `.o.c:` make each of `foo.o` and `foo.c` the
    // other's source. `Edges::prerequisites_of` reported only named and
    // pattern edges, so the cycle check saw nothing and the ledger blocked the
    // one thread forever on a target it was itself building. Single-threaded:
    // this is not a `-j` race.
    #[test]
    fn mutually_recursive_inference_rules_are_a_cycle_not_a_hang() {
        let _ = std::fs::write("infcyc.c", "");
        let _ = std::fs::write("infcyc.o", "");
        let (_, code) = run(&["-f", "tests/makefiles/graph/inference_cycle.mk", "infcyc.o"]);
        assert_eq!(code, Some(8), "expected a cycle diagnostic, not a hang");
        let _ = std::fs::remove_file("infcyc.c");
        let _ = std::fs::remove_file("infcyc.o");
    }

    // Audit #84: `sib_a sib_b:` is two rules. A later `sib_a: sib_extra` was
    // absorbed into the rule both targets shared, so building `sib_b` built
    // `sib_extra` too and reported it in `$^`.
    #[test]
    fn a_later_rule_does_not_leak_prerequisites_to_siblings() {
        let (stdout, code) = run(&[
            "-f",
            "tests/makefiles/graph/sibling_prerequisites.mk",
            "sib_b",
        ]);
        assert!(stdout.contains("T=sib_b CARET=[]"), "stdout: {stdout}");
        assert!(!stdout.contains("BUILT-EXTRA"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        // ...and the target that *does* name it still gets it.
        let (stdout, _) = run(&[
            "-f",
            "tests/makefiles/graph/sibling_prerequisites.mk",
            "sib_a",
        ]);
        assert!(stdout.contains("BUILT-EXTRA"), "stdout: {stdout}");
        assert!(
            stdout.contains("T=sib_a CARET=[sib_extra]"),
            "stdout: {stdout}"
        );
    }
}

// Inference rules, `%` pattern rules, and default-target selection.
mod inference {
    use super::*;
    use std::fs;

    fn run(args: &[&str]) -> (String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            output.status.code(),
        )
    }

    fn with_files(files: &[&str], body: impl FnOnce()) {
        for f in files {
            let _ = File::create(f);
        }
        body();
        for f in files {
            let _ = fs::remove_file(f);
        }
    }

    // `%.o: %.c` -- not POSIX, but how real makefiles express inference.
    #[test]
    fn pattern_rule_builds_with_stem_and_input() {
        with_files(&["pat_probe.c"], || {
            let (stdout, code) = run(&["-f", "tests/makefiles/inference/pattern.mk", "all"]);
            assert!(
                stdout.contains("target=pat_probe.o input=pat_probe.c stem=pat_probe"),
                "stdout: {stdout}"
            );
            assert_eq!(code, Some(0));
        });
        let _ = fs::remove_file("pat_probe.o");
    }

    // Audit #37: `$*` is the target with its suffix removed, not the target.
    #[test]
    fn star_is_the_stem() {
        with_files(&["star_probe.c"], || {
            let (stdout, _) = run(&["-f", "tests/makefiles/inference/star.mk", "all"]);
            assert!(stdout.contains("STAR=[star_probe]"), "stdout: {stdout}");
            assert!(stdout.contains("AT=[star_probe.o]"), "stdout: {stdout}");
        });
        let _ = fs::remove_file("star_probe.o");
    }

    // Audit #47: POSIX make, Inference Rules -- ".SUFFIXES" order picks the
    // rule, not the order the rules happen to appear in the makefile. Both
    // orderings must agree, and both must pick .sh because it is listed first.
    #[test]
    fn suffixes_order_decides_not_rule_order() {
        with_files(&["ord_probe.c", "ord_probe.sh"], || {
            for fixture in [
                "tests/makefiles/inference/suffix_order_c_first.mk",
                "tests/makefiles/inference/suffix_order_sh_first.mk",
            ] {
                let _ = fs::remove_file("ord_probe");
                let (stdout, _) = run(&["-f", fixture, "ord_probe"]);
                assert!(stdout.contains("VIA-SH"), "{fixture} gave: {stdout}");
            }
        });
        let _ = fs::remove_file("ord_probe");
    }

    // Audit #38: `.config` is not an inference rule just because it starts
    // with a dot. It used to be classified as one, find no files to scan, and
    // silently run nothing -- while also displacing the real default target.
    #[test]
    fn a_dot_target_is_not_an_inference_rule() {
        let (stdout, code) = run(&["-f", "tests/makefiles/inference/dot_target.mk", ".config"]);
        assert!(stdout.contains("BUILT-DOTCONFIG"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
    }

    // POSIX make, OPERANDS: the default is the first target that is not special
    // or an inference rule, so a leading dot-target is skipped. GNU agrees.
    #[test]
    fn default_target_skips_a_dot_target() {
        let (stdout, code) = run(&["-f", "tests/makefiles/inference/dot_target.mk"]);
        assert!(stdout.contains("BUILT-REAL"), "stdout: {stdout}");
        assert!(!stdout.contains("DOTCONFIG"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
    }
}

// Recipe execution and command-line semantics.
mod execution {
    use super::*;
    use std::fs;

    fn run(args: &[&str]) -> (String, String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            String::from_utf8_lossy(&output.stderr).to_string(),
            output.status.code(),
        )
    }

    // Audit #33: -k means "keep building the other targets", not "build this
    // target's dependents anyway". The failing recipe used to return Ok, so
    // `all` ran against inputs that were never produced.
    #[test]
    fn keep_going_skips_a_target_whose_prerequisite_failed() {
        let (stdout, _, code) = run(&[
            "-f",
            "tests/makefiles/execution/keep_going_skips.mk",
            "-k",
            "all",
        ]);
        assert!(!stdout.contains("SHOULD-NOT-RUN"), "stdout: {stdout}");
        // ...but an independent sibling still gets built, which is the point of -k.
        assert!(stdout.contains("B-RAN"), "stdout: {stdout}");
        assert_eq!(code, Some(2));
    }

    // Audit #42: `-t` on a .PHONY target used to create a file named after it,
    // after which every `make <target>` reported it up to date forever.
    #[test]
    fn touch_does_not_materialize_a_phony_target() {
        let _ = fs::remove_file("phony_probe");
        let (_, _, code) = run(&[
            "-f",
            "tests/makefiles/execution/phony_touch.mk",
            "-t",
            "phony_probe",
        ]);
        assert_eq!(code, Some(0));
        assert!(
            !std::path::Path::new("phony_probe").exists(),
            "-t created a file for a .PHONY target"
        );
    }

    // Audit #82: `-t` marks a target up to date; it does not empty it. The
    // touch path opened the file with `File::create`, which truncates, so
    // `make -t` destroyed the contents of every target it touched.
    #[test]
    fn touch_preserves_the_target_contents() {
        use std::{thread, time::Duration};
        let _ = fs::write("tch_out", "CONTENTS\n");
        thread::sleep(Duration::from_millis(1100));
        let _ = fs::write("tch_dep", "");
        let _ = fs::write("tch.mk", "tch_out: tch_dep\n\t@echo rebuild\n");
        let (stdout, _, code) = run(&["-f", "tch.mk", "-t", "tch_out"]);
        assert!(stdout.contains("touch tch_out"), "stdout: {stdout}");
        assert_eq!(
            fs::read_to_string("tch_out").unwrap_or_default(),
            "CONTENTS\n",
            "-t truncated the target"
        );
        assert_eq!(code, Some(0));
        for f in ["tch_out", "tch_dep", "tch.mk"] {
            let _ = fs::remove_file(f);
        }
    }

    // Audit #39: a target is a filename and need not be valid UTF-8.
    #[test]
    fn a_non_utf8_target_is_diagnosed_not_a_panic() {
        use std::os::unix::ffi::OsStrExt;
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .arg("-f")
            .arg("tests/makefiles/execution/makeflags.mk")
            .arg(std::ffi::OsStr::from_bytes(b"\xff"))
            .output()
            .expect("failed to run make");
        // 101 is the Rust panic exit status.
        assert_ne!(output.status.code(), Some(101), "make panicked");
        assert_eq!(output.status.code(), Some(2));
    }

    // Audit #71: a command-line macro must beat a definition in the makefile,
    // including in a rule *header*. Appending the operand after the text left
    // the header already expanded by the time it was read. POSIX make, Macros.
    #[test]
    fn a_command_line_macro_overrides_a_rule_header() {
        let _ = std::fs::write(
            "cmdline_hdr.mk",
            "OBJ = a.o\nall: $(OBJ)\n\t@echo \"prereqs=$^\"\na.o:\n\t@echo MADE-A\nb.o:\n\t@echo MADE-B\n",
        );
        let (stdout, _, _) = run(&["-f", "cmdline_hdr.mk", "OBJ=b.o", "all"]);
        assert!(stdout.contains("MADE-B"), "stdout: {stdout}");
        assert!(stdout.contains("prereqs=b.o"), "stdout: {stdout}");
        let _ = std::fs::remove_file("cmdline_hdr.mk");
    }

    // ...and a later ordinary assignment must not undo it, which is what the
    // append-at-the-end arrangement was implicitly providing.
    #[test]
    fn a_later_assignment_does_not_clobber_a_command_line_macro() {
        let _ = std::fs::write("cmdline_late.mk", "all:\n\t@echo [$(V)]\nV = fromfile\n");
        let (stdout, _, _) = run(&["-f", "cmdline_late.mk", "V=fromcmd", "all"]);
        assert!(stdout.contains("[fromcmd]"), "stdout: {stdout}");
        let _ = std::fs::remove_file("cmdline_late.mk");
    }

    // `override` is the documented escape hatch.
    #[test]
    fn override_defeats_a_command_line_macro() {
        let _ = std::fs::write(
            "cmdline_override.mk",
            "CFLAGS = -O2\noverride CFLAGS += -fPIC\nall:\n\t@echo [$(CFLAGS)]\n",
        );
        let (stdout, _, _) = run(&["-f", "cmdline_override.mk", "CFLAGS=-O0", "all"]);
        assert!(stdout.contains("[-O0 -fPIC]"), "stdout: {stdout}");
        let _ = std::fs::remove_file("cmdline_override.mk");
    }

    // Audit #73: `?=` and `+=` consult the environment, which is macro source 3.
    #[test]
    fn conditional_and_append_see_the_environment() {
        let _ = std::fs::write("env_ops.mk", "CC ?= gcc\nall:\n\t@echo [$(CC)]\n");
        let bin = get_binary_path("make");
        let out = Command::new(&bin)
            .args(["-f", "env_ops.mk", "all"])
            .env("CC", "clang")
            .output()
            .expect("run make");
        assert!(
            String::from_utf8_lossy(&out.stdout).contains("[clang]"),
            "?= ignored the environment"
        );
        let _ = std::fs::write("env_ops.mk", "CC += -Wall\nall:\n\t@echo [$(CC)]\n");
        let out = Command::new(&bin)
            .args(["-f", "env_ops.mk", "all"])
            .env("CC", "clang")
            .output()
            .expect("run make");
        assert!(
            String::from_utf8_lossy(&out.stdout).contains("[clang -Wall]"),
            "+= dropped the inherited value"
        );
        let _ = std::fs::remove_file("env_ops.mk");
    }

    // Audit #74: a valueless `export NAME` put the macro in the recipe
    // environment; it used to reach the rule scanner and fail on a missing colon.
    #[test]
    fn export_directive_puts_a_macro_in_the_environment() {
        let _ = std::fs::write(
            "export_dir.mk",
            "MYVAR = fromfile\nexport MYVAR\nall:\n\t@echo \"env=[$$MYVAR]\"\n",
        );
        let (stdout, _, code) = run(&["-f", "export_dir.mk", "all"]);
        assert!(stdout.contains("env=[fromfile]"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = std::fs::remove_file("export_dir.mk");
    }

    // Without the directive it stays out, per POSIX make, Macros.
    #[test]
    fn a_macro_is_not_exported_without_the_directive() {
        let _ = std::fs::write(
            "export_none.mk",
            "MYVAR = fromfile\nall:\n\t@echo \"env=[$$MYVAR]\"\n",
        );
        let (stdout, _, _) = run(&["-f", "export_none.mk", "all"]);
        assert!(stdout.contains("env=[]"), "stdout: {stdout}");
        let _ = std::fs::remove_file("export_none.mk");
    }

    // Audit #40: POSIX make, Macros -- make passes its options down through
    // MAKEFLAGS. It was never constructed, so a sub-make saw nothing.
    #[test]
    fn makeflags_carries_options_to_children() {
        let (stdout, _, _) = run(&["-f", "tests/makefiles/execution/makeflags.mk", "-k", "all"]);
        assert!(stdout.contains("MAKEFLAGS=[k]"), "stdout: {stdout}");
    }

    #[test]
    fn makeflags_is_empty_when_no_options_are_given() {
        let (stdout, _, _) = run(&["-f", "tests/makefiles/execution/makeflags.mk", "all"]);
        assert!(stdout.contains("MAKEFLAGS=[]"), "stdout: {stdout}");
    }
}

// VPATH search, and the built-in inference rules POSIX requires.
mod builtins {
    use super::*;
    use std::fs;

    /// Like `run`, but keeps stderr too.
    fn run3(args: &[&str]) -> (String, String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            String::from_utf8_lossy(&output.stderr).to_string(),
            output.status.code(),
        )
    }

    fn run(args: &[&str]) -> (String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            output.status.code(),
        )
    }

    // Audit #53: VPATH names directories to search for a prerequisite that is
    // not where the rule says. `$<` must name where it was actually found.
    #[test]
    fn vpath_finds_a_prerequisite_and_names_it() {
        let _ = fs::create_dir_all("vpath_src");
        let _ = fs::write("vpath_src/vp_probe.c", "");
        let (stdout, code) = run(&["-f", "tests/makefiles/vpath/vpath.mk", "all"]);
        assert!(
            stdout.contains("IN=vpath_src/vp_probe.c"),
            "stdout: {stdout}"
        );
        assert_eq!(code, Some(0));
        let _ = fs::remove_file("vp_probe.o");
        let _ = fs::remove_dir_all("vpath_src");
    }

    // Audit #55: the `vpath` directive gives a search path per pattern, unlike
    // the blanket VPATH macro. `$<` must name where the file was found.
    #[test]
    fn vpath_directive_finds_a_prerequisite() {
        let _ = fs::create_dir_all("vpath_dir_probe");
        let _ = fs::write("vpath_dir_probe/vpd_probe.c", "");
        let (stdout, code) = run(&["-f", "tests/makefiles/vpath/directive.mk", "all"]);
        assert!(
            stdout.contains("IN=vpath_dir_probe/vpd_probe.c"),
            "stdout: {stdout}"
        );
        assert_eq!(code, Some(0));
        let _ = fs::remove_file("vpd_probe.o");
        let _ = fs::remove_dir_all("vpath_dir_probe");
    }

    // Audit #54: the default rules existed only as display strings in the -p
    // table, so `make f.o` with an f.c present reported "no target" -- every
    // makefile relying on the built-in .c.o rule, which is most of them.
    #[test]
    fn builtin_c_to_o_rule_applies() {
        let _ = fs::write("builtin_probe.c", "int probe(void){return 0;}\n");
        // CFLAGS defaults to POSIX's `-O 1` (POSIX make, Default Rules), which
        // c17 takes as two arguments and cc does not, so it is cleared
        // alongside CC.
        let (_, code) = run(&[
            "-f",
            "tests/makefiles/vpath/builtin.mk",
            "CC=cc",
            "CFLAGS=",
            "all",
        ]);
        assert_eq!(code, Some(0), "built-in .c.o rule did not apply");
        assert!(std::path::Path::new("builtin_probe.o").exists());
        let _ = fs::remove_file("builtin_probe.o");
        let _ = fs::remove_file("builtin_probe.c");
    }

    // Audit #67: the built-ins used to be seeded by pasting every macro back
    // into makefile text as `NAME ::= value` and re-parsing it. A `define`
    // body has a newline in it, so the text no longer parsed, and the error
    // was swallowed -- every built-in rule vanished silently.
    #[test]
    fn a_multi_line_macro_does_not_delete_the_builtin_rules() {
        let _ = fs::write("builtin_define_probe.c", "int probe(void){return 0;}\n");
        let _ = fs::write(
            "builtin_define.mk",
            "define GREETING\nhello\nworld\nendef\n\nall: builtin_define_probe.o\n\t@echo LINKED\n",
        );
        let (stdout, _, code) = run3(&["-n", "-f", "builtin_define.mk", "all"]);
        assert!(
            stdout.contains("-c builtin_define_probe.c"),
            "built-in .c.o rule was lost; stdout: {stdout}"
        );
        assert_eq!(code, Some(0));
        let _ = fs::remove_file("builtin_define.mk");
        let _ = fs::remove_file("builtin_define_probe.c");
    }

    // A built-in recipe that cannot be expanded must be reported. Seeding used
    // to be wrapped in `if let Ok`, which is why losing every rule was silent.
    // A command-line macro carries its text unexpanded to the seeding step, so
    // this reaches that expansion and nothing earlier -- under `-r`, which
    // skips seeding entirely, the same run is merely "no target".
    #[test]
    fn a_broken_builtin_expansion_is_reported() {
        let _ = fs::write("builtin_broken_probe.c", "int probe(void){return 0;}\n");
        let _ = fs::write(
            "builtin_broken.mk",
            "all: builtin_broken_probe.o\n\t@echo LINKED\n",
        );
        let args = [
            "-n",
            "-f",
            "builtin_broken.mk",
            "CFLAGS=$(wordlist x,2,a b)",
        ];
        let (_, stderr, code) = run3(&args);
        assert_eq!(code, Some(4), "stderr: {stderr}");
        assert!(stderr.contains("is not a number"), "stderr: {stderr}");
        let _ = fs::remove_file("builtin_broken.mk");
        let _ = fs::remove_file("builtin_broken_probe.c");
    }

    // -r suppresses them, as POSIX requires. Its own fixture and source file,
    // so it cannot race the test above under parallel execution.
    #[test]
    fn dash_r_suppresses_the_builtin_rules() {
        let _ = fs::write("builtin_r_probe.c", "int probe(void){return 0;}\n");
        let (_, code) = run(&[
            "-r",
            "-f",
            "tests/makefiles/vpath/builtin_r.mk",
            "CC=cc",
            "CFLAGS=",
            "all",
        ]);
        assert_ne!(code, Some(0), "-r must suppress the built-in rules");
        let _ = fs::remove_file("builtin_r_probe.o");
        let _ = fs::remove_file("builtin_r_probe.c");
    }
}

// Whether a target is up to date. The inference and pattern branches used to
// bypass the check entirely, so every build recompiled everything.
mod up_to_date {
    use super::*;
    use std::fs;

    fn run(args: &[&str]) -> (String, Option<i32>) {
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            output.status.code(),
        )
    }

    // Audit #63: an inference rule ran with up_to_date=false and no mtime
    // comparison, so `make foo.o` recompiled on every invocation.
    #[test]
    fn an_inference_rule_is_not_rerun_when_current() {
        let _ = fs::write("utd_inf.c", "");
        let _ = fs::remove_file("utd_inf.o");
        let (first, _) = run(&["-f", "tests/makefiles/uptodate/inference.mk", "utd_inf.o"]);
        assert!(first.contains("COMPILING"), "first run must build: {first}");
        let (second, code) = run(&["-f", "tests/makefiles/uptodate/inference.mk", "utd_inf.o"]);
        assert!(
            !second.contains("COMPILING"),
            "second run rebuilt: {second}"
        );
        assert_eq!(code, Some(0));
        let _ = fs::remove_file("utd_inf.o");
        let _ = fs::remove_file("utd_inf.c");
    }

    // Audit #64: same for a pattern rule. The phony root matters -- with a
    // real-file intermediate the traversal short-circuits and hides this.
    #[test]
    fn a_pattern_rule_is_not_rerun_when_current() {
        let _ = fs::write("utd_pat.c", "");
        let _ = fs::remove_file("utd_pat.o");
        let (first, _) = run(&["-f", "tests/makefiles/uptodate/pattern.mk", "all"]);
        assert!(
            first.contains("PATCOMPILE"),
            "first run must build: {first}"
        );
        let (second, _) = run(&["-f", "tests/makefiles/uptodate/pattern.mk", "all"]);
        assert!(
            !second.contains("PATCOMPILE"),
            "second run rebuilt: {second}"
        );
        assert!(
            second.contains("ALL"),
            "phony root must still run: {second}"
        );
        let _ = fs::remove_file("utd_pat.o");
        let _ = fs::remove_file("utd_pat.c");
    }

    // Audit #64: `$?` is the prerequisites *newer* than the target, not all of
    // them. The pattern branch filled it with every prerequisite.
    #[test]
    fn question_mark_lists_only_newer_prerequisites() {
        use std::{thread, time::Duration};
        let _ = fs::write("utd_old", "");
        thread::sleep(Duration::from_millis(1100));
        let _ = fs::write("utd_target", "");
        thread::sleep(Duration::from_millis(1100));
        let _ = fs::write("utd_new", "");
        let _ = fs::write(
            "utd_question.mk",
            "utd_target: utd_old utd_new\n\t@echo \"Q=[$?]\"\n",
        );
        let (out, _) = run(&["-f", "utd_question.mk", "utd_target"]);
        assert!(out.contains("Q=[utd_new]"), "out: {out}");
        for f in ["utd_old", "utd_new", "utd_target", "utd_question.mk"] {
            let _ = fs::remove_file(f);
        }
    }

    // Audit #62: a function whose argument reads an automatic variable used to
    // run while the makefile was being read, when `$^` was still the literal two
    // characters -- so `$(notdir $^)` returned them unchanged. Such a call is
    // now deferred to the rule stage, which knows the target.
    #[test]
    fn functions_see_automatic_variables() {
        let _ = fs::create_dir_all("fn_probe_src");
        let _ = fs::write("fn_probe_src/a.o", "");
        let _ = fs::write("fn_probe_src/b.o", "");
        let (out, code) = run(&[
            "-f",
            "tests/makefiles/uptodate/functions_on_automatic.mk",
            "all",
        ]);
        assert!(out.contains("notdir=[a.o b.o]"), "out: {out}");
        assert!(out.contains("dir=[fn_probe_src/]"), "out: {out}");
        assert!(
            out.contains("base=[fn_probe_src/a fn_probe_src/b]"),
            "out: {out}"
        );
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all("fn_probe_src");
    }

    // A shell variable reference in a recipe must survive: expanding the whole
    // line again at rule time would turn `$MAKEFLAGS` into `$M` + `AKEFLAGS`,
    // so only the deferred call itself is evaluated.
    #[test]
    fn a_shell_variable_in_a_recipe_survives() {
        let _ = fs::write("fn_shellvar.mk", "all:\n\t@FOO=bar; echo \"[$$FOO]\"\n");
        let (out, _) = run(&["-f", "fn_shellvar.mk", "all"]);
        assert!(out.contains("[bar]"), "out: {out}");
        let _ = fs::remove_file("fn_shellvar.mk");
    }

    // Audit #79: a function call nested inside another. `$(...)` was read to
    // the first `)`, so the outer call was evaluated truncated and the real
    // closing paren was left in the shell command: `[o/x.c)]`.
    #[test]
    fn nested_functions_read_to_the_matching_paren() {
        let _ = fs::create_dir_all("nf_probe_src");
        let _ = fs::write("nf_probe_src/x.c", "");
        let (out, code) = run(&["-f", "tests/makefiles/uptodate/nested_functions.mk", "all"]);
        assert!(out.contains("prefixed=[o/x.c]"), "out: {out}");
        assert!(out.contains("stem=[x]"), "out: {out}");
        assert!(out.contains("deep=[o/x]"), "out: {out}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all("nf_probe_src");
    }

    // Audit #83: `foo.o: foo.h` with no commands, plus a `.c.o:` rule. The
    // staleness test used only the *named* prerequisites and returned before
    // the inference rule was ever looked up, so a changed `foo.c` never
    // recompiled -- make reported the target up to date.
    #[test]
    fn an_inference_rule_sees_a_changed_source_through_an_explicit_rule() {
        use std::{thread, time::Duration};
        let _ = fs::write("inf_prereq.c", "");
        let _ = fs::write("inf_prereq.h", "");
        let _ = fs::remove_file("inf_prereq.o");
        let mk = "tests/makefiles/uptodate/inference_with_prereq.mk";
        let (first, _) = run(&["-f", mk, "inf_prereq.o"]);
        assert!(first.contains("COMPILE inf_prereq.c"), "first: {first}");
        thread::sleep(Duration::from_millis(1100));
        let _ = fs::write("inf_prereq.c", "changed");
        let (second, code) = run(&["-f", mk, "inf_prereq.o"]);
        assert!(
            second.contains("COMPILE inf_prereq.c"),
            "a changed source did not recompile: {second}"
        );
        assert_eq!(code, Some(0));
        for f in ["inf_prereq.c", "inf_prereq.h", "inf_prereq.o"] {
            let _ = fs::remove_file(f);
        }
    }

    // Audit #85: only `$<` was resolved through VPATH, so `$^`, `$+` and `$?`
    // named a file that does not exist in the working directory.
    #[test]
    fn vpath_resolves_every_prerequisite_macro() {
        let _ = fs::create_dir_all("vpm_probe_src");
        let _ = fs::write("vpm_probe_src/vpm_a.txt", "");
        let (out, code) = run(&["-f", "tests/makefiles/uptodate/vpath_macros.mk", "all"]);
        assert!(
            out.contains(
                "LT=[vpm_probe_src/vpm_a.txt] CARET=[vpm_probe_src/vpm_a.txt] \
PLUS=[vpm_probe_src/vpm_a.txt] Q=[vpm_probe_src/vpm_a.txt]"
            ),
            "out: {out}"
        );
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all("vpm_probe_src");
    }

    // Audit #90: a call that mentions an automatic variable is deferred to the
    // rule stage, and its error was swallowed there -- the unevaluated call
    // was handed to the shell, which reported `error: not found` and carried
    // on with exit 0.
    #[test]
    fn a_deferred_function_error_is_reported() {
        let _ = fs::write("def_err.mk", "all:\n\t@echo \"[$(error bad $@)]\"\n");
        let bin = get_binary_path("make");
        let output = Command::new(bin)
            .args(["-f", "def_err.mk", "all"])
            .output()
            .expect("failed to run make");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("bad all"), "stderr: {stderr}");
        assert_ne!(
            output.status.code(),
            Some(0),
            "the error must not be ignored"
        );
        let _ = fs::remove_file("def_err.mk");
    }

    // Audit #66: a prerequisite with no rule of its own, supplied by VPATH. The
    // up-to-date probe used the unresolved name, so it looked missing.
    #[test]
    fn vpath_supplies_a_prerequisite_with_no_rule() {
        let _ = fs::create_dir_all("utd_vpath_src");
        let _ = fs::write("utd_vpath_src/utd_dep.c", "");
        let (out, code) = run(&["-f", "tests/makefiles/uptodate/vpath_prereq.mk", "all"]);
        assert!(out.contains("IN=[utd_vpath_src/utd_dep.c]"), "out: {out}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all("utd_vpath_src");
    }
}

// Interrupt handling, and the `-q` question. Both used to be answered from
// inside the recipe loop.
mod interrupt {
    use super::*;
    use std::fs;
    use std::thread::sleep;
    use std::time::Duration;

    /// Signal `pid`, the way a shell would.
    fn interrupt(pid: u32) {
        let _ = Command::new("kill")
            .args(["-INT", &pid.to_string()])
            .status();
    }

    // Audit #75: the in-flight target was one global slot, written before
    // every recipe line and never cleared. Under `-j` the second worker
    // overwrote the first, so an interrupt cleaned up one partial file and
    // left the other on disk -- exactly the state POSIX has make delete.
    #[test]
    fn an_interrupt_cleans_up_every_target_in_flight() {
        let dir = "interrupt_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(
            format!("{dir}/Makefile"),
            ".PHONY: all\nall: ip_p ip_q\nip_p:\n\t@echo partial > ip_p; sleep 2\nip_q:\n\t@echo partial > ip_q; sleep 2\n",
        );

        let mut child = Command::new(get_binary_path("make"))
            .args(["-C", dir, "-j4"])
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
            .expect("failed to run make");

        // Long enough for both recipes to have written their partial file.
        sleep(Duration::from_millis(600));
        interrupt(child.id());
        let _ = child.wait();

        let left: Vec<&str> = ["ip_p", "ip_q"]
            .into_iter()
            .filter(|name| std::path::Path::new(&format!("{dir}/{name}")).exists())
            .collect();
        let _ = fs::remove_dir_all(dir);
        assert!(left.is_empty(), "partial files left behind: {left:?}");
    }

    // Audit #76: `-q` used to answer by calling `process::exit` from the
    // recipe loop. The status is decided by `main` now; the answer itself must
    // not change, and nothing may be printed.
    #[test]
    fn dash_q_answers_with_a_status_and_no_output() {
        let dir = "quiet_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(
            format!("{dir}/Makefile"),
            "all: qp_a qp_b\nqp_a:\n\t@echo a > qp_a\nqp_b:\n\t@echo b > qp_b\n",
        );

        let out = Command::new(get_binary_path("make"))
            .args(["-C", dir, "-j2", "-q", "all"])
            .output()
            .expect("failed to run make");

        assert_eq!(out.status.code(), Some(1));
        assert!(out.stdout.is_empty(), "-q printed to stdout");
        assert!(out.stderr.is_empty(), "-q printed to stderr");
        assert!(
            !std::path::Path::new(&format!("{dir}/qp_a")).exists(),
            "-q ran a recipe"
        );
        let _ = fs::remove_dir_all(dir);
    }
}

// The attribute special targets name *targets*, not rules.
mod attributes {
    use super::*;
    use std::fs;

    fn run(args: &[&str]) -> (String, String, Option<i32>) {
        let output = Command::new(get_binary_path("make"))
            .args(args)
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            String::from_utf8_lossy(&output.stderr).to_string(),
            output.status.code(),
        )
    }

    // Audit #77: POSIX make, Target Rules -- a `.PHONY` with no prerequisites
    // shall be ignored. It used to fall through to the global modifier and mark
    // every rule phony, so nothing in the makefile was ever up to date.
    #[test]
    fn a_bare_phony_is_ignored() {
        let dir = "bare_phony_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(
            format!("{dir}/Makefile"),
            ".PHONY:\nbp_out:\n\t@echo BUILT\n",
        );
        let _ = fs::write(format!("{dir}/bp_out"), "");

        let (stdout, _, code) = run(&["-C", dir, "bp_out"]);
        assert!(!stdout.contains("BUILT"), "bare .PHONY made it phony");
        assert!(stdout.contains("is up to date"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    // ...and a `.PHONY` that does name a target still works.
    #[test]
    fn a_named_phony_is_always_out_of_date() {
        let dir = "named_phony_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(
            format!("{dir}/Makefile"),
            ".PHONY: np_out\nnp_out:\n\t@echo BUILT\n",
        );
        let _ = fs::write(format!("{dir}/np_out"), "");

        let (stdout, _, code) = run(&["-C", dir, "np_out"]);
        assert!(stdout.contains("BUILT"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    // Audit #78: `.IGNORE: a` used to set a flag on the whole `Rule`, so the
    // other target on `a b: dep` was silenced too.
    #[test]
    fn ignore_applies_to_the_named_target_only() {
        let dir = "ignore_scope_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(
            format!("{dir}/Makefile"),
            ".IGNORE: is_a\nis_a is_b:\n\t@echo running $@; false\n",
        );

        let (_, _, ignored) = run(&["-C", dir, "is_a"]);
        assert_eq!(ignored, Some(0), ".IGNORE did not reach its own target");

        let (_, _, not_ignored) = run(&["-C", dir, "is_b"]);
        assert_eq!(not_ignored, Some(2), ".IGNORE leaked to a sibling target");
        let _ = fs::remove_dir_all(dir);
    }

    // Same for `.SILENT`: the recipe of the target it names is not echoed, the
    // sibling's still is.
    #[test]
    fn silent_applies_to_the_named_target_only() {
        let dir = "silent_scope_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(
            format!("{dir}/Makefile"),
            ".SILENT: ss_a\nss_a ss_b:\n\techo running $@\n",
        );

        let (quiet, _, _) = run(&["-C", dir, "ss_a"]);
        assert_eq!(quiet, "running ss_a\n", "the recipe line was echoed");

        let (loud, _, _) = run(&["-C", dir, "ss_b"]);
        assert!(
            loud.contains("echo running ss_b"),
            ".SILENT leaked to a sibling target; stdout: {loud}"
        );
        let _ = fs::remove_dir_all(dir);
    }
}

// XSI SCCS retrieval: a source file with an `SCCS/s.` history is fetched
// rather than reported missing.
mod sccs {
    use super::*;
    use std::fs;
    use std::os::unix::fs::PermissionsExt;

    fn run(args: &[&str]) -> (String, Option<i32>) {
        run_env(args, &[])
    }

    /// `run`, with environment variables set on the child -- `PROJECTDIR` is
    /// read from the environment, so there is no other way to exercise it.
    fn run_env(args: &[&str], env: &[(&str, &str)]) -> (String, Option<i32>) {
        let mut cmd = Command::new(get_binary_path("make"));
        cmd.args(args);
        for (k, v) in env {
            cmd.env(k, v);
        }
        let output = cmd.output().expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            output.status.code(),
        )
    }

    /// A working directory with a `.SCCS_GET` of its own, so the test does not
    /// need `sccs` installed to exercise the retrieval path.
    fn fixture(dir: &str) {
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(format!("{dir}/SCCS"));
        let _ = fs::write(
            format!("{dir}/Makefile"),
            ".SCCS_GET:\n\t@echo RETRIEVED $@; echo from-sccs > $@\n\nall: sg_probe.c\n\t@cat sg_probe.c\n",
        );
        let _ = fs::write(format!("{dir}/SCCS/s.sg_probe.c"), "history\n");
    }

    // Audit #61: `.SCCS_GET` was parsed, validated, and then dropped, so a
    // target that exists only in SCCS was simply "no target".
    #[test]
    fn a_missing_source_is_retrieved_from_sccs() {
        let dir = "sccs_probe";
        fixture(dir);
        let (stdout, code) = run(&["-C", dir, "all"]);
        assert!(stdout.contains("RETRIEVED sg_probe.c"), "stdout: {stdout}");
        assert!(stdout.contains("from-sccs"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    // POSIX make, Target Rules (.SCCS_GET): "if the target is writable by
    // anyone, make shall not retrieve a new version" -- a checked-out file is
    // the author's.
    #[test]
    fn a_writable_target_is_not_retrieved() {
        let dir = "sccs_writable_probe";
        fixture(dir);
        let file = format!("{dir}/sg_probe.c");
        let _ = fs::write(&file, "edited\n");
        let _ = fs::set_permissions(&file, fs::Permissions::from_mode(0o644));
        // History newer than the target, so only the write bit can stop this.
        let _ = fs::write(format!("{dir}/SCCS/s.sg_probe.c"), "newer history\n");

        let (stdout, code) = run(&["-C", dir, "all"]);
        assert!(!stdout.contains("RETRIEVED"), "stdout: {stdout}");
        assert!(stdout.contains("edited"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    // A read-only target that is current is not retrieved again either.
    #[test]
    fn an_up_to_date_source_is_not_retrieved() {
        let dir = "sccs_current_probe";
        fixture(dir);
        let (first, _) = run(&["-C", dir, "all"]);
        assert!(first.contains("RETRIEVED"), "stdout: {first}");
        let (second, code) = run(&["-C", dir, "all"]);
        assert!(!second.contains("RETRIEVED"), "stdout: {second}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    // The default recipe is in POSIX make, Default Rules, and -r suppresses it
    // with the rest of the built-ins.
    #[test]
    fn the_default_recipe_is_seeded_unless_dash_r() {
        let dir = "sccs_default_probe";
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(format!("{dir}/Makefile"), "all:\n\t@:\n");

        let (with, _) = run(&["-C", dir, "-p", "all"]);
        assert!(with.contains(".SCCS_GET:"), "stdout: {with}");
        // Shown as written: command lines are expanded when they run.
        assert!(with.contains("get $(SCCSGETFLAGS) $@"), "stdout: {with}");

        let (without, _) = run(&["-C", dir, "-rp", "all"]);
        assert!(!without.contains(".SCCS_GET:"), "stdout: {without}");
        let _ = fs::remove_dir_all(dir);
    }
}

// XSI `~` suffix rules: POSIX make, Inference Rules -- "A <tilde> ('~') in the
// above rules refers to an SCCS file in the current directory. Thus, the rule
// .c~.o would transform an SCCS C-language source file into an object file
// (.o). Because the s. of the SCCS files is a prefix, it is incompatible with
// make's suffix point of view. Hence, the '~' is a way of changing any file
// reference into an SCCS file reference."
//
// Distinct from `.SCCS_GET` retrieval (POSIX make, Target Rules), which POSIX
// specifies against `SCCS/s.source_file`; here the history file sits beside the
// target.
mod tilde_suffix_rules {
    use super::*;
    use std::fs;

    fn run(args: &[&str]) -> (String, String, Option<i32>) {
        let output = Command::new(get_binary_path("make"))
            .args(args)
            .output()
            .expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            String::from_utf8_lossy(&output.stderr).to_string(),
            output.status.code(),
        )
    }

    /// A directory holding `s.<stem>.c` and a `get` stand-in, so the test
    /// needs no SCCS installation. `GET` is a macro, so the stub is selected
    /// on the command line (`GET=./getstub`) rather than through PATH.
    fn fixture(dir: &str, makefile: &str) {
        use std::os::unix::fs::PermissionsExt;

        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(format!("{dir}/Makefile"), makefile);
        // An SCCS history file is not C; `get -p` is what turns it into the
        // source, and the stub stands in for that.
        let _ = fs::write(format!("{dir}/s.tilde_probe.c"), "@(#) history\n");

        // `getstub -p s.tilde_probe.c` writes the checked-out source to stdout.
        let stub = format!("{dir}/getstub");
        let _ = fs::write(
            &stub,
            "#!/bin/sh\nprintf 'int tilde_probe(void){return 0;}\\n'\n",
        );
        let _ = fs::set_permissions(&stub, fs::Permissions::from_mode(0o755));
        // `execve` refuses a file any process holds open for writing, and
        // every other test here forks: a `fork` during the write leaves the
        // descriptor open in the child until that child's `exec`. Wait out
        // `ETXTBSY` here rather than have make report it.
        for attempt in 0..10 {
            match Command::new(&stub).output() {
                Err(e) if e.raw_os_error() == Some(libc::ETXTBSY) => {
                    std::thread::sleep(std::time::Duration::from_millis(10 << attempt.min(4)));
                }
                _ => break,
            }
        }
    }

    // The `$<` a `~` rule sees is the SCCS history file, and `$*` is the stem
    // without the `.c`. A rule written in the makefile pins both.
    #[test]
    fn a_tilde_rule_reads_the_sccs_file_and_sets_the_stem() {
        let dir = "tilde_explicit_probe";
        fixture(
            dir,
            ".SUFFIXES: .o .c .c~\n\
             .c~.o:\n\t@echo IN=$< STEM=$* TARGET=$@; : > $@\n\n\
             all: tilde_probe.o\n\t@echo BUILT\n",
        );

        let (stdout, stderr, code) = run(&["-C", dir, "all"]);
        assert_eq!(code, Some(0), "stdout: {stdout}stderr: {stderr}");
        assert!(
            stdout.contains("IN=s.tilde_probe.c"),
            "$< must name the SCCS file: {stdout}"
        );
        assert!(
            stdout.contains("STEM=tilde_probe"),
            "$* must be the stem without the .c: {stdout}"
        );
        assert!(
            stdout.contains("TARGET=tilde_probe.o"),
            "$@ must be the target: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    // The built-in `.c~.o` (POSIX make, Default Rules) retrieves with $(GET)
    // and then compiles the retrieved source.
    #[test]
    fn the_builtin_tilde_c_to_o_rule_applies() {
        let dir = "tilde_builtin_probe";
        fixture(dir, "all: tilde_probe.o\n\t@echo BUILT\n");

        // CFLAGS defaults to POSIX's `-O 1`, which cc does not take as one
        // argument, so it is cleared alongside CC. GET is a `cat`-alike: the
        // built-in rule invokes `$(GET) $(GFLAGS) -p $< > $*.c`.
        let (stdout, stderr, code) = run(&["-C", dir, "CC=cc", "CFLAGS=", "GET=./getstub", "all"]);
        let _ = stderr;
        assert_eq!(code, Some(0), "stdout: {stdout}stderr: {stderr}");
        assert!(
            std::path::Path::new(&format!("{dir}/tilde_probe.o")).exists(),
            "the built-in .c~.o rule did not produce the object: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    // `-r` clears the suffix list and the built-in rules, so nothing infers.
    #[test]
    fn dash_r_suppresses_the_builtin_tilde_rules() {
        let dir = "tilde_dash_r_probe";
        fixture(dir, "all: tilde_probe.o\n\t@echo BUILT\n");

        let (stdout, _, code) = run(&["-C", dir, "-r", "CC=cc", "CFLAGS=", "all"]);
        assert_ne!(code, Some(0), "-r must leave no rule to infer: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    // A `~` is a suffix marker only where the suffix ends: `.c~` or `.c~.o`.
    // Accepting it anywhere renamed the target -- `.gitignore~old` parsed as
    // the single-suffix inference rule `.gitignore~`, silently dropping the
    // rest, so the rule was registered under a name nothing could ask for.
    #[test]
    fn a_tilde_inside_a_target_name_is_not_a_suffix_marker() {
        let dir = "tilde_name_probe";
        fixture(dir, ".gitignore~old:\n\t@echo BUILT $@\n");

        let (stdout, stderr, code) = run(&["-C", dir, ".gitignore~old"]);
        assert_eq!(code, Some(0), "stdout: {stdout}stderr: {stderr}");
        assert!(
            stdout.contains("BUILT .gitignore~old"),
            "the target keeps its whole name: {stdout}"
        );

        // And the truncated name is not a target at all.
        let (_, _, code) = run(&["-C", dir, ".gitignore~"]);
        assert_ne!(code, Some(0), "`.gitignore~` must not name anything");
        let _ = fs::remove_dir_all(dir);
    }

    // The forms that *are* suffix rules still parse: `.c~` ends the suffix,
    // and `.c~.o` continues to a second one.
    #[test]
    fn a_terminal_tilde_is_still_a_suffix_marker() {
        let dir = "tilde_terminal_probe";
        fixture(
            dir,
            ".SUFFIXES: .o .c .c~\n\
             .c~.o:\n\t@echo TWO $< $@\n\
             all: tilde_probe.o\n\t@echo BUILT\n",
        );

        let (stdout, stderr, code) = run(&["-C", dir, "all"]);
        assert_eq!(code, Some(0), "stdout: {stdout}stderr: {stderr}");
        assert!(
            stdout.contains("TWO s.tilde_probe.c tilde_probe.o"),
            "`.c~.o` must still be an inference rule: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    // A `~` suffix names an SCCS file, so a file literally called
    // `tilde_probe.c~` must NOT satisfy the rule.
    #[test]
    fn a_literal_tilde_suffixed_file_does_not_satisfy_the_rule() {
        let dir = "tilde_literal_probe";
        fixture(
            dir,
            ".SUFFIXES: .o .c .c~\n\
             .c~.o:\n\t@echo IN=$<; : > $@\n\n\
             all: tl_other.o\n\t@echo BUILT\n",
        );
        let _ = fs::write(format!("{dir}/tl_other.c~"), "not an SCCS file\n");

        let (stdout, _, code) = run(&["-C", dir, "all"]);
        assert_ne!(
            code,
            Some(0),
            "a plain `.c~` file is not an SCCS history file: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }
}

// POSIX make, Macros, numbers the macro sources: 1 command line, 2 MAKEFLAGS, 3
// environment, 4 the built-in rules. "Macro definitions from these sources
// shall not override macro definitions from a lower-numbered source", and
// makefile definitions sit between 3 and 4 -- above the environment unless `-e`
// is given, and never above 1 or 2.
mod macro_sources {
    use super::*;
    use std::fs;

    fn run_env(args: &[&str], env: &[(&str, &str)]) -> (String, String, Option<i32>) {
        let mut cmd = Command::new(get_binary_path("make"));
        cmd.args(args);
        for (k, v) in env {
            cmd.env(k, v);
        }
        let output = cmd.output().expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            String::from_utf8_lossy(&output.stderr).to_string(),
            output.status.code(),
        )
    }

    fn fixture(dir: &str, makefile: &str) {
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(dir);
        let _ = fs::write(format!("{dir}/Makefile"), makefile);
    }

    const ECHO_CC: &str = "all:\n\t@echo CC=[$(CC)]\n";

    // The built-in macros were seeded into the Make struct *after* the parse,
    // so a makefile could not see them: `$(CC)` expanded to nothing while
    // `make -p` reported `CC = c17`. The dump and the expansion disagreed.
    #[test]
    fn a_builtin_macro_is_visible_to_the_makefile() {
        let dir = "macsrc_builtin_probe";
        fixture(dir, ECHO_CC);
        let (stdout, stderr, code) = run_env(&["-C", dir, "all"], &[]);
        assert_eq!(code, Some(0), "stderr: {stderr}");
        assert!(stdout.contains("CC=[c17]"), "stdout: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    // The -p dump and what the makefile expands must be the same thing.
    #[test]
    fn the_database_agrees_with_what_expansion_yields() {
        let dir = "macsrc_database_probe";
        fixture(dir, ECHO_CC);
        let (stdout, _, _) = run_env(&["-C", dir, "-p", "all"], &[]);
        assert!(stdout.contains("CC = c17"), "database: {stdout}");
        assert!(stdout.contains("CC=[c17]"), "expansion: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    // Source 4 is the weakest: a makefile assignment beats it.
    #[test]
    fn a_makefile_assignment_overrides_a_builtin() {
        let dir = "macsrc_makefile_probe";
        fixture(dir, &format!("CC = mycc\n{ECHO_CC}"));
        let (stdout, _, _) = run_env(&["-C", dir, "all"], &[]);
        assert!(stdout.contains("CC=[mycc]"), "stdout: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    // Source 3 beats source 4 too, with no -e needed.
    #[test]
    fn the_environment_overrides_a_builtin() {
        let dir = "macsrc_env_probe";
        fixture(dir, ECHO_CC);
        let (stdout, _, _) = run_env(&["-C", dir, "all"], &[("CC", "envcc")]);
        assert!(stdout.contains("CC=[envcc]"), "stdout: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    // ... but a makefile assignment still beats the environment without -e,
    // and loses to it with -e. Both sit above the built-in either way.
    #[test]
    fn dash_e_swaps_only_the_makefile_and_the_environment() {
        let dir = "macsrc_dash_e_probe";
        fixture(dir, &format!("CC = mycc\n{ECHO_CC}"));

        let (plain, _, _) = run_env(&["-C", dir, "all"], &[("CC", "envcc")]);
        assert!(plain.contains("CC=[mycc]"), "without -e: {plain}");

        let (with_e, _, _) = run_env(&["-C", dir, "-e", "all"], &[("CC", "envcc")]);
        assert!(with_e.contains("CC=[envcc]"), "with -e: {with_e}");

        // POSIX make, Macros: a makefile definition never overrides source 1,
        // and a command-line macro is not demoted by -e either.
        let (cmdline, _, _) = run_env(&["-C", dir, "-e", "CC=cmdcc", "all"], &[("CC", "envcc")]);
        assert!(
            cmdline.contains("CC=[cmdcc]"),
            "with -e and a macro: {cmdline}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    // `override` exists so a makefile can beat a command-line macro. Under -e
    // it lost to the environment instead: `settle_environment` saw an ordinary
    // `Makefile` source, which -e ranks below `Environment`. Command-line
    // macros are also exported into make's own environment (POSIX make,
    // Macros), so the -e + command-line case went the same way.
    #[test]
    fn override_outranks_the_environment_and_the_command_line() {
        let dir = "macsrc_override_probe";
        fixture(dir, &format!("override CC = mycc\n{ECHO_CC}"));

        for (args, env, what) in [
            (vec!["-C", dir, "all"], vec![], "plain"),
            (
                vec!["-C", dir, "-e", "all"],
                vec![("CC", "envcc")],
                "-e + env",
            ),
            (vec!["-C", dir, "CC=cmdcc", "all"], vec![], "command line"),
            (
                vec!["-C", dir, "-e", "CC=cmdcc", "all"],
                vec![("CC", "envcc")],
                "-e + command line",
            ),
        ] {
            let (stdout, stderr, code) = run_env(&args, &env);
            assert_eq!(code, Some(0), "{what}: stderr: {stderr}");
            assert!(
                stdout.contains("CC=[mycc]"),
                "override must win ({what}): {stdout}"
            );
        }
        let _ = fs::remove_dir_all(dir);
    }

    // `ifdef` has to consult the same precedence as expansion, or a macro can
    // expand to a value while reading as undefined.
    #[test]
    fn ifdef_sees_a_builtin_macro() {
        let dir = "macsrc_ifdef_probe";
        fixture(
            dir,
            "ifdef CC\nall:\n\t@echo SEEN=[$(CC)]\nelse\nall:\n\t@echo UNSEEN\nendif\n",
        );
        let (stdout, _, _) = run_env(&["-C", dir, "all"], &[]);
        assert!(stdout.contains("SEEN=[c17]"), "stdout: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    // The environment is source 3 and the built-ins are source 4, so POSIX
    // make, Macros, forbids a built-in from overriding the environment -- in
    // every consumer, not just in the makefile's own expansions.
    //
    // `resolve` weighed the environment live but never stored it, so
    // `into_macros` handed `Make` the built-in's value and everything
    // downstream of it disagreed with the makefile: the built-in `.c.o` rule
    // ran `c17` and `-p` reported `CC = c17`, while `$(CC)` in the makefile
    // expanded to the environment's value.
    #[test]
    fn a_builtin_recipe_sees_an_environment_override() {
        let dir = "macsrc_builtin_recipe_probe";
        fixture(dir, "all: mbr_probe.o\n\t@echo done\n");
        let _ = fs::write(format!("{dir}/mbr_probe.c"), "int probe(void){return 0;}\n");

        let (stdout, stderr, code) = run_env(&["-C", dir, "-n", "all"], &[("CC", "envcc")]);
        assert_eq!(code, Some(0), "stderr: {stderr}");
        assert!(
            stdout.contains("envcc"),
            "the built-in .c.o recipe must use the environment's CC: {stdout}"
        );
        assert!(
            !stdout.contains("c17"),
            "the built-in default must not override the environment: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    #[test]
    fn the_database_reports_an_environment_override() {
        let dir = "macsrc_db_env_probe";
        fixture(dir, ECHO_CC);
        let (stdout, _, _) = run_env(&["-C", dir, "-p", "all"], &[("CC", "envcc")]);
        assert!(stdout.contains("CC = envcc"), "database: {stdout}");
        assert!(stdout.contains("CC=[envcc]"), "expansion: {stdout}");
        assert!(
            !stdout.contains("CC = c17"),
            "the database must not report the overridden built-in: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    // `$(call F,...)` looked the function body up straight out of the table,
    // so a function defined only in the environment was invisible to `call`
    // while `$(F)` found it -- two answers to the same question.
    #[test]
    fn call_finds_a_function_defined_in_the_environment() {
        let dir = "macsrc_call_env_probe";
        fixture(dir, "all:\n\t@echo \"call=[$(call F,x)] plain=[$(F)]\"\n");
        let (stdout, stderr, code) = run_env(&["-C", dir, "all"], &[("F", "got $(1)")]);
        assert_eq!(code, Some(0), "stderr: {stderr}");
        assert!(
            stdout.contains("call=[got x]"),
            "call must resolve the body the same way $(F) does: {stdout}"
        );
        let _ = fs::remove_dir_all(dir);
    }

    // `-r` drops the built-in rules and the macros that belong to them, so
    // nothing is left for `$(CC)` to expand to.
    #[test]
    fn dash_r_removes_the_builtin_macros() {
        let dir = "macsrc_dash_r_probe";
        fixture(dir, ECHO_CC);
        let (stdout, _, _) = run_env(&["-C", dir, "-r", "all"], &[]);
        assert!(stdout.contains("CC=[]"), "stdout: {stdout}");

        // The environment still supplies one, since -r removes source 4 only.
        let (with_env, _, _) = run_env(&["-C", dir, "-r", "all"], &[("CC", "envcc")]);
        assert!(with_env.contains("CC=[envcc]"), "stdout: {with_env}");
        let _ = fs::remove_dir_all(dir);
    }
}

// XSI PROJECTDIR (POSIX make, ENVIRONMENT VARIABLES): a directory to search for
// SCCS files "not found in the current directory".
mod projectdir {
    use super::*;
    use std::fs;

    fn run_env(args: &[&str], env: &[(&str, &str)]) -> (String, Option<i32>) {
        let mut cmd = Command::new(get_binary_path("make"));
        cmd.args(args);
        for (k, v) in env {
            cmd.env(k, v);
        }
        let output = cmd.output().expect("failed to run make");
        (
            String::from_utf8_lossy(&output.stdout).to_string(),
            output.status.code(),
        )
    }

    /// A working directory with no `SCCS/` of its own, and a separate project
    /// directory that has one. Returns the absolute project path.
    fn fixture(dir: &str) -> String {
        let _ = fs::remove_dir_all(dir);
        let _ = fs::create_dir_all(format!("{dir}/work"));
        let _ = fs::create_dir_all(format!("{dir}/proj/SCCS"));
        let _ = fs::write(
            format!("{dir}/work/Makefile"),
            ".SCCS_GET:\n\t@echo RETRIEVED $@; echo from-sccs > $@\n\nall: pd_probe.c\n\t@cat pd_probe.c\n",
        );
        let _ = fs::write(format!("{dir}/proj/SCCS/s.pd_probe.c"), "history\n");
        fs::canonicalize(format!("{dir}/proj"))
            .expect("project dir")
            .to_string_lossy()
            .to_string()
    }

    /// Without PROJECTDIR there is nothing to find: this is the precondition
    /// that makes every assertion below mean something.
    #[test]
    fn without_projectdir_the_target_is_simply_missing() {
        let dir = "pd_absent_probe";
        let _ = fixture(dir);
        let (stdout, code) = run_env(&["-C", &format!("{dir}/work"), "all"], &[]);
        assert!(
            !stdout.contains("RETRIEVED"),
            "nothing may be retrieved without PROJECTDIR: {stdout}"
        );
        assert_ne!(code, Some(0), "the target does not exist: {stdout}");
        let _ = fs::remove_dir_all(dir);
    }

    /// "If the value of PROJECTDIR begins with a <slash>, it shall be
    /// considered an absolute pathname", and the search is made "in the
    /// directory SCCS in the identified directory" (POSIX make, ENVIRONMENT
    /// VARIABLES).
    #[test]
    fn an_absolute_projectdir_is_searched() {
        let dir = "pd_absolute_probe";
        let proj = fixture(dir);
        let (stdout, code) = run_env(
            &["-C", &format!("{dir}/work"), "all"],
            &[("PROJECTDIR", &proj)],
        );
        assert!(stdout.contains("RETRIEVED pd_probe.c"), "stdout: {stdout}");
        assert!(stdout.contains("from-sccs"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    /// "Otherwise, the value is used as a relative pathname" (POSIX make,
    /// ENVIRONMENT VARIABLES) -- the branch sccs had dropped, reached here
    /// because the value names no user.
    #[test]
    fn a_relative_projectdir_is_searched() {
        let dir = "pd_relative_probe";
        let _ = fixture(dir);
        // Relative to make's working directory, which -C has moved into work/.
        let (stdout, code) = run_env(
            &["-C", &format!("{dir}/work"), "all"],
            &[("PROJECTDIR", "../proj")],
        );
        assert!(stdout.contains("RETRIEVED pd_probe.c"), "stdout: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    /// "If PROJECTDIR is not set or has a null value, the search for SCCS files
    /// shall be made in the directory SCCS in the current directory" (POSIX
    /// make, ENVIRONMENT VARIABLES). A null value must not be treated as a
    /// relative pathname.
    #[test]
    fn a_null_projectdir_means_the_current_directory() {
        let dir = "pd_null_probe";
        let _ = fixture(dir);
        let (stdout, code) = run_env(
            &["-C", &format!("{dir}/work"), "all"],
            &[("PROJECTDIR", "")],
        );
        assert!(!stdout.contains("RETRIEVED"), "stdout: {stdout}");
        assert_ne!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }

    /// PROJECTDIR is a *fallback*: it names a directory to search for SCCS
    /// files "not found in the current directory" (POSIX make, ENVIRONMENT
    /// VARIABLES). A local SCCS/s.file must still win.
    #[test]
    fn a_local_sccs_directory_takes_precedence() {
        let dir = "pd_precedence_probe";
        let proj = fixture(dir);
        let _ = fs::create_dir_all(format!("{dir}/work/SCCS"));
        let _ = fs::write(format!("{dir}/work/SCCS/s.pd_probe.c"), "local history\n");
        let _ = fs::write(
            format!("{dir}/work/Makefile"),
            ".SCCS_GET:\n\t@echo RETRIEVED $@; echo local > $@\n\nall: pd_probe.c\n\t@cat pd_probe.c\n",
        );

        let (stdout, code) = run_env(
            &["-C", &format!("{dir}/work"), "all"],
            &[("PROJECTDIR", &proj)],
        );
        assert!(stdout.contains("local"), "the local history wins: {stdout}");
        assert_eq!(code, Some(0));
        let _ = fs::remove_dir_all(dir);
    }
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn make_option_argument_may_begin_with_hyphen() {
    for opt in ["-C", "-f", "-j"] {
        plib::testing::assert_hyphen_option_argument("make", &[opt, "-zq", "--help"]);
    }
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("make", &["--help"], b"", 1);
}
