//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::process::Output;

use plib::testing::{run_test_with_checker, run_test_with_checker_and_env, TestPlan};

fn test_checker_more(plan: &TestPlan, output: &Output) {
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains(&plan.expected_out));

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(stderr, *plan.expected_err);

    assert_eq!(output.status.code(), Some(plan.expected_exit_code));
    if plan.expected_exit_code == 0 {
        assert!(output.status.success());
    }
}

fn run_test_more(
    args: &[&str],
    stdin_data: &str,
    expected_out: &str,
    expected_err: &str,
    expected_exit_code: i32,
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test_with_checker(
        TestPlan {
            cmd: String::from("more"),
            args: str_args,
            stdin_data: String::from(stdin_data),
            expected_out: String::from(expected_out),
            expected_err: String::from(expected_err),
            expected_exit_code,
        },
        test_checker_more,
    );
}

fn run_test_more_with_env(
    args: &[&str],
    stdin_data: &str,
    expected_out: &str,
    expected_err: &str,
    expected_exit_code: i32,
    env_vars: &[(&str, &str)],
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test_with_checker_and_env(
        TestPlan {
            cmd: String::from("more"),
            args: str_args,
            stdin_data: String::from(stdin_data),
            expected_out: String::from(expected_out),
            expected_err: String::from(expected_err),
            expected_exit_code,
        },
        env_vars,
        test_checker_more,
    );
}

// base tests
#[test]
fn test_minus_files() {
    run_test_more(&["-p", "\":n\"", "-"], "ABC", "", "", 0);
}

#[test]
fn test_0_files() {
    run_test_more(&["-p", "\":n\""], "ABC", "", "", 0);
}

// POSIX: empty stdin is valid input, not an error. `cat /dev/null | more` must
// exit cleanly. (Earlier code returned MoreError::InputRead when
// `lines().next()` yielded None on empty stdin; the implicit-stdin path now
// uses `read_to_string`, which returns Ok on EOF.)
#[test]
fn test_0_files_empty_stdin() {
    run_test_more(&["-p", "\":n\""], "", "", "", 0);
}

// POSIX regression: with no file operands, all of stdin must be paginated,
// not just the first line. Earlier code used
// `BufReader::new(stdin).lines().next()`, so `printf 'a\nb\nc\n' | more`
// displayed only "a" and exited.  In filter mode (stdout is not a tty during
// `cargo test`), the full content must reach stdout.
#[test]
fn test_0_files_multiline_stdin_not_truncated() {
    run_test_more(
        &[],
        "alpha\nbravo\ncharlie\n",
        "alpha\nbravo\ncharlie\n",
        "",
        0,
    );
}

#[test]
fn test_1_file() {
    run_test_more(
        &["--test", "-p", "\":n\"", "test_files/plain1.txt"],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_3_files() {
    run_test_more(
        &[
            "--test",
            "-p",
            ":n:n:n",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_styled_text() {
    run_test_more(
        &["--test", "-p", "jjjjjjjjjjj:n", "test_files/styled.txt"],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_styled_text_1() {
    run_test_more(
        &[
            "--test",
            "-p",
            ":n:njjjjjjjjjjj:n",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_styled_text_2() {
    run_test_more(
        &[
            "--test",
            "-p",
            ":n:nG:n",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_styled_text_3() {
    run_test_more(
        &["--test", "-p", "jjjjjjjjjjj:n", "test_files/styled1.txt"],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_styled_text_4() {
    run_test_more(
        &[
            "--test",
            "-p",
            ":n:njjjjjjjjjjj:n",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled1.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_styled_text_5() {
    run_test_more(
        &[
            "--test",
            "-p",
            ":n:nG:n",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled1.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

// commands tests
#[test]
fn test_help() {
    run_test_more(
        &["--test", "-p", "\"h:n:n\"", "test_files/plain1.txt"],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_forward_screenful() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"f\x06f\x06f\x06 \"",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_backward_screenful() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"f\x06f\x06b\x02b\x02b\x02:n\"",
            "test_files/plain1.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_forward_one_line() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\" j\n j\n j\n j\n:n j\n j\n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_backward_one_line() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"jjjjjkkkkkkkkk:n kkkjjjj\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_forward_halfscreen() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"d\x04d\x04d\x04:nd\x04\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_backward_halfscreen() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"d\x04d\x04d\x04u\x15u\x15u\x15u\x15:nu\x15d\x04\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_skip_lines() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"ssssssssssss:n sssss\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_goto_beggining() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"        g:nGg:n   \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_goto_eof() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"G G G  \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_refresh() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"r\x0Cr\x0Cr\x0Cr\x0C:nr\x0Cr\x0C:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_discard() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"RRRRRR:nRRRRRRRR:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_mark() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"maffmbffmcff:nmaffmbffmcff:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_goto_mark() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"ma'a:nma'a:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_goto_mark_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"'a:q\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "Couldn't find mark for 'a\n",
        "Couldn't find mark for 'a\n",
        1,
    );
}

#[test]
fn test_return_to_last() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"''fff'''':n''ffff'''':n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_search_forward() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"15/goal\n :n15/test\n:gn \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_search_backward() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"Gk?goal\n :nG?test\n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_search_forward_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"15/\\<sdfsdfsfewcwiu,lxnsb\\>\n :n \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "Couldn't find '\\<sdfsdfsfewcwiu,lxnsb\\>' pattern\n",
        "Couldn't find '\\<sdfsdfsfewcwiu,lxnsb\\>' pattern\n",
        1,
    );
}

#[test]
fn test_search_backward_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"Gk?\\<sdfsdfsfewcwiu,lxnsb\\>\n :n \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "Couldn't find '\\<sdfsdfsfewcwiu,lxnsb\\>' pattern\n",
        "Couldn't find '\\<sdfsdfsfewcwiu,lxnsb\\>' pattern\n",
        1,
    );
}

#[test]
fn test_search_repeat() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"/goal\n:n:n \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_search_repeat_1() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"g/goal\n:nG15?test\ngn:n \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_scroll_file() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\":p:n:p:n:p:n:n:p:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_examine_new_file() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\":e test_files/plain1.txt\n q\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_examine_new_file_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\":e \n q\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "Couldn't read file \'\'\n",
        "Couldn't read file \'\'\n",
        1,
    );
}

#[test]
fn test_tag() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\":t SeekPositions\n q \"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_quit() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"\x03f\x04f\x1Cfq\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );

    run_test_more(
        &[
            "--test",
            "-p",
            "\":q\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );

    run_test_more(
        &[
            "--test",
            "-p",
            "\"ZZ\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_unknown_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\"aaaaa\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
        ],
        ":n ",
        "Couldn't execute unknown command\n",
        "Couldn't execute unknown command\n",
        1,
    );
}

// with flags tests
#[test]
fn test_c() {
    run_test_more(
        &[
            "--test",
            "-c",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_e() {
    run_test_more(
        &[
            "--test",
            "-e",
            "-p",
            "\":n:n:n:nj\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_i() {
    run_test_more(
        &[
            "--test",
            "-i",
            "-p",
            "\"15/!\\<GOAL\\>\n:n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_n() {
    run_test_more(
        &[
            "--test",
            "-n",
            "18",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_s() {
    run_test_more(
        &[
            "--test",
            "-s",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_u() {
    run_test_more(
        &[
            "--test",
            "-u",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

// tag tests
#[test]
fn test_tag_1() {
    run_test_more(
        &[
            "--test",
            "-t",
            "SeekPositions",
            "-p",
            "\":t SeekPositions\n :n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_tag_2() {
    run_test_more(
        &[
            "--test",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_tag_3() {
    run_test_more(
        &[
            "--test",
            "-t",
            "[0123456789]",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't find '[0123456789]' pattern\n",
        1,
    );
}

#[test]
fn test_tag_4() {
    run_test_more(
        &[
            "--test",
            "-t",
            "setlocale",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't find 'setlocale' pattern\n",
        1,
    );
}

#[test]
fn test_tag_5() {
    run_test_more(
        &[
            "--test",
            "-t",
            "^struct",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't find '^struct' pattern\n",
        1,
    );
}

#[test]
fn test_tag_6() {
    run_test_more(
        &[
            "--test",
            "-t",
            "\\<let\\>",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't find '\\<let\\>' pattern\n",
        1,
    );
}

#[test]
fn test_tag_empty_error() {
    run_test_more(
        &[
            "--test",
            "-t",
            "",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "Couldn't read file ''\n",
        "Couldn't read file ''\n",
        1,
    );
}

#[test]
fn test_tag_not_found_error() {
    run_test_more(
        &[
            "--test",
            "-t",
            "\\<dflbowvwvwvdfbfd\\>",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't find '\\<dflbowvwvwvdfbfd\\>' pattern\n",
        1,
    );
}

#[test]
fn test_command_tag_empty_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\":t \n :n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't read file ''\n",
        1,
    );
}

#[test]
fn test_command_tag_not_found_error() {
    run_test_more(
        &[
            "--test",
            "-p",
            "\":t \\<dflbodfbfd\\>\n :n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "Couldn't find '\\<dflbodfbfd\\>' pattern\n",
        1,
    );
}

// tags with flags tests
#[test]
fn test_c_tag() {
    run_test_more(
        &[
            "--test",
            "-c",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_e_tag() {
    run_test_more(
        &[
            "--test",
            "-e",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_i_tag() {
    run_test_more(
        &[
            "--test",
            "-i",
            "-t",
            "SeekPositions",
            "-p",
            "\"15/!\\<GOAL\\>\n:n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_n_tag() {
    run_test_more(
        &[
            "--test",
            "-n",
            "18",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_s_tag() {
    run_test_more(
        &[
            "--test",
            "-s",
            "-t",
            "SeekPositions",
            "-p",
            "\"ffffffffffff:n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_u_tag() {
    run_test_more(
        &[
            "--test",
            "-u",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

// complex_tests
#[test]
fn test_flags_tag() {
    run_test_more(
        &[
            "--test",
            "-ceisu",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

#[test]
fn test_flags_n_tag() {
    run_test_more(
        &[
            "--test",
            "-ceisu",
            "-n",
            "18",
            "-t",
            "SeekPositions",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
    );
}

// POSIX compliance tests: MORE environment variable
#[test]
fn test_more_env_variable() {
    // Test that MORE environment variable is parsed and applied
    // Using -s option from MORE env var
    run_test_more_with_env(
        &[
            "--test",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
        &[("MORE", "-s")],
    );
}

#[test]
fn test_more_env_variable_with_n() {
    // Test that MORE environment variable with -n option is parsed
    run_test_more_with_env(
        &[
            "--test",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
        &[("MORE", "-n 15")],
    );
}

#[test]
fn test_more_env_variable_combined() {
    // Test that MORE environment variable can combine multiple options
    run_test_more_with_env(
        &[
            "--test",
            "-p",
            "\":n:n:n:n:n\"",
            "test_files/plain1.txt",
            "test_files/plain2.txt",
            "test_files/styled.txt",
        ],
        ":n ",
        "",
        "",
        0,
        &[("MORE", "-s -c")],
    );
}

// ---------------------------------------------------------------------------
// Audit regressions
// ---------------------------------------------------------------------------

/// Audit #7 / POSIX more, CONSEQUENCES OF ERRORS: "If an error is encountered
/// accessing a file when using the :n command, more shall attempt to examine
/// the next file in the argument list, but the final exit status shall be
/// affected."
#[test]
fn test_audit_next_file_error_affects_exit_status() {
    run_test_more(
        &[
            "--test",
            "-p",
            ":n",
            "test_files/plain1.txt",
            "test_files/does_not_exist.md",
        ],
        "",
        "",
        "Couldn't read file 'test_files/does_not_exist.md'\n",
        1,
    );
}

// The success counterpart -- `:n` over readable files still exiting 0 -- is
// already asserted by `test_1_file` and `test_3_files` above; a dedicated
// test cannot be added here because `more --test` blocks in its interactive
// loop whenever a command lands mid-list rather than running past the end.

/// Run `path` until it is not `ETXTBSY`, so the caller can hand it to `exec`.
///
/// `execve` refuses a file any process holds open for writing. This test
/// writes its own editor and has `more` exec it moments later, and every
/// other test in this binary is forking the whole time -- a `fork` during
/// the write copies the descriptor into the child, where `O_CLOEXEC` only
/// closes it at `exec`, not at `fork`. Competing load stretches that gap.
///
/// `more` reports such a failure honestly and exits 1, which is correct of
/// it and useless to a test that wanted to ask about argument order. So the
/// wait is here rather than a retry there.
#[cfg(unix)]
fn wait_until_executable(path: &std::path::Path) {
    for attempt in 0..10 {
        match std::process::Command::new(path).arg("--probe").status() {
            Ok(_) => return,
            Err(e) if e.raw_os_error() == Some(libc::ETXTBSY) => {
                std::thread::sleep(std::time::Duration::from_millis(10 << attempt.min(4)));
            }
            // Anything else is this test's own setup being wrong, and the
            // assertions below will say so far more clearly than here.
            Err(_) => return,
        }
    }
}

/// A stand-in `vi` in `dir` that writes each argument it is given, one per
/// line, to `record`: a shell script on Unix, a batch file on Windows.
#[cfg(unix)]
fn stand_in_vi(dir: &std::path::Path, record: &std::path::Path) -> std::path::PathBuf {
    use std::io::Write as _;
    use std::os::unix::fs::PermissionsExt as _;

    let editor = dir.join("vi");
    let mut script = std::fs::File::create(&editor).unwrap();
    writeln!(script, "#!/bin/sh").unwrap();
    // `wait_until_executable` runs this, so the probe has to be inert: a
    // probe that recorded its own arguments would leave them behind for the
    // assertions to read if `more` never ran at all.
    writeln!(script, "[ \"$1\" = --probe ] && exit 0").unwrap();
    writeln!(script, "printf '%s\\n' \"$@\" > {}", record.display()).unwrap();
    drop(script);
    std::fs::set_permissions(&editor, std::fs::Permissions::from_mode(0o755)).unwrap();
    wait_until_executable(&editor);
    editor
}

/// A stand-in `vi` in `dir` that writes each argument it is given, one per
/// line, to `record`: a shell script on Unix, a batch file on Windows.
#[cfg(windows)]
fn stand_in_vi(dir: &std::path::Path, record: &std::path::Path) -> std::path::PathBuf {
    let editor = dir.join("vi.cmd");
    // The redirection comes first so that an argument such as `1` is not
    // read as the handle of a `1>>` redirection.
    let script = format!(
        "@echo off\r\ntype nul > \"{0}\"\r\nfor %%a in (%*) do >>\"{0}\" echo %%~a\r\n",
        record.display()
    );
    std::fs::write(&editor, script).unwrap();
    editor
}

/// Audit #10/#11 / POSIX more, Invoke Editor: the editor is chosen by the *last
/// pathname component* of EDITOR, and vi/ex are invoked with `-c linenumber`.
#[test]
fn test_audit_invoke_editor_arguments() {
    // A *unique* directory, not a fixed path under the system temporary
    // directory: two concurrent runs of this suite otherwise share it, and
    // whichever starts second removes the first one's recording between the
    // editor writing it and this test reading it back.
    let dir = plib::tmp::tempdir().unwrap();
    let dir = dir.path();

    let record = dir.join("args");
    // Named `vi`, but reached through a full path: the basename is what
    // decides whether `-c linenumber` is passed.
    let editor = stand_in_vi(dir, &record);

    run_test_more_with_env(
        &["--test", "-p", "vq", "test_files/plain1.txt"],
        "",
        "",
        "",
        0,
        &[("EDITOR", editor.to_str().unwrap())],
    );

    let args = std::fs::read_to_string(&record).unwrap_or_else(|e| {
        panic!(
            "the editor left no record at {}: {e}. `more` reports a failed \
             editor on stderr and exits 1, so if the run above passed its \
             checks the editor ran and something removed the file.",
            record.display()
        )
    });
    let args: Vec<&str> = args.lines().collect();
    assert_eq!(
        args.first().copied(),
        Some("-c"),
        "vi must be invoked with -c linenumber, got {args:?}"
    );
    assert!(
        args.get(1).is_some_and(|n| n.parse::<usize>().is_ok()),
        "-c must be followed by a line number, got {args:?}"
    );
    assert_eq!(args.get(2).copied(), Some("--"), "got {args:?}");
    // The directory goes with the `TempDir` at end of scope.
}

/// The arguments `v` hands a `vi` named by EDITOR, after `keys`, with the
/// file `content` on a `rows` x 20 screen.
#[cfg(unix)]
fn editor_args_after(content: &[u8], rows: u16, keys: &str) -> Vec<String> {
    let dir = plib::tmp::tempdir().unwrap();
    let record = dir.path().join("args");
    let editor = stand_in_vi(dir.path(), &record);

    let path = dir.path().join("file.txt");
    std::fs::write(&path, content).unwrap();
    let Some(mut session) = MoreSession::spawn(
        &[path.to_str().unwrap()],
        &[("EDITOR", editor.to_str().unwrap())],
        rows,
        20,
    ) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return Vec::new();
    };
    session.keys(keys);
    session.keys("v");
    assert_eq!(session.quit(), Some(0));
    std::fs::read_to_string(&record)
        .unwrap()
        .lines()
        .map(String::from)
        .collect()
}

/// POSIX more, Invoke Editor: `-c linenumber` names "the file line containing
/// the display line currently displayed as the first line of the screen".
#[cfg(unix)]
#[test]
fn test_pty_editor_line_is_the_top_line_of_the_screen() {
    let content: String = (1..=30).map(|n| format!("l{n}\n")).collect();
    let args = editor_args_after(content.as_bytes(), 5, "");
    if !args.is_empty() {
        assert_eq!(args[..2], ["-c", "1"], "first screen");
    }
    let args = editor_args_after(content.as_bytes(), 5, "jj");
    if !args.is_empty() {
        assert_eq!(args[..2], ["-c", "3"], "after two lines");
    }

    // A file line wider than the screen is several display lines; the
    // number is the file line's, not the display line's. Line 1 folds into
    // three display lines, so after one `j` the top of the screen is the
    // second part of line 1, and after three it is line 2.
    let mut folded = "x".repeat(50);
    folded.push('\n');
    folded.push_str(&content);
    let args = editor_args_after(folded.as_bytes(), 5, "j");
    if !args.is_empty() {
        assert_eq!(args[..2], ["-c", "1"], "inside a folded line");
    }
    let args = editor_args_after(folded.as_bytes(), 5, "jjj");
    if !args.is_empty() {
        assert_eq!(args[..2], ["-c", "2"], "after the folded line");
    }
}

// ---------------------------------------------------------------------------
// PTY render tests
//
// `more` only takes its interactive render path when standard output is a
// terminal, so these are the only tests that exercise it at all. They pin
// behavior that is already correct, so that changes to the render path show up
// as a clean diff.
// ---------------------------------------------------------------------------

#[cfg(unix)]
use crate::common::MoreSession;

/// Write `content` to a fresh file under a per-test temporary directory,
/// removed with it when dropped.
fn render_fixture(name: &str, content: &[u8]) -> plib::testing::TempFile {
    plib::testing::TempFile::new(name, content)
}

#[cfg(unix)]
#[test]
fn test_pty_renders_plain_lines() {
    let path = render_fixture("plain.txt", b"alpha\nbravo\ncharlie\n");
    let Some(session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 10, 40) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    let grid = session.grid();
    assert_eq!(grid[0], "alpha");
    assert_eq!(grid[1], "bravo");
    assert_eq!(grid[2], "charlie");

    assert_eq!(session.quit(), Some(0));
}

#[cfg(unix)]
#[test]
fn test_pty_folds_without_losing_content() {
    // A line longer than the display is folded, not truncated (POSIX more,
    // EXTENDED DESCRIPTION). The fold *column* is deliberately not asserted
    // here: the current parser gives back up to three columns per folded line
    // (the `buffer_str` backoff in `find_next_line_len_with_skip`), so a
    // 20-column terminal folds at 17. That is a defect, tracked separately;
    // what must hold either way is that no byte is dropped.
    const LINE: &str = "abcdefghijklmnopqrstuvwxyz0123";
    let path = render_fixture("fold.txt", format!("{LINE}\n").as_bytes());
    let Some(session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 10, 20) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    let grid = session.grid();
    assert!(
        LINE.starts_with(&grid[0]),
        "first row must be a prefix of the line, got {:?}",
        grid[0]
    );
    assert!(!grid[0].is_empty() && grid[0].len() <= 20);
    assert_eq!(
        format!("{}{}", grid[0], grid[1]),
        LINE,
        "folding must not drop content"
    );

    assert_eq!(session.quit(), Some(0));
}

#[cfg(unix)]
#[test]
fn test_pty_scroll_forward_one_line() {
    let path = render_fixture("scroll.txt", b"l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8\n");
    let Some(mut session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 4, 20) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    assert_eq!(session.row(0), "l1");
    session.keys("j");
    assert_eq!(session.row(0), "l2");

    assert_eq!(session.quit(), Some(0));
}

/// The arrow keys scroll by a line, and another key the terminal encodes as
/// an escape sequence does nothing: Page Up's `ESC [ 5 ~` must not leave a
/// count of 5 for the next command.
#[cfg(unix)]
#[test]
fn test_pty_arrow_keys_scroll_and_other_keys_do_nothing() {
    let content: String = (1..=20).map(|n| format!("l{n}\n")).collect();
    let path = render_fixture("arrows.txt", content.as_bytes());
    let Some(mut session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 5, 20) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    assert_eq!(session.row(0), "l1");
    session.keys("\x1b[B");
    assert_eq!(session.row(0), "l2", "Down scrolls forward a line");
    session.keys("\x1b[A");
    assert_eq!(session.row(0), "l1", "Up scrolls back a line");

    session.keys("\x1b[5~");
    session.keys("j");
    assert_eq!(session.row(0), "l2", "Page Up must not become a count");

    assert_eq!(session.quit(), Some(0));
}

/// Commands typed ahead arrive in one read; each of them runs, in order.
/// Only `R` discards input that is waiting.
#[cfg(unix)]
#[test]
fn test_pty_typed_ahead_commands_all_run() {
    let content: String = (1..=20).map(|n| format!("l{n}\n")).collect();
    let path = render_fixture("typeahead.txt", content.as_bytes());
    let Some(mut session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 5, 20) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    session.keys("jjj");
    assert_eq!(session.row(0), "l4", "three j's scroll three lines");
    session.keys("jjk");
    assert_eq!(session.row(0), "l5", "j, j, then k");

    assert_eq!(session.quit(), Some(0));
}

/// In a four-row terminal the first screen is lines 1-3, and the backward
/// commands must be able to return to it. A file header three lines long is
/// shown only when there are several files, but it was subtracted anyway,
/// which made line 4 the lowest bottom line a screen could have.
#[cfg(unix)]
#[test]
fn test_pty_four_rows_back_to_the_first_screen() {
    let content: String = (1..=20).map(|n| format!("l{n}\n")).collect();
    let path = render_fixture("fourrows.txt", content.as_bytes());
    let Some(mut session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 4, 20) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    assert_eq!(session.row(0), "l1");
    session.keys("j");
    assert_eq!(session.row(0), "l2");
    session.keys("k");
    assert_eq!(session.row(0), "l1", "k returns to the first screen");

    session.keys("f");
    assert_eq!(session.row(0), "l4");
    session.keys("b");
    assert_eq!(session.row(0), "l1", "b returns to the first screen");

    session.keys("f");
    session.keys("g");
    assert_eq!(session.row(0), "l1", "g goes to the first screen");

    assert_eq!(session.quit(), Some(0));
}

#[cfg(unix)]
#[test]
fn test_pty_prompt_reports_percentage() {
    // POSIX more, Display Position: the prompt reports "what percentage of the
    // file precedes the current position". It is computed from byte offsets
    // against the source's total size, which is O(1) to obtain -- a line count
    // would require reading the whole source.
    let content: String = (1..=500).map(|n| format!("{n}\n")).collect();
    let path = render_fixture("percent.txt", content.as_bytes());
    let Some(mut session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 10, 40) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    // The prompt occupies the last row and is erased on exit, so it has to be
    // sampled before quitting.
    let first = session.row(9);
    assert!(
        first.contains("-- More --(") && first.ends_with("%)"),
        "expected a percentage in the prompt, got {first:?}"
    );

    // The figure must advance as the user moves through the file.
    let percent_of = |row: &str| -> u32 {
        row.rsplit_once('(')
            .and_then(|(_, rest)| rest.trim_end_matches("%)").parse().ok())
            .unwrap_or_else(|| panic!("no percentage in {row:?}"))
    };
    // Move forward a few screenfuls -- but not to the end, which would swap
    // the prompt for the exit prompt.
    let before = percent_of(&first);
    session.keys("fff");
    let after = percent_of(&session.row(9));
    assert!(
        after > before,
        "percentage should grow moving toward the end: {before} -> {after}"
    );

    assert_eq!(session.quit(), Some(0));
}

#[test]
fn test_filter_mode_squeezes_blank_lines() {
    // POSIX more, APPLICATION USAGE: "When the standard output is not a
    // terminal, only the -s filter-modification option is effective." It
    // previously had no effect there at all.
    run_test_more(&["-s"], "a\n\n\n\nb\n\n\nc\n", "a\n\nb\n\nc\n", "", 0);
    // Without -s the input is reproduced exactly.
    run_test_more(&[], "a\n\n\n\nb\n\n\nc\n", "a\n\n\n\nb\n\n\nc\n", "", 0);
}

#[test]
fn test_filter_mode_is_byte_exact() {
    // POSIX more, DESCRIPTION: when standard output is not a terminal more
    // filters its input to standard output. That is a byte copy -- non-UTF-8
    // input used to fail with "Couldn't parse", because the filter path decoded
    // every line.
    let path = render_fixture("binary.txt", b"a\xff\xfeb\nsecond\n");
    let output = std::process::Command::new(plib::testing::get_binary_path("more"))
        .arg(&path)
        .output()
        .expect("failed to run more");

    assert_eq!(output.status.code(), Some(0));
    assert_eq!(output.stdout, b"a\xff\xfeb\nsecond\n".to_vec());
}

#[cfg(unix)]
#[test]
fn test_pty_renders_non_printable_and_tabs() {
    // The four render-path items the audit deferred, end to end. Every one of
    // these inputs used to terminate the line at the control byte, dropping
    // the rest of it.
    let path = render_fixture(
        "render.txt",
        b"aaa\tbbb\nccc\x01ddd\nzzz\r\nA\x08_ under\na\x08a\x08a\x08a bold\n",
    );
    let Some(session) = MoreSession::spawn(&[path.to_str().unwrap()], &[], 12, 40) else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    let grid = session.grid();
    assert_eq!(grid[0], "aaa     bbb", "tab expands to the next stop");
    assert_eq!(
        grid[1], "ccc\\001ddd",
        "control byte renders, line survives"
    );
    assert_eq!(grid[2], "zzz", "carriage return before newline is ignored");
    assert_eq!(grid[3], "A under", "overstrike underline resolves");
    assert_eq!(grid[4], "a bold", "a\\ba\\ba\\ba collapses to one 'a'");

    assert_eq!(session.quit(), Some(0));
}

#[cfg(unix)]
#[test]
fn test_pty_renders_full_width_non_ascii() {
    // A line of non-ASCII is many more bytes than columns. Folding used to be
    // byte-based, so it split the line mid-character and decoding failed.
    let path = render_fixture("wide.txt", "ééééééééééééééééééét\n".as_bytes());
    let Some(session) =
        MoreSession::spawn(&[path.to_str().unwrap()], &[("LC_ALL", "C.UTF-8")], 10, 20)
    else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    let grid = session.grid();
    // 19 accented characters plus 't' is exactly 20 columns -- and 39 bytes,
    // which the byte-based screen bound used to reject outright.
    assert_eq!(grid[0], "ééééééééééééééééééét");
    assert!(
        !grid.iter().any(|r| r.contains("Couldn't")),
        "no error should be reported, got {grid:?}"
    );

    assert_eq!(session.quit(), Some(0));
}

#[cfg(unix)]
#[test]
fn test_pty_equals_reports_source_line() {
    // POSIX more, Display Position: the `=` message reports "the line number in
    // the file". Folding makes the display line larger than the source line, so
    // the two must be tracked separately. Each source line here folds into
    // three display lines in a 20-column terminal.
    let wide: String = (1..=6)
        .map(|n| format!("{}{}\n", n, "x".repeat(150)))
        .collect();
    let path = render_fixture("wide_lines.txt", wide.as_bytes());
    // Run from the fixture directory and name the file relatively: the `=`
    // message echoes the operand, and an absolute path under macOS's
    // /var/folders/…/T temporary directory does not fit in 60 columns, which
    // would truncate the line number this test is reading.
    let dir = path.parent().unwrap().to_path_buf();
    let Some(mut session) = MoreSession::spawn_in(Some(&dir), &["wide_lines.txt"], &[], 8, 60)
    else {
        println!("Skipping PTY test: no pseudo-terminal available");
        return;
    };

    // Each 150-character source line folds into three display lines here, so
    // three `j` presses advance the reported file line by exactly one. Before
    // source lines were tracked, the display line was reported and it grew by
    // three.
    let reported = |session: &mut MoreSession| -> usize {
        session.keys("=");
        let prompt = session.row(7);
        prompt
            .split_whitespace()
            .nth(2)
            .and_then(|n| n.parse().ok())
            .unwrap_or_else(|| panic!("no line number in {prompt:?}"))
    };

    let before = reported(&mut session);
    session.keys("j");
    session.keys("j");
    session.keys("j");
    let after = reported(&mut session);
    assert_eq!(
        after,
        before + 1,
        "three display lines are one source line ({before} -> {after})"
    );

    assert_eq!(session.quit(), Some(0));
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    for opt in ["-p", "-t", "-n"] {
        plib::testing::assert_hyphen_option_argument("more", &[opt, "-zq", "--help"]);
    }
}

// When stdout is not a terminal more copies its input; a write error on a
// final line without a <newline> sat in the line buffer until exit, where it
// was lost.
#[test]
fn more_filter_mode_reports_write_error_on_final_partial_line() {
    plib::testing::assert_write_error_on_full_device("more", &[], b"x", 1);
}

// With $MORE set, an argument that is not valid UTF-8 is refused like any
// other, not a panic.
#[cfg(unix)]
#[test]
fn more_env_with_non_utf8_argument() {
    use plib::testing::{get_binary_path, os_bytes};
    let output = std::process::Command::new(get_binary_path("more"))
        .env("MORE", "-s")
        .arg(os_bytes(b"x\xff"))
        .stdin(std::process::Stdio::null())
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(2), "{output:?}");
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("invalid UTF-8"),
        "{output:?}"
    );
}

// A failed write of the help text is a write error, not a silent success.
#[cfg(target_os = "linux")]
#[test]
fn help_write_error_on_full_device() {
    plib::testing::assert_write_error_message_on_full_device("more", &["--help"], b"", 1);
}
