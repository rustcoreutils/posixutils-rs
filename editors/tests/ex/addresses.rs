//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! ex addresses and errors: a search address is an address like any
//! other, a lone address prints its line, and a command that fails is an
//! error a script stops on.

use plib::testing::get_binary_path;
use plib::tmp::TempDir;
use std::fs;
use std::io::Write;
use std::process::{Command, Stdio};

/// `ex -s f` on a file holding `content`, `script` on stdin:
/// (stdout, stderr, exit code, the file afterwards).
pub(super) fn ex(content: &str, script: &str) -> (String, String, i32, String) {
    ex_env(content, script, &[])
}

/// `ex`, with extra environment variables.
pub(super) fn ex_env(
    content: &str,
    script: &str,
    env: &[(&str, &str)],
) -> (String, String, i32, String) {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("f"), content).unwrap();
    let mut child = Command::new(get_binary_path("ex"))
        .args(["-s", "f"])
        .current_dir(dir.path())
        .env("HOME", dir.path())
        .env("TMPDIR", dir.path())
        .env_remove("EXINIT")
        // `preserve` mails the user named by USER: not from a test.
        .env_remove("USER")
        .envs(env.iter().copied())
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn ex");
    child
        .stdin
        .as_mut()
        .unwrap()
        .write_all(script.as_bytes())
        .unwrap();
    let out = child.wait_with_output().expect("wait for ex");
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
        out.status.code().unwrap_or(-1),
        fs::read_to_string(dir.path().join("f")).unwrap(),
    )
}

/// The stdout of a script that must succeed.
pub(super) fn ok(content: &str, script: &str) -> String {
    let (out, err, code, _) = ex(content, script);
    assert_eq!(code, 0, "ex failed: {err}");
    out
}

const ABCD: &str = "a\nb\nc\nd\n";

#[test]
fn test_command_after_search_address_runs() {
    assert_eq!(ok(ABCD, "/b/d\n%p\nq!\n"), "a\nc\nd\n");
    assert_eq!(ok(ABCD, "/b/,/c/d\n%p\nq!\n"), "a\nd\n");
    assert_eq!(ok(ABCD, "$\n?b?s/b/X/\n%p\nq!\n"), "d\na\nX\nc\nd\n");
    assert_eq!(ok(ABCD, "/c/-1p\nq!\n"), "b\n");
}

#[test]
fn test_lone_search_address_moves_and_prints() {
    assert_eq!(ok(ABCD, "/c/\n.=\nq!\n"), "c\n3\n");
}

#[test]
fn test_lone_address_prints_its_line() {
    // POSIX ex, Command Line Parsing: the implied command is print.
    assert_eq!(ok(ABCD, "2\nq!\n"), "b\n");
    assert_eq!(ok(ABCD, "$\nq!\n"), "d\n");
    // The implied print is of every addressed line.
    assert_eq!(ok(ABCD, "1,3\nq!\n"), "a\nb\nc\n");
}

#[test]
fn test_empty_line_prints_next_line() {
    // POSIX ex, Command Line Parsing: no address and no command is `.+1p`.
    assert_eq!(ok(ABCD, "1\n\n\nq!\n"), "a\nb\nc\n");
}

#[test]
fn test_failed_substitute_is_an_error_and_stops_the_script() {
    // POSIX ex `substitute`: no match "shall be an error"; with stdin not a
    // terminal the script stops before `w` (CONSEQUENCES OF ERRORS).
    let (_, _, code, file) = ex("a\nb\n", "s/zzz/y/\n1d\nw\nq\n");
    assert_ne!(code, 0);
    assert_eq!(file, "a\nb\n");
}

#[test]
fn test_repeat_substitute_with_none_is_an_error() {
    let (_, _, code, file) = ex("a\n", "&\nw\nq\n");
    assert_ne!(code, 0);
    assert_eq!(file, "a\n");
}

#[test]
fn test_address_offset_overflow_is_an_error() {
    let (out, _, code, _) = ex(ABCD, ".+18446744073709551615p\nq!\n");
    assert_ne!(code, 0);
    assert_eq!(out, "");
}

#[test]
fn test_error_with_piped_stdin_stops_even_without_s() {
    // POSIX ex, CONSEQUENCES OF ERRORS is keyed to standard input not being a
    // terminal, not to -s: the `w` after the failed command must not run.
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("f"), "a\nb\n").unwrap();
    let mut child = Command::new(get_binary_path("ex"))
        .arg("f")
        .current_dir(dir.path())
        .env("HOME", dir.path())
        .env("TMPDIR", dir.path())
        .env_remove("EXINIT")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .as_mut()
        .unwrap()
        .write_all(b"1d\nnosuchcommand\nw\nq\n")
        .unwrap();
    let out = child.wait_with_output().unwrap();
    assert_ne!(out.status.code(), Some(0));
    assert_eq!(fs::read_to_string(dir.path().join("f")).unwrap(), "a\nb\n");
}

#[test]
fn test_global_with_no_commands_prints_each_line() {
    // POSIX ex `global` and Command Line Parsing: the implied command is print.
    assert_eq!(ok("a\nxb\nc\nxd\n", "g/x/\nq!\n"), "xb\nxd\n");
}

#[test]
fn test_search_address_honours_nowrapscan() {
    let (_, err, code, _) = ex(ABCD, "set nowrapscan\n$\n/a/p\nq!\n");
    assert_ne!(code, 0, "wrapped to line 1 despite nowrapscan");
    assert!(err.contains("not found"), "{err}");
    assert_eq!(ok(ABCD, "$\n/a/p\nq!\n"), "d\na\n");
}

#[test]
fn test_empty_search_address_with_no_previous_re() {
    let (_, err, code, _) = ex(ABCD, "//p\nq!\n");
    assert_ne!(code, 0);
    assert!(err.contains("No previous search"), "{err}");
}

#[test]
fn test_destination_search_address_is_the_last_re() {
    // After `t` the copy is current; `2s//X/` then uses the destination RE.
    assert_eq!(ok(ABCD, "1t/b/\n2s//X/\n%p\nq!\n"), "a\nX\na\nc\nd\n");
}

/// `$` in an empty buffer is line 0, as `.` is.
#[test]
fn test_last_line_of_an_empty_buffer_is_zero() {
    let (out, _, code, _) = ex("", "$=\nq!\n");
    assert_eq!((out.as_str(), code), ("0\n", 0));
    let (_, _, code, file) = ex("", "$a\nx\n.\nw\nq\n");
    assert_eq!((file.as_str(), code), ("x\n", 0));
}

/// A flag `s` does not know is an error, not ignored.
#[test]
fn test_unknown_substitute_flag_is_an_error() {
    let (_, err, code, file) = ex("abc\n", "s/a/b/z\nw\nq\n");
    assert_ne!(code, 0);
    assert!(!err.is_empty());
    assert_eq!(file, "abc\n");
    let (_, _, code, file) = ex("abc\n", "s/a/b/ g 1\nw\nq\n");
    assert_eq!((file.as_str(), code), ("bbc\n", 0));
}

/// There are no `backup` and `expandtab` options.
#[test]
fn test_set_backup_is_an_unknown_option() {
    for opt in ["backup", "expandtab", "et"] {
        let (_, err, code, _) = ex("a\n", &format!("set {opt}\nq!\n"));
        assert_ne!(code, 0, "{opt}");
        assert!(!err.is_empty(), "{opt}");
    }
}

/// ex `<` and `>` shift as vi's do: the leading blanks are rendered again,
/// with tabs where they fit, by `shiftwidth` per `<` or `>`.
#[test]
fn test_ex_shift_renders_the_indent_as_vi_does() {
    let (_, _, _, file) = ex("a\n", "set sw=8\n>\nw\nq\n");
    assert_eq!(file, "\ta\n");
    let (_, _, _, file) = ex("a\n", "set sw=4\n>>\nw\nq\n");
    assert_eq!(file, "\ta\n");
    let (_, _, _, file) = ex("\t\ta\n", "set sw=4\n<\nw\nq\n");
    assert_eq!(file, "\t    a\n");
    let (_, _, _, file) = ex("  \ta\n", "set sw=4\n<\nw\nq\n");
    assert_eq!(file, "    a\n");
}

/// `s`, `&` and `~` end in `[options][count][flags]`: the flags are those
/// of every command, `+` and `-` included, and write the current line --
/// the last one substituted -- once, after the command.
#[test]
fn test_substitute_options_count_and_flags() {
    let out = |content: &str, script: &str| ex(content, &format!("{script}\nq!\n")).0;
    assert_eq!(out("a\nb\nc\n", "1s/a/X/+\n.="), "b\n2\n");
    assert_eq!(out("a\nba\nc\n", "%s/a/X/g-"), "X\n");
    assert_eq!(out("a\na\nb\n", "%s/a/X/p"), "X\n");
    assert_eq!(out("ab\n", "s/a/X/ #"), "     1  Xb\n");
    let file = |content: &str, script: &str| ex(content, &format!("{script}\nw\nq\n")).3;
    assert_eq!(file("a\na\na\n", "1s/a/X/g 2p"), "X\nX\na\n");
    assert_eq!(file("a\na\na\n", "1s/a/X/\n&2"), "X\nX\na\n");
    assert_eq!(file("aa\naa\naa\n", "1s/a/X/\n& 2"), "XX\nXa\naa\n");
    assert_eq!(file("aa\naa\naa\n", "1s/a/X/\n&g 2"), "XX\nXX\naa\n");
    assert_eq!(file("a\na\na\n", "1s/a/X/\n~ 2"), "X\nX\na\n");
    for bad in ["s/a/b/2x", "s/a/b/pg", "&z"] {
        let (_, err, code, f) = ex("a\na\n", &format!("{bad}\nw\nq\n"));
        assert!(code != 0 && !err.is_empty(), "{bad}");
        assert_eq!(f, "a\na\n", "{bad}");
    }
}

/// A command that takes no address is an error with one (POSIX ex,
/// Addressing in ex).
#[test]
fn test_zero_address_commands_refuse_addresses() {
    for cmd in ["1q", "2version", "1,2set ai", "%undo", "1args", ".file"] {
        let (_, err, code, _) = ex("a\nb\n", &format!("{cmd}\nq!\n"));
        assert!(code != 0 && !err.is_empty(), "{cmd}: exit {code}");
    }
}

/// Address offsets may be blank-separated, a number alone adds itself,
/// and only the final value must be in the buffer (POSIX ex, Addressing
/// in ex).
#[test]
fn test_address_offsets_sum_before_the_check() {
    let five = "a\nb\nc\nd\ne\n";
    let out = |script: &str| ex(five, &format!("{script}\nq!\n")).0;
    assert_eq!(out("3+3-2p"), "d\n");
    assert_eq!(out("1 +1p"), "b\n");
    assert_eq!(out("2 1p"), "c\n");
    assert_eq!(out("/c/ -1 p"), "b\n");
    assert_eq!(out("1-1+2p"), "b\n");
    let (_, err, code, _) = ex(five, "3+3p\nq!\n");
    assert!(code != 0 && !err.is_empty());
}

/// `s` with neither pattern nor replacement -- `s`, `s//`, `s///` --
/// repeats the last `s` command, whatever was searched for since; a
/// replacement that is `%` alone is the last one (POSIX ex, substitute).
#[test]
fn test_substitute_repeats_and_percent() {
    let file = |script: &str| ex("ab\nab\n", &format!("{script}\nw\nq\n")).3;
    assert_eq!(file("1s/a/X/\n2s//"), "Xb\nXb\n");
    assert_eq!(file("1s/a/X/\n2s///"), "Xb\nXb\n");
    assert_eq!(file("1s/a/X/\n/b/\n2s"), "Xb\nXb\n");
    assert_eq!(file("1s/a/Y/\n2s/b/%/"), "Yb\naY\n");
    assert_eq!(file("1s/a/Y/\n2s/b/\\%/"), "Yb\na%\n");
    // `%` as the delimiter, escaped, is a literal `%` too.
    assert_eq!(file("1s/a/Y/\n2s%b%\\%%"), "Yb\na%\n");
    // An empty pattern alone is still the last RE.
    assert_eq!(file("1s/a/X/\n/b/\n2s//Z/"), "Xb\naZ\n");
    let (_, err, code, _) = ex("ab\n", "s/a/%/\nq!\n");
    assert!(code != 0 && !err.is_empty());
}
