//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! ex addresses that default, and the writes and quits that must not lose
//! text: an omitted address beside `,` or `;` is the current line, a file
//! named by `:r` is not overwritten by a bare `:w`, `:wq` of part of the
//! buffer is a quit like any other, and a failed `-c` command is an error.

use super::addresses::ex;
use super::argv::run;
use plib::tmp::TempDir;
use std::fs;

const FIVE: &str = "1\n2\n3\n4\n5\n";

/// POSIX ex: "If no address is specified before or after a <comma> or
/// <semicolon> separator, it shall be as if the address of the current
/// line was specified".
#[test]
fn test_an_omitted_address_beside_a_separator_is_the_current_line() {
    // A lone address prints its line: what is left is read from the file.
    let after = |script: &str| ex(FIVE, &format!("{script}\nw\nq\n")).3;
    assert_eq!(after("3\n,d"), "1\n2\n4\n5\n");
    assert_eq!(after("3\n,4d"), "1\n2\n5\n");
    assert_eq!(after("4\n3,d"), "1\n2\n5\n");
    // `;` makes the first address current before the second defaults.
    assert_eq!(after("2\n3;d"), "1\n2\n4\n5\n");
    assert_eq!(after("3\n;d"), "1\n2\n4\n5\n");
    assert_eq!(after("2\n;4d"), "1\n5\n");
}

/// `:r file` in a buffer with no name makes `file` the current pathname,
/// changed by `read`: a bare `:w` then fails, and `file` is kept.
#[test]
fn test_a_write_to_a_name_read_in_fails() {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("p"), "precious\n").unwrap();
    let (_, err, code) = run(dir.path(), &["-s"], "a\nnew text\n.\nr p\nw\nq!\n");
    assert_ne!(code, 0);
    assert!(!err.is_empty());
    assert_eq!(
        fs::read_to_string(dir.path().join("p")).unwrap(),
        "precious\n"
    );
}

/// The changed pathname goes with the buffer: after `:e` of another file
/// a bare `:w` writes that file.
#[test]
fn test_an_edited_file_is_written_after_a_read_named_the_buffer() {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("p"), "precious\n").unwrap();
    fs::write(dir.path().join("real"), "old\n").unwrap();
    let (_, err, code) = run(dir.path(), &["-s"], "r p\ne! real\ns/old/new/\nw\nq\n");
    assert_eq!((err.as_str(), code), ("", 0));
    assert_eq!(
        fs::read_to_string(dir.path().join("real")).unwrap(),
        "new\n"
    );
    assert_eq!(
        fs::read_to_string(dir.path().join("p")).unwrap(),
        "precious\n"
    );
}

/// `:[range]wq file` writes the lines and then quits as `:q` does: with
/// the buffer modified since its last complete write, the quit fails.
#[test]
fn test_wq_of_part_of_a_modified_buffer_does_not_quit() {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("f"), "a\nb\nc\n").unwrap();
    let (_, err, code) = run(dir.path(), &["-s", "f"], "1s/a/X/\n1,2wq new2\n");
    assert_ne!(code, 0);
    assert!(!err.is_empty());
    assert_eq!(
        fs::read_to_string(dir.path().join("new2")).unwrap(),
        "X\nb\n"
    );
    assert_eq!(
        fs::read_to_string(dir.path().join("f")).unwrap(),
        "a\nb\nc\n"
    );
}

/// A `-c` command that fails is an error: with input not a terminal, ex
/// writes nothing after it and exits non-zero.
#[test]
fn test_a_failed_c_command_is_an_error() {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("g"), "abc\n").unwrap();
    let (_, err, code) = run(dir.path(), &["-s", "-c", "bogus", "g"], "1s/a/A/\nwq\n");
    assert_ne!(code, 0);
    assert!(!err.is_empty());
    assert_eq!(fs::read_to_string(dir.path().join("g")).unwrap(), "abc\n");
}

/// `next` and `previous` with no file to go to are errors before anything
/// else: with `autowrite` set, the modified buffer is not written by the
/// command that then fails.
#[test]
fn test_next_with_no_next_file_writes_nothing() {
    for cmd in ["n", "prev"] {
        let dir = TempDir::new().unwrap();
        fs::write(dir.path().join("f"), "a\n").unwrap();
        let script = format!("set autowrite\n1s/a/X/\n{cmd}\n");
        let (_, err, code) = run(dir.path(), &["-s", "f"], &script);
        assert!(code != 0 && !err.is_empty(), "{cmd}: exit {code}");
        assert_eq!(
            fs::read_to_string(dir.path().join("f")).unwrap(),
            "a\n",
            "{cmd}"
        );
    }
}
