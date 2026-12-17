//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The `autoprint` edit option (POSIX ex): the current line is written
//! after each ex command that changes the buffer, but not inside `g`,
//! `v` or `@`, not for `a`, `c`, `i` or a `read` of a file, not for a
//! command a `|` ends, and not where the command's own flags write it.
//! `-s` turns it off, as batch use has always done; `set ap` turns it
//! back on.

use super::addresses::ex;

const FIVE: &str = "1\n2\n3\n4\n5\n";

/// What `script`, after `set ap`, writes to standard output.
fn out(content: &str, script: &str) -> String {
    let (stdout, stderr, code, _) = ex(content, &format!("set ap\n{script}\nq!\n"));
    assert_eq!((stderr.as_str(), code), ("", 0), "{script:?}");
    stdout
}

#[test]
fn test_autoprint_writes_the_current_line_after_a_change() {
    assert_eq!(out(FIVE, "2d"), "3\n");
    assert_eq!(out(FIVE, "2s/2/X/"), "X\n");
    assert_eq!(out(FIVE, "1,2m4"), "2\n");
    assert_eq!(out(FIVE, "2>"), "\t2\n");
    assert_eq!(out(FIVE, "2d\nu"), "3\n2\n");
    assert_eq!(out(FIVE, "3j"), "3 4\n");
}

#[test]
fn test_autoprint_skips_what_does_not_change_the_buffer() {
    assert_eq!(out(FIVE, "2ka\nw\nset nu"), "");
    // `p` writes its line once, as it always does.
    assert_eq!(out(FIVE, "2p"), "2\n");
}

#[test]
fn test_autoprint_exceptions() {
    // A `|` ends the first command: only the second writes.
    assert_eq!(out(FIVE, "2d|d"), "4\n");
    // Flags write the line themselves, once.
    assert_eq!(out(FIVE, "2d p"), "3\n");
    assert_eq!(out(FIVE, "2d #"), "     2  3\n");
    // Inside `g` and `v`, and for the `g` itself.
    assert_eq!(out(FIVE, "g/[24]/d"), "");
    assert_eq!(out(FIVE, "v/3/d"), "");
    // `a`, `c` and `i`.
    assert_eq!(out(FIVE, "2a\nx\n.\n2c\ny\n.\n2i\nz\n."), "");
    // `@` and what it runs.
    assert_eq!(out("1\n2\n3\n2d\n", "4y a\n@a"), "");
    // A `read` of a file, but not of a command's output.
    assert_eq!(out(FIVE, "w g\n2r g"), "");
    assert_eq!(out(FIVE, "2r !echo hi"), "hi\n");
}

#[test]
fn test_s_turns_autoprint_off() {
    let (stdout, _, _, _) = ex(FIVE, "set ap?\n2d\nq!\n");
    assert_eq!(stdout, "noautoprint\n");
}
