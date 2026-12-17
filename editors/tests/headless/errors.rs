//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Headless vi tests: a failing command alerts and stops, and the session
//! goes on with its edits (POSIX vi, Command Descriptions in vi).

use super::*;

/// Run `keys`, which must fail, then show the session is intact: it
/// reports an error, stays in command mode, and takes more commands.
fn fails_and_continues(text: &str, keys: &str) -> Editor {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text(text);
    editor.execute_keys("Aworld\x1b");
    let edited = editor.get_buffer_text();

    editor.execute_keys(keys);
    assert!(!editor.should_quit(), "{keys:?} ended the session");
    assert!(editor.is_error_message(), "{keys:?} reported no error");
    assert_eq!(editor.get_buffer_text(), edited, "{keys:?} lost the edit");
    assert_eq!(editor.get_mode(), Mode::Command);

    editor.execute_keys("0x");
    assert_ne!(
        editor.get_buffer_text(),
        edited,
        "no command after {keys:?}"
    );
    editor
}

#[test]
fn test_a_put_from_an_empty_buffer_does_not_end_the_session() {
    fails_and_continues("hello", "p");
    fails_and_continues("hello", "P");
    fails_and_continues("hello", "\"zp");
}

#[test]
fn test_a_failed_search_motion_does_not_end_the_session() {
    fails_and_continues("hello", "d/nomatch\r");
    fails_and_continues("hello", "/nomatch\r");
}

#[test]
fn test_a_failed_ex_command_does_not_end_the_session() {
    fails_and_continues("hello", ":nosuchcommand\r");
    fails_and_continues("hello", ":99d\r");
}

/// The partial command is discarded: the count typed before a failing
/// command does not carry over to the next.
#[test]
fn test_a_failed_command_discards_its_count() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("a\nb\nc\nd");
    editor.execute_keys("3p");
    editor.execute_keys("dd");
    assert_eq!(editor.get_buffer_text(), "b\nc\nd\n");
}

/// `.` still repeats its command after a repeat that failed.
#[test]
fn test_a_failed_repeat_keeps_the_command_to_repeat() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("azbz");
    editor.execute_keys("dfz");
    editor.execute_keys(".");
    assert_eq!(editor.get_buffer_text(), "\n");
    // Nothing left to find: the repeat fails.
    editor.execute_keys(".");
    assert!(editor.is_error_message());
    editor.execute_keys(":s/^/czdz/\r0");
    editor.execute_keys(".");
    assert_eq!(editor.get_buffer_text(), "dz\n");
}

/// The interrupt character in text input mode is <ESC> (POSIX ex,
/// ASYNCHRONOUS EVENTS), and `^V` quotes it.
#[test]
fn test_interrupt_ends_text_input_like_escape() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("abc");
    editor.execute_keys("iZZ\x03");
    assert_eq!(editor.get_mode(), Mode::Command);
    editor.execute_keys("x");
    assert_eq!(editor.get_buffer_text(), "Zabc\n");

    editor.execute_keys("i\x16\x03\x1b");
    assert_eq!(editor.get_buffer_text(), "Z\x03abc\n");
}

/// On the colon line the interrupt character abandons the line.
#[test]
fn test_interrupt_abandons_the_colon_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("abc");
    editor.execute_keys(":s/a/Q/\x03");
    assert_eq!(editor.get_mode(), Mode::Command);
    editor.execute_keys("x");
    assert_eq!(editor.get_buffer_text(), "bc\n");
}

/// In ex text input the lines completed so far go into the buffer, and the
/// partial one does not.
#[test]
fn test_interrupt_keeps_completed_ex_input_lines() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("top");
    editor.execute_keys(":a\rone\rtw\x03");
    assert_eq!(editor.get_mode(), Mode::Command);
    assert_eq!(editor.get_buffer_text(), "top\none\n");
}

/// `:a` typed in vi reads its text on the colon line, up to the `.`.
#[test]
fn test_ex_text_input_from_vi_reads_lines_until_dot() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("top");
    editor.execute_keys(":a\rone\rtwo\r.\r");
    assert_eq!(editor.get_mode(), Mode::Command);
    assert_eq!(editor.get_buffer_text(), "top\none\ntwo\n");
    editor.execute_keys("x");
    assert_eq!(editor.get_buffer_text(), "top\none\nwo\n");
}

/// In command mode it discards the partial command.
#[test]
fn test_interrupt_discards_the_partial_command() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("a\nb\nc");
    editor.execute_keys("2d\x03");
    editor.execute_keys("dd");
    assert_eq!(editor.get_buffer_text(), "b\nc\n");
}

/// A `!` filter abandoned on the colon line -- by interrupt, <ESC> or
/// erasing the prompt -- leaves no range behind for a later `:!` to
/// filter.
#[test]
fn test_an_abandoned_filter_leaves_no_range_behind() {
    // `!!` leaves `!` on the line, so erasing the prompt takes two.
    for abandon in ["\x03", "\x1b", "\x7f\x7f"] {
        let mut editor = Editor::new_headless();
        editor.set_buffer_text("a\nb");
        editor.execute_keys(&format!("!!{abandon}"));
        assert_eq!(editor.get_mode(), Mode::Command, "after {abandon:?}");
        editor.execute_keys(":!true\r");
        assert_eq!(editor.get_buffer_text(), "a\nb\n", "after {abandon:?}");
    }
}

/// `C` with a count on an empty line changes to the end of a later line.
#[test]
fn test_counted_change_to_end_from_an_empty_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\nfoo\nbar");
    editor.execute_keys("2CX\x1b");
    assert_eq!(editor.get_buffer_text(), "X\nbar\n");

    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\nfoo");
    editor.execute_keys("CX\x1b");
    assert_eq!(editor.get_buffer_text(), "X\nfoo\n");
}

/// A write of the edit file that fails part way leaves the buffer
/// modified, even one that was not: the file may be damaged, and the
/// buffer is the only whole copy.  (`/dev/full` fails every write.)
#[cfg(target_os = "linux")]
#[test]
fn test_a_failed_write_leaves_the_buffer_modified() {
    // Never read /dev/full: it reads as endless zeros.  Name it as the edit
    // file, and leave the buffer unmodified by a complete write elsewhere.
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("text");
    editor.execute_keys(":f /dev/full\r:w! /dev/null\r");
    editor.execute_keys(":q\r");
    assert!(editor.should_quit(), "the buffer was not left unmodified");
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("text");
    editor.execute_keys(":f /dev/full\r:w! /dev/null\r:w!\r");
    assert!(editor.is_error_message());
    editor.execute_keys(":q\r");
    assert!(!editor.should_quit(), "`:q` lost the buffer");
}

/// A `:r` that fails names nothing: neither the buffer, if it had no name,
/// nor the alternate file.
#[test]
fn test_a_failed_read_names_no_file() {
    let dir = plib::tmp::TempDir::new().unwrap();
    let sub = dir.path().join("sub");
    std::fs::create_dir(&sub).unwrap();
    let mut e = Editor::new_headless();
    e.set_buffer_text("a\n");
    e.execute_keys(&format!(":r {}\r", sub.display()));
    assert!(e.get_message().is_some(), "reading a directory is an error");
    e.execute_keys("\x07");
    let info = e.get_message().unwrap_or_default().to_string();
    assert!(!info.contains("sub"), "the buffer was named: {info}");
}
