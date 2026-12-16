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
