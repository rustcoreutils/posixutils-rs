//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Headless vi tests: shifting, `U`, autoindent, `:file` and `:visual`,
//! crash stoppers, character boundaries, counts, and `:g`.

use super::*;

// ============================================================================
// Shift width, TAB, ^V literal, ^T
// ============================================================================

/// `>>` shifts by one shiftwidth, not by `shiftwidth` tabs.
///
/// `shiftwidth` is a width, not `shift_right`'s repeat-**count**: the default
/// `shiftwidth = 8` must not produce eight tab characters on every `>>`.
#[test]
fn test_shift_right_inserts_one_shiftwidth_not_eight_tabs() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello");

    editor.execute_keys(">>");

    let line = editor.get_buffer_text().lines().next().unwrap().to_string();
    assert_eq!(
        line, "\thello",
        "default shiftwidth 8 at tabstop 8 is one tab, got {line:?}"
    );
    assert_eq!(
        line.chars().filter(|c| *c == '\t').count(),
        1,
        "got {line:?}"
    );
}

/// `<<` removes one shiftwidth, not 64 columns.
#[test]
fn test_shift_left_removes_one_shiftwidth() {
    let mut editor = Editor::new_headless();
    // Two tabs = 16 columns; one `<<` at shiftwidth 8 must leave 8.
    editor.set_buffer_text("\t\thello");

    editor.execute_keys("<<");

    let line = editor.get_buffer_text().lines().next().unwrap().to_string();
    assert_eq!(line, "\thello", "got {line:?}");
}

/// `:set sw=4` must actually change the shift amount.
#[test]
fn test_shift_right_honors_set_shiftwidth() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello");

    editor.execute_keys(":set sw=4\n");
    editor.execute_keys(">>");

    let line = editor.get_buffer_text().lines().next().unwrap().to_string();
    assert_eq!(
        line, "    hello",
        "4 columns is below tabstop 8, so four spaces, got {line:?}"
    );
}

/// Shifting left past column 0 clamps instead of eating the text.
#[test]
fn test_shift_left_clamps_at_column_zero() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("  hello");

    editor.execute_keys("<<");

    assert_eq!(editor.get_buffer_text().lines().next().unwrap(), "hello");
}

/// A typed TAB must reach the buffer, not fall through the
/// ignore-everything-else arm as `Ctrl('i')`.
#[test]
fn test_tab_inserts_a_tab_in_insert_mode() {
    let mut editor = Editor::new_headless();

    editor.execute_keys("ia\tb\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "a\tb");
}

/// `^V` takes the next character literally, ESC included, rather than letting
/// it end the insert session.
#[test]
fn test_ctrl_v_inserts_literal_escape() {
    let mut editor = Editor::new_headless();

    // i ^V ESC ESC  -> one literal 0x1b in the buffer, then leave insert mode.
    editor.execute_keys("i\x16\x1b\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "\x1b");
    assert!(matches!(editor.get_mode(), Mode::Command));
}

/// A literalized control character must not trigger its normal insert-mode
/// action. `^D` would otherwise dedent.
#[test]
fn test_ctrl_v_inserts_literal_control_char() {
    let mut editor = Editor::new_headless();

    editor.execute_keys("iX\x16\x04Y\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "X\x04Y");
}

/// POSIX vi `^V` in input mode: a `^V` before a <newline> is *discarded* and
/// the newline behaves normally, so this must split the line rather than insert
/// a literal carriage return.
#[test]
fn test_ctrl_v_before_newline_is_discarded() {
    let mut editor = Editor::new_headless();

    editor.execute_keys("iA\x16\nB\x1b");

    let text = editor.get_buffer_text();
    let lines: Vec<&str> = text.lines().collect();
    assert_eq!(lines, vec!["A", "B"], "got {text:?}");
}

/// The pending-literal flag is consumed by exactly one key.
#[test]
fn test_ctrl_v_consumes_only_one_key() {
    let mut editor = Editor::new_headless();

    editor.execute_keys("i\x16aa\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "aa");
}

/// `^Q` is the spec's synonym for `^V`.
#[test]
fn test_ctrl_q_is_a_synonym_for_ctrl_v() {
    let mut editor = Editor::new_headless();

    editor.execute_keys("i\x11\x1b\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "\x1b");
}

/// A literal inserted via `^V` is part of the insert session, so `.` repeats it.
#[test]
fn test_ctrl_v_literal_is_recorded_for_dot_repeat() {
    let mut editor = Editor::new_headless();

    editor.execute_keys("i\x16\x02\x1b");
    editor.execute_keys(".");

    let text = editor.get_buffer_text();
    assert_eq!(
        text.trim_end().matches('\x02').count(),
        2,
        "`.` must repeat the literal, got {text:?}"
    );
}

/// `^T` inserts blanks at the *cursor* up to the next shiftwidth boundary, not
/// a single tab at column 0.
#[test]
fn test_ctrl_t_indents_at_cursor_to_shiftwidth_boundary() {
    let mut editor = Editor::new_headless();
    editor.execute_keys(":set sw=4\n");

    // Type "ab", then ^T: the cursor is at column 2, so the next 4-column
    // boundary is 4, i.e. two blanks. Then type "c".
    editor.execute_keys("iab\x14c\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "ab  c");
}

/// `^T` goes through the insert-session record, so `u` removes it along with
/// the rest of the session and `.` can repeat it.
#[test]
fn test_ctrl_t_is_recorded_in_the_insert_session() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("base");
    editor.execute_keys(":set sw=4\n");

    editor.execute_keys("A\x14x\x1b");
    let after = editor.get_buffer_text().trim_end().to_string();
    assert_ne!(after, "base", "^T + x must have changed the line");

    editor.execute_keys("u");
    assert_eq!(
        editor.get_buffer_text().trim_end(),
        "base",
        "undo must remove the ^T blanks too"
    );
}

/// `u` after an insert session must remove exactly what was typed.
///
/// `InsertState::start_pos` must name where typing starts, not the pre-command
/// column: for `A`, `Axy<ESC>u` on "base" must not leave "sexy" — two
/// characters removed from column 0 instead of the two that were appended.
#[test]
fn test_undo_after_append_removes_only_the_appended_text() {
    for (keys, typed) in [
        ("Axy\x1b", "basexy"), // A - append at end of line
        ("axy\x1b", "bxyase"), // a - append after cursor
        ("Ixy\x1b", "xybase"), // I - insert at first non-blank
        ("ixy\x1b", "xybase"), // i - insert before cursor (was already right)
    ] {
        let mut editor = Editor::new_headless();
        editor.set_buffer_text("base");

        editor.execute_keys(keys);
        assert_eq!(
            editor.get_buffer_text().trim_end(),
            typed,
            "typing {keys:?} produced the wrong text"
        );

        editor.execute_keys("u");
        assert_eq!(
            editor.get_buffer_text().trim_end(),
            "base",
            "undo after {keys:?} must restore the original line exactly"
        );
    }
}

/// `^U` in insert mode deletes back to the start of the *insert*, not past it
/// into pre-existing text. This shares the `start_pos` anchor with the test
/// above.
#[test]
fn test_ctrl_u_stops_at_the_start_of_the_insert() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("keep");

    // Append "junk", then ^U: only "junk" may go.
    editor.execute_keys("Ajunk\x15\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "keep");
}

// ============================================================================
// U (undo current line)
// ============================================================================

/// `U` restores the line to its state when the cursor arrived on it.
#[test]
fn test_upper_u_restores_line_after_deletions() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello world\nsecond line");

    editor.execute_keys("xxx");
    assert_eq!(
        editor.get_buffer_text().lines().next().unwrap(),
        "lo world",
        "three x's should have removed three characters"
    );

    editor.execute_keys("U");
    assert_eq!(
        editor.get_buffer_text().lines().next().unwrap(),
        "hello world"
    );
    // POSIX vi `U`: first column, not first non-blank.
    assert_eq!(editor.get_cursor().column, 0);
}

/// A whole insert session is undone by `U`, since it all happened after the
/// cursor arrived on the line.
#[test]
fn test_upper_u_restores_line_after_insert_session() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("original");

    editor.execute_keys("iABC\x1b");
    assert_eq!(editor.get_buffer_text().trim_end(), "ABCoriginal");

    editor.execute_keys("U");
    assert_eq!(editor.get_buffer_text().trim_end(), "original");
}

/// `U` is its own inverse — pressing it twice returns to the modified text.
#[test]
fn test_upper_u_is_its_own_inverse() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello");

    editor.execute_keys("x");
    assert_eq!(editor.get_buffer_text().trim_end(), "ello");

    editor.execute_keys("U");
    assert_eq!(editor.get_buffer_text().trim_end(), "hello");

    editor.execute_keys("U");
    assert_eq!(
        editor.get_buffer_text().trim_end(),
        "ello",
        "a second U must put the change back"
    );
}

/// `U` is a buffer-modifying command, so `u` reverses it (POSIX ex `undo`).
#[test]
fn test_lowercase_u_reverses_an_upper_u() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello");

    editor.execute_keys("xx");
    assert_eq!(editor.get_buffer_text().trim_end(), "llo");

    editor.execute_keys("U");
    assert_eq!(editor.get_buffer_text().trim_end(), "hello");

    editor.execute_keys("u");
    assert_eq!(
        editor.get_buffer_text().trim_end(),
        "llo",
        "u must reverse the U"
    );
}

/// Leaving a line and coming back re-snapshots it, so `U` does not reach back
/// past the return.
#[test]
fn test_upper_u_resnapshots_when_the_cursor_returns_to_a_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("first line\nsecond line");

    editor.execute_keys("xx");
    assert_eq!(editor.get_buffer_text().lines().next().unwrap(), "rst line");

    // Leave the line and come back: the snapshot is retaken from "rst line".
    editor.execute_keys("jk");
    editor.execute_keys("U");

    assert_eq!(
        editor.get_buffer_text().lines().next().unwrap(),
        "rst line",
        "U must not reach back past the cursor's return to the line"
    );
}

/// `U` on an untouched line changes nothing and leaves the undo stack alone.
#[test]
fn test_upper_u_on_unchanged_line_is_a_noop() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("untouched\nsecond");

    editor.execute_keys("U");
    assert_eq!(
        editor.get_buffer_text().lines().next().unwrap(),
        "untouched"
    );
}

/// `.` repeats `y`, as POSIX lists it among the commands `.` repeats.
#[test]
fn test_dot_repeats_a_yank() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("one two three\n");
    e.execute_keys("yww.P");
    assert_eq!(e.get_buffer_text(), "one two two three\n");
}

/// Backspace over a line break typed in the same insert takes the break
/// back and nothing else: the blanks after it stay.
#[test]
fn test_backspace_over_a_typed_line_break_keeps_the_blanks() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("ab  cd\n");
    e.execute_keys("lli\r\x08\x1b");
    assert_eq!(e.get_buffer_text(), "ab  cd\n");
}

/// `[count]J` is ex `join` of `count` lines (two with no count), the
/// current line unchanged.
#[test]
fn test_join_count_is_the_lines_joined() {
    let joined = |keys: &str| {
        let mut e = Editor::new_headless();
        e.set_buffer_text("a\nb\nc\nd\ne\n");
        e.execute_keys(keys);
        (e.get_buffer_text(), e.get_cursor().line)
    };
    assert_eq!(joined("J"), ("a b\nc\nd\ne\n".to_string(), 1));
    assert_eq!(joined("1J"), ("a b\nc\nd\ne\n".to_string(), 1));
    assert_eq!(joined("2J"), ("a b\nc\nd\ne\n".to_string(), 1));
    assert_eq!(joined("3J"), ("a b c\nd\ne\n".to_string(), 1));
    assert_eq!(joined("j9J"), ("a\nb c d e\n".to_string(), 2));
}

/// `J` spaces as ex `join` does: two spaces after a period, none before a
/// `)` or after a trailing blank, leading blanks dropped, blank lines left
/// out.
#[test]
fn test_join_spaces_as_ex_join_does() {
    for text in [
        "end.\nnext\n",
        "f(\n)\n",
        "a \nb\n",
        "a\n   b\n",
        "a\n\nb\n",
    ] {
        let mut vi = Editor::new_headless();
        vi.set_buffer_text(text);
        vi.execute_keys("J");
        let mut ex = Editor::new_headless();
        ex.set_buffer_text(text);
        ex.execute_keys(":j\r");
        assert_eq!(vi.get_buffer_text(), ex.get_buffer_text(), "{text:?}");
    }
}

/// After `J` the cursor is on the first character appended, the space put
/// between the lines if there is one; with nothing appended, on the line's
/// last character.
#[test]
fn test_join_leaves_the_cursor_on_what_was_appended() {
    let col = |text: &str| {
        let mut e = Editor::new_headless();
        e.set_buffer_text(text);
        e.execute_keys("J");
        e.get_cursor().column
    };
    assert_eq!(col("abc\ndef\n"), 3);
    assert_eq!(col("a.\nb\n"), 2);
    assert_eq!(col("f(\n)\n"), 2);
    assert_eq!(col("abc\n\n"), 2);
    assert_eq!(col("\u{e9}\u{e9}\n\n"), 2);
}

/// `J` on the last line is an error, and changes nothing.
#[test]
fn test_join_on_the_last_line_is_an_error() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("a\nb\n");
    e.execute_keys("GJ");
    assert!(e.get_message().is_some());
    assert_eq!(e.get_buffer_text(), "a\nb\n");
}

/// `U` follows the line itself, not its number: after `J` the current line
/// is the same line, so `U` gives it back its text from when it became the
/// current line (POSIX vi `U`), and `u` still restores the join.
#[test]
fn test_upper_u_restores_the_joined_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("one\ntwo\nthree");

    editor.execute_keys("J");
    assert_eq!(editor.get_buffer_text(), "one two\nthree\n");
    editor.execute_keys("U");
    assert_eq!(editor.get_buffer_text(), "one\nthree\n");
    editor.execute_keys("uu");
    assert_eq!(editor.get_buffer_text(), "one\nthree\n");
}

/// A line that arrived in place of a deleted one is a different line: `U`
/// on it has nothing to restore, and leaves the buffer alone.
#[test]
fn test_upper_u_does_not_reach_a_deleted_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("one\ntwo");

    editor.execute_keys("xdd");
    editor.execute_keys("U");
    assert_eq!(editor.get_buffer_text(), "two\n");
}

// ============================================================================
// Autoindent and ^D
// ============================================================================

/// `o`/`O` indent the new line to match the line the command was issued on
/// (POSIX vi).
#[test]
fn test_autoindent_o_derives_indent_from_originating_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\tindented");
    editor.execute_keys(":set ai\n");

    editor.execute_keys("oNEW\x1b");

    assert_eq!(editor.get_buffer_text(), "\tindented\n\tNEW\n");
}

/// With autoindent unset the new line gets no indent at all.
#[test]
fn test_autoindent_unset_leaves_new_line_flush() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\tindented");

    editor.execute_keys("oNEW\x1b");

    assert_eq!(editor.get_buffer_text(), "\tindented\nNEW\n");
}

/// A <newline> in input mode carries the indent onto the next line.
#[test]
fn test_autoindent_is_carried_across_newline() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\tbase");
    editor.execute_keys(":set ai\n");

    editor.execute_keys("oONE\nTWO\x1b");

    assert_eq!(editor.get_buffer_text(), "\tbase\n\tONE\n\tTWO\n");
}

/// "Any autoindent characters entered on newly created lines that have no
/// other non-<newline> characters shall be deleted" on ESC — so `o<ESC>` leaves
/// an empty line, not a line full of whitespace.
#[test]
fn test_autoindent_only_line_is_emptied_on_escape() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\tbase");
    editor.execute_keys(":set ai\n");

    editor.execute_keys("o\x1b");

    assert_eq!(editor.get_buffer_text(), "\tbase\n\n");
}

/// `^D` moves back to the column after the previous shiftwidth boundary
/// in display columns. With two tabs (16 columns at tabstop 8) and shiftwidth
/// 4, one `^D` leaves 12 columns.
#[test]
fn test_ctrl_d_backs_up_one_shiftwidth() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\t\tbase");
    editor.execute_keys(":set ai\n");
    editor.execute_keys(":set sw=4\n");

    editor.execute_keys("o\x04X\x1b");

    // 12 columns at tabstop 8 renders as one tab plus four spaces.
    assert_eq!(editor.get_buffer_text(), "\t\tbase\n\t    X\n");
}

/// `0^D` discards the whole autoindent and the `0` itself.
#[test]
fn test_zero_ctrl_d_clears_the_whole_indent() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\t\tbase");
    editor.execute_keys(":set ai\n");

    editor.execute_keys("o0\x04X\x1b");

    assert_eq!(editor.get_buffer_text(), "\t\tbase\nX\n");
}

/// The one behavior that distinguishes `^^D` from `0^D`: both clear the
/// current line's indent, but after `^^D` "the autoindent level for the next
/// input line shall be derived from the same line from which the autoindent
/// level for the current input line was derived".
#[test]
fn test_caret_ctrl_d_restores_the_indent_on_the_next_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\t\tbase");
    editor.execute_keys(":set ai\n");

    editor.execute_keys("o^\x04A\nB\x1b");

    assert_eq!(
        editor.get_buffer_text(),
        "\t\tbase\nA\n\t\tB\n",
        "^^D must un-indent only the current line"
    );
}

/// The contrasting case: after `0^D` the next line does *not* get the indent
/// back. Paired with the test above, this is what proves the two are handled
/// differently rather than both mapped onto "clear the indent".
#[test]
fn test_zero_ctrl_d_does_not_restore_the_indent_on_the_next_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("\t\tbase");
    editor.execute_keys(":set ai\n");

    editor.execute_keys("o0\x04A\nB\x1b");

    assert_eq!(editor.get_buffer_text(), "\t\tbase\nA\nB\n");
}

/// When the cursor does not follow autoindent characters, `^D` "shall have no
/// special meaning" — it is appended like any other input character.
#[test]
fn test_ctrl_d_after_typed_text_has_no_special_meaning() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("");

    editor.execute_keys("iabc\x04\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "abc\u{4}");
}

/// In column 1 with nothing to erase, `^D` "shall be discarded and no further
/// action taken" — it must not insert a literal.
#[test]
fn test_ctrl_d_in_column_one_is_discarded() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("");

    editor.execute_keys("i\x04X\x1b");

    assert_eq!(editor.get_buffer_text().trim_end(), "X");
}

// ============================================================================
// `:file` informational message (POSIX ex `file`)
// ============================================================================

/// The message must carry the current pathname (or say there is none), the
/// current line and the line count (or say the buffer is empty), and the fact
/// that the buffer has been modified.
#[test]
fn test_file_info_reports_position_and_state() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("one\ntwo\nthree\n");
    editor.execute_keys(":2\n:f\n");

    let msg = editor.get_message().unwrap_or_default().to_string();
    assert!(
        msg.contains("line 2 of 3"),
        "expected the current line and line count in {msg:?}"
    );
    assert!(
        !msg.contains("[Modified]"),
        "a buffer that was only navigated is not modified: {msg:?}"
    );
    assert!(
        msg.contains("[No file]"),
        "with no pathname the message must say so: {msg:?}"
    );
}

#[test]
fn test_file_info_reports_modification() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("one\n");
    editor.execute_keys("ix\x1b:f\n");

    let msg = editor.get_message().unwrap_or_default().to_string();
    assert!(msg.contains("[Modified]"), "expected [Modified] in {msg:?}");
}

// ============================================================================
// `:vi[sual]` as `edit` (POSIX ex `visual`)
// ============================================================================

/// "If ex is currently in open or visual mode, the Synopsis and behavior of the
/// visual command shall be the same as the edit command", which includes its
/// `[+command][file]` arguments, which `:vi` must not throw away.
#[test]
fn test_visual_command_in_visual_mode_edits_a_file() {
    let dir = plib::tmp::tempdir().unwrap();
    let path = dir.path().join("v.txt");
    std::fs::write(&path, "one\ntwo\nthree\n").unwrap();

    let mut editor = Editor::new_headless();
    editor.execute_keys(&format!(":vi +2 {}\n", path.display()));

    assert!(
        editor.get_buffer_text().contains("three"),
        "expected the file to have been loaded: {:?}",
        editor.get_buffer_text()
    );
    assert_eq!(
        editor.get_cursor().line,
        2,
        "expected the +command to have moved to line 2"
    );
}

// ============================================================================
// Crash & hang stoppers
// ============================================================================

/// `:s` with a `\n` in the replacement splits one line into several. The loop
/// that walks the range must step *past* the lines it just inserted; stepping
/// back onto the first part re-substitutes it forever, growing the buffer
/// without bound until the process is killed.
///
/// Run on a worker thread so a regression fails the suite instead of hanging it.
#[test]
fn test_ex_substitute_newline_terminates() {
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut editor = Editor::new_headless();
        editor.set_buffer_text("a\n");
        // POSIX ex `substitute`: in vi a `^V`-escaped carriage return splits.
        editor.execute_keys(":1s/^/\x16\r/\r");
        let r = match editor.is_error_message() {
            true => Err(editor.get_message().unwrap_or_default().to_string()),
            false => Ok(editor.get_buffer_text()),
        };
        let _ = tx.send(r);
    });

    match rx.recv_timeout(std::time::Duration::from_secs(10)) {
        Ok(Ok(text)) => assert_eq!(
            text, "\na\n",
            "the empty match at `^` should have split line 1 in two"
        ),
        Ok(Err(e)) => panic!("substitute failed: {}", e),
        Err(_) => panic!("`:1s/^/^V^M/` did not terminate within 10s"),
    }
}

/// An ex command that fails must report on the status line and leave the editor
/// running. Propagating the error out of `handle_key` unwinds to `run_editor`,
/// which prints and exits — so visual-mode `:q` on a modified buffer would quit
/// vi and discard the unsaved work it is supposed to be protecting.
#[test]
fn test_visual_quit_on_modified_buffer_warns_without_quitting() {
    let mut editor = Editor::new_headless();
    editor.execute_keys("ihello\x1b");

    editor.execute_keys(":q\n");

    assert!(
        !editor.should_quit(),
        "vi must stay running so the unsaved buffer is not lost"
    );
    assert!(
        editor.is_error_message(),
        "expected an error on the status line, got {:?}",
        editor.get_message()
    );
    assert_eq!(editor.get_buffer_text().trim(), "hello");
}

/// Every failing ex command takes the same path out of `handle_ex_key`, so one
/// escaping error means all of them escape.
#[test]
fn test_failing_ex_commands_do_not_quit_the_editor() {
    for cmd in [":e /nonexistent/nope\n", ":n\n", ":zzzz\n"] {
        let mut editor = Editor::new_headless();
        editor.execute_keys("ihello\x1b");

        editor.execute_keys(cmd);
        assert!(!editor.should_quit(), "{:?} quit the editor", cmd);
        assert_eq!(
            editor.get_buffer_text().trim(),
            "hello",
            "{:?} lost the buffer",
            cmd
        );
    }
}

/// `:d`/`:y` accept an explicit count. A count of zero must not reach
/// `start + count - 1` unguarded.
#[test]
fn test_ex_delete_and_yank_reject_zero_count() {
    for cmd in [":1d 0\n", ":1y 0\n"] {
        let mut editor = Editor::new_headless();
        editor.set_buffer_text("one\ntwo\nthree\n");

        editor.execute_keys(cmd);
        assert!(
            editor.is_error_message(),
            "{:?} should be rejected, got message {:?}",
            cmd,
            editor.get_message()
        );
        assert_eq!(
            editor.get_buffer_text(),
            "one\ntwo\nthree\n",
            "{:?} must leave the buffer alone",
            cmd
        );
    }
}

// ============================================================================
// The cursor and every range endpoint stay on a character boundary
// ============================================================================
//
// `Position::column` is a 0-indexed *byte* offset (buffer/position.rs), which
// is what the renderer assumes too. Clamping with a bare `min()` lowers an
// out-of-range column and otherwise leaves it alone -- so a mid-character byte
// offset would survive, and the next slice panic.

#[test]
fn test_multibyte_toggle_case_does_not_panic() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("héllo\n");
    // Three toggles, each advancing one *character*: h, é, l.
    editor.execute_keys("~~~");
    assert_eq!(editor.get_buffer_text(), "HÉLlo\n");
}

#[test]
fn test_multibyte_substitute_char_does_not_panic() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("éx\n");
    editor.execute_keys("sZ\x1b");
    assert_eq!(editor.get_buffer_text(), "Zx\n");
}

#[test]
fn test_multibyte_change_word_does_not_panic() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("café x\n");
    editor.execute_keys("cwZ\x1b");
    assert_eq!(editor.get_buffer_text(), "Z x\n");
}

/// `p` backs the cursor up one *character*, not one *byte*, to land on the last
/// character it pasted; inside a multi-byte character the next `x` would panic
/// in `String::remove`.
#[test]
fn test_multibyte_put_then_delete_does_not_panic() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("aébc\n");
    editor.execute_keys("lxp");
    editor.execute_keys("x");
    assert!(
        editor.get_buffer_text().is_char_boundary(0),
        "buffer must remain valid UTF-8"
    );
}

/// Whatever the keys, the cursor must never be left inside a character.
#[test]
fn test_cursor_stays_on_a_character_boundary() {
    // `p`/`P` need something in the unnamed register, so they yank first.
    for keys in [
        "$", "0", "w", "b", "e", "x", "X", "~", "A!\x1b", "iZ\x1b", "dw", "de", "D", "ywp", "ywP",
        "yyp", "dwp",
    ] {
        let mut editor = Editor::new_headless();
        editor.set_buffer_text("héllo wörld — naïve\n");
        editor.execute_keys("ll");
        editor.execute_keys(keys);

        let text = editor.get_buffer_text();
        let cursor = editor.get_cursor();
        let line = text.lines().nth(cursor.line - 1).unwrap_or("");
        assert!(
            line.is_char_boundary(cursor.column.min(line.len())),
            "{:?} left the cursor at byte {} of {:?}, mid-character",
            keys,
            cursor.column,
            line
        );
    }
}

/// `r` and `~` must mark the buffer dirty and record undo, or `rX` then `:q`
/// exits with no warning and the edit is lost silently.
#[test]
fn test_replace_char_marks_buffer_modified() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello\n");
    editor.execute_keys("rX");
    editor.execute_keys(":q\n");
    assert!(
        !editor.should_quit(),
        "`r` must mark the buffer modified so `:q` warns"
    );
}

#[test]
fn test_toggle_case_marks_buffer_modified() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("hello\n");
    editor.execute_keys("~");
    editor.execute_keys(":q\n");
    assert!(
        !editor.should_quit(),
        "`~` must mark the buffer modified so `:q` warns"
    );
}

/// The vi counterpart of ed's malformed-command corpus: drive the editor with
/// generated key sequences over multi-byte text and assert it neither panics
/// nor corrupts the buffer.
///
/// Deterministic (fixed-seed LCG, no `rand` dependency), so any failure is
/// reproducible from the reported case.  The committed case count is sized to
/// keep the suite fast; raise it for a deeper run.
#[test]
fn test_generated_keys_over_multibyte_text_never_panic() {
    // Excludes anything that can reach the filesystem or the shell: ':' (ex
    // commands), 'Z' (ZZ writes the file), and '!' -- the filter operator,
    // which with '>' and Enter in the alphabet runs shell redirections and
    // really does litter the working directory.
    const KEYS: &[char] = &[
        'h', 'j', 'k', 'l', 'w', 'W', 'b', 'B', 'e', 'E', '0', '^', '$', 'G', 'H', 'L', 'M', '%',
        '|', '(', ')', '{', '}', 'x', 'X', 'D', 'J', 'p', 'P', 'u', '.', '~', 'd', 'y', 'c', 's',
        'r', 'a', 'i', 'A', 'I', 'o', 'O', 'R', 'f', 't', 'F', 'T', 'n', 'N', '1', '2', '3', 'é',
        'ö', '\x1b', '\x1b', '"', 'q', 'm', '\'', '`', 'Y', 'C', 'S', '_', '+', '-', '\n', '\t',
        '\x7f', '&', 'g', '[', ']', '<', '>',
    ];
    const SEEDS: &[&str] = &[
        "héllo wörld — naïve\nsecond ligne aé\nthird\n",
        "αβγ δεζ\nηθι\n",
        "\ta\tb\n\né\n",
        "one\ntwo\nthree\n",
        "",
        "é",
        "\n\n\n",
        "   \n\ta\n",
    ];

    let mut state: u64 = 0x9E37_79B9_7F4A_7C15;
    let mut next = || {
        state = state
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        (state >> 33) as usize
    };

    for case in 0..5000 {
        let seed = SEEDS[next() % SEEDS.len()];
        let len = 1 + next() % 40;
        let keys: String = (0..len).map(|_| KEYS[next() % KEYS.len()]).collect();

        let mut editor = Editor::new_headless();
        editor.set_buffer_text(seed);
        // Errors are fine (many sequences are invalid); panics are not.
        editor.execute_keys(&keys);
        // Always leave insert mode, so the next assertion sees a settled state.
        editor.execute_keys("\x1b");

        let text = editor.get_buffer_text();
        let cursor = editor.get_cursor();
        let line = text
            .lines()
            .nth(cursor.line.saturating_sub(1))
            .unwrap_or("");
        assert!(
            line.is_char_boundary(cursor.column.min(line.len())),
            "case {} keys {:?} on {:?}: cursor at byte {} is mid-character in {:?}",
            case,
            keys,
            seed,
            cursor.column,
            line
        );
    }
}

// ============================================================================
// Search reports byte offsets like everything else
// ============================================================================
//
// `Position::column` is a byte offset everywhere in the editor, but
// `search_forward`/`search_backward` both read `from.column` as a character
// index and returned a character index in the same field. On any line with
// multi-byte text before the match the cursor therefore landed short, and the
// snapping added with the cursor invariant hid it as a silent off-by-N.

#[test]
fn test_search_forward_reports_a_byte_column() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("aé bcd\n");
    editor.execute_keys("/bcd\n");
    // a=0, é=1..2, space=3, b=4.
    assert_eq!(editor.get_cursor().column, 4);
}

#[test]
fn test_search_backward_reports_a_byte_column() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("aé bcd é xy\n");
    editor.execute_keys("$?bcd\n");
    assert_eq!(editor.get_cursor().column, 4);
}

/// The cursor lands on the match, so deleting a word there deletes the match.
#[test]
fn test_search_then_operate_hits_the_match() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("aé bcd\n");
    editor.execute_keys("/bcd\n");
    // The cursor is on the match, so `D` truncates exactly at it.
    editor.execute_keys("D");
    assert_eq!(editor.get_buffer_text(), "aé \n");
}

/// An empty line has nothing after the search start, and the "is there room
/// to search" guard used a strict `<` -- so `/^$/` could never match one.
#[test]
fn test_search_finds_an_empty_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("one\n\nthree\n");
    editor.execute_keys("/^$\n");
    assert_eq!(editor.get_cursor().line, 2);
}

#[test]
fn test_search_next_and_previous_on_multibyte_lines() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("aé x\nbö x\ncü x\n");
    // Each line is "<ascii><2-byte> x", so the x sits at byte 4, not char 3.
    editor.execute_keys("/x\n");
    assert_eq!(
        (editor.get_cursor().line, editor.get_cursor().column),
        (1, 4)
    );
    editor.execute_keys("n");
    assert_eq!(
        (editor.get_cursor().line, editor.get_cursor().column),
        (2, 4)
    );
    editor.execute_keys("n");
    assert_eq!(
        (editor.get_cursor().line, editor.get_cursor().column),
        (3, 4)
    );
    editor.execute_keys("N");
    assert_eq!(
        (editor.get_cursor().line, editor.get_cursor().column),
        (2, 4)
    );
}

/// `^` anchors to the start of the *line*, so a global substitute must not
/// re-anchor it at each restart: `:s/^/> /g` inserts one prefix, not one per
/// character.
#[test]
fn test_global_substitute_does_not_reanchor_caret() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("abc\n");
    editor.execute_keys(":s/^/> /g\n");
    assert_eq!(editor.get_buffer_text(), "> abc\n");
}

/// Likewise `$`.
#[test]
fn test_global_substitute_does_not_reanchor_dollar() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("abc\n");
    editor.execute_keys(":s/$/!/g\n");
    assert_eq!(editor.get_buffer_text(), "abc!\n");
}

// ============================================================================
// Counts that mean characters, not bytes
// ============================================================================

/// `3s` substitutes three *characters*: the end column must not mix a character
/// count with a byte offset, or on multi-byte text it consumes the wrong span.
#[test]
fn test_substitute_count_counts_characters() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("héllo\n");
    editor.execute_keys("3sZ\x1b");
    assert_eq!(editor.get_buffer_text(), "Zlo\n");
}

#[test]
fn test_substitute_count_past_end_of_line_is_clamped() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("éx\n");
    editor.execute_keys("9sZ\x1b");
    assert_eq!(editor.get_buffer_text(), "Z\n");
}

/// `cw` extends the range past the last character of the word: one *character*,
/// not one *byte*, which would land inside a multi-byte one.
#[test]
fn test_change_word_includes_a_multibyte_final_character() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("café x\n");
    editor.execute_keys("cwZ\x1b");
    assert_eq!(editor.get_buffer_text(), "Z x\n");
}

/// `^W` deletes the word before the cursor, `^U` the whole insert. Both
/// counted a byte distance and then deleted that many *characters*, so they
/// over-deleted on multi-byte text -- `^U` ate the preceding newline.
#[test]
fn test_insert_delete_word_before_cursor_on_multibyte() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("");
    editor.execute_keys("ihéllo wörld\x17");
    editor.execute_keys("\x1b");
    // trim only the newline -- the trailing blank is exactly what `^W` keeps.
    assert_eq!(
        editor.get_buffer_text().trim_end_matches('\n'),
        "héllo ",
        "^W deletes the word, not the blank before it"
    );
}

#[test]
fn test_insert_delete_line_does_not_eat_the_previous_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("keep\n");
    editor.execute_keys("A\nhéllo wörld\x15");
    editor.execute_keys("\x1b");
    assert_eq!(
        editor.get_buffer_text(),
        "keep\n\n",
        "^U must clear only what was inserted on this line"
    );
}

/// POSIX (vi, "Move to Specified Column"): `|` moves to a *column*, so a tab
/// counts for as many columns as it displays. The implementation used the
/// count as a character index, which disagrees with the screen on any line
/// containing a tab.
#[test]
fn test_pipe_moves_to_a_display_column() {
    let mut editor = Editor::new_headless();
    // With tabstop 8: 'a' is column 1, the tab spans columns 2-8, 'b' is
    // column 9 and 'c' column 10. As a character index, column 9 would run
    // past the four characters and clamp to 'c'.
    editor.set_buffer_text("a\tbc\n");
    editor.execute_keys("9|");
    assert_eq!(editor.get_cursor().column, 2, "column 9 is 'b' at byte 2");
}

#[test]
fn test_pipe_display_column_with_consecutive_tabs() {
    let mut editor = Editor::new_headless();
    // Two tabs span columns 1-8 and 9-16; 'x' is column 17.
    editor.set_buffer_text("\t\tx\n");
    editor.execute_keys("9|");
    assert_eq!(
        editor.get_cursor().column,
        1,
        "column 9 is the second tab, at byte 1"
    );
}

/// Without tabs a column is a character, which on multi-byte text is still
/// not a byte.
#[test]
fn test_pipe_column_is_not_a_byte_offset_on_multibyte() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("héllo\n");
    // h=1, é=2, l=3 -- and 'l' sits at byte 3 because é is two bytes.
    editor.execute_keys("3|");
    assert_eq!(editor.get_cursor().column, 3);
}

// ============================================================================
// `:g` must survive the renumbering its own commands cause
// ============================================================================
//
// POSIX marks the lines matching the pattern first, then runs the command list
// against each in order. Every command that inserts, removes or relocates
// lines renumbers the marks not yet visited, so marks are followed through the
// buffer's edit journal -- for `.d`, `.,.+1d`, `j`, `m` and everything else,
// not just a command starting with `d`.

#[test]
fn test_ex_global_delete_with_explicit_current_address() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("a\nX\nb\nX\nc\n");
    editor.execute_keys(":g/X/.d\n");
    assert_eq!(editor.get_buffer_text(), "a\nb\nc\n");
}

#[test]
fn test_ex_global_bare_delete_still_works() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("a\nX\nb\nX\nc\n");
    editor.execute_keys(":g/X/d\n");
    assert_eq!(editor.get_buffer_text(), "a\nb\nc\n");
}

#[test]
fn test_ex_global_delete_two_lines_per_match() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("X\ngone\nkeep\nX\ngone\nkeep\n");
    editor.execute_keys(":g/X/.,.+1d\n");
    assert_eq!(editor.get_buffer_text(), "keep\nkeep\n");
}

#[test]
fn test_ex_global_join_does_not_lose_lines() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("X\ntail\nkeep\nX\ntail\n");
    editor.execute_keys(":g/X/j\n");
    assert_eq!(editor.get_buffer_text(), "X tail\nkeep\nX tail\n");
}

#[test]
fn test_ex_global_move_to_top() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("a\nX1\nb\nX2\nc\n");
    editor.execute_keys(":g/X/m0\n");
    assert_eq!(editor.get_buffer_text(), "X2\nX1\na\nb\nc\n");
}

#[test]
fn test_ex_global_substitute_that_adds_lines() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("aXb\ncXd\n");
    editor.execute_keys(":g/X/s/X/-/\n");
    assert_eq!(editor.get_buffer_text(), "a-b\nc-d\n");
}

/// A relocating command leaves the line count alone while still renumbering
/// the marks not yet visited -- the case a count delta cannot see, and the
/// reason marks are followed through the edit journal. Matches /usr/bin/ex.
#[test]
fn test_ex_global_move_to_last_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("X1\na\nX2\nb\n");
    editor.execute_keys(":g/X/m$\n");
    assert_eq!(editor.get_buffer_text(), "a\nb\nX1\nX2\n");
}

#[test]
fn test_ex_global_copy_to_last_line() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("X1\na\nX2\nb\n");
    editor.execute_keys(":g/X/t$\n");
    assert_eq!(editor.get_buffer_text(), "X1\na\nX2\nb\nX1\nX2\n");
}

#[test]
fn test_put_after_last_character_goes_after_it() {
    // `p` with the cursor on the last character puts the text after it,
    // and the cursor lands on the last character put.
    let mut e = Editor::new_headless();
    e.set_buffer_text("abc\n");
    e.execute_keys("lD$p");
    assert_eq!(e.get_buffer_text(), "abc\n");
    assert_eq!(e.get_cursor().column, 2);
    let mut e = Editor::new_headless();
    e.set_buffer_text("x\u{e9}\n");
    e.execute_keys("ly$P$p");
    assert_eq!(e.get_buffer_text(), "x\u{e9}\u{e9}\u{e9}\n");
    assert_eq!(e.get_cursor().column, 5);
}

// ============================================================================
// Undo inside one command, and no-op commands
// ============================================================================

/// A `u` inside a map undoes the change the map made just before it, not
/// the command before the map: the map's `dd` is the last change.
#[test]
fn test_undo_inside_a_map_undoes_the_maps_own_change() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("1\n2\n3\n4\n5");

    editor.execute_keys("GoX\x1b");
    editor.execute_keys(":map q ddu\n");
    editor.execute_keys("2Gq");
    assert_eq!(editor.get_buffer_text(), "1\n2\n3\n4\n5\nX\n");
    // The last change was that undo, so `u` puts the `dd` back.
    editor.execute_keys("u");
    assert_eq!(editor.get_buffer_text(), "1\n3\n4\n5\nX\n");
    editor.execute_keys("u");
    assert_eq!(editor.get_buffer_text(), "1\n2\n3\n4\n5\nX\n");
}

/// A command that changes nothing is not the last change: after `u`, a
/// `~` on a digit leaves `u` still redoing.
#[test]
fn test_a_command_that_changes_nothing_keeps_the_undo_toggle() {
    let mut editor = Editor::new_headless();
    editor.set_buffer_text("a1b\nz");

    editor.execute_keys("dd");
    editor.execute_keys("u");
    assert_eq!(editor.get_buffer_text(), "a1b\nz\n");
    editor.execute_keys("0l~");
    assert_eq!(editor.get_buffer_text(), "a1b\nz\n");
    editor.execute_keys("u");
    assert_eq!(editor.get_buffer_text(), "z\n");
    editor.execute_keys(":redo\n");
    assert_eq!(editor.get_buffer_text(), "z\n");
}

/// Undo of a large line put is not quadratic.
#[test]
fn test_undo_of_a_large_put_is_fast() {
    let text: String = (0..50_000).map(|i| format!("line {i}\n")).collect();
    let mut editor = Editor::new_headless();
    editor.set_buffer_text(&text);

    let start = std::time::Instant::now();
    editor.execute_keys("yGp");
    assert_eq!(editor.get_buffer_text().lines().count(), 100_000);
    editor.execute_keys("u");
    assert_eq!(editor.get_buffer_text(), text);
    assert!(
        start.elapsed() < std::time::Duration::from_secs(30),
        "took {:?}",
        start.elapsed()
    );
}

/// Numbered buffers (POSIX ex, buffers): a `c` or `d` of several lines,
/// of whole lines, or by `%`, `` ` ``, `/`, `?`, `(`, `)`, `N`, `n`, `{` or
/// `}` shifts 1-8 up and goes into 1 -- named or not; `.` after `"Np`
/// takes the next buffer.
#[test]
fn test_numbered_buffers() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("a\nb\nc\n");
    e.execute_keys("\"add\"1p");
    assert_eq!(e.get_buffer_text(), "b\na\nc\n");

    let mut e = Editor::new_headless();
    e.set_buffer_text("x(y)z\n");
    e.execute_keys("ld%\"1P");
    assert_eq!(e.get_buffer_text(), "x(y)z\n");
    assert_eq!(e.get_register('1').map(|r| r.text.as_str()), Some("(y)"));

    let mut e = Editor::new_headless();
    e.set_buffer_text("a b\n");
    e.execute_keys("d/b\r");
    assert_eq!(e.get_register('1').map(|r| r.text.as_str()), Some("a "));
    // A small delete by another motion is not numbered.
    e.execute_keys("x");
    assert_eq!(e.get_register('1').map(|r| r.text.as_str()), Some("a "));

    let mut e = Editor::new_headless();
    e.set_buffer_text("a\nb\nc\nd\n");
    e.execute_keys("dddddd\"1p..");
    assert_eq!(e.get_buffer_text(), "d\nc\nb\na\n");
}

/// Appending to a buffer sets its mode to the appended text's, and adds a
/// line (POSIX ex, buffers).
#[test]
fn test_append_to_a_buffer_takes_the_new_mode() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("one\ntwo three\n");
    e.execute_keys("\"ayyj\"Ayw");
    let a = e.get_register('a').unwrap();
    assert_eq!((a.text.as_str(), a.linewise), ("one\ntwo ", false));

    let mut e = Editor::new_headless();
    e.set_buffer_text("one two\nx\n");
    e.execute_keys("\"aywj\"Ayy");
    let a = e.get_register('a').unwrap();
    assert_eq!((a.text.as_str(), a.linewise), ("one \nx\n", true));
}

/// The text and cursor (line, column) after `keys`.
fn edit(text: &str, keys: &str) -> (String, (usize, usize)) {
    let mut e = Editor::new_headless();
    e.set_buffer_text(text);
    e.execute_keys(keys);
    let c = e.get_cursor();
    (e.get_buffer_text(), (c.line, c.column))
}

/// `~` goes on past the end of a line: "the next character after the
/// last non-<newline> on the line shall be the next character in the edit
/// buffer" (POSIX vi, Reverse Case).  The cursor stays on the line of
/// the last character changed; `u` undoes it all.
#[test]
fn test_reverse_case_crosses_lines() {
    assert_eq!(edit("ab\ncd\n", "l3~"), ("aB\nCD\n".into(), (2, 1)));
    assert_eq!(edit("ab\ncd\nef\n", "l2~"), ("aB\nCd\nef\n".into(), (2, 1)));
    // An empty line has no character to change; the buffer's end stops it.
    assert_eq!(edit("a\n\nbc\n", "9~"), ("A\n\nBC\n".into(), (3, 1)));
    assert_eq!(edit("ab\ncd\n", "l3~u").0, "ab\ncd\n");
    // An empty line has no current character: nothing changes.
    assert_eq!(edit("\nabc\n", "~"), ("\nabc\n".into(), (1, 0)));
}

/// The cursor after a character-mode put (POSIX vi, Put from Buffer
/// Following and Before): text from more than one line, or from a named
/// buffer, leaves it on the first character put; text of one line from
/// the unnamed buffer on the last.
#[test]
fn test_cursor_after_a_character_put() {
    assert_eq!(edit("ab cd\n", "yw$p"), ("ab cdab \n".into(), (1, 7)));
    assert_eq!(edit("ab cd\n", "\"ayw$\"ap"), ("ab cdab \n".into(), (1, 5)));
    assert_eq!(edit("ab cd\n", "yw$P"), ("ab cab d\n".into(), (1, 6)));
    assert_eq!(edit("ab cd\n", "\"ayw$\"aP"), ("ab cab d\n".into(), (1, 4)));
    // From more than one line: its first character.
    assert_eq!(edit("ab\ncd\n", "ld/d\rp"), ("adb\nc\n".into(), (1, 2)));
    assert_eq!(edit("ab\ncd\n", "ld/d\rP"), ("ab\ncd\n".into(), (1, 1)));
}

/// `.` repeats a command; it is not an `f`, `F`, `t` or `T` of its own,
/// so `;` still repeats the last one typed.
#[test]
fn test_dot_does_not_change_what_semicolon_repeats() {
    assert_eq!(edit("abcabcabc\n", "dfcfb0.;"), ("abc\n".into(), (1, 1)));
}
