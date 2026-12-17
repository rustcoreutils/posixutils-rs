//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! vi motions: the commands that had none (`W B E + - <CR> <space> ^N ^P
//! ^H ^J`), the motions operators lacked (`/ ? n N [[ ]] ; ,`), and the
//! boundaries `{ } [[ ]]` land on (POSIX vi).

use vi_rs::Editor;

fn run(text: &str, keys: &str) -> (String, usize, usize) {
    let mut e = Editor::new_headless();
    e.set_buffer_text(text);
    e.execute_keys(keys);
    let c = e.get_cursor();
    (e.get_buffer_text(), c.line, c.column)
}

fn at(text: &str, keys: &str) -> (usize, usize) {
    let (_, l, c) = run(text, keys);
    (l, c)
}

fn text(text: &str, keys: &str) -> String {
    run(text, keys).0
}

/// `B` at the start of a line goes back to the last bigword of a line
/// before it, over blank lines.
#[test]
fn test_bigword_back_from_a_line_start() {
    assert_eq!(at("a.b c.d\nx\n", "jB"), (1, 4));
    assert_eq!(at("a.b c.d\n\n  \nx\n", "GB"), (1, 4));
    assert_eq!(at("x\n", "B"), (1, 0));
}

/// `b`, `e`, `E` and `)` over multi-byte text land on character starts.
#[test]
fn test_word_motions_over_multibyte_text() {
    assert_eq!(at("\u{e9}t\u{e9} \u{e9}t\u{e9}\n", "$b"), (1, 6));
    assert_eq!(at("\u{e9}t\u{e9} \u{e9}t\u{e9}\n", "e"), (1, 3));
    assert_eq!(at("\u{e9}t\u{e9} \u{e9}t\u{e9}\n", "ee"), (1, 9));
    assert_eq!(at("\u{e9}t\u{e9} \u{e9}t\u{e9}\n", "EE"), (1, 9));
    assert_eq!(at("x\n\u{e9}\u{e9}\u{e9}\n", ")"), (2, 4));
}

#[test]
fn test_bigword_commands() {
    assert_eq!(at("a.b c.d e\n", "W"), (1, 4));
    assert_eq!(at("a.b c.d e\n", "$B"), (1, 4));
    assert_eq!(at("a.b c.d e\n", "$BB"), (1, 0));
    assert_eq!(at("a.b c.d e\n", "E"), (1, 2));
}

#[test]
fn test_line_motions() {
    let t = "a\n  b\n  c\n";
    assert_eq!(at(t, "+"), (2, 2));
    assert_eq!(at(t, "\r"), (2, 2));
    assert_eq!(at(t, "2+"), (3, 2));
    assert_eq!(at(t, "G-"), (2, 2));
    assert_eq!(at(t, "\x0e"), (2, 0), "^N is j");
    assert_eq!(at(t, "G\x10"), (2, 2), "^P is k");
    // (`\n` here is <CR>, as a map's right-hand side reads; a typed ^J is
    // the parser's, tested there.)
}

#[test]
fn test_line_motion_past_the_end_is_an_error() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("a\nb\n");
    e.execute_keys("5+");
    assert_eq!(e.get_cursor().line, 1);
    assert!(e.is_error_message());
}

#[test]
fn test_space_and_ctrl_h() {
    assert_eq!(at("abc\n", "  "), (1, 2));
    assert_eq!(at("abc\n", "$\x08"), (1, 1));
}

#[test]
fn test_operator_with_search_motions() {
    assert_eq!(text("ab cd ef\n", "d/ef\r"), "ef\n");
    assert_eq!(text("ab cd ef\n", "$d?cd\r"), "ab f\n");
    assert_eq!(text("x a x b\n", "/x\r1Gdn"), "x b\n");
    assert_eq!(text("a x b x c\n", "/x\r0dn"), "x b x c\n");
    assert_eq!(text("a x b x c\n", "/x\r$dN"), "a x b c\n");
    // With a line offset the region is whole lines.
    assert_eq!(text("a\nb\nc\nd\n", "d/c/-\r"), "c\nd\n");
    // `.` repeats the search motion.
    assert_eq!(text("a x b x c x\n", "d/x\r.."), "x\n");
}

#[test]
fn test_operator_with_find_repeat() {
    // f-type motions are inclusive.
    assert_eq!(text("a.b.c.d\n", "f.d;"), "ac.d\n");
    assert_eq!(text("a.b.c.d\n", "$F.d,"), "a.b.c.d\n");
    assert_eq!(text("a.b.c.d\n", "$F.0d,"), "b.c.d\n");
}

#[test]
fn test_operator_with_sections() {
    // POSIX vi `[[`: line-wise, through the boundary line.
    assert_eq!(text("a\nb\n{\nc\n", "d]]"), "c\n");
    assert_eq!(text("x\n{\nb\nc\n", "Gd[["), "x\n");
}

#[test]
fn test_paragraph_lands_on_the_blank_line() {
    let t = "a\nb\n\nc\n\n\nd\n";
    assert_eq!(at(t, "}"), (3, 0));
    assert_eq!(
        at(t, "}}"),
        (5, 0),
        "a run of blank lines starts the boundary"
    );
    assert_eq!(at(t, "G{"), (5, 0));
    assert_eq!(at(t, "G{{"), (3, 0));
    // Past the last boundary: the last character of the buffer.
    assert_eq!(at("a\nbc\n", "}"), (2, 1));
}

#[test]
fn test_delete_paragraph_is_line_wise_through_the_boundary() {
    // From a line start, d} takes whole lines up to and including the boundary
    // line.
    assert_eq!(text("a\nb\n\nc\n", "d}"), "c\n");
    // From mid-line, up to but not including the boundary's first
    // character -- so through the newline before it.
    assert_eq!(text("ab\nb\n\nc\n", "ld}"), "a\nc\n");
}

#[test]
fn test_paragraph_and_section_macros_follow_the_options() {
    let t = "a\n.PP\nb\n.XY\nc\n";
    assert_eq!(at(t, "}"), (2, 0));
    assert_eq!(at(t, ":set paragraphs=XY\r}"), (4, 0));
    let t = "a\n.SH\nb\n.QQ\nc\n";
    assert_eq!(at(t, "]]"), (2, 0));
    assert_eq!(at(t, ":set sections=QQ\r]]"), (4, 0));
    // A one-letter macro matches a pair ending in a space.
    assert_eq!(at("a\n.H\nb\n", "]]"), (2, 0));
}

#[test]
fn test_count_on_g_motion() {
    assert_eq!(text("a\nb\nc\nd\n", "d2G"), "c\nd\n");
}

#[test]
fn test_huge_count_does_not_panic() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("a\n");
    e.execute_keys("99999999999999999999999j");
    assert_eq!(e.get_cursor().line, 1);
}

#[test]
fn test_replace_with_newline() {
    // POSIX vi `r`: count characters become count new lines.
    assert_eq!(run("abcd\n", "lr\r"), ("a\ncd\n".to_string(), 2, 0));
    assert_eq!(run("abcd\n", "l2r\r"), ("a\n\nd\n".to_string(), 3, 0));
    assert_eq!(text("  abcd\n", ":set ai\r3lr\r"), "  a\n  cd\n");
    assert_eq!(text("abcd\n", "lr\ru"), "abcd\n");
}

#[test]
fn test_control_motions_as_operator_motions() {
    assert_eq!(text("a\nb\nc\n", "d\x0e"), "c\n", "d^N is dj");
    assert_eq!(text("a\nb\nc\n", "Gd\x10"), "a\n", "d^P is dk");
    assert_eq!(text("a\nb\nc\n", "d\r"), "c\n", "d<CR> is d+");
}

#[test]
fn test_count_before_scroll_is_not_left_for_the_next_command() {
    let t: String = (1..=100).map(|n| format!("{n}\n")).collect();
    // ^F takes the 2; the `x` after it deletes one character, not two.
    let mut e = Editor::new_headless();
    e.set_buffer_text("abc\n");
    e.execute_keys("2\x06x");
    assert_eq!(e.get_buffer_text(), "bc\n");
    // Two screens are further than one.
    let one = at(&t, "\x06").0;
    let two = at(&t, "2\x06").0;
    assert!(two > one, "2^F {two} vs ^F {one}");
}

#[test]
fn test_count_on_backward_boundary_from_mid_line() {
    // Each pass moves on: the cursor's own line counts only the first time.
    assert_eq!(at("a\n{\nb\n{ x\n", "G$2[["), (2, 0));
}

#[test]
fn test_empty_pattern_search_motion_goes_the_prompt_way() {
    // `?` with the last pattern searches backward, whatever `/` set.
    assert_eq!(text("foo a foo b foo\n", "/foo\r/\rhd?\r"), "foo a  foo\n");
}

#[test]
fn test_dot_repeats_an_offset_search_motion() {
    assert_eq!(text("a\nb\nx\nc\nd\nx\n", "d/x/-\r."), "x\n");
}

#[test]
fn test_count_on_dot_reaches_g() {
    assert_eq!(text("1\n2\n3\n4\n5\n", "jdGu1G3."), "4\n5\n");
}

#[test]
fn test_huge_counts_terminate() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("a x\nb x\n");
    e.execute_keys("/x\r");
    // `n` from off a match: the cycle starts at the first match.
    e.execute_keys("1G0");
    for keys in [
        "99999999999999999999\x04",
        "99999999999999999999\x06",
        "99999999999999999999\x05",
        "99999999999n",
        "99999999999999999999H",
        "99999999999999999999l",
        "99999999999999999999$",
        "99999999999999999999~",
        "99999999999999999999x",
    ] {
        e.execute_keys(keys);
    }
}

#[test]
fn test_erasing_the_search_prompt_leaves_it() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("a\n");
    // Backspace over `/`, then `x`: a command, not text for the prompt.
    e.execute_keys("ab\x1b/\x7fx");
    assert_eq!(e.get_buffer_text(), "a\n");
}

#[test]
fn test_operator_find_sets_last_find() {
    assert_eq!(at("ab,cd,ef\n", "dt,;"), (1, 2));
    assert_eq!(text("ab,cd,ef\n", "dt,ld;"), ",,ef\n");
}

#[test]
fn test_replace_with_del_is_del() {
    assert_eq!(text("ab\n", "r\x7f"), "\x7fb\n");
}

#[test]
fn test_count_on_n_wraps_around() {
    // Matches at (1,2) and (2,2): from the start, 3n is the first again.
    assert_eq!(at("a x\nb x\n", "/x\r1G03n"), (1, 2));
}

fn numbered(n: usize) -> String {
    (1..=n).map(|i| format!("{i}\n")).collect()
}

/// ^F and ^B move the display by `count` times (window - 2) lines, and the
/// cursor by the lines newly shown.
#[test]
fn test_page_forward_and_back_scroll_the_display() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys(":set window=10\r\x06");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (9, 9));
    e.execute_keys("2\x06");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (25, 25));
    e.execute_keys("\x02");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (17, 17));
    e.execute_keys("9\x02");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (1, 1));
}

/// With a window under 3, ^F shows the lines after the display: none of the
/// old lines remain, so the cursor goes to the first line shown.
#[test]
fn test_page_forward_with_a_small_window_shows_the_next_screen() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys(":set window=2\r\x06");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (24, 24));
}

/// ^F on the last line and ^B on the first are errors.
#[test]
fn test_paging_past_the_ends_is_an_error() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(3));
    e.execute_keys("G\x06");
    assert!(e.get_message().is_some(), "^F on the last line");
    e.execute_keys("1G\x02");
    assert!(e.get_message().is_some(), "^B on the first line");
}

/// ^D and ^U scroll the display with the cursor, and a count is kept for
/// the next ^D or ^U.
#[test]
fn test_scroll_forward_and_back_move_the_display() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys("5\x04");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (6, 6));
    e.execute_keys("\x04");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (11, 11));
    e.execute_keys("\x15");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (6, 6));
}

/// Keys typed ahead, or a map's, see the display where the cursor has
/// taken it, though nothing was drawn between them.
#[test]
fn test_keys_typed_ahead_see_where_the_display_is() {
    // 23 text rows: after G the display is lines 78 to 100.
    assert_eq!(at(&numbered(100), "GH").0, 78);
    assert_eq!(at(&numbered(100), "GM").0, 89);
    assert_eq!(at(&numbered(100), "GL").0, 100);
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys("G\x02");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (57, 79));
}

/// A display left below the end of a buffer that shrank is not paged from:
/// the cursor brings it back first.
#[test]
fn test_paging_after_the_buffer_shrinks_under_the_display() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys("\x06\x06");
    assert_eq!(e.get_top_line(), 43);
    e.execute_keys(":1,60d\r\x06");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (22, 22));
}

/// Lines that wrap fill the screen with fewer lines: `L` is the last line
/// that starts on it, and ^F leaves none unshown.
#[test]
fn test_paging_over_lines_that_wrap() {
    // Lines 1 to 5 take five rows each: lines 1 to 5 start on the screen.
    let long = format!("{}\n", "x".repeat(400));
    let text = long.repeat(5) + &numbered(20);
    assert_eq!(at(&text, "L").0, 5);
    let mut e = Editor::new_headless();
    e.set_buffer_text(&text);
    e.execute_keys("\x06");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (4, 4));
}

/// Top line and cursor line after `keys` on 100 numbered lines, 23 text
/// rows.
fn z(keys: &str) -> (usize, usize, Option<String>) {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys(keys);
    (
        e.get_top_line(),
        e.get_cursor().line,
        e.get_message().map(String::from),
    )
}

/// `[line]z<CR>`, `z.` and `z-` put the line at the top, the middle (as `M`
/// finds it) and the bottom of the display, and make it current.
#[test]
fn test_z_places_the_line() {
    assert_eq!((z("50z\r").0, z("50z\r").1), (50, 50));
    assert_eq!((z("50z.").0, z("50z.").1), (39, 50));
    assert_eq!(z("50z.M").1, 50);
    assert_eq!((z("50z-").0, z("50z-").1), (28, 50));
    assert_eq!((z("500z\r").0, z("500z\r").1), (100, 100));
    // No line: the current line.
    assert_eq!((z("50Gz\r").0, z("50Gz\r").1), (50, 50));
    // `+` with a line is <CR>.
    assert_eq!((z("50z+").0, z("50z+").1), (50, 50));
}

/// `z+` with no line shows the lines after the display; `z^` the lines
/// before it; past either end, an error.
#[test]
fn test_z_plus_and_caret_page() {
    assert_eq!((z("z+").0, z("z+").1), (24, 24));
    assert_eq!((z("50z\rz^").0, z("50z\rz^").1), (27, 49));
    assert!(z("z^").2.is_some(), "no lines before the display");
    assert!(z("Gz+").2.is_some(), "no lines after the display");
    // `[line]z^`: the screen before the one that ends with `line`.
    assert_eq!((z("50z^").0, z("50z^").1), (6, 28));
}

/// A count after `z` sets the window option; any other character after
/// `z` is an error.
#[test]
fn test_z_count_sets_the_window() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys("z5\r:set window?\r");
    assert!(
        e.get_message().is_some_and(|m| m.contains("window=5")),
        "{:?}",
        e.get_message()
    );
    assert!(z("zx").2.is_some());
}

/// Cursor and message after `keys` on `text`.
fn searched(text: &str, keys: &str) -> ((usize, usize), Option<String>) {
    let mut e = Editor::new_headless();
    e.set_buffer_text(text);
    e.execute_keys(keys);
    let c = e.get_cursor();
    ((c.line, c.column), e.get_message().map(String::from))
}

/// `/re1/;/re2/` searches for `re2` from the match of `re1`.
#[test]
fn test_search_chains_with_semicolons() {
    let text = "a\nb x\nc\nb\nx\n";
    assert_eq!(searched(text, "/b/;/x/\r").0, (2, 2));
    assert_eq!(searched(text, "/b/ ; /x/\r").0, (2, 2));
    assert_eq!(searched(text, "/c/;/b/;/x/\r").0, (5, 0));
}

/// A line offset after the search is an ex address offset: `+` and `-`
/// alone are one line, signs repeat, a bare number adds.
#[test]
fn test_search_line_offsets() {
    let text = "a\nb\nc\nd\ne\n";
    assert_eq!(searched(text, "/c/-\r").0, (2, 0));
    assert_eq!(searched(text, "/c/+\r").0, (4, 0));
    assert_eq!(searched(text, "/c/--\r").0, (1, 0));
    assert_eq!(searched(text, "/c/2\r").0, (5, 0));
    assert_eq!(searched(text, "/c/+1-1\r").0, (3, 0));
    assert_eq!(searched(text, "/c/ +1\r").0, (4, 0));
}

/// An offset off either end of the buffer, or anything but blanks after
/// the offset, is an error, and the cursor stays.
#[test]
fn test_search_line_errors() {
    let text = "a\nb\nc\nd\ne\n";
    for keys in ["/c/+5\r", "/c/-3\r", "/c/ junk\r", "/c/+1x\r", "/c/;x\r"] {
        let (at, msg) = searched(text, keys);
        assert_eq!(at, (1, 0), "{keys:?}");
        assert!(msg.is_some(), "{keys:?}");
    }
}

/// A `z` after the search is run where the search ends.
#[test]
fn test_search_then_z() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(100));
    e.execute_keys("/^50$/z\r");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (50, 50));
    e.execute_keys("1G/^60$/ z - \r");
    assert_eq!((e.get_top_line(), e.get_cursor().line), (38, 60));
}

/// `z+` and `z^` after a search page from the screen as the search left
/// it -- showing the match -- "as if the z command was executed after the
/// / command".
#[test]
fn test_search_then_z_pages_from_the_match() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&numbered(1000));
    e.execute_keys("/^500$/z+\r");
    assert!(e.get_top_line() > 500, "top {}", e.get_top_line());
    e.execute_keys("1G/^500$/z^\r");
    assert!(
        e.get_top_line() < 500 && e.get_top_line() > 400,
        "top {}",
        e.get_top_line()
    );
}

/// As a motion: an offset of zero is still an offset, so the region is
/// whole lines; a `z` is an error.
#[test]
fn test_search_offset_motions() {
    let text = "a\nb\nc\nd\n";
    assert_eq!(super::motions::text(text, "d/c/+0\r"), "d\n");
    assert_eq!(super::motions::text(text, "d/c/-\r"), "c\nd\n");
    let mut e = Editor::new_headless();
    e.set_buffer_text(text);
    e.execute_keys("d/c/z.\r");
    assert_eq!(e.get_buffer_text(), text);
    assert!(e.get_message().is_some());
}

/// A count on an operator's search counts matches, as `n` does, and `.`
/// repeats it, with its own count if given.
#[test]
fn test_search_motion_counts() {
    let text = "x foo foo foo foo\n";
    assert_eq!(super::motions::text(text, "2d/foo\r"), "foo foo foo\n");
    assert_eq!(super::motions::text(text, "d2/foo\r"), "foo foo foo\n");
    assert_eq!(super::motions::text(text, "d/foo\r."), "foo foo foo\n");
    assert_eq!(super::motions::text(text, "d/foo\r2."), "foo foo\n");
    // With an offset, the count picks the match the offset counts from.
    let lines = "a\nfoo\nb\nfoo\nc\n";
    assert_eq!(super::motions::text(lines, "2d/foo/+0\r"), "c\n");
}

/// `.` repeats the operator search it recorded, not a later one that
/// failed: no offset of that one.  The search is again, as `n`'s is, for
/// the last RE -- which the failed command's search did set.
#[test]
fn test_dot_repeats_its_own_search_motion() {
    let mut e = Editor::new_headless();
    e.set_buffer_text("x foo bar foo bar\n");
    e.execute_keys("d/foo\r");
    assert_eq!(e.get_buffer_text(), "foo bar foo bar\n");
    // Fails: the offset is past the buffer.  Nothing changes.
    e.execute_keys("d/bar/+999\r");
    assert_eq!(e.get_buffer_text(), "foo bar foo bar\n");
    e.execute_keys("l.");
    assert_eq!(e.get_buffer_text(), "fbar foo bar\n");
}

/// `j` and `k` keep the current column, a display column (POSIX vi, the
/// current column): through tabs, wide characters and shorter lines, and
/// at every line's end after `$`.
#[test]
fn test_j_and_k_keep_the_display_column() {
    let col = |text: &str, keys: &str| {
        let mut e = Editor::new_headless();
        e.set_buffer_text(text);
        e.execute_keys(keys);
        let c = e.get_cursor();
        (c.line, c.column)
    };
    // `b` shows at column 8, after the tab; so does `i`.
    assert_eq!(col("a\tb\nabcdefghijk\n", "2lj"), (2, 8));
    // On the tab itself: its last column, 7.
    assert_eq!(col("\tx\nabcdefghij\n", "j"), (2, 7));
    // A shorter line on the way does not lose the column.
    assert_eq!(col("abcdef\nab\nabcdef\n", "4ljj"), (3, 4));
    assert_eq!(col("abcdef\nab\nabcdef\n", "4lj"), (2, 1));
    // `$` holds to each line's end until a command sets the column.
    assert_eq!(col("abc\nabcdef\nab\n", "$j"), (2, 5));
    assert_eq!(col("abc\nabcdef\nab\n", "$jj"), (3, 1));
    assert_eq!(col("abcdef\nabcdef\n", "$hj"), (2, 4));
    // A control character shows as two columns (`^A`): `x` after it is
    // at 2, and the character is wherever either of its columns is.
    assert_eq!(col("\u{1}x\nabcd\n", "lj"), (2, 2));
    assert_eq!(col("\u{1}x\nabcd\n", "j"), (2, 1));
    assert_eq!(col("abcd\n\u{1}x\n", "lj"), (2, 0));
    assert_eq!(col("abcd\n\u{1}x\n", "2lj"), (2, 1));
    // A move by anything else -- a search, an ex command, `^^`, a tag --
    // sets the column where it leaves the cursor.
    let line = "aaaaaaaaaaaaaaaaaaaa foo\nbbbbbbbbbbbbbbbbbbbbbbbbbbb\n";
    assert_eq!(col(line, "jk/foo\rj"), (2, 21));
    assert_eq!(col(line, "5ljk:s/foo/fo/\rj"), (2, 0));
    assert_eq!(col(line, "5ljk:2\r:1\rj"), (2, 0));
    // Even where that leaves the cursor where it was: on an empty line,
    // `:2` sets the column to 0.
    let empty = "aaaaaaaaaaaaaaaaaaaaaa\n\nbbbbbbbbbbbbbbbbbbbbbbbb\n";
    assert_eq!(col(empty, "20lj:2\rj"), (3, 0));
    // A command that fails moves nothing and sets no column.
    assert_eq!(col(empty, "20lj/nomatch\rj"), (3, 20));
    assert_eq!(col(empty, "20lj\x1ej"), (3, 20));
    assert_eq!(col("ab\nabcdef\n", "$/nomatch\rj"), (2, 5));
    // `k` alike.
    assert_eq!(col("abcdefghijk\na\tb\n", "j2lk"), (1, 8));
    // `^E` keeps it too, when the cursor has to move down with the screen.
    let text = format!("abcdef\nab\n{}", "abcdef\n".repeat(60));
    assert_eq!(col(&text, "4l\x05"), (2, 1));
    assert_eq!(col(&text, "4l\x05\x05"), (3, 4));
}

/// `?` back from the end of a long line where a match begins at every
/// character: the last before the cursor is found in a few searches, not
/// one per match.
#[test]
fn test_backward_search_on_a_long_line() {
    let mut e = Editor::new_headless();
    e.set_buffer_text(&format!("{}\n", "ab".repeat(100_000)));
    let start = std::time::Instant::now();
    e.execute_keys("$?[a-z]*\r");
    assert!(start.elapsed() < std::time::Duration::from_secs(30));
    assert_eq!(e.get_cursor().column, 199_998);
    // `N` turns forward: the next match is the next character.
    e.execute_keys("N");
    assert_eq!(e.get_cursor().column, 199_999);
}

/// Sentence boundaries (POSIX vi): a paragraph boundary, the first
/// non-blank after one, and the first non-blank after `.`, `!` or `?`,
/// closing characters, and two spaces or the end of the line.  Columns
/// are bytes.
#[test]
fn test_sentence_boundaries() {
    // A multibyte character before: `b` is at byte 5.
    assert_eq!(at("\u{e9}.  b\n", ")"), (1, 5));
    // A tab is not two spaces.
    assert_eq!(at("a.\tb c.  d\n", ")"), (1, 9));
    // Closers between the mark and the spaces; the end of a line ends it.
    assert_eq!(at("a.)\"'  b\n", ")"), (1, 7));
    assert_eq!(at("a.\n  b\n", ")"), (2, 2));
    // A blank line, and a paragraphs macro line, are boundaries; then the
    // first non-blank after them.
    assert_eq!(at("a\n\n\n  b\n", ")"), (2, 0));
    assert_eq!(at("a\n\n\n  b\n", "))"), (4, 2));
    assert_eq!(at("a\n.PP\nb\n", ")"), (2, 0));
    assert_eq!(at("a\n.PP\nb\n", "))"), (3, 0));
    // Back, from the next line.
    assert_eq!(at("a.  b\nc\n", "j("), (1, 4));
    assert_eq!(at("a\n.PP\nb\n", "G("), (2, 0));
}
