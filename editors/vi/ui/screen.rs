//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Which part of the buffer the screen shows, and how a line is laid out
//! in rows.
//!
//! A line longer than the screen is wide wraps onto further rows.  Every
//! question about that -- how many rows a line takes, which row and column
//! a character lands on, what the rows show -- is answered by one walk over
//! the line ([`Screen::cells`]), and each stops as soon as it has its
//! answer, so drawing costs the rows shown, not the length of the line.
//!
//! Where a row starts depends on every character before it, so on a long
//! line the walk would cost the distance from its start each time.  The
//! screen keeps where the rows of one long line start, worked out once for
//! each state of the buffer ([`RowStarts`]); a walk begins at the nearest
//! row start before what it wants.

use super::display::{char_width, push_glyph};
use super::terminal::TerminalSize;
use crate::buffer::{Buffer, Position};
use std::cell::RefCell;

/// A line to lay out: its text and, for a line of the buffer, which line of
/// which state of the buffer it is, so what is worked out about it can be
/// kept until the buffer changes.
#[derive(Debug, Clone, Copy)]
pub struct Text<'a> {
    content: &'a str,
    /// The buffer's stamp and the line's number.
    key: Option<(u64, usize)>,
}

impl<'a> Text<'a> {
    /// Line `n` of `buffer`; past its end, an empty line.
    pub fn of(buffer: &'a Buffer, n: usize) -> Self {
        Self {
            content: buffer.line(n).map_or("", |l| l.content()),
            key: Some((buffer.stamp(), n)),
        }
    }
}

impl<'a> From<&'a str> for Text<'a> {
    fn from(content: &'a str) -> Self {
        Self { content, key: None }
    }
}

/// A line this long or longer has its row starts kept.
const LONG: usize = 8192;
/// Kept row starts are at least this many bytes apart: a walk from one
/// goes no further than this and a row to reach what it wants.
const SPACING: usize = 4096;

/// Where rows of one long line start.
#[derive(Debug)]
struct RowStarts {
    /// Buffer stamp, line number, columns and tab stop it was worked out for.
    key: (u64, usize, usize, usize),
    /// Row starts as (byte, row), in order, the first (0, 0).
    starts: Vec<(usize, usize)>,
    /// The rows the line takes.
    rows: usize,
}

/// Which part of the buffer the screen shows.
pub struct Screen {
    /// Terminal size.
    size: TerminalSize,
    /// First line of buffer shown on screen (1-indexed).
    top_line: usize,
    /// The row of `top_line` the screen starts at (0-indexed): a line taller
    /// than the screen is shown from part way down.
    top_line_offset: usize,
    /// Tab stop width.
    tabstop: usize,
    /// Where the rows of the last long line asked about start.
    row_starts: RefCell<Option<RowStarts>>,
}

/// One character of a line, where it lands: its row and column (from 0),
/// its byte offset in the line, and its width in columns.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Cell {
    row: usize,
    col: usize,
    byte: usize,
    ch: char,
    width: usize,
}

impl Screen {
    /// Create a new screen.
    pub fn new(size: TerminalSize) -> Self {
        Self {
            size,
            top_line: 1,
            top_line_offset: 0,
            tabstop: 8,
            row_starts: RefCell::new(None),
        }
    }

    /// Get the terminal size.
    pub fn size(&self) -> TerminalSize {
        self.size
    }

    /// Take the terminal's new size.
    pub fn resize(&mut self, size: TerminalSize) {
        self.size = size;
    }

    /// Get the top line number (1-indexed).
    pub fn top_line(&self) -> usize {
        self.top_line
    }

    /// Get the row of the top line the screen starts at (0-indexed).
    pub fn top_line_offset(&self) -> usize {
        self.top_line_offset
    }

    /// Show the screen from the start of line `line`.
    pub fn set_top_line(&mut self, line: usize) {
        self.top_line = line.max(1);
        self.top_line_offset = 0;
    }

    /// Get number of text rows (excluding status line).
    pub fn text_rows(&self) -> usize {
        self.size.rows.saturating_sub(1) as usize
    }

    /// Set tab stop width.
    pub fn set_tabstop(&mut self, tabstop: usize) {
        self.tabstop = tabstop.max(1);
    }

    /// The characters of `line` from byte `byte`, the start of row `row`,
    /// laid out in rows `cols` wide: the one rule for wrapping.  A character
    /// goes on the next row when it does not fit in what is left of this
    /// one, unless the row is empty (a glyph wider than the screen has a row
    /// to itself).
    fn cells<'a>(
        &self,
        line: &'a str,
        cols: usize,
        (byte, row): (usize, usize),
    ) -> impl Iterator<Item = Cell> + 'a {
        let tabstop = self.tabstop;
        let cols = cols.max(1);
        let (mut row, mut col) = (row, 0);
        line[byte..].char_indices().map(move |(at, ch)| {
            let mut width = char_width(ch, col, tabstop);
            if col > 0 && col + width > cols {
                row += 1;
                col = 0;
                width = char_width(ch, col, tabstop);
            }
            let cell = Cell {
                row,
                col,
                byte: byte + at,
                ch,
                width,
            };
            col += width;
            cell
        })
    }

    /// The row start of `text`, `cols` wide, nearest before what is wanted:
    /// the last kept one for which `before` holds, or the line's start.
    fn start(
        &self,
        text: Text<'_>,
        cols: usize,
        before: impl Fn(&(usize, usize)) -> bool,
    ) -> (usize, usize) {
        self.with_row_starts(text, cols, |r| {
            r.starts[r.starts.partition_point(before).saturating_sub(1)]
        })
        .unwrap_or((0, 0))
    }

    /// `f` of the kept row starts of `text`, `cols` wide, worked out now
    /// if they are not kept yet; `None` for a line that is not a long line
    /// of the buffer.
    fn with_row_starts<R>(
        &self,
        text: Text<'_>,
        cols: usize,
        f: impl FnOnce(&RowStarts) -> R,
    ) -> Option<R> {
        let (stamp, n) = text.key?;
        if text.content.len() < LONG {
            return None;
        }
        let key = (stamp, n, cols.max(1), self.tabstop);
        let mut kept = self.row_starts.borrow_mut();
        if kept.as_ref().is_none_or(|r| r.key != key) {
            let mut starts = vec![(0, 0)];
            let mut rows = 1;
            for cell in self.cells(text.content, cols, (0, 0)) {
                if cell.col == 0 && cell.byte >= starts[starts.len() - 1].0 + SPACING {
                    starts.push((cell.byte, cell.row));
                }
                rows = cell.row + 1;
            }
            *kept = Some(RowStarts { key, starts, rows });
        }
        kept.as_ref().map(f)
    }

    /// The number of rows a line takes, `cols` wide -- or `cap`, if it
    /// takes at least that many: counting stops there.
    pub fn rows<'a>(&self, text: impl Into<Text<'a>>, cols: usize, cap: usize) -> usize {
        let text = text.into();
        // Many rows of a long line: from what is kept, not a long walk.
        if cap > SPACING {
            if let Some(rows) = self.with_row_starts(text, cols, |r| r.rows) {
                return rows.min(cap);
            }
        }
        let mut rows = 1;
        for cell in self.cells(text.content, cols, (0, 0)) {
            rows = cell.row + 1;
            if rows >= cap {
                return cap;
            }
        }
        rows
    }

    /// The current column (POSIX vi) the character at byte `byte` of
    /// `line` gives: the last display column any portion of it occupies,
    /// on a line of infinite width.  An empty line, or a byte past its
    /// end, gives the last character's (0 for none).
    pub fn column_of(&self, line: &str, byte: usize) -> usize {
        let mut last = 0;
        for cell in self.cells(line, usize::MAX, (0, 0)) {
            last = cell.col + cell.width.max(1) - 1;
            if cell.byte >= byte {
                break;
            }
        }
        last
    }

    /// The character the current column `column` puts the cursor on in
    /// `line`: the one displayed in that column, or the last if the line
    /// ends before it (POSIX vi, the display cursor column).  Its byte
    /// offset; 0 for an empty line.
    pub fn byte_at_column(&self, line: &str, column: usize) -> usize {
        let mut at = 0;
        for cell in self.cells(line, usize::MAX, (0, 0)) {
            at = cell.byte;
            if cell.col + cell.width.max(1) > column {
                break;
            }
        }
        at
    }

    /// Where byte offset `byte` of a line lands, `cols` wide: its row and
    /// column.  Past the last character, the place after it -- the start of
    /// the next row if the last row is full.
    pub fn place<'a>(&self, text: impl Into<Text<'a>>, cols: usize, byte: usize) -> (usize, usize) {
        let text = text.into();
        let from = self.start(text, cols, |&(b, _)| b <= byte);
        let mut end = (from.1, 0);
        for cell in self.cells(text.content, cols, from) {
            if cell.byte >= byte {
                return (cell.row, cell.col);
            }
            end = (cell.row, cell.col + cell.width);
        }
        if end.1 >= cols.max(1) {
            (end.0 + 1, 0)
        } else {
            end
        }
    }

    /// Rows `skip..skip + take` of a line, `cols` wide, as drawn: tabs as
    /// spaces, controls in caret notation.  An empty line is one empty row.
    pub fn draw<'a>(
        &self,
        text: impl Into<Text<'a>>,
        cols: usize,
        skip: usize,
        take: usize,
    ) -> Vec<String> {
        let text = text.into();
        let mut rows: Vec<String> = Vec::new();
        if skip == 0 && take > 0 {
            rows.push(String::new());
        }
        let from = self.start(text, cols, |&(_, r)| r <= skip);
        for cell in self.cells(text.content, cols, from) {
            if cell.row < skip {
                continue;
            }
            let at = cell.row - skip;
            if at >= take {
                break;
            }
            while rows.len() <= at {
                rows.push(String::new());
            }
            push_glyph(&mut rows[at], cell.ch, cell.col, self.tabstop);
        }
        rows
    }

    /// The last line that starts on the screen when it shows from row
    /// `offset` of line `top`, lines laid out `cols` wide.  A line that
    /// starts on the last row counts, though it goes on below.
    pub fn bottom_from(&self, buffer: &Buffer, top: usize, offset: usize, cols: usize) -> usize {
        let rows = self.text_rows().max(1);
        let last = buffer.line_count().max(1);
        let top = top.clamp(1, last);
        let text = |n: usize| Text::of(buffer, n);
        let mut used = self
            .rows(text(top), cols, rows + offset)
            .saturating_sub(offset);
        let mut bottom = top;
        while used < rows && bottom < last {
            bottom += 1;
            used += self.rows(text(bottom), cols, rows);
        }
        bottom
    }

    /// The last line that starts on the screen as it stands.
    pub fn bottom_line(&self, buffer: &Buffer, cols: usize) -> usize {
        self.bottom_from(buffer, self.top_line, self.top_line_offset, cols)
    }

    /// The highest top line from which line `line` is still whole on the
    /// screen: lines before it fill what rows it leaves.
    pub fn top_ending_with(&self, buffer: &Buffer, line: usize, cols: usize) -> usize {
        let rows = self.text_rows().max(1);
        let own = self.rows(Text::of(buffer, line), cols, rows);
        self.top_above(buffer, line, rows - own, cols)
    }

    /// The top line that puts as many whole lines before line `line` as
    /// fit in `above` rows.
    pub fn top_above(&self, buffer: &Buffer, line: usize, above: usize, cols: usize) -> usize {
        let mut used = 0;
        let mut top = line.max(1);
        while top > 1 {
            let r = self.rows(Text::of(buffer, top - 1), cols, above + 1);
            if used + r > above {
                break;
            }
            used += r;
            top -= 1;
        }
        top
    }

    /// Scroll so the cursor at `pos` shows, lines laid out `cols` wide.
    ///
    /// A cursor above the screen starts it: its line from the top, or, if
    /// that line is taller than the screen, from the cursor's row.  A cursor
    /// below the screen ends it, on the last row.  Rows are counted only as
    /// far as a screenful, so the cost is the screen, not the lines.
    pub fn scroll_to(&mut self, buffer: &Buffer, pos: Position, cols: usize) {
        let rows = self.text_rows();
        if rows == 0 || cols == 0 {
            return;
        }
        let text = |n: usize| Text::of(buffer, n);
        let (cursor_row, _) = self.place(text(pos.line), cols, pos.column);

        if pos.line < self.top_line
            || (pos.line == self.top_line && cursor_row < self.top_line_offset)
        {
            self.top_line = pos.line.max(1);
            self.top_line_offset = if cursor_row < rows { 0 } else { cursor_row };
            return;
        }

        // The cursor's row on the screen as it stands.
        let mut above = 0;
        let mut n = self.top_line;
        while n < pos.line && above < rows {
            // The top line's rows from its offset on, counted far enough.
            let skip = if n == self.top_line {
                self.top_line_offset
            } else {
                0
            };
            let r = self.rows(text(n), cols, rows.saturating_add(skip) + 1);
            above += r.saturating_sub(skip);
            n += 1;
        }
        let at = if pos.line == self.top_line {
            cursor_row - self.top_line_offset
        } else {
            above + cursor_row
        };
        if n == pos.line && at < rows {
            return;
        }

        // Below the screen: the cursor's row is the last.
        let mut need = cursor_row + 1;
        if need >= rows {
            self.top_line = pos.line.max(1);
            self.top_line_offset = need - rows;
            return;
        }
        let mut top = pos.line;
        let mut offset = 0;
        while need < rows && top > 1 {
            let prev = top - 1;
            let r = self.rows(text(prev), cols, rows + 1);
            top = prev;
            if need + r <= rows {
                need += r;
            } else {
                // Only the end of this line shows.
                offset = self.rows(text(prev), cols, usize::MAX) - (rows - need);
                break;
            }
        }
        self.top_line = top.max(1);
        self.top_line_offset = offset;
    }
}

impl Default for Screen {
    fn default() -> Self {
        Self::new(TerminalSize::default())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn screen(rows: u16, cols: u16) -> Screen {
        Screen::new(TerminalSize { rows, cols })
    }

    #[test]
    fn test_draw_short_and_empty_lines() {
        let s = screen(24, 80);
        assert_eq!(s.draw("hello", 80, 0, 5), ["hello"]);
        assert_eq!(s.draw("", 80, 0, 5), [""]);
        assert_eq!(s.draw("a\tb", 80, 0, 5), ["a       b"]);
    }

    #[test]
    fn test_draw_wraps_and_takes_only_the_rows_asked() {
        let s = screen(24, 10);
        let line = "this is a very long line that should wrap";
        assert_eq!(s.draw(line, 10, 0, 2), ["this is a ", "very long "]);
        assert_eq!(s.draw(line, 10, 1, 1), ["very long "]);
        assert_eq!(s.rows(line, 10, usize::MAX), 5);
        assert_eq!(s.rows(line, 10, 3), 3);
    }

    #[test]
    fn test_a_glyph_that_does_not_fit_goes_to_the_next_row() {
        let s = screen(24, 10);
        // ^A takes two columns: it does not fit in the last one.
        let line = "abcdefghi\x01";
        assert_eq!(s.draw(line, 10, 0, 5), ["abcdefghi", "^A"]);
        assert_eq!(s.place(line, 10, 9), (1, 0));
        // A tab at a row's start is a full tab stop.
        assert_eq!(s.draw("ab\tcd\tef", 10, 0, 5), ["ab      cd", "        ef"]);
    }

    #[test]
    fn test_place_of_characters_and_the_end() {
        let s = screen(24, 4);
        assert_eq!(s.place("a\tb", 80, 2), (0, 8));
        assert_eq!(s.place("abcdef", 4, 5), (1, 1));
        // After a full last row: the start of the next.
        assert_eq!(s.place("abcd", 4, 4), (1, 0));
        assert_eq!(s.place("", 4, 0), (0, 0));
    }

    fn numbered(n: usize) -> Buffer {
        let text: String = (1..=n).map(|i| format!("Line {i}\n")).collect();
        Buffer::from_text(&text)
    }

    #[test]
    fn test_scroll_to_follows_the_cursor() {
        // 9 text rows.
        let mut s = screen(10, 80);
        let b = numbered(100);
        s.scroll_to(&b, Position::new(5, 0), 80);
        assert_eq!(s.top_line(), 1);
        s.scroll_to(&b, Position::new(15, 0), 80);
        assert_eq!(s.top_line(), 7);
        s.scroll_to(&b, Position::new(3, 0), 80);
        assert_eq!(s.top_line(), 3);
    }

    #[test]
    fn test_scroll_to_a_cursor_deep_in_a_tall_line() {
        // 4 text rows, 10 columns: the line takes 100 rows.
        let mut s = screen(5, 10);
        let b = Buffer::from_text(&format!("x\n{}\n", "a".repeat(1000)));
        s.scroll_to(&b, Position::new(2, 555), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (2, 52));
        // Back up the line, above the screen: the cursor's row starts it.
        s.scroll_to(&b, Position::new(2, 105), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (2, 10));
        // Near its start: the line from its start.
        s.scroll_to(&b, Position::new(2, 5), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (2, 0));
    }

    #[test]
    fn test_scroll_to_shows_the_end_of_a_tall_line_above() {
        // 4 text rows; line 1 takes 10 rows, the cursor is on line 2.
        let mut s = screen(5, 10);
        let b = Buffer::from_text(&format!("{}\ny\n", "a".repeat(100)));
        s.scroll_to(&b, Position::new(2, 0), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (1, 7));
    }

    /// What is worked out from kept row starts is what a walk from the
    /// line's start gives, and an edit of the line is not answered from
    /// starts kept for the text before it.
    #[test]
    fn test_kept_row_starts_agree_with_a_walk_from_the_start() {
        let s = screen(24, 13);
        let piece = "ab\tc\u{1}\u{4e2d}d \u{e9}xyz\t";
        let line = piece.repeat(4000);
        let mut b = Buffer::from_text(&format!("{line}\n"));
        let keyed = Text::of(&b, 1);
        let rows = s.rows(line.as_str(), 13, usize::MAX);
        assert_eq!(s.rows(keyed, 13, usize::MAX), rows);
        let bytes: Vec<usize> = line.char_indices().map(|(i, _)| i).step_by(997).collect();
        for &at in bytes.iter().chain([line.len()].iter()) {
            assert_eq!(
                s.place(keyed, 13, at),
                s.place(line.as_str(), 13, at),
                "byte {at}"
            );
        }
        for skip in (0..rows).step_by(331) {
            assert_eq!(
                s.draw(keyed, 13, skip, 5),
                s.draw(line.as_str(), 13, skip, 5),
                "row {skip}"
            );
        }
        // An edit: the first character goes, and every row after moves.
        b.set_cursor(Position::new(1, 0));
        b.delete_char();
        let edited = &line[1..];
        let at = edited.len() / 2;
        let at = (at..).find(|&i| edited.is_char_boundary(i)).unwrap();
        assert_eq!(s.place(Text::of(&b, 1), 13, at), s.place(edited, 13, at));
    }

    /// `rows` stops at `cap` whether it walks the line or answers from the
    /// kept row starts: a cap past their spacing is still a cap.
    #[test]
    fn test_rows_never_exceed_the_cap() {
        let s = screen(24, 2);
        let line = "x".repeat(LONG * 2);
        let b = Buffer::from_text(&format!("{line}\n"));
        let cap = SPACING + 1;
        assert_eq!(s.rows(Text::of(&b, 1), 2, cap), cap);
        assert_eq!(s.rows(line.as_str(), 2, cap), cap);
        assert_eq!(s.rows(Text::of(&b, 1), 2, usize::MAX), LONG);
    }

    /// Leaving a tall line shown from part way down for the line after it
    /// shows that line: the rows left of the tall line are counted whole.
    #[test]
    fn test_scroll_to_the_line_after_a_tall_line_shown_part_way() {
        // 4 text rows, 10 columns: line 2 takes 100 rows.
        let mut s = screen(5, 10);
        let b = Buffer::from_text(&format!("x\n{}\ny\n", "a".repeat(1000)));
        s.scroll_to(&b, Position::new(2, 555), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (2, 52));
        s.scroll_to(&b, Position::new(3, 0), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (2, 97));
        let mut s = screen(5, 10);
        s.scroll_to(&b, Position::new(2, 25), 10);
        s.scroll_to(&b, Position::new(3, 0), 10);
        assert_eq!((s.top_line(), s.top_line_offset()), (2, 97));
    }
}
