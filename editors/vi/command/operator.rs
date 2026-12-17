//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Operator commands (d, c, y, >, <, !).
//!
//! Operators work on text ranges defined by motions or text objects.

use crate::buffer::{
    leading_blank_width, prev_char_boundary, render_indent, split_lines, Buffer, BufferMode,
    Position, Range,
};
use crate::error::{Result, ViError};
use crate::register::{RegisterContent, Registers};

/// Result of an operator execution.
#[derive(Debug)]
pub struct OperatorResult {
    /// Whether to enter insert mode after.
    pub enter_insert: bool,
    /// New cursor position.
    pub cursor: Position,
    /// Text that was operated on (for undo).
    pub affected_text: Option<String>,
}

impl OperatorResult {
    /// Create a simple result with just a cursor position.
    pub fn cursor(pos: Position) -> Self {
        Self {
            enter_insert: false,
            cursor: pos,
            affected_text: None,
        }
    }

    /// Set enter_insert flag.
    pub fn with_insert(mut self) -> Self {
        self.enter_insert = true;
        self
    }

    /// Set affected text.
    pub fn with_text(mut self, text: String) -> Self {
        self.affected_text = Some(text);
        self
    }
}

/// Delete operator (d).
pub fn delete(
    buffer: &mut Buffer,
    range: Range,
    registers: &mut Registers,
    register: Option<char>,
    numbered: bool,
) -> Result<OperatorResult> {
    let text = buffer.get_text(range);
    if text.is_empty() {
        return Ok(OperatorResult::cursor(buffer.cursor()));
    }

    let linewise = range.mode == BufferMode::Line;
    let content = RegisterContent::new(text.clone(), linewise);
    registers.store(register, content, numbered);

    // Perform the delete
    let cursor = if linewise {
        delete_lines(buffer, range)?
    } else {
        delete_chars(buffer, range)?
    };

    Ok(OperatorResult::cursor(cursor).with_text(text))
}

/// Change operator (c).
pub fn change(
    buffer: &mut Buffer,
    range: Range,
    registers: &mut Registers,
    register: Option<char>,
    numbered: bool,
) -> Result<OperatorResult> {
    let text = buffer.get_text(range);
    let linewise = range.mode == BufferMode::Line;
    let content = RegisterContent::new(text.clone(), linewise);
    registers.store(register, content, numbered);

    // Perform the delete and prepare for insert
    let cursor = if linewise {
        change_lines(buffer, range)?
    } else {
        delete_chars(buffer, range)?
    };

    Ok(OperatorResult::cursor(cursor).with_insert().with_text(text))
}

/// Yank operator (y).
pub fn yank(
    buffer: &Buffer,
    range: Range,
    registers: &mut Registers,
    register: Option<char>,
) -> Result<OperatorResult> {
    let text = buffer.get_text(range);
    if text.is_empty() {
        return Ok(OperatorResult::cursor(buffer.cursor()));
    }

    let linewise = range.mode == BufferMode::Line;
    let content = RegisterContent::new(text.clone(), linewise);
    registers.yank(register, content);

    // Yank doesn't move cursor (returns to start of range)
    let cursor = range.start;

    Ok(OperatorResult::cursor(cursor).with_text(text))
}

/// Shift lines `start..=end` by `columns` display columns, to the right
/// if `right`: the one shift, for ex and vi `<` and `>` alike.
///
/// POSIX ex `<` and `>`: "Only leading <blank> characters shall be deleted
/// or changed into other <blank> characters"; the new indent is rendered
/// with tabs where they fit.  An empty line is not changed, and a shift
/// left stops at column 0.  The lines go first into the unnamed buffer, in
/// line mode, as both commands require.
pub fn shift_lines(
    buffer: &mut Buffer,
    (start, end): (usize, usize),
    columns: usize,
    right: bool,
    tabstop: usize,
    registers: &mut Registers,
) -> Result<()> {
    let text: String = buffer
        .line_range(start, end)
        .flat_map(|l| [l.content(), "\n"])
        .collect();
    if !text.is_empty() {
        registers.set_unnamed(RegisterContent::new(text, true));
    }
    for line_num in start..=end {
        let Some(line) = buffer.line(line_num) else {
            continue;
        };
        let content = line.content();
        let (width, offset) = leading_blank_width(content, tabstop);
        if content.is_empty() || (!right && width == 0) {
            continue;
        }
        let new_width = if right {
            width.saturating_add(columns)
        } else {
            width.saturating_sub(columns)
        };
        let new_content = format!(
            "{}{}",
            render_indent(new_width, tabstop),
            &content[offset..]
        );
        buffer.replace_line(line_num, &new_content)?;
    }
    Ok(())
}

/// Shift right operator (>).
///
/// `shiftwidth` is the number of display columns to shift by, not a repeat
/// count: POSIX vi `>` shifts "one shiftwidth ... as described
/// by the ex > command".  The `count` prefix selects the *text region*
/// instead, which the caller has already resolved into `range`.
pub fn shift_right(
    buffer: &mut Buffer,
    range: Range,
    shiftwidth: usize,
    tabstop: usize,
    registers: &mut Registers,
) -> Result<OperatorResult> {
    let lines = (range.start_line(), range.end_line());
    shift_lines(buffer, lines, shiftwidth, true, tabstop, registers)?;
    buffer.set_line(lines.0);
    buffer.move_to_first_non_blank();
    Ok(OperatorResult::cursor(buffer.cursor()))
}

/// Shift left operator (<): as [`shift_right`], to the left.
pub fn shift_left(
    buffer: &mut Buffer,
    range: Range,
    shiftwidth: usize,
    tabstop: usize,
    registers: &mut Registers,
) -> Result<OperatorResult> {
    let lines = (range.start_line(), range.end_line());
    shift_lines(buffer, lines, shiftwidth, false, tabstop, registers)?;
    buffer.set_line(lines.0);
    buffer.move_to_first_non_blank();
    Ok(OperatorResult::cursor(buffer.cursor()))
}

/// Put text after cursor (p).
pub fn put_after(
    buffer: &mut Buffer,
    registers: &Registers,
    register: Option<char>,
    count: usize,
) -> Result<OperatorResult> {
    let reg_name = register.unwrap_or('"');
    let content = registers
        .get(reg_name)
        .ok_or(ViError::BufferEmpty(reg_name))?;

    let count = count.max(1);
    let cursor = if content.linewise {
        put_lines_after(buffer, &content.text, count)?
    } else {
        put_chars(buffer, &content.text, count, true, reg_name == '"')?
    };

    Ok(OperatorResult::cursor(cursor))
}

/// Put text before cursor (P).
pub fn put_before(
    buffer: &mut Buffer,
    registers: &Registers,
    register: Option<char>,
    count: usize,
) -> Result<OperatorResult> {
    let reg_name = register.unwrap_or('"');
    let content = registers
        .get(reg_name)
        .ok_or(ViError::BufferEmpty(reg_name))?;

    let count = count.max(1);
    let cursor = if content.linewise {
        put_lines_before(buffer, &content.text, count)?
    } else {
        put_chars(buffer, &content.text, count, false, reg_name == '"')?
    };

    Ok(OperatorResult::cursor(cursor))
}

// Helper functions

/// Delete lines in range.
fn delete_lines(buffer: &mut Buffer, range: Range) -> Result<Position> {
    let start = range.start_line().max(1);
    let end = range.end_line().min(buffer.line_count());

    buffer.delete_lines(start, end);

    // Position cursor at first non-blank of resulting line
    let new_line = start.min(buffer.line_count().max(1));
    buffer.set_line(new_line);
    buffer.move_to_first_non_blank();

    Ok(buffer.cursor())
}

/// Change lines - delete but leave one empty line for insert.
fn change_lines(buffer: &mut Buffer, range: Range) -> Result<Position> {
    let start = range.start_line().max(1);
    let end = range.end_line().min(buffer.line_count());

    // Delete lines but keep cursor line empty for insert
    if start == end {
        // Single line - clear it
        buffer.replace_line(start, "")?;
    } else {
        // Multiple lines - delete all but first, then clear first
        buffer.delete_lines(start + 1, end);
        buffer.replace_line(start, "")?;
    }

    buffer.set_line(start);
    buffer.set_column(0);

    Ok(buffer.cursor())
}

/// Delete characters in range.
fn delete_chars(buffer: &mut Buffer, range: Range) -> Result<Position> {
    buffer.delete_text(range);
    buffer.set_cursor(range.start);
    Ok(buffer.cursor())
}

/// The lines of `text`, `count` times over, to put in one splice.
fn repeated_lines(text: &str, count: usize) -> Result<Vec<crate::buffer::Line>> {
    let lines: Vec<&str> = split_lines(text).collect();
    crate::buffer::repeat::repeat_lines(&lines, count)
}

/// Put lines after current line.
fn put_lines_after(buffer: &mut Buffer, text: &str, count: usize) -> Result<Position> {
    let after_line = buffer.cursor().line;
    buffer.insert_lines_after(after_line, repeated_lines(text, count)?);

    // Move to first non-blank of first inserted line
    buffer.set_line(after_line + 1);
    buffer.move_to_first_non_blank();

    Ok(buffer.cursor())
}

/// Put lines before current line.
fn put_lines_before(buffer: &mut Buffer, text: &str, count: usize) -> Result<Position> {
    let before_line = buffer.cursor().line;
    let lines = repeated_lines(text, count)?;
    buffer.insert_lines_after(before_line.saturating_sub(1), lines);

    // Move to first non-blank of first inserted line
    buffer.set_line(before_line);
    buffer.move_to_first_non_blank();

    Ok(buffer.cursor())
}

/// Put `text`, `count` times as one insertion, after the cursor or
/// before it.  The cursor goes (POSIX vi, Put from Buffer Following and
/// Before) to the first character put when the text is from more than one
/// line or from a buffer with a name -- `unnamed` false -- and otherwise to
/// the last.
fn put_chars(
    buffer: &mut Buffer,
    text: &str,
    count: usize,
    after: bool,
    unnamed: bool,
) -> Result<Position> {
    let pos = buffer.cursor();
    let repeated = crate::buffer::repeat::repeat(text, count)?;
    if after {
        if let Some(line) = buffer.line(pos.line) {
            if !line.is_empty() {
                // Past the last character is a text-input position:
                // `set_column` would clamp it back onto that character, and
                // the text would go in before it.
                let at = line.next_char_offset(pos.column).unwrap_or(line.len());
                buffer.set_column_for_insert(at);
            }
        }
    }
    let start = buffer.cursor();
    buffer.insert_str(&repeated);
    let end = buffer.cursor();

    let (line, at) = if text.contains('\n') || !unnamed {
        (start.line, start.column)
    } else {
        let content = buffer.line(end.line).map_or("", |l| l.content());
        let last = prev_char_boundary(content, end.column).unwrap_or(end.column);
        (end.line, last)
    };
    // On a character: text put at a line's end that begins with a
    // <newline> starts past the last one.
    let content = buffer.line(line).map_or("", |l| l.content());
    let at = if at >= content.len() {
        prev_char_boundary(content, content.len()).unwrap_or(0)
    } else {
        at
    };
    buffer.set_cursor(Position::new(line, at));
    Ok(buffer.cursor())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_delete_lines() {
        let mut buf = Buffer::from_text("line1\nline2\nline3");
        let mut regs = Registers::new();

        let range = Range::lines(Position::new(1, 0), Position::new(2, 0));
        delete(&mut buf, range, &mut regs, None, true).unwrap();

        assert_eq!(buf.line_count(), 1);
        assert_eq!(buf.line(1).unwrap().content(), "line3");

        // Check register
        let content = regs.get('1').unwrap();
        assert!(content.linewise);
        assert!(content.text.contains("line1"));
    }

    #[test]
    fn test_delete_chars() {
        let mut buf = Buffer::from_text("hello world");
        let mut regs = Registers::new();

        // Range end is exclusive, so 0..5 deletes "hello"
        let range = Range::chars(Position::new(1, 0), Position::new(1, 5));
        delete(&mut buf, range, &mut regs, None, false).unwrap();

        assert_eq!(buf.line(1).unwrap().content(), " world");
    }

    #[test]
    fn test_yank() {
        let buf = Buffer::from_text("hello world");
        let mut regs = Registers::new();

        // Range end is exclusive, so 0..5 yanks "hello"
        let range = Range::chars(Position::new(1, 0), Position::new(1, 5));
        yank(&buf, range, &mut regs, Some('a')).unwrap();

        // Check both named and unnamed register
        assert_eq!(regs.get('a').unwrap().text, "hello");
        assert_eq!(regs.get_unnamed().unwrap().text, "hello");
    }

    #[test]
    fn test_shift_right() {
        let mut buf = Buffer::from_text("hello\nworld");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(2, 0));

        // One shiftwidth of 8 columns, tabstop 8 -> exactly one tab.
        shift_right(&mut buf, range, 8, 8, &mut regs).unwrap();

        assert_eq!(buf.line(1).unwrap().content(), "\thello");
        assert_eq!(buf.line(2).unwrap().content(), "\tworld");
    }

    #[test]
    fn test_shift_left() {
        let mut buf = Buffer::from_text("\thello\n\tworld");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(2, 0));

        shift_left(&mut buf, range, 8, 8, &mut regs).unwrap();

        assert_eq!(buf.line(1).unwrap().content(), "hello");
        assert_eq!(buf.line(2).unwrap().content(), "world");
    }

    // Shiftwidth is a column count, not a repeat count, and it is
    // independent of tabstop; sw=4 with ts=8 tells them apart in both
    // directions.
    #[test]
    fn test_shift_right_shiftwidth_differs_from_tabstop() {
        let mut buf = Buffer::from_text("hello");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(1, 0));

        // 0 + 4 = 4 columns; below the tabstop, so four spaces and no tab.
        shift_right(&mut buf, range, 4, 8, &mut regs).unwrap();
        assert_eq!(buf.line(1).unwrap().content(), "    hello");

        // 4 + 4 = 8 columns; now exactly one tabstop.
        let range = Range::lines(Position::new(1, 0), Position::new(1, 0));
        shift_right(&mut buf, range, 4, 8, &mut regs).unwrap();
        assert_eq!(buf.line(1).unwrap().content(), "\thello");
    }

    #[test]
    fn test_shift_left_shiftwidth_differs_from_tabstop() {
        // One tab is 8 columns; removing a 4-column shiftwidth leaves 4.
        let mut buf = Buffer::from_text("\thello");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(1, 0));

        shift_left(&mut buf, range, 4, 8, &mut regs).unwrap();
        assert_eq!(buf.line(1).unwrap().content(), "    hello");
    }

    // Shifting left past column 0 clamps; only leading blanks may be removed.
    #[test]
    fn test_shift_left_clamps_at_column_zero() {
        let mut buf = Buffer::from_text("  hello");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(1, 0));

        shift_left(&mut buf, range, 8, 8, &mut regs).unwrap();
        assert_eq!(buf.line(1).unwrap().content(), "hello");
    }

    // "Empty lines shall not be changed".
    #[test]
    fn test_shift_right_leaves_empty_lines_alone() {
        let mut buf = Buffer::from_text("hello\n\nworld");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(3, 0));

        shift_right(&mut buf, range, 8, 8, &mut regs).unwrap();

        assert_eq!(buf.line(1).unwrap().content(), "\thello");
        assert_eq!(buf.line(2).unwrap().content(), "");
        assert_eq!(buf.line(3).unwrap().content(), "\tworld");
    }

    // The unshifted lines go to the unnamed buffer in line mode.
    #[test]
    fn test_shift_saves_unshifted_lines_to_unnamed_buffer() {
        let mut buf = Buffer::from_text("hello\nworld");
        let mut regs = Registers::new();
        let range = Range::lines(Position::new(1, 0), Position::new(2, 0));

        shift_right(&mut buf, range, 8, 8, &mut regs).unwrap();

        let unnamed = regs
            .get_unnamed()
            .expect("shift must set the unnamed buffer");
        assert_eq!(unnamed.text, "hello\nworld\n");
        assert!(unnamed.linewise, "the unnamed buffer must be line mode");
    }

    #[test]
    fn test_put_after_lines() {
        let mut buf = Buffer::from_text("line1\nline2");
        let mut regs = Registers::new();
        regs.set_unnamed(RegisterContent::lines("new\n".to_string()));

        put_after(&mut buf, &regs, None, 1).unwrap();

        assert_eq!(buf.line_count(), 3);
        assert_eq!(buf.line(2).unwrap().content(), "new");
    }

    #[test]
    fn test_put_after_chars() {
        let mut buf = Buffer::from_text("hello");
        buf.set_column(0);
        let mut regs = Registers::new();
        regs.set_unnamed(RegisterContent::chars("X".to_string()));

        put_after(&mut buf, &regs, None, 1).unwrap();

        assert_eq!(buf.line(1).unwrap().content(), "hXello");
    }

    #[test]
    fn test_change_lines() {
        let mut buf = Buffer::from_text("line1\nline2\nline3");
        let mut regs = Registers::new();

        let range = Range::lines(Position::new(1, 0), Position::new(2, 0));
        let result = change(&mut buf, range, &mut regs, None, false).unwrap();

        assert!(result.enter_insert);
        assert_eq!(buf.line_count(), 2);
        assert_eq!(buf.line(1).unwrap().content(), "");
    }
}
