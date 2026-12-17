//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Text object definitions (word, bigword, sentence, paragraph, section).

use crate::buffer::{Buffer, Position};

/// Check if a character is a word character (alphanumeric or underscore).
pub fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

/// Check if a character is a blank (space or tab).
pub fn is_blank(c: char) -> bool {
    c == ' ' || c == '\t'
}

/// Check if a character is punctuation (non-blank, non-word).
pub fn is_punct(c: char) -> bool {
    !is_blank(c) && !is_word_char(c) && c != '\n'
}

/// Whether a character is of the same kind as `c`, for runs of it: word
/// characters with word characters, punctuation with punctuation.  A blank
/// is of no kind.
fn same_kind(c: char) -> impl Fn(char) -> bool {
    move |d| {
        if is_word_char(c) {
            is_word_char(d)
        } else if is_punct(c) {
            is_punct(d)
        } else {
            false
        }
    }
}

/// The byte offset where the run of `same` characters that ends with the one
/// at `at` starts.  Scans back from `at` only as far as the run goes.
fn run_start(content: &str, at: usize, same: impl Fn(char) -> bool) -> usize {
    let mut start = at;
    for (b, c) in content[..at].char_indices().rev() {
        if !same(c) {
            break;
        }
        start = b;
    }
    start
}

/// The byte offset of the last character of the run of `same` characters
/// that starts with the one at `at`.  Scans on from `at` only as far as the
/// run goes.
fn run_end(content: &str, at: usize, same: impl Fn(char) -> bool) -> usize {
    let mut end = at;
    for (b, c) in content[at..].char_indices().skip(1) {
        if !same(c) {
            break;
        }
        end = at + b;
    }
    end
}

/// The last non-blank character before byte offset `end`: its offset and
/// itself.
fn last_non_blank(content: &str, end: usize) -> Option<(usize, char)> {
    content[..end]
        .char_indices()
        .rev()
        .find(|&(_, c)| !is_blank(c))
}

/// The first non-blank character at or after byte offset `from`.
fn first_non_blank(content: &str, from: usize) -> Option<(usize, char)> {
    content[from..]
        .char_indices()
        .find(|&(_, c)| !is_blank(c))
        .map(|(b, c)| (from + b, c))
}

/// Find the start of the current word.
pub fn word_start(buffer: &Buffer, pos: Position) -> Position {
    let Some(line) = buffer.line(pos.line) else {
        return pos;
    };
    let content = line.content();
    match content.get(pos.column..).and_then(|s| s.chars().next()) {
        Some(c) if !is_blank(c) => {
            Position::new(pos.line, run_start(content, pos.column, same_kind(c)))
        }
        _ => pos,
    }
}

/// Find the end of the current word.
pub fn word_end(buffer: &Buffer, pos: Position) -> Position {
    let line = match buffer.line(pos.line) {
        Some(l) => l,
        None => return pos,
    };

    if line.is_empty() {
        return pos;
    }

    let content = line.content();
    // `len() - 1` is inside the final character whenever it is multi-byte;
    // `last_char_offset` is the boundary-correct equivalent.
    let start_col = pos.column.min(line.last_char_offset());

    let current_char = content[start_col..].chars().next().unwrap_or(' ');
    let is_current_word = is_word_char(current_char);
    let is_current_punct = is_punct(current_char);

    let mut result = start_col;

    for (byte_idx, c) in content[start_col..].char_indices() {
        let actual_idx = start_col + byte_idx;
        if is_current_word {
            if !is_word_char(c) {
                break;
            }
        } else if is_current_punct {
            if !is_punct(c) {
                break;
            }
        } else {
            // On blank, find next word
            if !is_blank(c) {
                result = actual_idx;
                break;
            }
        }
        result = actual_idx;
    }

    Position::new(pos.line, result)
}

/// Find the start of the next word.
pub fn next_word_start(buffer: &Buffer, pos: Position) -> Option<Position> {
    let mut line_num = pos.line;
    let mut col = pos.column;

    while line_num <= buffer.line_count() {
        let line = buffer.line(line_num)?;
        let content = line.content();

        if line_num == pos.line {
            // Skip current word/punct/blanks
            let mut in_initial = true;
            let start_char = content[col.min(line.last_char_offset())..].chars().next();
            let initial_word = start_char.map(is_word_char).unwrap_or(false);
            let initial_punct = start_char.map(is_punct).unwrap_or(false);

            for (byte_idx, c) in content[col..].char_indices() {
                let actual_idx = col + byte_idx;

                if in_initial {
                    if (initial_word && !is_word_char(c)) || (initial_punct && !is_punct(c)) {
                        in_initial = false;
                    } else if !initial_word && !initial_punct && !is_blank(c) {
                        return Some(Position::new(line_num, actual_idx));
                    }
                }

                if !in_initial && !is_blank(c) {
                    return Some(Position::new(line_num, actual_idx));
                }
            }
        } else {
            // New line - find first non-blank
            for (byte_idx, c) in content.char_indices() {
                if !is_blank(c) {
                    return Some(Position::new(line_num, byte_idx));
                }
            }
        }

        // Move to next line
        line_num += 1;
        col = 0;
    }

    None
}

/// Find the start of the previous word: the start of the run that holds the
/// last non-blank before the cursor, on its line or a line before.  A line
/// before that is all blanks is a word at its start.
pub fn prev_word_start(buffer: &Buffer, pos: Position) -> Option<Position> {
    let line = buffer.line(pos.line)?;
    if let Some((b, c)) = last_non_blank(line.content(), pos.column.min(line.len())) {
        return Some(Position::new(
            pos.line,
            run_start(line.content(), b, same_kind(c)),
        ));
    }
    for n in (1..pos.line).rev() {
        let content = buffer.line(n)?.content();
        if content.is_empty() {
            continue;
        }
        return Some(Position::new(
            n,
            last_non_blank(content, content.len())
                .map_or(0, |(b, c)| run_start(content, b, same_kind(c))),
        ));
    }
    None
}

/// The first character after the cursor: its line and byte offset, the start
/// of the next line if the cursor is on its line's last.
fn after_cursor(buffer: &Buffer, pos: Position) -> (usize, usize) {
    let Some(line) = buffer.line(pos.line) else {
        return (pos.line, pos.column);
    };
    match line.next_char_offset(pos.column) {
        Some(next) if next < line.len() => (pos.line, next),
        _ => (pos.line + 1, 0),
    }
}

/// The end of the run of `same` characters that the first non-blank at or
/// after the character after the cursor starts, over lines; `kind` gives a
/// character's `same`.
fn next_end<F: Fn(char) -> bool>(
    buffer: &Buffer,
    pos: Position,
    kind: impl Fn(char) -> F,
) -> Option<Position> {
    let (mut n, mut col) = after_cursor(buffer, pos);
    while n <= buffer.line_count() {
        let content = buffer.line(n)?.content();
        if let Some((b, c)) = first_non_blank(content, col.min(content.len())) {
            return Some(Position::new(n, run_end(content, b, kind(c))));
        }
        n += 1;
        col = 0;
    }
    None
}

/// Find the end of the current/next word.
pub fn next_word_end(buffer: &Buffer, pos: Position) -> Option<Position> {
    next_end(buffer, pos, same_kind)
}

/// Find the start of the next bigword (space-delimited).
pub fn next_bigword_start(buffer: &Buffer, pos: Position) -> Option<Position> {
    let mut line_num = pos.line;
    let mut col = pos.column;

    while line_num <= buffer.line_count() {
        let line = buffer.line(line_num)?;
        let content = line.content();

        let start_col = if line_num == pos.line { col } else { 0 };
        let mut in_word = line_num == pos.line;

        for (byte_idx, c) in content[start_col..].char_indices() {
            let actual_idx = start_col + byte_idx;

            if in_word {
                if is_blank(c) {
                    in_word = false;
                }
            } else if !is_blank(c) {
                return Some(Position::new(line_num, actual_idx));
            }
        }

        line_num += 1;
        col = 0;
    }

    None
}

/// Find the start of the previous bigword: the start of the run of
/// non-blanks that holds the last non-blank before the cursor, on its line
/// or a line before.
pub fn prev_bigword_start(buffer: &Buffer, pos: Position) -> Option<Position> {
    let line = buffer.line(pos.line)?;
    let mut end = pos.column.min(line.len());
    for n in (1..=pos.line).rev() {
        let content = buffer.line(n)?.content();
        if n < pos.line {
            end = content.len();
        }
        if let Some((b, _)) = last_non_blank(content, end) {
            return Some(Position::new(n, run_start(content, b, |c| !is_blank(c))));
        }
    }
    None
}

/// Find the end of the current/next bigword.
pub fn next_bigword_end(buffer: &Buffer, pos: Position) -> Option<Position> {
    next_end(buffer, pos, |_| |c: char| !is_blank(c))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_is_word_char() {
        assert!(is_word_char('a'));
        assert!(is_word_char('Z'));
        assert!(is_word_char('5'));
        assert!(is_word_char('_'));
        assert!(!is_word_char(' '));
        assert!(!is_word_char('.'));
    }

    #[test]
    fn test_is_blank() {
        assert!(is_blank(' '));
        assert!(is_blank('\t'));
        assert!(!is_blank('a'));
        assert!(!is_blank('\n'));
    }

    #[test]
    fn test_is_punct() {
        assert!(is_punct('.'));
        assert!(is_punct(','));
        assert!(is_punct('!'));
        assert!(!is_punct('a'));
        assert!(!is_punct(' '));
    }

    #[test]
    fn test_next_word_start() {
        let buf = Buffer::from_text("hello world test");
        // From 'h', next word is 'w' at col 6
        let pos = next_word_start(&buf, Position::new(1, 0));
        assert_eq!(pos, Some(Position::new(1, 6)));

        // From 'w', next word is 't' at col 12
        let pos = next_word_start(&buf, Position::new(1, 6));
        assert_eq!(pos, Some(Position::new(1, 12)));
    }

    #[test]
    fn test_next_word_across_lines() {
        let buf = Buffer::from_text("hello\nworld");
        // From end of first line, next word is 'world'
        let pos = next_word_start(&buf, Position::new(1, 4));
        assert_eq!(pos, Some(Position::new(2, 0)));
    }

    #[test]
    fn test_prev_word_start() {
        let buf = Buffer::from_text("hello world");
        // From 'w', prev word starts at 'h'
        let pos = prev_word_start(&buf, Position::new(1, 6));
        assert_eq!(pos, Some(Position::new(1, 0)));
    }
}
