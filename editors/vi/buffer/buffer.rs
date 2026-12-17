//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The edit buffer.
//!
//! Lines carry an identity ([`LineId`]) for as long as they exist: through
//! in-place edits, moves, and an undo that puts them back.  Everything that
//! must follow a line -- marks, a held position, the lines a
//! `:g` has still to visit, the line `U` restores -- names it by identity,
//! so no edit has to renumber anything.
//!
//! Every change goes through one of two primitives, [`Buffer::splice_entries`]
//! (whole lines) and [`Buffer::edit`] (one line in place), and both record
//! the change in the buffer's undo journal ([`History`]) as they make it.

use super::line::{ceil_char_boundary, floor_char_boundary, Line};
use super::position::{BufferMode, Position, Range};
use crate::block::BlockVec;
use crate::error::{Result, ViError};
use crate::undo::{Group, GroupKind, History, Splice, UndoReport};
use std::collections::HashSet;

/// A line's identity, kept while the line exists.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct LineId(u64);

/// A line and its identity.
#[derive(Debug, Clone)]
pub struct Entry {
    pub(crate) id: LineId,
    pub(crate) line: Line,
}

/// A position that follows its line: the line by identity, and where it
/// was last seen, to start looking from.
#[derive(Debug, Clone, Copy)]
struct Anchor {
    id: LineId,
    column: usize,
    hint: usize,
    /// The line is out of the buffer, so the anchor is nowhere: it is not
    /// looked for.  An undo that puts the line back brings it back.
    gone: bool,
}

/// The edit buffer containing the text being edited.
#[derive(Debug)]
pub struct Buffer {
    lines: BlockVec<Entry>,
    /// The identity the next new line gets.
    next_id: u64,
    /// Current cursor position.
    cursor: Position,
    /// Whether the buffer has been modified.
    modified: bool,
    /// Changes made to the lines so far, recorded or not: what has changed
    /// since some moment is the difference.
    changes: u64,
    /// The marks `a`-`z`, then the previous-context mark (`'`/`` ` ``).
    marks: [Option<Anchor>; MARK_SLOTS],
    /// Positions held for callers ([`Buffer::hold`]), a stack.
    held: Vec<Option<Anchor>>,
    /// While a caller tracks lines by identity ([`Buffer::track_gone`]):
    /// the identities of lines removed since, so asking where one of them
    /// is costs nothing rather than a search of the whole buffer.
    gone: Option<HashSet<LineId>>,
    /// The undo journal.
    history: History,
}

/// Slots in the mark table: `a`-`z`, then the previous-context mark.
pub const MARK_SLOTS: usize = 27;
/// The previous-context mark's slot.
pub const CONTEXT_MARK: usize = 26;

/// The mark-table slot of mark `name`: `a`-`z`, or `'`/`` ` `` for the
/// previous-context mark.
pub fn mark_slot(name: char) -> Option<usize> {
    match name {
        'a'..='z' => Some((name as u8 - b'a') as usize),
        '\'' | '`' => Some(CONTEXT_MARK),
        _ => None,
    }
}

/// Snap a character-mode span to character boundaries: the start rounds down
/// and the end rounds up, so the span never bisects a character from either
/// side.
///
/// Range endpoints are built freely by callers and never pass through the
/// cursor, so the cursor invariant does not cover them -- this is the second
/// place a mid-character offset could reach a slice.
fn snap_span(line: &Line, start: usize, end: usize) -> (usize, usize) {
    let end = ceil_char_boundary(line.content(), end);
    let start = floor_char_boundary(line.content(), start.min(end));
    (start, end)
}

/// The first byte offset at which `a` and `b` differ, on a character
/// boundary of both.
fn first_difference(a: &str, b: &str) -> usize {
    a.char_indices()
        .zip(b.chars())
        .find(|&((_, x), y)| x != y)
        .map_or(a.len().min(b.len()), |((i, _), _)| i)
}

impl Buffer {
    /// Create an empty buffer.
    pub fn new() -> Self {
        Self::from_text("")
    }

    /// Create a buffer from text content.
    pub fn from_text(text: &str) -> Self {
        Self::from_lines(split_lines(text).map(Line::from))
    }

    /// Create a buffer of text read in -- a file's bytes, decoded a line at
    /// a time ([`decode_lines`]).
    pub fn from_bytes(bytes: &[u8]) -> Self {
        Self::from_lines(decode_lines(bytes))
    }

    fn from_lines(lines: impl IntoIterator<Item = Line>) -> Self {
        let lines: BlockVec<Entry> = lines
            .into_iter()
            .enumerate()
            .map(|(i, line)| Entry {
                id: LineId(i as u64),
                line,
            })
            .collect();
        Self {
            next_id: lines.len() as u64,
            lines,
            cursor: Position::start(),
            modified: false,
            changes: 0,
            marks: [None; MARK_SLOTS],
            held: Vec::new(),
            gone: None,
            history: History::default(),
        }
    }

    // ---- the two primitives every change goes through ----

    /// A new line, with a new identity.
    fn fresh(&mut self, line: Line) -> Entry {
        let id = LineId(self.next_id);
        self.next_id += 1;
        Entry { id, line }
    }

    /// Replace the lines at indices `at..end` (from 0, clamped) with `new`,
    /// recording the change; returns the lines removed.
    fn splice_entries(&mut self, at: usize, end: usize, new: Vec<Entry>) -> Vec<Entry> {
        let at = at.min(self.lines.len());
        let end = end.clamp(at, self.lines.len());
        if at == end && new.is_empty() {
            return Vec::new();
        }
        let added = new.len();
        let removed = self.store(at, end, new);
        self.history.record(
            Splice {
                at,
                removed: removed.clone(),
                added,
            },
            self.cursor,
        );
        self.modified = true;
        removed
    }

    /// Replace the lines at indices `at..end` in the store, unrecorded,
    /// keeping the set of removed lines while one is kept.  Every change to
    /// the lines, recorded or a reversal, goes through here.
    fn store(&mut self, at: usize, end: usize, new: Vec<Entry>) -> Vec<Entry> {
        if let Some(gone) = &mut self.gone {
            for e in &new {
                gone.remove(&e.id);
            }
        }
        // The lines anchors are on, to note which go and which come back.
        let mut anchored: Vec<LineId> = self.anchors().map(|a| a.id).collect();
        anchored.sort_unstable();
        let came: Vec<LineId> = if anchored.is_empty() {
            Vec::new()
        } else {
            new.iter()
                .map(|e| e.id)
                .filter(|id| anchored.binary_search(id).is_ok())
                .collect()
        };
        let removed = self.lines.splice(at, end, new);
        self.changes += 1;
        if let Some(gone) = &mut self.gone {
            gone.extend(removed.iter().map(|e| e.id));
        }
        if !anchored.is_empty() {
            let went: Vec<LineId> = removed
                .iter()
                .map(|e| e.id)
                .filter(|id| anchored.binary_search(id).is_ok())
                .collect();
            for a in self.anchors_mut() {
                if went.contains(&a.id) {
                    a.gone = true;
                }
                if came.contains(&a.id) {
                    a.gone = false;
                }
            }
        }
        removed
    }

    /// The set marks and held positions.
    fn anchors(&self) -> impl Iterator<Item = &Anchor> {
        self.marks.iter().chain(&self.held).flatten()
    }

    fn anchors_mut(&mut self) -> impl Iterator<Item = &mut Anchor> {
        self.marks.iter_mut().chain(&mut self.held).flatten()
    }

    /// [`Buffer::splice_entries`] for new lines.
    fn splice_lines(
        &mut self,
        at: usize,
        end: usize,
        new: impl IntoIterator<Item = Line>,
    ) -> Vec<Line> {
        let new = new.into_iter().map(|l| self.fresh(l)).collect();
        self.splice_entries(at, end, new)
            .into_iter()
            .map(|e| e.line)
            .collect()
    }

    /// Change the line at index `idx` (from 0) in place, recording the
    /// change.  The line keeps its identity, and with it its marks.
    fn edit<R>(&mut self, idx: usize, f: impl FnOnce(&mut Line) -> R) -> Option<R> {
        let entry = self.lines.get(idx)?;
        let id = entry.id;
        let covered = self.history.covers(idx, id);
        let before = (!covered).then(|| entry.clone());
        let line = &mut self.lines.get_mut(idx)?.line;
        let result = f(line);
        self.changes += 1;
        match before {
            // Nothing changed: not a change, for `u` or for the file.  A
            // record made first would have cleared the redo list.
            Some(old) if old.line == *line => {}
            Some(old) => {
                self.history.record(
                    Splice {
                        at: idx,
                        removed: vec![old],
                        added: 1,
                    },
                    self.cursor,
                );
                self.modified = true;
            }
            None => self.modified = true,
        }
        Some(result)
    }

    // ---- undo ----

    /// Begin one command's undo group (see [`History::begin_group`]).
    pub fn begin_group(&mut self, kind: GroupKind) {
        self.history.begin_group(self.cursor, kind);
    }

    /// End the current command's undo group.
    pub fn end_group(&mut self) {
        self.history.end_group();
    }

    /// Set the kind of the command being recorded.
    pub fn set_group_kind(&mut self, kind: GroupKind) {
        self.history.set_kind(kind);
    }

    /// Whether there is anything to undo.
    pub fn can_undo(&self) -> bool {
        self.history.can_undo()
    }

    /// Whether there is anything to redo.
    pub fn can_redo(&self) -> bool {
        self.history.can_redo()
    }

    /// Reverse the last command.
    pub fn undo(&mut self) -> Result<UndoReport> {
        let group = self.history.take_undo()?;
        Ok(self.reverse(group, true))
    }

    /// Re-apply the last undone command.
    pub fn redo(&mut self) -> Result<UndoReport> {
        let group = self.history.take_redo()?;
        Ok(self.reverse(group, false))
    }

    /// `u`: reverse the last command that changed the buffer, *including
    /// undo*, so a second `u` puts the change back.
    pub fn undo_toggle(&mut self) -> Result<UndoReport> {
        let (group, was_undo) = self.history.take_for_toggle()?;
        Ok(self.reverse(group, was_undo))
    }

    /// Apply the inverse of every change in `group`, last first, file the
    /// inverse for the opposite command, and place the cursor.
    fn reverse(&mut self, group: Group, was_undo: bool) -> UndoReport {
        let single = group.splices.len() == 1
            && group.splices[0].added == 1
            && group.splices[0].removed.len() == 1;
        let mut inverse = Vec::with_capacity(group.splices.len());
        // The lines put back, each with where it went, and for a change
        // that only took lines out, the line before the gap.
        let mut put_back: Vec<(LineId, usize)> = Vec::new();
        let mut before_gap: Vec<(Option<LineId>, usize)> = Vec::new();
        let mut changed_column = None;
        for splice in group.splices.into_iter().rev() {
            let at = splice.at.min(self.lines.len());
            let restored = splice.removed.len();
            put_back.extend(splice.removed.iter().map(|e| (e.id, at)));
            let taken = self.store(at, at + splice.added, splice.removed);
            if restored == 0 && !taken.is_empty() {
                let prev = at.checked_sub(1).and_then(|i| self.lines.get(i));
                before_gap.push((prev.map(|e| e.id), at));
            }
            if single && taken.len() == 1 {
                if let Some(now) = self.lines.get(at) {
                    if now.id == taken[0].id {
                        changed_column = Some(first_difference(
                            now.line.content(),
                            taken[0].line.content(),
                        ));
                    }
                }
            }
            inverse.push(Splice {
                at,
                removed: taken,
                added: restored,
            });
        }
        self.modified = true;

        let line = self
            .first_index_of(&put_back)
            .map(|i| i + 1)
            .or_else(|| {
                if before_gap.iter().any(|(id, _)| id.is_none()) {
                    return Some(0);
                }
                let prev: Vec<(LineId, usize)> = before_gap
                    .iter()
                    .filter_map(|&(id, at)| Some((id?, at)))
                    .collect();
                // The line before the gap is line (its index + 1).
                self.first_index_of(&prev).map(|i| i + 1)
            })
            .unwrap_or(1);
        let report = UndoReport {
            line,
            changed_column,
            kind: group.kind,
            entry: group.entry,
        };
        self.history.file(
            Group {
                splices: inverse,
                entry: group.entry,
                kind: group.kind,
            },
            was_undo,
        );
        self.place_after_undo(&report);
        report
    }

    /// The lowest index among `ids` (each with a hint of where it is) that
    /// still exist.  A few are looked for from their hints; many, in one
    /// pass over the buffer, since a line a later reversal removed is
    /// looked for everywhere.
    fn first_index_of(&self, ids: &[(LineId, usize)]) -> Option<usize> {
        if ids.len() <= 16 {
            ids.iter()
                .filter_map(|&(id, hint)| self.index_of(id, hint))
                .min()
        } else {
            let set: HashSet<LineId> = ids.iter().map(|&(id, _)| id).collect();
            self.lines.iter().position(|e| set.contains(&e.id))
        }
    }

    /// Put the cursor where `u` leaves it.
    fn place_after_undo(&mut self, report: &UndoReport) {
        self.set_line(report.line);
        match (report.kind, report.changed_column) {
            (GroupKind::Ex, _) => self.move_to_first_non_blank(),
            (GroupKind::TextInput { keep_column: true }, _) => self.set_column(report.entry.column),
            (_, Some(column)) => self.set_column(column),
            _ => self.move_to_first_non_blank(),
        }
    }

    /// Note the current line for `U`: call between commands.
    pub fn sync_line_original(&mut self) {
        let Some(entry) = self.lines.get(self.cursor.line.wrapping_sub(1)) else {
            return;
        };
        let (id, line) = (entry.id, &entry.line);
        self.history
            .sync_original(id, || line.content().to_string());
    }

    /// `U`: restore the current line to what it was when it became the
    /// current line.  A second `U` undoes the first.
    pub fn restore_line(&mut self) -> Result<()> {
        let idx = self.cursor.line.wrapping_sub(1);
        let entry = self.lines.get(idx).ok_or(ViError::NothingToUndo)?;
        let id = entry.id;
        let current = entry.line.content().to_string();
        let original = self
            .history
            .original(id)
            .ok_or(ViError::NothingToUndo)?
            .to_string();
        if current != original {
            self.edit(idx, |l| l.set_content(&original));
            self.history.set_original(id, current);
        }
        self.set_column(0);
        Ok(())
    }

    // ---- identity ----

    /// The identity of line `line_num` (from 1).
    pub fn line_id(&self, line_num: usize) -> Option<LineId> {
        self.lines.get(line_num.checked_sub(1)?).map(|e| e.id)
    }

    /// The index (from 0) of line `id`, looking outward from index `hint`.
    fn index_of(&self, id: LineId, hint: usize) -> Option<usize> {
        if self.gone.as_ref().is_some_and(|g| g.contains(&id)) {
            return None;
        }
        self.lines.position_near(hint, |e| e.id == id)
    }

    /// Where line `id` is now (from 1), looking outward from line `hint`;
    /// `None` once it is gone.
    pub fn line_of(&self, id: LineId, hint: usize) -> Option<usize> {
        self.index_of(id, hint.saturating_sub(1)).map(|i| i + 1)
    }

    /// Start noting removed lines, so [`Buffer::line_of`] answers for a
    /// removed line at once.  Returns whether this call started it; only
    /// that caller should [`Buffer::untrack_gone`].
    pub fn track_gone(&mut self) -> bool {
        let start = self.gone.is_none();
        if start {
            self.gone = Some(HashSet::new());
        }
        start
    }

    /// Stop noting removed lines.
    pub fn untrack_gone(&mut self) {
        self.gone = None;
    }

    fn anchor(&self, pos: Position) -> Option<Anchor> {
        let hint = pos.line.checked_sub(1)?;
        let id = self.lines.get(hint)?.id;
        Some(Anchor {
            id,
            column: pos.column,
            hint,
            gone: false,
        })
    }

    fn resolve(&self, anchor: &Anchor) -> Option<Position> {
        if anchor.gone {
            return None;
        }
        let i = self.index_of(anchor.id, anchor.hint)?;
        Some(Position::new(i + 1, anchor.column))
    }

    // ---- marks and held positions ----

    /// Mark slot `slot` (see [`MARK_SLOTS`]): where its line is now, if it
    /// is set and its line exists.
    pub fn mark(&self, slot: usize) -> Option<Position> {
        self.resolve(self.marks.get(slot)?.as_ref()?)
    }

    /// Set mark slot `slot` to `pos`.
    pub fn set_mark(&mut self, slot: usize, pos: Position) {
        let anchor = self.anchor(pos);
        if let Some(m) = self.marks.get_mut(slot) {
            *m = anchor;
        }
    }

    /// Move lines `start..=end` to follow line `after` (numbered as before
    /// the move, and outside the range; 0 for the top).  A moved line is the
    /// same line, and keeps its marks.  Returns the moved
    /// lines' new first line number.
    pub fn move_lines(&mut self, start: usize, end: usize, after: usize) -> usize {
        let moved = self.splice_entries(start - 1, end, Vec::new());
        let count = moved.len();
        let after = if after > end { after - count } else { after };
        self.splice_entries(after, after, moved);
        after + 1
    }

    /// Hold `pos`, to be followed through the edits that come, as a mark's
    /// line is, until the matching [`Buffer::release`].  Holds nest.
    pub fn hold(&mut self, pos: Position) {
        let anchor = self.anchor(pos);
        self.held.push(anchor);
    }

    /// Release the latest hold: where its position is now, or `None` if its
    /// line went.
    pub fn release(&mut self) -> Option<Position> {
        let anchor = self.held.pop().flatten()?;
        self.resolve(&anchor)
    }

    // ---- queries ----

    /// Check if buffer is empty.
    pub fn is_empty(&self) -> bool {
        self.lines.is_empty()
    }

    /// Get number of lines.
    pub fn line_count(&self) -> usize {
        self.lines.len()
    }

    /// Get the current cursor position.
    pub fn cursor(&self) -> Position {
        self.cursor
    }

    /// Get the current line number (1-indexed).
    pub fn current_line_num(&self) -> usize {
        self.cursor.line
    }

    /// Get the current column (0-indexed byte offset).
    pub fn current_column(&self) -> usize {
        self.cursor.column
    }

    /// Check if buffer is modified.
    pub fn is_modified(&self) -> bool {
        self.modified
    }

    /// Changes made to the lines so far.
    pub fn changes(&self) -> u64 {
        self.changes
    }

    /// Mark buffer as saved.
    pub fn mark_saved(&mut self) {
        self.modified = false;
    }

    /// Mark buffer as modified.
    pub fn mark_modified(&mut self) {
        self.modified = true;
    }

    /// Get a reference to a line (1-indexed).
    pub fn line(&self, line_num: usize) -> Option<&Line> {
        self.lines.get(line_num.checked_sub(1)?).map(|e| &e.line)
    }

    /// Get the current line.
    pub fn current_line(&self) -> Option<&Line> {
        self.line(self.cursor.line)
    }

    /// Get the character under the cursor.
    pub fn char_at_cursor(&self) -> Option<char> {
        self.current_line()
            .and_then(|line| line.char_at(self.cursor.column))
    }

    // ---- cursor ----

    /// Set cursor position, clamping to valid bounds.
    pub fn set_cursor(&mut self, pos: Position) {
        self.cursor.line = pos.line.clamp(1, self.line_count().max(1));
        self.cursor.column = pos.column;
        self.clamp_column();
    }

    /// Set cursor line (1-indexed), clamping to valid bounds.
    pub fn set_line(&mut self, line_num: usize) {
        self.cursor.line = line_num.clamp(1, self.line_count().max(1));
        self.clamp_column();
    }

    /// Set cursor column (0-indexed byte offset), clamping to valid bounds.
    /// In normal mode, cursor must be ON a character (not past end of line).
    pub fn set_column(&mut self, column: usize) {
        self.cursor.column = column;
        self.clamp_column();
    }

    /// Set cursor column for insert mode, allowing cursor to be past end of line.
    /// In insert mode, cursor can be at line.len() (after the last character)
    /// to allow appending at end of line.
    pub fn set_column_for_insert(&mut self, column: usize) {
        if let Some(line) = self.line(self.cursor.line) {
            // In insert mode, allow cursor at line.len() (one past last char)
            self.cursor.column = line.snap_column(column.min(line.len()));
        } else {
            self.cursor.column = 0;
        }
    }

    /// Clamp column to valid position on current line.
    /// For normal mode: cursor must be ON a character.
    ///
    /// Snapping is what makes a mid-character cursor unrepresentable: `min`
    /// alone only lowers an out-of-range column, so any caller that computed
    /// one by byte arithmetic left it intact for the next slice to panic on.
    pub fn clamp_column(&mut self) {
        if let Some(line) = self.line(self.cursor.line) {
            let max_col = if line.is_empty() {
                0
            } else {
                line.last_char_offset()
            };
            self.cursor.column = line.snap_column(self.cursor.column.min(max_col));
        } else {
            self.cursor.column = 0;
        }
    }

    /// Keep the cursor on a line after lines `start..` (from 1) went.
    fn cursor_after_removal(&mut self, start: usize) {
        if self.is_empty() {
            self.cursor = Position::start();
        } else if self.cursor.line > self.lines.len() {
            self.cursor.line = self.lines.len();
        } else if self.cursor.line >= start {
            self.cursor.line = start.min(self.lines.len());
        }
        self.clamp_column();
    }

    /// Move cursor to first non-blank on current line.
    pub fn move_to_first_non_blank(&mut self) {
        if let Some(line) = self.line(self.cursor.line) {
            let col = line.first_non_blank();
            self.set_column(col);
        }
    }

    // ---- character edits ----

    /// Make sure there is a line to type on.
    fn ensure_a_line(&mut self) {
        if self.is_empty() {
            self.splice_lines(0, 0, vec![Line::new()]);
            self.cursor = Position::new(1, 0);
        }
    }

    /// Insert a character at the cursor position.
    pub fn insert_char(&mut self, c: char) {
        self.ensure_a_line();
        let col = self.cursor.column;
        if self
            .edit(self.cursor.line - 1, |l| l.insert_char(col, c))
            .is_some()
        {
            self.cursor.column += c.len_utf8();
        }
    }

    /// Insert a string at the cursor position, leaving the cursor after
    /// it.  One edit of the cursor line, and one splice for the lines a
    /// newline in `s` makes, however long `s` is.
    pub fn insert_str(&mut self, s: &str) {
        if s.is_empty() {
            return;
        }
        self.ensure_a_line();
        let idx = self.cursor.line - 1;
        let col = self.cursor.column;
        let mut parts = s.split('\n');
        let first = parts.next().unwrap_or_default();
        let rest: Vec<&str> = parts.collect();
        let Some(last) = rest.last() else {
            if self.edit(idx, |l| l.insert_str(col, first)).is_some() {
                self.cursor.column += first.len();
            }
            return;
        };
        let column = last.len();
        let Some(tail) = self.edit(idx, |l| {
            let tail = l.split_off(col);
            l.push_str(first);
            tail
        }) else {
            return;
        };
        let count = rest.len();
        let mut new: Vec<Line> = rest.iter().map(|t| Line::from(*t)).collect();
        if let Some(end) = new.last_mut() {
            end.insert_str(column, tail.content());
        }
        self.splice_lines(idx + 1, idx + 1, new);
        self.cursor = Position::new(idx + 1 + count, column);
    }

    /// Insert a newline at the cursor, splitting the line.
    pub fn insert_newline(&mut self) {
        if self.is_empty() {
            self.splice_lines(0, 0, vec![Line::new(), Line::new()]);
            self.cursor = Position::new(2, 0);
            return;
        }
        let idx = self.cursor.line - 1;
        let col = self.cursor.column;
        let Some(tail) = self.edit(idx, |l| l.split_off(col)) else {
            return;
        };
        self.splice_lines(idx + 1, idx + 1, vec![tail]);
        self.cursor.line += 1;
        self.cursor.column = 0;
    }

    /// Delete the character at the cursor.
    pub fn delete_char(&mut self) -> Option<char> {
        let col = self.cursor.column;
        let idx = self.cursor.line.checked_sub(1)?;
        if col >= self.lines.get(idx)?.line.len() {
            return None;
        }
        let deleted = self.edit(idx, |l| l.delete_char(col)).flatten();
        self.clamp_column();
        deleted
    }

    /// Replace bytes `start..end` of line `line_num` with `with`, as one
    /// edit however long either is, and return what was there.
    pub fn replace_span(
        &mut self,
        line_num: usize,
        start: usize,
        end: usize,
        with: &str,
    ) -> String {
        let Some(idx) = line_num.checked_sub(1) else {
            return String::new();
        };
        self.edit(idx, |l| {
            let removed = l.delete_range(start, end);
            l.insert_str(start, with);
            removed
        })
        .unwrap_or_default()
    }

    /// Delete the character at the cursor and leave the column where it is,
    /// as text input mode needs (its cursor may sit past the last
    /// character, where `delete_char` would clamp it).
    pub fn delete_char_at_insert(&mut self) -> Option<char> {
        let col = self.cursor.column;
        let idx = self.cursor.line.checked_sub(1)?;
        if col >= self.lines.get(idx)?.line.len() {
            return None;
        }
        self.edit(idx, |l| l.delete_char(col)).flatten()
    }

    /// Delete the character before the cursor (backspace).
    pub fn delete_char_before(&mut self) -> Option<char> {
        let idx = self.cursor.line.checked_sub(1)?;
        let line = &self.lines.get(idx)?.line;
        if self.cursor.column > 0 {
            let offset = line.prev_char_offset(self.cursor.column).unwrap_or(0);
            self.cursor.column = offset;
            self.edit(idx, |l| l.delete_char(offset)).flatten()
        } else if idx > 0 {
            // Join with the previous line, which keeps its identity.
            let removed = self.splice_lines(idx, idx + 1, Vec::new());
            let join_col = self.lines.get(idx - 1)?.line.len();
            self.edit(idx - 1, |l| {
                for r in &removed {
                    l.join(r);
                }
            });
            self.cursor.line -= 1;
            self.cursor.column = join_col;
            Some('\n')
        } else {
            None
        }
    }

    // ---- line edits ----

    /// Delete a range of lines (1-indexed, inclusive).
    pub fn delete_lines(&mut self, start: usize, end: usize) -> Vec<Line> {
        let start = start.max(1);
        let end = end.min(self.lines.len());
        if start > end {
            return Vec::new();
        }
        let deleted = self.splice_lines(start - 1, end, Vec::new());
        self.cursor_after_removal(start);
        deleted
    }

    /// Insert a line after the given line number (0 = before first line).
    pub fn insert_line_after(&mut self, line_num: usize, line: Line) {
        let idx = line_num.min(self.lines.len());
        self.splice_lines(idx, idx, vec![line]);
    }

    /// Insert lines after the given line number (0 = before first line),
    /// as one change.
    pub fn insert_lines_after(&mut self, line_num: usize, lines: impl IntoIterator<Item = Line>) {
        let idx = line_num.min(self.lines.len());
        self.splice_lines(idx, idx, lines);
    }

    /// Insert an empty line below the given line number (1-indexed).
    pub fn insert_line_below(&mut self, line_num: usize) -> Result<()> {
        if line_num == 0 || line_num > self.lines.len() {
            return Err(ViError::InvalidLine(line_num));
        }
        self.splice_lines(line_num, line_num, vec![Line::new()]);
        Ok(())
    }

    /// Insert an empty line above the given line number (1-indexed).
    pub fn insert_line_above(&mut self, line_num: usize) -> Result<()> {
        if line_num == 0 || line_num > self.lines.len() {
            return Err(ViError::InvalidLine(line_num));
        }
        self.splice_lines(line_num - 1, line_num - 1, vec![Line::new()]);
        Ok(())
    }

    /// Replace a line's content.  The line stays the same line.
    pub fn replace_line(&mut self, line_num: usize, content: &str) -> Result<()> {
        line_num
            .checked_sub(1)
            .and_then(|idx| self.edit(idx, |l| l.set_content(content)))
            .ok_or_else(|| ViError::InvalidAddress(format!("line {} out of range", line_num)))
    }

    /// Replace lines `start..=end` (1-indexed) with `new`.  The first line
    /// stays the same line, as in a substitute that splits it, when both
    /// sides have one; the rest are new.
    pub fn replace_lines(&mut self, start: usize, end: usize, new: Vec<Line>) {
        let start = start.max(1);
        let end = end.min(self.lines.len());
        let mut new = new.into_iter();
        if start <= end {
            if let Some(first) = new.next() {
                self.edit(start - 1, |l| *l = first);
                self.splice_lines(start, end, new);
                return;
            }
        }
        self.splice_lines(start - 1, end.max(start - 1), new);
    }

    /// Clear the current line (make it empty).
    pub fn clear_line(&mut self) {
        if let Some(idx) = self.cursor.line.checked_sub(1) {
            if self.edit(idx, Line::clear).is_some() {
                self.cursor.column = 0;
            }
        }
    }

    /// Delete from cursor to end of current line.
    pub fn delete_to_end_of_line(&mut self) -> String {
        let col = self.cursor.column;
        let Some(idx) = self.cursor.line.checked_sub(1) else {
            return String::new();
        };
        self.edit(idx, |l| {
            if col < l.len() {
                l.split_off(col).content().to_string()
            } else {
                String::new()
            }
        })
        .unwrap_or_default()
    }

    /// Get text in a range.
    pub fn get_text(&self, range: Range) -> String {
        if self.is_empty() {
            return String::new();
        }

        match range.mode {
            BufferMode::Line => {
                use std::fmt::Write;
                let start = range.start_line().max(1);
                let end = range.end_line().min(self.lines.len());
                self.lines
                    .range(start - 1, end)
                    .fold(String::new(), |mut acc, e| {
                        writeln!(acc, "{}", e.line.content()).unwrap();
                        acc
                    })
            }
            BufferMode::Character => {
                if range.start.line == range.end.line {
                    // Single line
                    if let Some(line) = self.line(range.start.line) {
                        let (start, end) = snap_span(line, range.start.column, range.end.column);
                        line.content()[start..end].to_string()
                    } else {
                        String::new()
                    }
                } else {
                    // Multiple lines
                    let mut result = String::new();

                    // First line (from column to end)
                    if let Some(line) = self.line(range.start.line) {
                        let start = line.snap_column(range.start.column.min(line.len()));
                        result.push_str(&line.content()[start..]);
                        result.push('\n');
                    }

                    // Middle lines (complete)
                    for line_num in (range.start.line + 1)..range.end.line {
                        if let Some(line) = self.line(line_num) {
                            result.push_str(line.content());
                            result.push('\n');
                        }
                    }

                    // Last line (from start to column)
                    if let Some(line) = self.line(range.end.line) {
                        let end = ceil_char_boundary(line.content(), range.end.column);
                        result.push_str(&line.content()[..end]);
                    }

                    result
                }
            }
        }
    }

    /// Delete text in a range.
    pub fn delete_text(&mut self, range: Range) -> String {
        if self.is_empty() {
            return String::new();
        }

        let deleted = self.get_text(range);

        match range.mode {
            BufferMode::Line => {
                self.delete_lines(range.start_line(), range.end_line());
            }
            BufferMode::Character => {
                let first = range.start.line - 1;
                if range.start.line == range.end.line {
                    self.edit(first, |l| {
                        let (start, end) = snap_span(l, range.start.column, range.end.column);
                        l.delete_range(start, end);
                    });
                } else {
                    // The first line keeps its identity and takes the end
                    // of the last; the lines from the second on go.
                    let suffix = self.line(range.end.line).map_or(String::new(), |l| {
                        let col = ceil_char_boundary(l.content(), range.end.column);
                        l.content()[col..].to_string()
                    });
                    self.splice_lines(first + 1, range.end.line, Vec::new());
                    self.edit(first, |l| {
                        let col = l.snap_column(range.start.column.min(l.len()));
                        l.split_off(col);
                        l.push_str(&suffix);
                    });
                }

                // Adjust cursor
                self.cursor = range.start;
                self.clamp_column();
            }
        }

        deleted
    }

    /// Join a line with the next line.
    pub fn join_lines(&mut self, line_num: usize, add_space: bool) -> Result<()> {
        if line_num == 0 || line_num >= self.lines.len() {
            return Err(ViError::InvalidAddress("cannot join last line".to_string()));
        }
        let next = self
            .splice_lines(line_num, line_num + 1, Vec::new())
            .pop()
            .unwrap_or_default();
        let join_col = self.lines.get(line_num - 1).map_or(0, |e| e.line.len());
        self.edit(line_num - 1, |current| {
            if add_space && !current.is_empty() && !next.is_empty() {
                current.push(' ');
            }
            current.push_str(next.content().trim_start());
        });
        self.cursor.column = join_col;
        Ok(())
    }

    /// Get all text as a string.
    pub fn as_text(&self) -> String {
        let mut text = String::new();
        for e in self.lines.iter() {
            text.push_str(e.line.content());
            text.push('\n');
        }
        text
    }

    /// Iterate over lines.
    pub fn iter_lines(&self) -> impl DoubleEndedIterator<Item = &Line> {
        self.lines.iter().map(|e| &e.line)
    }

    /// Lines `start..=end` (1-indexed, clamped).
    pub fn line_range(&self, start: usize, end: usize) -> impl DoubleEndedIterator<Item = &Line> {
        self.lines
            .range(start.saturating_sub(1), end)
            .map(|e| &e.line)
    }
}

impl Default for Buffer {
    fn default() -> Self {
        Self::new()
    }
}

impl std::fmt::Display for Buffer {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.as_text())
    }
}

/// Split text into lines on `\n` alone; a final `\n` ends the last line
/// rather than starting an empty one, and empty text has no lines.
///
/// `str::lines` is not this: it also strips a `\r` before each `\n`, so a
/// CRLF file came back from a write as LF, and callers that joined its
/// pieces back with `\n` dropped leading and trailing blank lines.
pub fn split_lines(text: &str) -> impl Iterator<Item = &str> {
    text.split_inclusive('\n')
        .map(|line| line.strip_suffix('\n').unwrap_or(line))
}

/// Text read in -- a file, a command's output -- as lines: split at each
/// newline (the last line's is optional), and each line decoded on its own
/// ([`crate::bytes::decode`]), so the text is never held whole as a
/// string as well as in lines.  A newline byte is never part of a
/// multibyte character, so this is the decoding of the whole, split.
/// The lines come one at a time, to be stored as they come.
pub fn decode_lines(bytes: &[u8]) -> impl Iterator<Item = Line> + '_ {
    bytes
        .split_inclusive(|&b| b == b'\n')
        .map(|l| Line::from(crate::bytes::decode(l.strip_suffix(b"\n").unwrap_or(l))))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::undo::GroupKind;

    #[test]
    fn test_decode_lines_is_decode_then_split() {
        for bytes in [
            &b""[..],
            b"\n",
            b"a",
            b"a\n\nb\n",
            b"a\r\nb",
            b"\xe2\x82\n\xff\n\xe2\x82\xac",
            b"\xe2\x82",
        ] {
            let whole = crate::bytes::decode(bytes);
            let split: Vec<&str> = split_lines(&whole).collect();
            let lines: Vec<Line> = decode_lines(bytes).collect();
            let got: Vec<&str> = lines.iter().map(Line::content).collect();
            assert_eq!(got, split, "{bytes:?}");
        }
    }

    #[test]
    fn test_empty_buffer() {
        let buf = Buffer::new();
        assert!(buf.is_empty());
        assert_eq!(buf.line_count(), 0);
    }

    #[test]
    fn test_split_lines() {
        let split = |t| split_lines(t).collect::<Vec<_>>();
        assert!(split("").is_empty());
        assert_eq!(split("\n"), [""]);
        assert_eq!(split("\n\na\n"), ["", "", "a"]);
        assert_eq!(split("a\n\n"), ["a", ""]);
        assert_eq!(split("a\r\nb"), ["a\r", "b"]);
    }

    #[test]
    fn test_from_text() {
        let buf = Buffer::from_text("hello\nworld");
        assert_eq!(buf.line_count(), 2);
        assert_eq!(buf.line(1).unwrap().content(), "hello");
        assert_eq!(buf.line(2).unwrap().content(), "world");
    }

    #[test]
    fn test_insert_char() {
        let mut buf = Buffer::new();
        buf.insert_char('h');
        buf.insert_char('i');
        assert_eq!(buf.line_count(), 1);
        assert_eq!(buf.line(1).unwrap().content(), "hi");
    }

    #[test]
    fn test_insert_newline() {
        let mut buf = Buffer::from_text("hello world");
        buf.set_column(5);
        buf.insert_newline();
        assert_eq!(buf.line_count(), 2);
        assert_eq!(buf.line(1).unwrap().content(), "hello");
        assert_eq!(buf.line(2).unwrap().content(), " world");
    }

    #[test]
    fn test_delete_char() {
        let mut buf = Buffer::from_text("hello");
        buf.set_column(0);
        let deleted = buf.delete_char();
        assert_eq!(deleted, Some('h'));
        assert_eq!(buf.line(1).unwrap().content(), "ello");
    }

    #[test]
    fn test_delete_char_before() {
        let mut buf = Buffer::from_text("hello");
        // Set to position 4 (on 'o'), and backspace deletes 'l' before it
        buf.set_column(4);
        let deleted = buf.delete_char_before();
        assert_eq!(deleted, Some('l'));
        assert_eq!(buf.line(1).unwrap().content(), "helo");

        // Also test from end - insert a char then backspace it
        let mut buf2 = Buffer::from_text("hi");
        buf2.set_column(2);
        buf2.insert_char('!'); // Now "hi!" with cursor at 3
        let deleted = buf2.delete_char_before();
        assert_eq!(deleted, Some('!'));
        assert_eq!(buf2.line(1).unwrap().content(), "hi");
    }

    #[test]
    fn test_delete_lines() {
        let mut buf = Buffer::from_text("one\ntwo\nthree");
        let deleted = buf.delete_lines(2, 2);
        assert_eq!(deleted[0].content(), "two");
        assert_eq!(buf.line_count(), 2);
        assert_eq!(buf.line(2).unwrap().content(), "three");
    }

    #[test]
    fn test_get_text_line_mode() {
        let buf = Buffer::from_text("one\ntwo\nthree");
        let range = Range::lines(Position::new(1, 0), Position::new(2, 0));
        let text = buf.get_text(range);
        assert_eq!(text, "one\ntwo\n");
    }

    #[test]
    fn test_get_text_char_mode_single_line() {
        let buf = Buffer::from_text("hello world");
        let range = Range::chars(Position::new(1, 0), Position::new(1, 5));
        let text = buf.get_text(range);
        assert_eq!(text, "hello");
    }

    #[test]
    fn test_delete_text_char_mode() {
        let mut buf = Buffer::from_text("hello world");
        let range = Range::chars(Position::new(1, 5), Position::new(1, 11));
        let deleted = buf.delete_text(range);
        assert_eq!(deleted, " world");
        assert_eq!(buf.line(1).unwrap().content(), "hello");
    }

    #[test]
    fn test_join_lines() {
        let mut buf = Buffer::from_text("hello\nworld");
        buf.join_lines(1, true).unwrap();
        assert_eq!(buf.line_count(), 1);
        assert_eq!(buf.line(1).unwrap().content(), "hello world");
    }

    #[test]
    fn test_cursor_clamping() {
        let mut buf = Buffer::from_text("hi");
        buf.set_column(100);
        assert_eq!(buf.current_column(), 1); // Clamped to last char offset
    }

    #[test]
    fn test_to_string() {
        let buf = Buffer::from_text("one\ntwo\nthree");
        assert_eq!(buf.to_string(), "one\ntwo\nthree\n");
    }

    #[test]
    fn test_modified_flag() {
        let mut buf = Buffer::from_text("hello");
        assert!(!buf.is_modified());

        buf.insert_char('!');
        assert!(buf.is_modified());

        buf.mark_saved();
        assert!(!buf.is_modified());
    }

    fn text(buf: &Buffer) -> String {
        buf.as_text()
    }

    #[test]
    fn test_typing_on_a_line_is_one_record() {
        let mut buf = Buffer::from_text("ab");
        buf.begin_group(GroupKind::Vi);
        for c in "xyz".chars() {
            buf.insert_char(c);
        }
        buf.end_group();
        assert_eq!(text(&buf), "xyzab\n");
        let group = buf.history.take_undo().unwrap();
        assert_eq!(group.splices.len(), 1);
    }

    #[test]
    fn test_a_change_that_changes_nothing_leaves_no_record() {
        let mut buf = Buffer::from_text("same");
        buf.replace_line(1, "same").unwrap();
        assert!(!buf.can_undo());
        assert!(!buf.is_modified());
    }

    #[test]
    fn test_undo_redo_and_the_toggle() {
        let mut buf = Buffer::from_text("a\nb");
        buf.delete_lines(1, 1);
        buf.undo().unwrap();
        assert_eq!(text(&buf), "a\nb\n");
        buf.redo().unwrap();
        assert_eq!(text(&buf), "b\n");
        // `u` alternates: undo, then redo, then undo.
        buf.undo_toggle().unwrap();
        assert_eq!(text(&buf), "a\nb\n");
        buf.undo_toggle().unwrap();
        assert_eq!(text(&buf), "b\n");
        buf.undo_toggle().unwrap();
        assert_eq!(text(&buf), "a\nb\n");
        assert!(buf.undo().is_err());
    }

    #[test]
    fn test_a_new_change_clears_redo() {
        let mut buf = Buffer::from_text("a\nb");
        buf.delete_lines(1, 1);
        buf.undo().unwrap();
        buf.insert_line_after(1, Line::from("c"));
        assert!(!buf.can_redo());
    }

    #[test]
    fn test_undo_brings_back_the_marks_of_lines_it_restores() {
        let mut buf = Buffer::from_text("a\nb\nc");
        buf.set_mark(0, Position::new(2, 0));
        buf.delete_lines(2, 2);
        assert_eq!(buf.mark(0), None);
        buf.undo().unwrap();
        assert_eq!(buf.mark(0), Some(Position::new(2, 0)));
    }

    #[test]
    fn test_a_mark_set_again_is_not_overridden_by_undo() {
        // "unless it was reset subsequent to the
        // deletion".
        let mut buf = Buffer::from_text("a\nb\nc");
        buf.set_mark(0, Position::new(2, 0));
        buf.delete_lines(2, 2);
        buf.set_mark(0, Position::new(1, 0));
        buf.undo().unwrap();
        assert_eq!(buf.mark(0), Some(Position::new(1, 0)));
    }

    #[test]
    fn test_a_moved_line_keeps_its_mark_and_undo_moves_it_back() {
        let mut buf = Buffer::from_text("a\nb\nc\nd");
        buf.set_mark(1, Position::new(2, 0));
        buf.begin_group(GroupKind::Ex);
        assert_eq!(buf.move_lines(2, 2, 4), 4);
        buf.end_group();
        assert_eq!(text(&buf), "a\nc\nd\nb\n");
        assert_eq!(buf.mark(1), Some(Position::new(4, 0)));
        buf.undo().unwrap();
        assert_eq!(text(&buf), "a\nb\nc\nd\n");
        assert_eq!(buf.mark(1), Some(Position::new(2, 0)));
    }

    #[test]
    fn test_an_edited_line_keeps_its_mark() {
        let mut buf = Buffer::from_text("a\nb");
        buf.set_mark(2, Position::new(2, 0));
        buf.replace_lines(2, 2, vec![Line::from("x"), Line::from("y")]);
        buf.insert_line_after(0, Line::from("top"));
        assert_eq!(buf.mark(2), Some(Position::new(3, 0)));
    }

    #[test]
    fn test_line_of_finds_a_line_by_identity() {
        let mut buf = Buffer::from_text("a\nb\nc");
        let id = buf.line_id(3).unwrap();
        buf.insert_line_after(0, Line::from("z"));
        assert_eq!(buf.line_of(id, 1), Some(4));
        assert!(buf.track_gone());
        assert!(!buf.track_gone());
        buf.delete_lines(4, 4);
        assert_eq!(buf.line_of(id, 4), None);
        buf.untrack_gone();
    }

    #[test]
    fn test_undo_cursor_follows_the_change() {
        // Lines put back: the first of them.
        let mut buf = Buffer::from_text("a\nb\nc\nd");
        buf.delete_lines(2, 3);
        buf.set_line(1);
        let report = buf.undo().unwrap();
        assert_eq!(report.line, 2);
        assert_eq!(buf.cursor().line, 2);

        // Lines taken out: the line before them.
        let mut buf = Buffer::from_text("a\nb");
        buf.insert_line_after(1, Line::from("new"));
        assert_eq!(buf.undo().unwrap().line, 1);

        // One line changed in place: the first column that differs.
        let mut buf = Buffer::from_text("abcdef");
        buf.replace_line(1, "abXdef").unwrap();
        let report = buf.undo().unwrap();
        assert_eq!(report.changed_column, Some(2));
        assert_eq!(buf.cursor(), Position::new(1, 2));
    }

    /// A group of many separate insertions undoes in linear time and
    /// leaves the cursor before the gap.
    #[test]
    fn test_undo_of_many_insertions_is_not_quadratic() {
        let text: String = (0..40_000).map(|i| format!("{i}\n")).collect();
        let mut buf = Buffer::from_text(&text);
        let start = std::time::Instant::now();
        buf.begin_group(GroupKind::Vi);
        for i in 0..40_000 {
            buf.insert_line_after(1 + i, Line::from("x"));
        }
        buf.end_group();
        buf.undo().unwrap();
        assert_eq!(buf.to_string(), text);
        assert_eq!(buf.cursor().line, 1);
        assert!(start.elapsed() < std::time::Duration::from_secs(20));
    }

    /// Inserting text with newlines into a line is one edit and one
    /// splice, not one saved copy of the line per character.
    #[test]
    fn test_insert_str_is_one_edit_and_one_splice() {
        let mut buf = Buffer::from_text("headTAIL");
        buf.set_cursor(Position::new(1, 4));
        buf.begin_group(GroupKind::Vi);
        buf.insert_str("a\nb\nc");
        buf.end_group();
        assert_eq!(buf.to_string(), "heada\nb\ncTAIL\n");
        assert_eq!(buf.cursor(), Position::new(3, 1));
        assert!(buf.history.last_group_len() <= 2);
        buf.undo().unwrap();
        assert_eq!(buf.to_string(), "headTAIL\n");

        let mut buf = Buffer::from_text("ab");
        buf.set_cursor(Position::new(1, 1));
        buf.insert_str("XY");
        assert_eq!(buf.to_string(), "aXYb\n");
        assert_eq!(buf.cursor(), Position::new(1, 3));

        let mut buf = Buffer::new();
        buf.insert_str("p\nq");
        assert_eq!(buf.to_string(), "p\nq\n");
        assert_eq!(buf.cursor(), Position::new(2, 1));
    }

    /// One level of undo: only the last command is kept, and it toggles.
    #[test]
    fn test_history_keeps_only_the_last_command() {
        let mut buf = Buffer::from_text("a");
        for c in ['b', 'c', 'd'] {
            buf.begin_group(GroupKind::Vi);
            buf.insert_str(&c.to_string());
            buf.end_group();
        }
        assert_eq!(buf.to_string(), "bcda\n");
        buf.undo().unwrap();
        assert_eq!(buf.to_string(), "bca\n");
        assert!(buf.undo().is_err());
        assert!(buf.can_redo());
        buf.redo().unwrap();
        assert!(buf.redo().is_err());
        buf.undo_toggle().unwrap();
        buf.undo_toggle().unwrap();
        assert_eq!(buf.to_string(), "bcda\n");
    }

    #[test]
    fn test_text_input_undo_keeps_the_entry_column() {
        let mut buf = Buffer::from_text("  abc def");
        buf.set_column(6);
        buf.begin_group(GroupKind::TextInput { keep_column: true });
        buf.insert_line_below(1).unwrap();
        buf.end_group();
        buf.set_line(2);
        buf.undo().unwrap();
        assert_eq!(buf.cursor(), Position::new(1, 6));
    }
}
