//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The undo journal.
//!
//! Every change to the edit buffer is one of two primitives -- a splice of
//! whole lines, or an edit of one line in place -- and the buffer records
//! each as a [`Splice`] here as it makes it.  Nothing outside the buffer
//! describes its own edits, so an edit cannot go unrecorded or be recorded
//! wrongly.
//!
//! A splice keeps the lines it removed, identities included, so undoing it
//! puts back the very lines that went: marks on them come back with them
//! (POSIX 95447-95448) and a moved line is the same line.  The inverse of a
//! splice is a splice, so undo and redo are one operation.

use crate::buffer::{Entry, LineId, Position};
use crate::error::{Result, ViError};

/// One recorded change: at line index `at` (from 0), `removed` were taken
/// out and `added` lines put in their place.
#[derive(Debug)]
pub struct Splice {
    pub(crate) at: usize,
    pub(crate) removed: Vec<Entry>,
    pub(crate) added: usize,
}

/// What kind of command a group is, for where `u` leaves the cursor
/// (vi.md 121548-121565).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GroupKind {
    /// A vi command that is not text input.
    Vi,
    /// An ex command: `u` leaves the cursor on the first non-blank.
    Ex,
    /// A text input command.  `keep_column` for `C c O o R S s`, after
    /// whose undo the column is the one the command was entered at.
    TextInput { keep_column: bool },
}

/// One command's changes, in the order made.
#[derive(Debug)]
pub struct Group {
    pub(crate) splices: Vec<Splice>,
    /// The cursor when the command began.
    pub(crate) entry: Position,
    pub(crate) kind: GroupKind,
}

/// The undo history of one edit buffer: the last command, either way.
///
/// POSIX has one level of undo: `u` reverses the last command that changed
/// the buffer, including an undo.  Only the last command is reachable --
/// done, to undo, or undone, to redo -- so that is all this keeps, and a
/// long session's history costs no more than its last command.
///
/// A command is one entry: POSIX makes a global, a visual-mode command, a
/// buffer execution and a map expansion each a single command, and a
/// change operator is a removal plus a text input session.
#[derive(Debug, Default)]
pub struct History {
    /// The last command, as it can be reversed now.
    last: Option<Group>,
    /// Whether `last` is an undone command, which reversing redoes.
    undone: bool,
    /// The command being recorded, while one is.
    open: Option<Group>,
    /// Nesting depth of [`History::begin_group`]; the outermost wins.
    depth: usize,
    /// The current line, by identity, as it was when it became current,
    /// for `U` (vi.md 121567-121569).
    original: Option<(LineId, String)>,
}

impl History {
    /// Begin one command's group.  Nests: a map expansion or buffer
    /// execution opens a group around commands that open their own.
    pub fn begin_group(&mut self, entry: Position, kind: GroupKind) {
        self.depth += 1;
        if self.depth == 1 {
            self.open = Some(Group {
                splices: Vec::new(),
                entry,
                kind,
            });
        }
    }

    /// End the current command's group.  One that changed nothing is not
    /// a command for `u`, which reverses the last that did.
    pub fn end_group(&mut self) {
        if self.depth == 0 {
            return;
        }
        self.depth -= 1;
        if self.depth > 0 {
            return;
        }
        if let Some(group) = self.open.take().filter(|g| !g.splices.is_empty()) {
            self.settle(group);
        }
    }

    /// Make `group`, a command just done, the last command.
    fn settle(&mut self, group: Group) {
        self.last = Some(group);
        self.undone = false;
    }

    /// Set the kind of the open group, once the command knows what it is
    /// (a change operator becomes text input when its session starts).
    pub fn set_kind(&mut self, kind: GroupKind) {
        if let Some(group) = &mut self.open {
            group.kind = kind;
        }
    }

    /// Record a change.  Outside any group it is a command by itself.
    pub(crate) fn record(&mut self, splice: Splice, cursor: Position) {
        match &mut self.open {
            Some(group) => group.splices.push(splice),
            None => self.settle(Group {
                splices: vec![splice],
                entry: cursor,
                kind: GroupKind::Vi,
            }),
        }
    }

    /// Whether the open group's last change already saved line `id`, at
    /// index `at`, as it stood before the group touched it -- so a further
    /// edit of it in place needs no record of its own.  Typing on a line
    /// is one record per line, not one per key.
    pub(crate) fn covers(&self, at: usize, id: LineId) -> bool {
        self.open
            .as_ref()
            .and_then(|g| g.splices.last())
            .is_some_and(|s| {
                s.at == at && s.added == 1 && s.removed.len() == 1 && s.removed[0].id == id
            })
    }

    /// Close what the open group has recorded so far as a command of its
    /// own, and go on recording into an empty group.  An undo inside one
    /// command -- `u` in a map, a buffer execution or a `:g` list --
    /// reverses the change made just before it (95442), and the open
    /// group's changes, recorded by index, must not outlive a reversal they
    /// did not see.
    fn close_open_changes(&mut self) {
        if let Some(group) = self.open.as_mut().filter(|g| !g.splices.is_empty()) {
            let done = Group {
                splices: std::mem::take(&mut group.splices),
                entry: group.entry,
                kind: group.kind,
            };
            self.settle(done);
        }
    }

    /// The last command, to reverse whichever way it went: `u` after an
    /// undo redoes (95442).  Also says whether reversing it is an undo.
    pub(crate) fn take_for_toggle(&mut self) -> Result<(Group, bool)> {
        self.close_open_changes();
        let group = self.last.take().ok_or(ViError::NothingToUndo)?;
        Ok((group, !self.undone))
    }

    /// The last command, to undo; an error if it is undone already.
    pub(crate) fn take_undo(&mut self) -> Result<Group> {
        self.close_open_changes();
        if self.undone {
            return Err(ViError::NothingToUndo);
        }
        self.last.take().ok_or(ViError::NothingToUndo)
    }

    /// The last command, to redo; an error unless it is undone.
    pub(crate) fn take_redo(&mut self) -> Result<Group> {
        self.close_open_changes();
        if !self.undone {
            return Err(ViError::AtFirstChange);
        }
        self.last.take().ok_or(ViError::AtFirstChange)
    }

    /// File the inverse of a command just reversed, as the last command:
    /// undone if the reversal was an undo.
    pub(crate) fn file(&mut self, inverse: Group, was_undo: bool) {
        self.last = Some(inverse);
        self.undone = was_undo;
    }

    /// The number of changes in the last command recorded.
    #[cfg(test)]
    pub(crate) fn last_group_len(&self) -> usize {
        self.last.as_ref().map_or(0, |g| g.splices.len())
    }

    /// Whether there is a command to undo.
    pub fn can_undo(&self) -> bool {
        self.last.is_some() && !self.undone
    }

    /// Whether there is an undone command to redo.
    pub fn can_redo(&self) -> bool {
        self.last.is_some() && self.undone
    }

    /// Note line `id` as the current line.  When it was not already, its
    /// content now is what `U` restores: between commands nothing changes
    /// the buffer, so this is the line as it became current.
    pub(crate) fn sync_original(&mut self, id: LineId, content: impl FnOnce() -> String) {
        if self.original.as_ref().is_none_or(|(have, _)| *have != id) {
            self.original = Some((id, content()));
        }
    }

    /// What `U` restores line `id` to, if it is the line last noted.
    pub(crate) fn original(&self, id: LineId) -> Option<&str> {
        match &self.original {
            Some((have, text)) if *have == id => Some(text),
            _ => None,
        }
    }

    /// Replace what `U` restores, so a second `U` undoes the first.
    pub(crate) fn set_original(&mut self, id: LineId, content: String) {
        self.original = Some((id, content));
    }
}

/// Where `u` leaves the cursor, as the change it reversed decides.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct UndoReport {
    /// The line: the first added or changed, else the one before the
    /// first deleted (0 for none), else 1 (vi.md 121548-121549, ex.md
    /// 95449-95453).
    pub line: usize,
    /// For a change to one line in place, the first column that differs.
    pub changed_column: Option<usize>,
    /// The reversed command's kind and where it began.
    pub kind: GroupKind,
    pub entry: Position,
}
