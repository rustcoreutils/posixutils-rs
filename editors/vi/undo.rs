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
//! wrongly: the hand-written records this replaces were the source of a
//! long run of undo bugs (an unrecorded removal made the next `u` destroy
//! unrelated text).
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

/// The undo and redo history of one edit buffer.
///
/// Each entry is one *command*: POSIX (ex `undo`, 95442-95445) makes a
/// global, a visual-mode command, a buffer execution and a map expansion
/// each a single command, and a change operator is a removal plus a text
/// input session.
#[derive(Debug, Default)]
pub struct History {
    undo: Vec<Group>,
    redo: Vec<Group>,
    /// The command being recorded, while one is.
    open: Option<Group>,
    /// Nesting depth of [`History::begin_group`]; the outermost wins.
    depth: usize,
    /// Whether the last change was an undo, so `u` alternates (95442).
    last_was_undo: bool,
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

    /// End the current command's group.  One that changed nothing leaves
    /// no entry, which `u` would otherwise consume silently.
    pub fn end_group(&mut self) {
        if self.depth == 0 {
            return;
        }
        self.depth -= 1;
        if self.depth > 0 {
            return;
        }
        if let Some(group) = self.open.take().filter(|g| !g.splices.is_empty()) {
            self.undo.push(group);
        }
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
        self.redo.clear();
        self.last_was_undo = false;
        match &mut self.open {
            Some(group) => group.splices.push(splice),
            None => self.undo.push(Group {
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
            self.undo.push(done);
        }
    }

    /// The command to undo.  `u` after an undo redoes (95442), so this is
    /// the last undone command then.
    pub(crate) fn take_for_toggle(&mut self) -> Result<(Group, bool)> {
        self.close_open_changes();
        if self.last_was_undo {
            Ok((self.take_redo()?, false))
        } else {
            Ok((self.take_undo()?, true))
        }
    }

    pub(crate) fn take_undo(&mut self) -> Result<Group> {
        self.close_open_changes();
        self.undo.pop().ok_or(ViError::NothingToUndo)
    }

    pub(crate) fn take_redo(&mut self) -> Result<Group> {
        self.close_open_changes();
        self.redo.pop().ok_or(ViError::AtFirstChange)
    }

    /// File the inverse of a command just reversed: on the redo stack if
    /// it was an undo, else back on the undo stack.
    pub(crate) fn file(&mut self, inverse: Group, was_undo: bool) {
        if was_undo {
            self.redo.push(inverse);
        } else {
            self.undo.push(inverse);
        }
        self.last_was_undo = was_undo;
    }

    /// The number of changes in the last command recorded.
    #[cfg(test)]
    pub(crate) fn last_group_len(&self) -> usize {
        self.undo.last().map_or(0, |g| g.splices.len())
    }

    /// Whether there is anything to undo.
    pub fn can_undo(&self) -> bool {
        !self.undo.is_empty()
    }

    /// Whether there is anything to redo.
    pub fn can_redo(&self) -> bool {
        !self.redo.is_empty()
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
