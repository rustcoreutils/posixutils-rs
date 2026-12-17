//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Error types for the vi editor.

use std::fmt;
use std::io;

/// Result type alias for vi operations.
pub type Result<T> = std::result::Result<T, ViError>;

/// All possible errors in the vi editor.
#[derive(Debug)]
pub enum ViError {
    /// I/O error (file operations, terminal).
    Io(io::Error),
    /// Invalid command or motion.
    InvalidCommand(String),
    /// Motion failed (e.g., cursor at buffer boundary).
    MotionFailed(String),
    /// No previous search pattern.
    NoPreviousSearch,
    /// Pattern not found.
    PatternNotFound(String),
    /// No previous substitution.
    NoPreviousSubstitution,
    /// Mark not set.
    MarkNotSet(char),
    /// Buffer is empty.
    EmptyBuffer,
    /// Invalid address.
    InvalidAddress(String),
    /// Invalid range.
    InvalidRange(String),
    /// File not found.
    FileNotFound(String),
    /// File modified since last write.
    FileModified,
    /// Read-only mode.
    ReadOnly,
    /// More files remain in the argument list (`:q` without `!`).
    MoreFiles,
    /// Target file exists and is not the current pathname (write rules 3/5).
    FileExists(String),
    /// A write that failed after it had begun to change the file, which may
    /// now hold part of the new contents and part of the old.
    WriteIncomplete(String, io::Error),
    /// The file to be written is no longer as it was read or last written:
    /// something else changed it.
    FileChanged(String),
    /// Partial write over an existing file (write rule 6; not overridable).
    PartialWriteExists(String),
    /// Invalid option.
    InvalidOption(String),
    /// Invalid regular expression.
    InvalidRegex(String),
    /// No alternate file.
    NoAlternateFile,
    /// No file name.
    NoFileName,
    /// Interrupted by signal.
    Interrupted,
    /// Nothing to undo.
    NothingToUndo,
    /// At first change (cannot undo further).
    AtFirstChange,
    /// Invalid buffer name.
    InvalidBuffer(char),
    /// Buffer is empty (for put operations).
    BufferEmpty(char),
    /// Line too long.
    LineTooLong,
    /// Count out of range.
    CountOutOfRange,
    /// `:pop` or `^T` with nothing left to return to.
    TagStackEmpty,
    /// `:unmap` naming something that is not in that mode's map list (POSIX ex
    /// `unmap`). Carries the `lhs` and whether `!` was given.
    NoSuchMap(String, bool),
    /// `:una` naming something that is not an abbreviation.
    NoSuchAbbreviation(String),
    /// Maps that expand into one another without ever yielding a key.
    MapLoop,
    /// What a count asks to add is more than one command may.
    TextTooLong,
    /// Invalid line number.
    InvalidLine(usize),
    /// Invalid pattern.
    InvalidPattern(String),
    /// Shell command error.
    ShellError(String),
    /// No previous shell command.
    NoPreviousCommand,
}

impl fmt::Display for ViError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ViError::Io(e) => f.write_str(&plib::diag::io_error_text(e)),
            ViError::InvalidCommand(s) => write!(f, "Invalid command: {}", s),
            ViError::MotionFailed(s) => write!(f, "{}", s),
            ViError::NoPreviousSearch => write!(f, "No previous search pattern"),
            ViError::PatternNotFound(p) => write!(f, "Pattern not found: {}", p),
            ViError::NoPreviousSubstitution => write!(f, "No previous substitution"),
            ViError::MarkNotSet(c) => write!(f, "Mark not set: '{}'", c),
            ViError::EmptyBuffer => write!(f, "Empty buffer"),
            ViError::InvalidAddress(s) => write!(f, "Invalid address: {}", s),
            ViError::InvalidRange(s) => write!(f, "Invalid range: {}", s),
            ViError::FileNotFound(s) => write!(f, "File not found: {}", s),
            ViError::FileModified => write!(f, "No write since last change"),
            ViError::ReadOnly => write!(f, "Read-only mode"),
            ViError::MoreFiles => write!(f, "No write since last change (more files to edit)"),
            ViError::FileExists(p) => write!(f, "File exists: {} (use ! to override)", p),
            ViError::WriteIncomplete(p, e) => {
                write!(
                    f,
                    "{}: write failed part way, the file may be damaged: {}",
                    p, e
                )
            }
            ViError::FileChanged(p) => {
                write!(f, "{}: changed since it was read (use ! to override)", p)
            }
            ViError::PartialWriteExists(p) => {
                write!(f, "File exists: {} (partial write cannot be forced)", p)
            }
            ViError::InvalidOption(s) => write!(f, "Invalid option: {}", s),
            ViError::InvalidRegex(s) => write!(f, "Invalid regular expression: {}", s),
            ViError::NoAlternateFile => write!(f, "No alternate file"),
            ViError::NoFileName => write!(f, "No file name"),
            ViError::Interrupted => write!(f, "Interrupted"),
            ViError::NothingToUndo => write!(f, "Nothing to undo"),
            ViError::AtFirstChange => write!(f, "Already at oldest change"),
            ViError::InvalidBuffer(c) => write!(f, "Invalid buffer: \"{}\"", c),
            ViError::BufferEmpty(c) => write!(f, "Buffer \"{}\" is empty", c),
            ViError::LineTooLong => write!(f, "Line too long"),
            ViError::CountOutOfRange => write!(f, "Count out of range"),
            ViError::TagStackEmpty => write!(f, "tag stack empty"),
            ViError::NoSuchMap(lhs, bang) => {
                let list = if *bang { "text input" } else { "command" };
                write!(f, "no {} mode map for: {}", list, lhs)
            }
            ViError::NoSuchAbbreviation(lhs) => write!(f, "no such abbreviation: {}", lhs),
            ViError::MapLoop => write!(f, "map expands without end"),
            ViError::TextTooLong => write!(f, "Resulting text too long"),
            ViError::InvalidLine(n) => write!(f, "Invalid line: {}", n),
            ViError::InvalidPattern(s) => write!(f, "Invalid pattern: {}", s),
            ViError::ShellError(s) => write!(f, "Shell error: {}", s),
            ViError::NoPreviousCommand => write!(f, "No previous command"),
        }
    }
}

impl std::error::Error for ViError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            ViError::Io(e) => Some(e),
            _ => None,
        }
    }
}

impl From<io::Error> for ViError {
    fn from(e: io::Error) -> Self {
        ViError::Io(e)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_error_display() {
        let err = ViError::MarkNotSet('a');
        assert_eq!(format!("{}", err), "Mark not set: 'a'");
    }

    #[test]
    fn test_io_error_conversion() {
        let io_err = io::Error::new(io::ErrorKind::NotFound, "file not found");
        let vi_err: ViError = io_err.into();
        assert!(matches!(vi_err, ViError::Io(_)));
    }

    #[test]
    fn io_error_display_has_no_os_error_suffix() {
        let io_err = std::fs::File::open("/nonexistent-dir/x").unwrap_err();
        let expected = plib::diag::io_error_text(&io_err);
        assert_eq!(ViError::Io(io_err).to_string(), expected);
    }
}
