//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Text a count repeats -- `[count]p`, `[count]i` -- built within a bound,
//! so that a count too large is an error rather than a machine run out of
//! memory or an allocation that aborts the editor.

use super::{Entry, Line};
use crate::error::{Result, ViError};

/// The most memory one command may add to the buffer.
pub const MAX_ADDED: usize = 1 << 30;

/// What a line costs beyond its text: its entry, and the allocation that
/// holds the text.
const LINE_COST: usize = std::mem::size_of::<Entry>() + 16;

/// Refuse `count` copies of `bytes` bytes making `lines` lines each, if
/// they would cost more than [`MAX_ADDED`].
fn check(bytes: usize, lines: usize, count: usize) -> Result<()> {
    lines
        .checked_mul(LINE_COST)
        .and_then(|cost| cost.checked_add(bytes))
        .and_then(|each| each.checked_mul(count))
        .filter(|&total| total <= MAX_ADDED)
        .map(|_| ())
        .ok_or(ViError::TextTooLong)
}

/// `count` copies of `text`, as one string.
pub fn repeat(text: &str, count: usize) -> Result<String> {
    // Nothing, however many times, is nothing: and no count to loop over.
    if text.is_empty() {
        return Ok(String::new());
    }
    check(text.len(), text.matches('\n').count(), count)?;
    let mut out = String::new();
    out.try_reserve_exact(text.len() * count)
        .map_err(|_| ViError::TextTooLong)?;
    for _ in 0..count {
        out.push_str(text);
    }
    Ok(out)
}

/// `count` copies of `lines`, as lines.
pub fn repeat_lines(lines: &[&str], count: usize) -> Result<Vec<Line>> {
    if lines.is_empty() {
        return Ok(Vec::new());
    }
    let bytes = lines.iter().map(|l| l.len()).sum();
    check(bytes, lines.len(), count)?;
    let mut out = Vec::new();
    out.try_reserve_exact(lines.len() * count)
        .map_err(|_| ViError::TextTooLong)?;
    for _ in 0..count {
        out.extend(lines.iter().map(|l| Line::from(*l)));
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_repeat_within_and_past_the_bound() {
        assert_eq!(repeat("ab\n", 3).unwrap(), "ab\nab\nab\n");
        assert_eq!(repeat("", usize::MAX).unwrap(), "");
        assert!(matches!(
            repeat("abc", 2_000_000_000),
            Err(ViError::TextTooLong)
        ));
        assert!(matches!(
            repeat("abc", usize::MAX),
            Err(ViError::TextTooLong)
        ));
        assert!(matches!(
            repeat_lines(&["a"], 100_000_000),
            Err(ViError::TextTooLong)
        ));
        assert_eq!(repeat_lines(&["a", "b"], 2).unwrap().len(), 4);
        assert!(repeat_lines(&[], usize::MAX).unwrap().is_empty());
    }
}
