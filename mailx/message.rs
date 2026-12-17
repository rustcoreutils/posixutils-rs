//
// Copyright (c) 2025 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! A message's state and place in the store, its header fields as read
//! back from it, and address parsing.

use crate::error::Result;
use crate::store::Span;

/// How much of a message the user has seen.
///
/// This is the axis the `Status:` header records and the `:n`/`:o`/`:r`/`:u`
/// selectors ask about. It is kept apart from [`Disposition`] so that
/// deleting, preserving or saving a message does not forget whether it was
/// read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReadState {
    /// Never seen in any session; no `Status:` header.
    New,
    /// Seen in an earlier session but not read; `Status: O`.
    Unread,
    /// Read; `Status: RO`.
    Read,
}

/// What should become of a message when the mailbox is closed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Disposition {
    /// Nothing requested; the mailbox's own rules apply.
    Keep,
    /// Marked for deletion by `delete`.
    Deleted,
    /// Held in place by `hold` or `preserve`.
    Preserved,
    /// Written out by `save`, `Save`, or `write`.
    Saved,
}

impl ReadState {
    /// The `Status:` value recording this state, or `None` for a new message.
    pub fn status_value(&self) -> Option<&'static str> {
        match self {
            ReadState::New => None,
            ReadState::Unread => Some("O"),
            ReadState::Read => Some("RO"),
        }
    }

    /// Whether the message has yet to be read: `new` or `unread`.
    pub fn is_unread(&self) -> bool {
        matches!(self, ReadState::New | ReadState::Unread)
    }
}

impl Message {
    /// The state character shown in a header summary.
    ///
    /// A requested disposition is what the user most needs to see, so it wins
    /// over the read state rather than replacing it in the model.
    pub fn status_char(&self) -> char {
        match self.disposition {
            Disposition::Deleted => 'D',
            Disposition::Saved => '*',
            Disposition::Preserved => 'P',
            Disposition::Keep => match self.read {
                ReadState::New => 'N',
                ReadState::Unread => 'U',
                ReadState::Read => 'R',
            },
        }
    }

    /// Whether `delete` has marked the message.
    pub fn is_deleted(&self) -> bool {
        self.disposition == Disposition::Deleted
    }

    /// Whether the message is `old`: seen before, and not new or read (POSIX
    /// mailx, EXTENDED DESCRIPTION).
    pub fn is_old(&self) -> bool {
        self.read == ReadState::Unread
    }
}

/// A message in a mailbox: where it lies in the store, and its state.
///
/// Its text stays in the store, read back as [`Headers`] or a body when a
/// command needs it, so memory holds a fixed amount per message however
/// large the message is.
#[derive(Debug, Clone)]
pub struct Message {
    /// Lines the message occupies in the mailbox file, from its `From ` line
    /// up to the next message's.
    pub raw_lines: usize,
    /// Bytes the message occupies in the mailbox file, measured the same way.
    pub raw_bytes: usize,
    /// The `From ` line and kept header lines, as stored in the mailbox's
    /// store.
    pub head: Span,
    /// The body as stored, `From `-quoting included, without the framing
    /// line after it.
    pub body_span: Span,
    /// Whether the message's lines end in CRLF.
    pub crlf: bool,
    /// How much of the message the user has seen.
    pub read: ReadState,
    /// The read state recorded in the mailbox file, by its `Status:` header.
    pub loaded_read: ReadState,
    /// What should become of it when the mailbox closes.
    pub disposition: Disposition,
    /// Whether this message has been displayed
    pub displayed: bool,
    /// Set by the `mbox`/`touch` commands: force this message into the
    /// secondary mbox at quit even when the `hold` variable is set (POSIX
    /// mailx, Direct Messages to mbox).
    pub force_mbox: bool,
}

impl Message {
    pub fn new() -> Self {
        Message {
            raw_lines: 0,
            raw_bytes: 0,
            head: Span::default(),
            body_span: Span::default(),
            crlf: false,
            read: ReadState::New,
            loaded_read: ReadState::New,
            disposition: Disposition::Keep,
            displayed: false,
            force_mbox: false,
        }
    }

    /// The message's size in bytes as stored, framing and `Status:` included.
    pub fn size(&self) -> usize {
        self.raw_bytes
    }

    /// The lines the message occupies as stored, folded header lines included.
    pub fn line_count(&self) -> usize {
        self.raw_lines
    }
}

/// A message's `From ` line and header fields, read from the store.
///
/// The lines are the bytes in the mailbox file: mail need not be UTF-8, and
/// a message is shown and copied exactly as it arrived.
#[derive(Debug, Default)]
pub struct Headers {
    /// The `From ` line, without its newline.
    pub from_line: Vec<u8>,
    /// The header lines in order, each with its folded continuations.
    pub lines: Vec<Vec<u8>>,
    /// The fields as (lowercase name, unfolded value); a field may appear
    /// more than once, and lookups take the first.
    fields: Vec<(String, String)>,
}

impl Headers {
    /// Parse a stored head: a `From ` line, then header lines.
    pub fn parse(head: &[u8]) -> Headers {
        let mut lines = head
            .split_inclusive(|&b| b == b'\n')
            .map(|l| l.strip_suffix(b"\n").unwrap_or(l));
        let mut headers = Headers {
            from_line: lines.next().unwrap_or_default().to_vec(),
            ..Headers::default()
        };
        for line in lines {
            if line.starts_with(b" ") || line.starts_with(b"\t") {
                if let Some(last) = headers.lines.last_mut() {
                    last.push(b'\n');
                    last.extend_from_slice(line);
                }
                if let Some((_, value)) = headers.fields.last_mut() {
                    value.push(' ');
                    value.push_str(String::from_utf8_lossy(line).trim());
                }
            } else if let Some(colon) = line.iter().position(|&b| b == b':') {
                let name = String::from_utf8_lossy(&line[..colon]).to_lowercase();
                let value = String::from_utf8_lossy(&line[colon + 1..])
                    .trim()
                    .to_string();
                headers.fields.push((name, value));
                headers.lines.push(line.to_vec());
            }
        }
        headers
    }

    /// The value of the first `name` field, compared without regard to case.
    pub fn get_header(&self, name: &str) -> Option<&str> {
        self.fields
            .iter()
            .find(|(field, _)| field.eq_ignore_ascii_case(name))
            .map(|(_, value)| value.as_str())
    }

    /// The `From:` value, or `(unknown)`.
    pub fn from(&self) -> &str {
        self.get_header("from").unwrap_or("(unknown)")
    }

    /// The `Subject:` value, or `(no subject)`.
    pub fn subject(&self) -> &str {
        self.get_header("subject").unwrap_or("(no subject)")
    }

    /// The `To:` value, or empty.
    pub fn to(&self) -> &str {
        self.get_header("to").unwrap_or("")
    }

    /// The `Date:` value, or empty.
    pub fn date(&self) -> &str {
        self.get_header("date").unwrap_or("")
    }

    /// The `From ` line as text, for parsing the sender and date out of it.
    pub fn envelope(&self) -> std::borrow::Cow<'_, str> {
        String::from_utf8_lossy(&self.from_line)
    }
}

/// The bare address of one mailbox written in a header: `Name <a@b>`,
/// `"Smith, J" <a@b>` and `a@b (Name)` are all `a@b`.
///
/// Follows the RFC 5322 syntax far enough to tell the address from its
/// decoration: a quoted string or a `(comment)` may contain `<`, `>`, or a
/// comma without meaning anything. The angle address ends at the first `>`
/// outside them and begins at the last `<` before it, so a stray `<` in a
/// display name (`Bob >_< Smith <bob@x>`) is passed over; anything after that
/// `>` is ignored. An unclosed `<`, as in `Name <a@b`, still introduces the
/// address. With no angle address, the text outside comments is the address.
pub fn extract_address(s: &str) -> String {
    let mut plain = String::new();
    let mut angle: Option<String> = None;
    let mut in_quote = false;
    let mut depth = 0usize;
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if let Some(a) = angle.as_mut() {
            match c {
                // Anything after the angle address is not part of it.
                '>' => return a.trim().to_string(),
                // A later `<` starts the angle address afresh.
                '<' => a.clear(),
                _ => a.push(c),
            }
            continue;
        }
        match c {
            '\\' if in_quote || depth > 0 => {
                let escaped = chars.next();
                if in_quote {
                    plain.push(c);
                    plain.extend(escaped);
                }
            }
            '"' if depth == 0 => {
                in_quote = !in_quote;
                plain.push(c);
            }
            _ if in_quote => plain.push(c),
            '(' => depth += 1,
            ')' if depth > 0 => depth -= 1,
            _ if depth > 0 => {}
            '<' => angle = Some(String::new()),
            _ => plain.push(c),
        }
    }
    if let Some(a) = angle {
        return a.trim().to_string();
    }
    plain.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// Extract login name from an email address
pub fn extract_login(addr: &str) -> String {
    let mut addr = extract_address(addr);
    if let Some(at) = addr.find('@') {
        addr.truncate(at);
    }
    addr
}

/// The login name of a message's author, usable as a filename component.
///
/// `Save`, `Copy`, `followup`, and `Followup` name a file after the author
/// (POSIX mailx, Save Messages), and the value comes straight out of a header
/// the sender controls. It is checked against a conservative allow-list rather
/// than a list of things to reject: a login is a login, and anything else -- a
/// path separator, a shell metacharacter, a leading `-` that would read as an
/// option -- means the header is not naming one. Rejecting beats sanitizing,
/// since a silently rewritten name is also a file the user did not ask for.
pub fn author_filename(from: &str) -> Result<String> {
    let login = extract_login(from);
    let acceptable = |c: char| c.is_ascii_alphanumeric() || matches!(c, '.' | '-' | '_' | '+');
    if login.is_empty()
        || login.starts_with('-')
        || login.starts_with('.')
        || !login.chars().all(acceptable)
    {
        return Err(format!("{}: invalid author name", from).into());
    }
    Ok(login)
}
