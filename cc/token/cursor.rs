//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// The token stream a preprocessing pass reads.
//

use super::lexer::{Token, TokenType, TokenValue};
use crate::strings::StringId;

/// Where the token just read came from.
///
/// The distinction is load-bearing once macro expansion pushes its result back
/// in front of the cursor: a `#` that came out of an expansion is not a
/// directive (C17 6.10.3p11 makes that undefined), so directive recognition
/// asks this rather than assuming.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Provenance {
    /// Read from the file being preprocessed.
    Main,
    /// Read from a macro expansion pushed back in front of the file.
    Expansion,
}

/// One entry on the pushback stack: either a token waiting to be read or a
/// marker closing an active macro expansion's scope.
enum PushItem {
    Token(Token, Provenance),
    /// Popped once every token of `StringId`'s expansion has been consumed,
    /// re-enabling that macro for subsequent tokens (C17 6.10.3.4p2).
    EndMacro(StringId),
    /// Trailing whitespace left at the end of a macro expansion (e.g. from an
    /// empty macro or empty parameter after whitespace inside the expansion),
    /// to be handed to whichever token follows the expansion.
    TrailingSpace,
}

/// A token stream that can be pushed back onto.
///
/// [`push_expansion_for`](Self::push_expansion_for) puts the substituted body
/// of a macro back in front of the cursor instead of into the output, so
/// rescanning is just the same loop reading on, and an expansion that ends
/// mid-call can finish it from the rest of the file.
///
/// Each pushed macro expansion is bracketed at its bottom by a
/// [`PushItem::EndMacro`] sentinel while its `StringId` sits in
/// `active_macros`. [`peek`](Self::peek) looks past sentinels so
/// `CALL(ADD)(10, 32)` can still see `(` in the file; [`take`](Self::take)
/// pops sentinels as tokens are consumed and blue-paints (`token.no_expand =
/// true`) any identifier matching a currently active macro.
pub(super) struct TokenCursor {
    /// The file, in order.
    main: std::vec::IntoIter<Token>,
    /// Pending tokens and end-of-expansion sentinels, held reversed so `pop`
    /// yields the next item. An expansion's output is not the only thing that
    /// gets pushed here: recovery from a malformed construct puts untouched
    /// *file* tokens back, and those have to stay file tokens or the rest of
    /// the file stops being preprocessed.
    pushback: Vec<PushItem>,
    /// Macros whose expansions are currently being rescanned (plus any active
    /// macros inherited by an argument pre-expansion sub-stream).
    active_macros: Vec<StringId>,
    /// Where the token most recently returned by `next` came from.
    last: Provenance,
    /// Spacing an expansion left for whichever token comes next.
    pending_spacing: Option<(bool, bool)>,
}

impl TokenCursor {
    pub(super) fn new(tokens: Vec<Token>) -> Self {
        Self::new_with_active(tokens, &[])
    }

    /// Create a cursor that starts with `active` macros already disabled
    /// (used when pre-expanding a macro argument inside an enclosing macro
    /// expansion).
    pub(super) fn new_with_active(tokens: Vec<Token>, active: &[StringId]) -> Self {
        Self {
            main: tokens.into_iter(),
            pushback: Vec::new(),
            active_macros: active.to_vec(),
            last: Provenance::Main,
            pending_spacing: None,
        }
    }

    /// Macros currently active on this cursor's expansion stack.
    pub(super) fn active_macros(&self) -> &[StringId] {
        &self.active_macros
    }

    /// The next token without consuming it, from the pushback if there is one
    /// and from the file otherwise. A comment kept for `-C` and any
    /// end-of-expansion sentinels are passed over, as [`next`](Iterator::next)
    /// passes them.
    pub(super) fn peek(&self) -> Option<&Token> {
        self.pushback
            .iter()
            .rev()
            .filter_map(|item| match item {
                PushItem::Token(token, _) => Some(token),
                PushItem::EndMacro(_) | PushItem::TrailingSpace => None,
            })
            .chain(self.main.as_slice())
            .find(|t| t.typ != TokenType::Comment)
    }

    /// [`peek`](Self::peek), a comment kept for `-C` included.
    pub(super) fn peek_or_comment(&self) -> Option<&Token> {
        self.pushback
            .iter()
            .rev()
            .find_map(|item| match item {
                PushItem::Token(token, _) => Some(token),
                PushItem::EndMacro(_) | PushItem::TrailingSpace => None,
            })
            .or_else(|| self.main.as_slice().first())
    }

    /// The next token, a comment kept for `-C` included: what the main
    /// preprocessing loop reads, the one place a comment can reach the
    /// output. Every other reader -- a directive, a macro's arguments --
    /// sees past it with [`next`](Iterator::next).
    pub(super) fn next_or_comment(&mut self) -> Option<Token> {
        let token = self.take()?;
        Some(self.with_pending_spacing(token))
    }

    /// The next token, its spacing as it is.
    fn take(&mut self) -> Option<Token> {
        let mut token = loop {
            match self.pushback.pop() {
                Some(PushItem::EndMacro(id)) => {
                    if let Some(pos) = self.active_macros.iter().rposition(|&m| m == id) {
                        self.active_macros.remove(pos);
                    }
                }
                Some(PushItem::TrailingSpace) => {
                    self.merge_pending_spacing(true, false);
                }
                Some(PushItem::Token(token, provenance)) => {
                    self.last = provenance;
                    break token;
                }
                None => {
                    self.last = Provenance::Main;
                    break self.main.next()?;
                }
            }
        };
        if !self.active_macros.is_empty() {
            if let TokenValue::Ident(id) = token.value {
                if self.active_macros.contains(&id) {
                    token.no_expand = true;
                }
            }
        }
        Some(token)
    }

    /// `token`, given the spacing an expansion left for whatever comes next.
    ///
    /// Added to, never taken away. The flags describe where the invocation
    /// stood, and the token they land on is the expansion's first -- unless
    /// the expansion was empty, in which case it is the next token of the
    /// *file*, which already knows where it stands. Overwriting would make
    /// an empty expansion swallow the following line break.
    fn with_pending_spacing(&mut self, mut token: Token) -> Token {
        if let Some((whitespace, newline)) = self.pending_spacing.take() {
            token
                .pos
                .set_whitespace(token.pos.whitespace() || whitespace);
            token.pos.set_newline(token.pos.newline() || newline);
        }
        token
    }

    /// Where the token most recently returned by [`next`](Iterator::next) came
    /// from. Meaningless before the first `next`, which is why it starts at
    /// `Main` rather than at something that would read as "unknown".
    pub(super) fn provenance(&self) -> Provenance {
        self.last
    }

    fn merge_pending_spacing(&mut self, whitespace: bool, newline: bool) {
        self.pending_spacing = match self.pending_spacing {
            Some((prev_ws, prev_nl)) => Some((prev_ws || whitespace, prev_nl || newline)),
            None => Some((whitespace, newline)),
        };
    }

    /// Whether pending whitespace remains unconsumed at the end of this stream
    /// (e.g. from a trailing empty macro expansion inside a macro argument).
    pub(super) fn has_pending_whitespace(&self) -> bool {
        self.pending_spacing.is_some_and(|(ws, _)| ws)
    }

    /// Put a macro expansion in front of the file, marking `macro_id` active
    /// while those tokens are rescanned.
    ///
    /// The tokens are read next, in the order given, and go through the same
    /// scanning as anything else. That is what makes rescanning free rather
    /// than a separate recursive pass over a separate vector, and it is what
    /// lets an expansion that ends mid-call finish the call from the rest of
    /// the file.
    ///
    /// `whitespace` and `newline` are the invocation's, and are handed to
    /// whichever token is yielded next -- from this expansion, or from the
    /// file if the expansion turns out to be empty. Stamping them onto
    /// `tokens[0]` instead loses them exactly when the expansion is empty or
    /// begins with a macro that expands to nothing.
    ///
    /// `trailing_ws` records whitespace left at the *end* of the expansion
    /// (for instance when a macro argument or trailing parameter expanded to
    /// empty after a space). When `tokens` is non-empty, a
    /// [`PushItem::TrailingSpace`] marker delivers it to the token after the
    /// expansion rather than the first token inside it.
    pub(super) fn push_expansion_for(
        &mut self,
        tokens: Vec<Token>,
        whitespace: bool,
        newline: bool,
        trailing_ws: bool,
        macro_id: Option<StringId>,
    ) {
        self.merge_pending_spacing(whitespace, newline);
        if tokens.is_empty() {
            if trailing_ws {
                self.merge_pending_spacing(true, false);
            }
            return;
        }
        let extra = usize::from(macro_id.is_some()) + usize::from(trailing_ws);
        self.pushback.reserve(tokens.len() + extra);
        if let Some(id) = macro_id {
            self.pushback.push(PushItem::EndMacro(id));
            self.active_macros.push(id);
        }
        if trailing_ws {
            self.pushback.push(PushItem::TrailingSpace);
        }
        self.pushback.extend(
            tokens
                .into_iter()
                .rev()
                .map(|t| PushItem::Token(t, Provenance::Expansion)),
        );
    }

    /// Put expansion tokens back in front of the file without opening a new
    /// active-macro scope (e.g., putting back an unexpanded token in
    /// `expand_ahead`).
    pub(super) fn push_expansion(&mut self, tokens: Vec<Token>, whitespace: bool, newline: bool) {
        self.push_expansion_for(tokens, whitespace, newline, false, None);
    }

    /// Put file tokens back, to be read again exactly as they were.
    ///
    /// This is recovery, not expansion: a construct was rejected and its tokens
    /// belong to the file, so they keep `Main` provenance and their own
    /// spacing. Pushing them as an expansion instead would stop `#` from being
    /// recognised as a directive, since directive dispatch asks where the token
    /// came from.
    pub(super) fn unread(&mut self, tokens: Vec<Token>) {
        self.pushback.reserve(tokens.len());
        self.pushback.extend(
            tokens
                .into_iter()
                .rev()
                .map(|t| PushItem::Token(t, Provenance::Main)),
        );
    }
}

impl Iterator for TokenCursor {
    type Item = Token;

    /// The next token that is not a comment kept for `-C`.
    fn next(&mut self) -> Option<Token> {
        let token = loop {
            let token = self.take()?;
            if token.typ != TokenType::Comment {
                break token;
            }
        };
        Some(self.with_pending_spacing(token))
    }
}
