//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Macro definition, substitution and expansion: turning a `#define` body into
// a replacement list, and a use of it back into tokens.
//
// A child module of `preprocess`, so these still reach `Preprocessor`'s
// private fields and the parent's helpers exactly as they did inline.
// `pub(super)` marks only what the parent, a sibling, or the tests call.
//

use super::*;

/// Compare two replacement lists, ignoring whitespace before the first token.
pub(super) fn replacement_lists_identical(a: &[MacroToken], b: &[MacroToken]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    a.iter().zip(b).enumerate().all(|(i, (x, y))| {
        x.typ == y.typ && x.value == y.value && (i == 0 || x.whitespace == y.whitespace)
    })
}

/// Strip the "begins a line" flag from a token being placed into a macro
/// expansion.
///
/// Nothing an expansion produces starts a line: C17 6.10.3p11 makes a
/// directive built by an expansion undefined, and `-E` breaks lines on this
/// flag. Argument tokens are the ones that carry it in, since they come
/// straight from the file and an argument list may span lines.
fn clear_newline(mut token: Token) -> Token {
    token.pos.set_newline(false);
    token
}

/// A function-like macro's arguments and the commas that separated them.
///
/// The commas are kept because `__VA_ARGS__` is the variadic arguments *with*
/// their separators (C17 6.10.3.1p2), spelled as written: `#__VA_ARGS__` of
/// `a , b` is `"a , b"`, and a comma rebuilt without its spacing gave
/// `"a, b"`.
pub(super) struct MacroCall {
    pub(super) args: Vec<Vec<Token>>,
    /// `commas[j]` separated `args[j]` from `args[j + 1]`.
    pub(super) commas: Vec<Token>,
}

/// The result of expanding a macro or pre-expanding one macro argument:
/// its emitted tokens plus whether trailing whitespace was left at the end
/// (for instance by an empty macro or empty parameter after a space).
pub(super) struct MacroExpansion {
    pub(super) tokens: Vec<Token>,
    pub(super) trailing_ws: bool,
}

impl MacroExpansion {
    pub(super) fn plain(tokens: Vec<Token>) -> Self {
        Self {
            tokens,
            trailing_ws: false,
        }
    }
}

/// One operand of the replacement list, as [`Preprocessor::paste_operand`]
/// emits it.
struct PasteOperand {
    /// The operand's tokens: one body token, or an argument as written.
    tokens: Vec<Token>,
    /// The spacing the operand stood with in the macro body.
    whitespace: bool,
    /// Whether a `##` stands between it and the operand before it.
    after_paste: bool,
}

impl<'a> Preprocessor<'a> {
    /// Resolve one `defined` operator: `defined X` or `defined ( X )`.
    ///
    /// `i` indexes the token just after `defined`. Returns the `0`/`1` it
    /// stands for and the index past the operand.
    fn resolve_defined(
        &self,
        tokens: &[Token],
        mut i: usize,
        pos: Position,
        idents: &IdentTable,
    ) -> (Token, usize) {
        let has_paren = matches!(
            tokens.get(i).map(|t| &t.value),
            Some(TokenValue::Special(code)) if *code == b'(' as u32
        );
        if has_paren {
            i += 1;
        }

        let is_defined = match tokens.get(i).map(|t| &t.value) {
            Some(TokenValue::Ident(id)) => {
                let defined = idents.get_opt(*id).is_some_and(|n| self.is_defined(n));
                i += 1;
                defined
            }
            _ => {
                diag::error(pos, &gettext("operator \"defined\" requires an identifier"));
                false
            }
        };

        if has_paren {
            let closed = matches!(
                tokens.get(i).map(|t| &t.value),
                Some(TokenValue::Special(code)) if *code == b')' as u32
            );
            if closed {
                i += 1;
            } else {
                diag::error(pos, &gettext("missing ')' after \"defined\""));
            }
        }

        (pp_number(if is_defined { "1" } else { "0" }, pos), i)
    }

    /// Expand macros in `#if`/`#elif` condition tokens.
    ///
    /// C17 6.10.1p1: macros are expanded, except for the operand of `defined`,
    /// and every identifier that survives becomes `0`.
    ///
    /// `defined` is recognised on both sides of expansion. Doing it only
    /// beforehand -- which is what the standard's wording literally describes
    /// -- left a `defined` that came *out* of an expansion to be zeroed along
    /// with everything else, so `#define D defined(FOO)` / `#if D` evaluated
    /// `0 (1)`. That form is undefined behaviour, but gcc, clang and MSVC all
    /// agree on the answer and the `IS_ENABLED(x)` idiom depends on it.
    pub(super) fn expand_if_tokens(
        &mut self,
        tokens: &[Token],
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        // Expand, with `defined` operands protected on the way through. The
        // condition decides whether to skip, so the expansion itself must not
        // be skipped: push a dummy active group.
        self.cond_stack.push(Conditional {
            state: CondState::Active,
            enclosing_skipping: false,
            had_true: true,
            seen_else: false,
            pos: Position::default(),
        });
        let saved_in_if = std::mem::replace(&mut self.in_if_condition, true);
        let expanded = self.preprocess(tokens.to_vec(), idents);
        self.in_if_condition = saved_in_if;
        self.cond_stack.pop();

        // Now resolve the operators, then zero whatever identifiers remain.
        let mut final_result = Vec::new();
        let mut i = 0;
        while i < expanded.len() {
            let token = &expanded[i];
            let TokenValue::Ident(id) = &token.value else {
                final_result.push(token.clone());
                i += 1;
                continue;
            };
            match idents.get_opt(*id) {
                Some("defined") => {
                    let (tok, next) = self.resolve_defined(&expanded, i + 1, token.pos, idents);
                    final_result.push(tok);
                    i = next;
                }
                // Still a macro name after expansion means it was blue-painted
                // by its own expansion; it is not defined *here*, so it is 0
                // like any other identifier.
                _ => {
                    final_result.push(pp_number("0", token.pos));
                    i += 1;
                }
            }
        }

        final_result
    }

    /// Convert tokens to macro body
    /// The index just past the `)` closing a `__VA_OPT__` whose identifier is
    /// at `i`, or `None` if it is not followed by a balanced `( ... )`.
    fn va_opt_extent(tokens: &[Token], i: usize) -> Option<usize> {
        let is_punct =
            |t: &Token, c: u8| matches!(&t.value, TokenValue::Special(code) if *code == c as u32);
        if !tokens.get(i + 1).is_some_and(|t| is_punct(t, b'(')) {
            return None;
        }
        // Balanced, because the content may itself contain parentheses --
        // `__VA_OPT__(f(a,b))` is one group, not a group ending at the inner
        // `)`.
        let mut depth = 0usize;
        for (j, t) in tokens.iter().enumerate().skip(i + 1) {
            if is_punct(t, b'(') {
                depth += 1;
            } else if is_punct(t, b')') {
                depth -= 1;
                if depth == 0 {
                    return Some(j + 1);
                }
            }
        }
        None
    }

    /// Where the comma is, if what has been built so far ends in the GNU
    /// `, ##` that precedes a `__VA_ARGS__`.
    ///
    /// Returns the index of the comma, so the caller can drop both it and the
    /// `##` and put a `__VA_OPT__(,)` group there instead.
    fn gnu_comma_elision(body: &[MacroToken]) -> Option<usize> {
        let n = body.len();
        if n < 2 || !matches!(body[n - 1].value, MacroTokenValue::Paste) {
            return None;
        }
        match body[n - 2].value {
            MacroTokenValue::Special(c) if c == b',' as u32 => Some(n - 2),
            _ => None,
        }
    }

    /// Build the flat marker group for a `__VA_OPT__(...)` whose identifier is
    /// at `at`, returning the tokens and the index just past the group.
    ///
    /// `end` inside the `VaOptStart` is relative to the group, and is fixed up
    /// by [`Self::patch_va_opt_end`] once the caller knows where the group
    /// landed in the body.
    #[allow(clippy::too_many_arguments)]
    fn build_va_opt(
        &self,
        tokens: &[Token],
        at: usize,
        stringify: bool,
        whitespace: bool,
        params: &[MacroParam],
        variadic_name: Option<&str>,
        is_function: bool,
        idents: &IdentTable,
    ) -> Option<(Vec<MacroToken>, usize)> {
        let after_close = Self::va_opt_extent(tokens, at)?;
        // The content goes through the same analysis, so `#param`, `##` and
        // `__VA_ARGS__` inside the group mean what they mean anywhere else.
        let mut inner = self.tokens_to_macro_body_inner(
            &tokens[at + 2..after_close - 1],
            params,
            variadic_name,
            is_function,
            true,
            true,
            idents,
        );
        // Leading whitespace immediately after `(` in `__VA_OPT__( x )` is
        // stripped, matching raw macro argument collection (gcc / clang).
        if let Some(first) = inner.first_mut() {
            first.whitespace = false;
        }
        let mut group = Vec::with_capacity(inner.len() + 2);
        group.push(MacroToken {
            typ: TokenType::Ident,
            value: MacroTokenValue::VaOptStart { end: 0, stringify },
            whitespace,
            spelling: Spelling::Canonical,
        });
        group.extend(inner);
        group.push(MacroToken {
            typ: TokenType::Ident,
            value: MacroTokenValue::VaOptEnd,
            whitespace: false,
            spelling: Spelling::Canonical,
        });
        Some((group, after_close))
    }

    /// Fill in the `end` of the group that was just pushed onto `body`.
    fn patch_va_opt_end(body: &mut [MacroToken]) {
        let end = body.len();
        // The group is the tail; its start is the last unfilled marker.
        for i in (0..body.len()).rev() {
            if let MacroTokenValue::VaOptStart { end: slot, .. } = &mut body[i].value {
                if *slot == 0 {
                    *slot = end;
                    return;
                }
            }
        }
    }

    pub(super) fn tokens_to_macro_body(
        &self,
        tokens: &[Token],
        params: &[MacroParam],
        variadic_name: Option<&str>,
        is_function: bool,
        is_variadic: bool,
        idents: &IdentTable,
    ) -> Vec<MacroToken> {
        self.tokens_to_macro_body_inner(
            tokens,
            params,
            variadic_name,
            is_function,
            is_variadic,
            false,
            idents,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn tokens_to_macro_body_inner(
        &self,
        tokens: &[Token],
        params: &[MacroParam],
        variadic_name: Option<&str>,
        is_function: bool,
        is_variadic: bool,
        in_va_opt: bool,
        idents: &IdentTable,
    ) -> Vec<MacroToken> {
        // C17 6.10.3.3p1: `##` shall occur at neither end of a replacement list.
        let is_paste = |t: &Token| {
            matches!(&t.value, TokenValue::Special(c)
                if *c == SpecialToken::HashHash as u32)
        };
        if let Some(first) = tokens.first() {
            if is_paste(first) {
                diag::error(
                    first.pos,
                    &gettext("'##' cannot appear at the start of a macro replacement list"),
                );
            }
        }
        if tokens.len() > 1 {
            if let Some(last) = tokens.last() {
                if is_paste(last) {
                    diag::error(
                        last.pos,
                        &gettext("'##' cannot appear at the end of a macro replacement list"),
                    );
                }
            }
        }

        let mut body = Vec::new();
        let mut i = 0;

        while i < tokens.len() {
            let token = &tokens[i];

            // Check for # (stringify)
            if let TokenValue::Special(code) = &token.value {
                if *code == b'#' as u32 {
                    // Check if followed by ##
                    if i + 1 < tokens.len() {
                        if let TokenValue::Special(next_code) = &tokens[i + 1].value {
                            if *next_code == b'#' as u32 {
                                // ## token paste
                                body.push(MacroToken {
                                    typ: TokenType::Special,
                                    value: MacroTokenValue::Paste,
                                    whitespace: token.pos.whitespace(),
                                    spelling: Spelling::Canonical,
                                });
                                i += 2;
                                continue;
                            }
                        }
                    }

                    // # stringify - look for following parameter
                    if i + 1 < tokens.len() {
                        if let TokenValue::Ident(id) = &tokens[i + 1].value {
                            if let Some(name) = idents.get_opt(*id) {
                                // Check if it's a parameter
                                let mut found_param = false;
                                for param in params {
                                    if param.name == name {
                                        body.push(MacroToken {
                                            typ: TokenType::Special,
                                            value: MacroTokenValue::Stringify(param.index),
                                            whitespace: token.pos.whitespace(),
                                            spelling: Spelling::Canonical,
                                        });
                                        found_param = true;
                                        break;
                                    }
                                }
                                if found_param {
                                    i += 2;
                                    continue;
                                }
                                // Check for __VA_ARGS__, or the GNU named
                                // variadic that stands in for it.
                                if name == "__VA_ARGS__" || Some(name) == variadic_name {
                                    body.push(MacroToken {
                                        typ: TokenType::Special,
                                        value: MacroTokenValue::Stringify(params.len()),
                                        whitespace: token.pos.whitespace(),
                                        spelling: Spelling::Canonical,
                                    });
                                    i += 2;
                                    continue;
                                }
                                // `#__VA_OPT__(...)`: the group's spelling, or
                                // `""` when there are no variadic arguments.
                                // The group builder is shared with the
                                // unprefixed form, one token further on.
                                if name == "__VA_OPT__" && is_variadic {
                                    if in_va_opt {
                                        diag::error(
                                            token.pos,
                                            &gettext("__VA_OPT__ may not appear in a __VA_OPT__"),
                                        );
                                        i = Self::va_opt_extent(tokens, i + 1).unwrap_or(i + 2);
                                        continue;
                                    }
                                    if let Some(built) = self.build_va_opt(
                                        tokens,
                                        i + 1,
                                        true,
                                        token.pos.whitespace(),
                                        params,
                                        variadic_name,
                                        is_function,
                                        idents,
                                    ) {
                                        let (group, after) = built;
                                        body.extend(group);
                                        Self::patch_va_opt_end(&mut body);
                                        i = after;
                                        continue;
                                    }
                                }
                            }
                        }
                    }

                    // C17 6.10.3.2p1: in a function-like macro each `#` shall
                    // be followed by a parameter.
                    if is_function {
                        diag::error(
                            token.pos,
                            &gettext("'#' is not followed by a macro parameter"),
                        );
                    }
                }

                // Check for ## (token paste) - also handle HashHash special token
                if *code == SpecialToken::HashHash as u32 {
                    body.push(MacroToken {
                        typ: TokenType::Special,
                        value: MacroTokenValue::Paste,
                        whitespace: token.pos.whitespace(),
                        spelling: Spelling::Canonical,
                    });
                    i += 1;
                    continue;
                }
            }

            // Check for parameter reference or __VA_ARGS__
            if let TokenValue::Ident(id) = &token.value {
                if let Some(name) = idents.get_opt(*id) {
                    // `__VA_OPT__(content)`: content when the variadic
                    // arguments are non-empty, nothing when they are not
                    // (C23 6.10.5.1).
                    if name == "__VA_OPT__" {
                        match Self::va_opt_extent(tokens, i) {
                            Some(after) if is_variadic && in_va_opt => {
                                diag::error(
                                    token.pos,
                                    &gettext("__VA_OPT__ may not appear in a __VA_OPT__"),
                                );
                                i = after;
                                continue;
                            }
                            Some(_) if is_variadic => {
                                let (group, after) = self
                                    .build_va_opt(
                                        tokens,
                                        i,
                                        false,
                                        token.pos.whitespace(),
                                        params,
                                        variadic_name,
                                        is_function,
                                        idents,
                                    )
                                    .expect("extent already checked");
                                body.extend(group);
                                Self::patch_va_opt_end(&mut body);
                                i = after;
                                continue;
                            }
                            Some(_) => {
                                // gcc warns and leaves it alone rather than
                                // rejecting the definition.
                                diag::pedwarn_default(
                                    token.pos,
                                    &gettext("__VA_OPT__ is only meaningful in a variadic macro"),
                                );
                            }
                            None => {
                                diag::error(token.pos, &gettext("expected '(' after __VA_OPT__"));
                            }
                        }
                    }

                    // Check if it's __VA_ARGS__, or the GNU named variadic
                    // that stands in for it.
                    if name == "__VA_ARGS__" || Some(name) == variadic_name {
                        // The GNU `, ## __VA_ARGS__` extension means exactly
                        // `__VA_OPT__(,) __VA_ARGS__`: keep the comma when
                        // there are trailing arguments, drop it when there are
                        // not. Lower it here so there is one mechanism rather
                        // than a second, subtly different one in the
                        // substitution loop.
                        if is_variadic {
                            if let Some(comma) = Self::gnu_comma_elision(&body) {
                                // Ignore the `#define` header separator when `,` was `body[0]`.
                                let comma_ws = comma > 0 && body[comma].whitespace;
                                body.truncate(comma);
                                body.push(MacroToken {
                                    typ: TokenType::Ident,
                                    value: MacroTokenValue::VaOptStart {
                                        end: comma + 4,
                                        stringify: false,
                                    },
                                    whitespace: false,
                                    spelling: Spelling::Canonical,
                                });
                                body.push(MacroToken {
                                    typ: TokenType::Special,
                                    value: MacroTokenValue::Special(b',' as u32),
                                    whitespace: comma_ws,
                                    spelling: Spelling::Canonical,
                                });
                                body.push(MacroToken {
                                    typ: TokenType::Ident,
                                    value: MacroTokenValue::VaArgs {
                                        keep_leading_ws: true,
                                    },
                                    whitespace: false,
                                    spelling: Spelling::Canonical,
                                });
                                body.push(MacroToken {
                                    typ: TokenType::Ident,
                                    value: MacroTokenValue::VaOptEnd,
                                    whitespace: false,
                                    spelling: Spelling::Canonical,
                                });
                                i += 1;
                                continue;
                            }
                        }
                        body.push(MacroToken {
                            typ: TokenType::Ident,
                            value: MacroTokenValue::VaArgs {
                                keep_leading_ws: false,
                            },
                            whitespace: token.pos.whitespace(),
                            spelling: Spelling::Canonical,
                        });
                        i += 1;
                        continue;
                    }

                    // Check if it's a parameter
                    let mut found_param = false;
                    for param in params {
                        if param.name == name {
                            body.push(MacroToken {
                                typ: TokenType::Ident,
                                value: MacroTokenValue::Param(param.index),
                                whitespace: token.pos.whitespace(),
                                spelling: Spelling::Canonical,
                            });
                            found_param = true;
                            break;
                        }
                    }
                    if found_param {
                        i += 1;
                        continue;
                    }
                }
            }

            // Regular token
            let macro_token = self.token_to_macro_token(token, idents);
            body.push(macro_token);
            i += 1;
        }

        body
    }

    /// Convert a regular token to a macro token
    fn token_to_macro_token(&self, token: &Token, idents: &IdentTable) -> MacroToken {
        let value = match &token.value {
            TokenValue::Number(n) => MacroTokenValue::Number(n.clone()),
            TokenValue::Ident(id) => {
                let name = idents.get_opt(*id).unwrap_or("").to_string();
                MacroTokenValue::Ident(name)
            }
            TokenValue::String(s) => MacroTokenValue::String(s.clone()),
            TokenValue::Char(c) => MacroTokenValue::Char(c.clone()),
            TokenValue::Special(code) => MacroTokenValue::Special(*code),
            TokenValue::WideString(s) | TokenValue::Utf16String(s) | TokenValue::Utf32String(s) => {
                MacroTokenValue::String(s.clone())
            }
            TokenValue::WideChar(c) | TokenValue::Utf16Char(c) | TokenValue::Utf32Char(c) => {
                MacroTokenValue::Char(c.clone())
            }
            TokenValue::HeaderName(h) => MacroTokenValue::String(h.clone()),
            // A change of file is never inside a definition.
            TokenValue::None | TokenValue::FileChange(_) => MacroTokenValue::None,
        };

        MacroToken {
            typ: token.typ,
            value,
            whitespace: token.pos.whitespace(),
            spelling: token.spelling,
        }
    }

    /// Render tokens as the message of a `#error` or `#warning`, spelled the
    /// way they were written.
    ///
    /// Not to be confused with the free `tokens_to_source_bytes`, which
    /// reproduces a whole translation unit for `-E` with its line structure
    /// intact. This one produces one line for a human to read.
    ///
    /// Built on `show_token` so that every token type is covered.
    pub(super) fn tokens_to_message(&self, tokens: &[Token], idents: &IdentTable) -> String {
        let mut bytes: Vec<u8> = Vec::new();
        for token in tokens {
            if !bytes.is_empty() && token.pos.whitespace() {
                bytes.push(b' ');
            }
            write_token(&mut bytes, token, idents);
        }
        // Decoded once at the end, not per token: a multi-byte character
        // outside a literal is several single-byte punctuators, and neither
        // half is valid UTF-8 alone. Decoding each separately turned `café`
        // in a `#error` into two replacement characters.
        String::from_utf8_lossy(&bytes).into_owned()
    }

    /// Stringify macro argument per C99 6.10.3.2p2
    /// Unlike tokens_to_text, this properly escapes string/char literals:
    /// - Inserts delimiting quotes around string/char constants
    /// - Escapes backslashes and double-quotes within them
    fn stringify_arg(&self, tokens: &[Token], idents: &IdentTable) -> String {
        let mut result = String::new();
        for token in tokens {
            if !result.is_empty() && token.pos.whitespace() {
                result.push(' ');
            }
            // A comment `-C` kept in the argument is already stored as a raw
            // byte-payload string (one `char` per source byte); do not pass it
            // through `literal_payload` again or non-ASCII bytes double-encode.
            if let (TokenType::Comment, TokenValue::String(text)) = (token.typ, &token.value) {
                result.push_str(text);
                continue;
            }
            match &token.value {
                TokenValue::Ident(id) => {
                    if let Some(name) = idents.get_opt(*id) {
                        // An identifier is Rust text -- a UCN in it decoded to
                        // a real `char` -- while the result is a literal
                        // payload, one `char` per byte.
                        result.push_str(&literal_payload(name));
                    }
                }
                TokenValue::Number(n) => result.push_str(n),
                TokenValue::String(s)
                | TokenValue::WideString(s)
                | TokenValue::Utf16String(s)
                | TokenValue::Utf32String(s) => {
                    // The encoding prefix is part of the spelling, so it must
                    // survive stringification (C99 6.10.3.2p2). `u8` is not
                    // one of the token types -- it folds into the narrow one
                    // -- so it comes off the token's own flag.
                    result.push_str(match &token.value {
                        TokenValue::WideString(_) => "L",
                        TokenValue::Utf16String(_) => "u",
                        TokenValue::Utf32String(_) => "U",
                        _ => token.encoding_prefix(),
                    });
                    // C99 6.10.3.2p2: insert \ before each " and \ including delimiters
                    result.push('\\');
                    result.push('"');
                    result.push_str(&escape_c_string(s));
                    // A literal left open is spelled as written, as gcc
                    // stringifies it: without the quote it never had.
                    if !token.is_unterminated_literal() {
                        result.push('\\');
                        result.push('"');
                    }
                }
                TokenValue::Char(c)
                | TokenValue::WideChar(c)
                | TokenValue::Utf16Char(c)
                | TokenValue::Utf32Char(c) => {
                    result.push_str(match &token.value {
                        TokenValue::WideChar(_) => "L",
                        TokenValue::Utf16Char(_) => "u",
                        TokenValue::Utf32Char(_) => "U",
                        _ => "",
                    });
                    // C99 6.10.3.2p2: insert \ before each " and \ in char constants
                    result.push('\'');
                    result.push_str(&escape_c_string(c));
                    if !token.is_unterminated_literal() {
                        result.push('\'');
                    }
                }
                // 6.10.3.2p2 asks for "the spelling of the preprocessing
                // token", which for a punctuator means its own spelling: a
                // multi-character one at all (dropping it turned `a >> b`
                // into `a  b`), and a digraph as the digraph (6.4.6p3 makes
                // `<:` behave as `[` "except for their spelling").
                TokenValue::Special(code) => match token.punctuator(*code) {
                    // The result is a payload -- one `char` per source byte --
                    // and a single-character punctuator already is a byte, so
                    // it goes in directly. Rendering it through a String first
                    // UTF-8-encodes it, which doubled every byte >= 0x80.
                    Punctuator::Byte(b) => result.push(char::from(b)),
                    // A digraph or a longer operator spells itself in ASCII,
                    // where text and payload are the same.
                    Punctuator::Text(t) => result.push_str(&t),
                },
                _ => {}
            }
        }
        result
    }

    /// The comma that separated argument `j - 1` from argument `j`, spaced as
    /// it was written. A line break before it is spacing like any other: the
    /// comma is now inside a line.
    fn variadic_separator(commas: &[Token], j: usize) -> Token {
        let mut comma = commas[j - 1].clone();
        comma
            .pos
            .set_whitespace(comma.pos.whitespace() || comma.pos.newline());
        comma.pos.set_newline(false);
        comma
    }

    /// The variadic arguments as the single token sequence `__VA_ARGS__`
    /// denotes (6.10.3.1p2), with their separating commas.
    fn join_variadic_args(args: &[Vec<Token>], commas: &[Token], start: usize) -> Vec<Token> {
        let mut out: Vec<Token> = Vec::new();
        for (j, arg) in args.iter().enumerate().skip(start) {
            if j > start {
                out.push(Self::variadic_separator(commas, j));
            }
            out.extend(arg.iter().cloned());
        }
        out
    }

    pub(super) fn try_expand_macro(
        &mut self,
        name: &str,
        invoker: &Token,
        iter: &mut TokenCursor,
        idents: &mut IdentTable,
    ) -> Option<MacroExpansion> {
        let pos = &invoker.pos;

        let mac = self.macros.get(name)?.clone();

        // Handle builtin macros
        if let Some(builtin) = mac.builtin {
            return self
                .expand_builtin(builtin, pos, &mac, iter, idents)
                .map(MacroExpansion::plain);
        }

        // Handle function-like macros
        if mac.is_function {
            // Check for opening paren
            if let Some(next) = iter.peek() {
                if let TokenValue::Special(code) = &next.value {
                    if *code == b'(' as u32 {
                        let open_paren = iter.next()?; // consume '('
                                                       // Returns None having pushed the '(' and everything
                                                       // after it back, so the macro name is emitted plain.
                        let call = self.collect_macro_args(iter, idents, pos, name, &open_paren)?;
                        // By the time `collect_macro_args` returns, any
                        // enclosing macro whose expansion ended before `)`
                        // has already had its `EndMacro` sentinel popped from
                        // `iter`, so `iter.active_macros()` holds the exact
                        // set of macros still active at the call's close.
                        return self.expand_function_macro(
                            &mac,
                            &call.args,
                            &call.commas,
                            pos,
                            iter.active_macros(),
                            idents,
                        );
                    }
                }
            }
            // No paren - don't expand
            return None;
        }

        // Object-like macro
        self.expand_object_macro(&mac, pos, idents)
            .map(MacroExpansion::plain)
    }

    /// Collect arguments for a function-like macro call
    pub(super) fn collect_macro_args(
        &mut self,
        iter: &mut TokenCursor,
        idents: &mut IdentTable,
        macro_pos: &Position,
        macro_name: &str,
        open_paren: &Token,
    ) -> Option<MacroCall> {
        let mut args = Vec::new();
        let mut commas = Vec::new();
        let mut current_arg = Vec::new();
        // Start at depth 1 because the opening '(' has already been consumed
        // by the caller. This is important for handling multiline macro calls.
        let mut paren_depth = 1;
        let mut found_closing_paren = false;
        // `-C` keeps the comments among the arguments, as gcc's does: each is
        // a token of its argument, substituted, stringified and counted with
        // it. They go on past the line they were written on, so a `//` one
        // becomes a `/* */` one.
        let keep_comments = self.comments.lexed();
        let next = |iter: &mut TokenCursor| {
            if keep_comments {
                iter.next_or_comment()
            } else {
                iter.next()
            }
        };

        while let Some(mut token) = next(iter) {
            if token.typ == TokenType::Comment {
                block_comment(&mut token);
                current_arg.push(token);
                continue;
            }
            if self.is_file_directive(&token, iter) {
                self.directive_in_macro_args(iter, &token, &mut current_arg, idents);
                continue;
            }
            match &token.value {
                TokenValue::Special(code) => {
                    if *code == b'(' as u32 {
                        paren_depth += 1;
                        current_arg.push(token);
                    } else if *code == b')' as u32 {
                        paren_depth -= 1;
                        if paren_depth == 0 {
                            // End of arguments - closing ')' of macro call
                            if !current_arg.is_empty() || !args.is_empty() {
                                args.push(std::mem::take(&mut current_arg));
                            }
                            found_closing_paren = true;
                            break;
                        }
                        // Nested ')' - add to current argument
                        current_arg.push(token);
                    } else if *code == b',' as u32 && paren_depth == 1 {
                        // Argument separator at top level (paren_depth == 1 since we're inside the macro call)
                        args.push(std::mem::take(&mut current_arg));
                        commas.push(token);
                    } else {
                        current_arg.push(token);
                    }
                }
                _ => {
                    current_arg.push(token);
                }
            }
        }

        // Unterminated: the whole file went by without a closing ')'.
        //
        // Give the tokens back rather than expanding with whatever was
        // collected: the scan runs to end of file looking for that ')', so
        // expanding anyway would substitute the rest of the translation unit
        // into the macro. gcc leaves the macro name in place, and so does this.
        if !found_closing_paren {
            crate::diag::error_args(
                *macro_pos,
                "unterminated argument list invoking macro \"{0}\"",
                &[macro_name],
            );
            let mut back = vec![open_paren.clone()];
            let mut commas = commas.into_iter();
            for (i, arg) in args.into_iter().enumerate() {
                if i > 0 {
                    back.extend(commas.next());
                }
                back.extend(arg);
            }
            back.extend(commas);
            back.extend(current_arg);
            iter.unread(back);
            return None;
        }

        Some(MacroCall { args, commas })
    }

    /// Whether `token`, just read from `iter`, begins a directive: a `#`
    /// first on its line, read from the file.
    ///
    /// Only from the file. C17 6.10.3p11 makes a directive produced by a
    /// macro expansion undefined, and taking one would be worse than
    /// undefined here: `skip_to_eol` and `collect_to_eol` stop at the next
    /// token that begins a line, so a stray `#` out of an expansion would
    /// swallow the rest of the file rather than the rest of a replacement
    /// list.
    pub(super) fn is_file_directive(&self, token: &Token, iter: &TokenCursor) -> bool {
        matches!(token.value, TokenValue::Special(code) if code == b'#' as u32)
            && token.pos.newline()
            && iter.provenance() == Provenance::Main
    }

    /// A directive among a function-like macro's arguments, which gcc obeys
    /// and C17 6.10.3p11 leaves undefined: binutils' elfnn-aarch64.c picks
    /// a `HOWTO` argument with `#if ARCH_SIZE == 64`. The directive is
    /// handled as anywhere else, and a group it turns off is skipped, its
    /// commas and parentheses included, up to the directive that ends it.
    /// What a directive produces (a `#pragma`'s marker) joins the argument.
    fn directive_in_macro_args(
        &mut self,
        iter: &mut TokenCursor,
        hash: &Token,
        current_arg: &mut Vec<Token>,
        idents: &mut IdentTable,
    ) {
        self.handle_directive(iter, hash, current_arg, idents);
        while self.is_skipping() {
            let Some(token) = iter.next() else {
                return;
            };
            if self.is_file_directive(&token, iter) {
                self.handle_directive(iter, &token, current_arg, idents);
            }
        }
    }

    /// Whether a variadic macro's trailing arguments amount to no tokens.
    ///
    /// C23 6.10.5.1 asks this of the arguments *before* expansion, so it is a
    /// token count and not a question about what they expand to: `F(a,)` is
    /// empty, `F(a, EMPTY)` is not, even when `EMPTY` expands to nothing.
    ///
    /// Two shapes mean "no arguments", because `collect_macro_args` yields an
    /// empty vector for `F()` and a one-empty-argument vector for `F(a,)`. It
    /// is deliberately not "all arguments empty": `F(a,,)` denotes a comma and
    /// is *not* empty.
    fn variadic_is_empty(mac: &Macro, args: &[Vec<Token>]) -> bool {
        let va: Vec<_> = args.iter().skip(mac.params.len()).collect();
        va.is_empty() || (va.len() == 1 && va[0].is_empty())
    }

    /// Whether a `##` sits next to `body[i]` in direction `step`, looking past
    /// the `__VA_OPT__` group markers.
    ///
    /// Those markers are not tokens of the replacement list; they say where a
    /// group begins and ends. A paste written against the group -- as in
    /// `a ## __VA_OPT__(b)` -- is adjacent to the token inside it, and stopping
    /// at the marker would silently drop the paste.
    fn paste_adjacent(body: &[MacroToken], i: usize, step: isize) -> bool {
        let mut j = i as isize + step;
        while j >= 0 && (j as usize) < body.len() {
            match body[j as usize].value {
                MacroTokenValue::VaOptStart { .. } | MacroTokenValue::VaOptEnd => j += step,
                MacroTokenValue::Paste => return true,
                _ => return false,
            }
        }
        false
    }

    /// A body slice with parameters replaced by their arguments *as written*.
    ///
    /// This is what `#` sees: 6.10.3.2p2 stringifies the argument's own
    /// spelling, not what it expands to, and `#__VA_OPT__(...)` inherits that.
    fn substitute_unexpanded(
        &self,
        mac: &Macro,
        args: &[Vec<Token>],
        commas: &[Token],
        body: &[MacroToken],
        pos: &Position,
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        let mut out = Vec::new();
        for mt in body {
            match &mt.value {
                MacroTokenValue::Param(idx) => {
                    out.extend(args.get(*idx).cloned().unwrap_or_default())
                }
                MacroTokenValue::VaArgs { .. } => {
                    out.extend(Self::join_variadic_args(args, commas, mac.params.len()))
                }
                // A nested group's markers contribute nothing of their own, and
                // `#`/`##` inside a stringified group are spelled as written.
                MacroTokenValue::VaOptStart { .. } | MacroTokenValue::VaOptEnd => {}
                MacroTokenValue::Paste => out.push(Token::with_value(
                    TokenType::Special,
                    *pos,
                    TokenValue::Special(SpecialToken::HashHash as u32),
                )),
                _ => out.push(self.macro_token_to_token(mt, pos, idents)),
            }
        }
        out
    }

    /// C17 6.10.3p4: a function-like macro invocation must supply as many
    /// arguments as the definition has parameters (and at least that many for a
    /// variadic one).
    ///
    /// Substitution reads `args.get(idx).unwrap_or_default()`, so without this
    /// check a missing argument is silently empty and an extra one dropped.
    fn check_macro_arity(&self, mac: &Macro, args: &[Vec<Token>], pos: &Position) {
        // `collect_macro_args` yields no arguments at all for `F()`. That spells
        // *one empty argument* unless the macro takes none, so recover the
        // distinction here rather than in the collector, which cannot see the
        // definition.
        let supplied = if args.is_empty() {
            if mac.params.is_empty() && !mac.is_variadic {
                0
            } else {
                1
            }
        } else {
            args.len()
        };
        let required = mac.params.len();

        // The variadic part may be empty; that is a GNU extension C23 adopted,
        // and rejecting it would break a great deal of existing code.
        let wrong = if mac.is_variadic {
            supplied < required
        } else {
            supplied != required
        };
        if !wrong {
            return;
        }

        let expected = if mac.is_variadic {
            format!("at least {}", required)
        } else {
            required.to_string()
        };
        // Both forms are msgids: the singular/plural split is part of the
        // English sentence and cannot be substituted in from outside.
        diag::error_plural(
            *pos,
            "macro '{0}' requires {1} argument, but {2} given",
            "macro '{0}' requires {1} arguments, but {2} given",
            required,
            &[&mac.name, &expected, &supplied.to_string()],
        );
    }

    /// Pre-expand a single macro argument once, stripping stream markers and
    /// re-pointing token positions to the invocation site while preserving
    /// each token's own whitespace flag and any trailing whitespace left by
    /// empty macro expansions at the end of the argument.
    fn expand_macro_arg_tokens(
        &mut self,
        mut arg: Vec<Token>,
        pos: &Position,
        active: &[StringId],
        strip_leading_ws: bool,
        idents: &mut IdentTable,
    ) -> MacroExpansion {
        // Leading whitespace before the first raw token of a macro argument
        // (between `(` or `,` and that token) is stripped; whitespace *between*
        // tokens inside the argument (e.g. after a leading empty macro in
        // `ARG(EOA |)`, or after a comma inside `__VA_ARGS__`) is preserved
        // (GCC PR 31869).
        if strip_leading_ws {
            if let Some(first) = arg.first_mut() {
                first.pos.set_whitespace(false);
            }
        }
        let (expanded, trailing_ws) = self.preprocess_with_active_trailing(arg, active, idents);
        let mut out = Vec::with_capacity(expanded.len());
        for mut tok in expanded {
            if matches!(tok.typ, TokenType::StreamBegin | TokenType::StreamEnd) {
                continue;
            }
            let whitespace = tok.pos.whitespace();
            tok.pos = *pos;
            tok.pos.set_newline(false);
            tok.pos.set_whitespace(whitespace);
            out.push(tok);
        }
        MacroExpansion {
            tokens: out,
            trailing_ws,
        }
    }

    pub(super) fn expand_function_macro(
        &mut self,
        mac: &Macro,
        args: &[Vec<Token>],
        commas: &[Token],
        pos: &Position,
        active: &[StringId],
        idents: &mut IdentTable,
    ) -> Option<MacroExpansion> {
        self.check_macro_arity(mac, args, pos);

        // One fully-replaced form per argument, filled in on first use. Only
        // the unquoted uses go through it: `#x` needs the argument's original
        // spelling and `a##b` needs its unexpanded tokens.
        //
        // Indexed by *parameter*, so it is sized by the parameter list rather
        // than by however many arguments were supplied. A call with too few --
        // already diagnosed by `check_macro_arity`, and then expanded anyway so
        // the rest of the file still makes sense -- otherwise indexed past the
        // end and panicked the compiler.
        let mut expanded_args: Vec<Option<MacroExpansion>> = std::iter::repeat_with(|| None)
            .take(args.len().max(mac.params.len()))
            .collect();

        // Arguments are macro-replaced on their own first (C17 6.10.3.1p1:
        // "as if they formed the rest of the preprocessing file"), and are not
        // yet hidden by this macro -- so `#define f(x) (x)` expands `f(f(1))`
        // to `((1))`.

        let mut result = Vec::new();
        let mut i = 0;
        // Whether the left operand of the `##` being processed produced no
        // tokens -- C17 6.10.3.3p2's placemarker -- and, if so, the spacing it
        // stood with, which the right operand inherits.
        let mut placemarker: Option<bool> = None;
        // Whitespace carried forward from an empty parameter substitution,
        // trailing whitespace inside an expanded argument, or an empty
        // `__VA_OPT__` group, to be applied to the next token in the body (or
        // returned as `trailing_ws` if the body ends without emitting another
        // token).
        let mut pending_ws = false;

        while i < mac.body.len() {
            let mt = &mac.body[i];
            // Whitespace before the first token of a replacement list is the
            // separator after `#define NAME(...)`, not spacing between body
            // tokens.
            let mt_ws = i > 0 && mt.whitespace;

            // Check for token pasting
            let next_is_paste = Self::paste_adjacent(&mac.body, i, 1);
            let prev_was_paste = Self::paste_adjacent(&mac.body, i, -1);

            if !prev_was_paste
                && !matches!(mt.value, MacroTokenValue::Paste | MacroTokenValue::VaOptEnd)
            {
                if let Some(pm_ws) = placemarker.take() {
                    pending_ws |= pm_ws;
                }
            }

            match &mt.value {
                MacroTokenValue::VaOptStart { end, stringify } => {
                    let empty = Self::variadic_is_empty(mac, args);
                    if *stringify {
                        // `#__VA_OPT__(...)`: one string token standing for the
                        // whole group, so the group's own tokens are never
                        // emitted and the scan resumes past it either way.
                        let text = if empty {
                            String::new()
                        } else {
                            let inner = self.substitute_unexpanded(
                                mac,
                                args,
                                commas,
                                &mac.body[i + 1..*end - 1],
                                pos,
                                idents,
                            );
                            self.stringify_arg(&inner, idents)
                        };
                        let mut str_pos = *pos;
                        str_pos.set_whitespace(mt_ws || pending_ws);
                        pending_ws = false;
                        str_pos.set_newline(false);
                        result.push(Token::with_value(
                            TokenType::String,
                            str_pos,
                            TokenValue::String(text),
                        ));
                        i = *end;
                        continue;
                    }
                    // The group's content stands only when there are variadic
                    // arguments and the group is non-empty; otherwise skip past
                    // its end entirely. An empty group (including `__VA_OPT__()`
                    // with non-empty `__VA_ARGS__`, C23 6.10.4.2p4) is a
                    // placemarker to a `##` after it.
                    if empty || *end == i + 2 {
                        let ws = mt_ws || pending_ws;
                        pending_ws = false;
                        // Look past the entire `__VA_OPT__(...)` group to see
                        // whether a `##` follows it (not at `i + 1` inside it).
                        let after_group_is_paste = Self::paste_adjacent(&mac.body, *end - 1, 1);
                        if after_group_is_paste {
                            if !prev_was_paste {
                                placemarker = Some(ws);
                            }
                        } else if !prev_was_paste {
                            pending_ws = ws;
                        }
                        i = *end;
                        continue;
                    }
                    pending_ws |= mt_ws;
                }
                MacroTokenValue::VaOptEnd => {}
                MacroTokenValue::Paste => {
                    // Skip paste markers
                    i += 1;
                    continue;
                }
                MacroTokenValue::Stringify(idx) => {
                    // Stringify the argument per C99 6.10.3.2p2.
                    //
                    // `#__VA_ARGS__` stringifies the *whole* variadic token
                    // sequence, commas included -- 6.10.3.1p2 makes
                    // __VA_ARGS__ that sequence, not its first element.
                    let arg = if *idx >= mac.params.len() {
                        Self::join_variadic_args(args, commas, *idx)
                    } else {
                        args.get(*idx).cloned().unwrap_or_default()
                    };
                    let text = self.stringify_arg(&arg, idents);
                    placemarker = None;
                    // The result is one token of the expansion, not the
                    // invocation: it takes the `#` operator's spacing, and it
                    // never starts a line. Copying `*pos` verbatim gave a
                    // line-initial `S(x)` a stringified token flagged as
                    // beginning a line, which `-E` then broke a line on.
                    let mut str_pos = *pos;
                    str_pos.set_whitespace(mt_ws || pending_ws);
                    pending_ws = false;
                    str_pos.set_newline(false);
                    result.push(Token::with_value(
                        TokenType::String,
                        str_pos,
                        TokenValue::String(text),
                    ));
                }
                MacroTokenValue::Param(idx) => {
                    let arg = args.get(*idx).cloned().unwrap_or_default();
                    let arg_start = result.len();

                    if next_is_paste || prev_was_paste {
                        // An operand of `##` is the argument as written,
                        // not macro-replaced (C17 6.10.3.1p1).
                        let ws = if prev_was_paste {
                            mt_ws
                        } else {
                            let combined = mt_ws || pending_ws;
                            pending_ws = false;
                            combined
                        };
                        let operand = PasteOperand {
                            tokens: arg,
                            whitespace: ws,
                            after_paste: prev_was_paste,
                        };
                        self.paste_operand(&mut result, operand, &mut placemarker, pos, idents);
                    } else {
                        // Expand the argument once, however many times the body
                        // names the parameter. C17 6.10.3.1p1 replaces a
                        // parameter with the *same* fully-replaced sequence
                        // each time, so re-running the pass per occurrence
                        // could only produce the same tokens again, at a cost
                        // that dominates any macro naming a parameter twice.
                        if expanded_args[*idx].is_none() {
                            expanded_args[*idx] =
                                Some(self.expand_macro_arg_tokens(arg, pos, active, true, idents));
                        }
                        let expanded = expanded_args[*idx].as_ref().unwrap();
                        let ws = mt_ws || pending_ws;
                        if expanded.tokens.is_empty() {
                            pending_ws = ws || expanded.trailing_ws;
                        } else {
                            result.extend(expanded.tokens.iter().cloned());
                            let first = &mut result[arg_start];
                            first.pos.set_whitespace(first.pos.whitespace() || ws);
                            pending_ws = expanded.trailing_ws;
                        }
                    }
                }
                MacroTokenValue::VaArgs { keep_leading_ws } => {
                    // Variadic arguments
                    let start = mac.params.len();

                    if next_is_paste || prev_was_paste {
                        // As an operand of `##`, `__VA_ARGS__` is the whole
                        // variadic sequence as written: its first token
                        // pastes onto what is before it, its last onto what is
                        // after, and an empty one is a placemarker.
                        let ws = if prev_was_paste {
                            mt_ws
                        } else {
                            let combined = mt_ws || pending_ws;
                            pending_ws = false;
                            combined
                        };
                        let operand = PasteOperand {
                            tokens: Self::join_variadic_args(args, commas, start),
                            whitespace: ws,
                            after_paste: prev_was_paste,
                        };
                        self.paste_operand(&mut result, operand, &mut placemarker, pos, idents);
                        i += 1;
                        continue;
                    }
                    let call_leading_ws = *keep_leading_ws
                        && args
                            .get(start)
                            .and_then(|a| a.first())
                            .is_some_and(|t| t.pos.whitespace());
                    let mut va_ws = mt_ws || pending_ws || call_leading_ws;
                    pending_ws = false;
                    let mut emitted_any = false;
                    for (j, arg) in args.iter().enumerate().skip(start) {
                        if j > start {
                            let mut comma = Self::variadic_separator(commas, j);
                            let mut ws = comma.pos.whitespace() || pending_ws;
                            pending_ws = false;
                            if !emitted_any {
                                ws |= va_ws;
                                va_ws = false;
                                emitted_any = true;
                            }
                            comma.pos = *pos;
                            comma.pos.set_whitespace(ws);
                            comma.pos.set_newline(false);
                            result.push(comma);
                        }
                        if expanded_args[j].is_none() {
                            expanded_args[j] = Some(self.expand_macro_arg_tokens(
                                arg.clone(),
                                pos,
                                active,
                                j == start,
                                idents,
                            ));
                        }
                        let expanded = expanded_args[j].as_ref().unwrap();
                        if expanded.tokens.is_empty() {
                            if !emitted_any {
                                va_ws |= expanded.trailing_ws;
                            } else {
                                pending_ws |= expanded.trailing_ws;
                            }
                        } else {
                            let start_idx = result.len();
                            result.extend(expanded.tokens.iter().cloned());
                            let first = &mut result[start_idx];
                            let mut ws = first.pos.whitespace() || pending_ws;
                            if !emitted_any {
                                ws |= va_ws;
                                va_ws = false;
                                emitted_any = true;
                            }
                            first.pos.set_whitespace(ws);
                            pending_ws = expanded.trailing_ws;
                        }
                    }
                    if !emitted_any {
                        pending_ws |= va_ws;
                    }
                }
                _ => {
                    let token = self.macro_token_to_token(mt, pos, idents);
                    let ws = if prev_was_paste {
                        mt_ws
                    } else {
                        let combined = mt_ws || pending_ws;
                        pending_ws = false;
                        combined
                    };
                    let operand = PasteOperand {
                        whitespace: ws,
                        tokens: vec![token],
                        after_paste: prev_was_paste,
                    };
                    self.paste_operand(&mut result, operand, &mut placemarker, pos, idents);
                }
            }

            i += 1;
        }

        if let Some(pm_ws) = placemarker.take() {
            pending_ws |= pm_ws;
        }

        // No rescan here: the caller pushes this back in front of the cursor
        // with an `EndMacro` sentinel for `mac`, so rescanning and recursion
        // control (C17 6.10.3.4p2) happen in the main loop without allocating
        // per-token hide sets.
        let mut filtered = result;

        // The FIRST token of a macro expansion stands where the invocation
        // stood: it inherits both the spacing before it and whether it begins
        // a line, while keeping any internal whitespace left by an earlier
        // empty expansion in the body or leading argument (e.g. `|PAIR(EOA, |)`).
        if let Some(first) = filtered.first_mut() {
            first
                .pos
                .set_whitespace(first.pos.whitespace() || pos.whitespace());
            first.pos.set_newline(pos.newline());
        }

        Some(MacroExpansion {
            tokens: filtered,
            trailing_ws: pending_ws,
        })
    }

    /// Emit one operand of the replacement list onto `result`, pasting it
    /// onto the token before it when a `##` stands between them.
    ///
    /// C17 6.10.3.3p2: an operand that is an empty argument is a placemarker.
    /// `placemarker ## x` is `x`, and `x ## placemarker` is `x`, so a paste
    /// whose left operand was empty must leave the token before it alone --
    /// `{ mod##INC` with `mod` empty is `{ INC`, not a paste of `{` and `INC`.
    /// `placemarker` carries that state from one operand to the next, with
    /// the spacing the empty operand stood with, which gcc gives to the
    /// operand that takes its place.
    fn paste_operand(
        &self,
        result: &mut Vec<Token>,
        operand: PasteOperand,
        placemarker: &mut Option<bool>,
        pos: &Position,
        idents: &mut IdentTable,
    ) {
        let PasteOperand {
            mut tokens,
            whitespace,
            after_paste,
        } = operand;
        if after_paste && placemarker.is_none() {
            if let Some(prev) = result.pop() {
                result.extend(self.paste_tokens(&prev, &tokens, pos, idents));
                return;
            }
        }
        let stood_with = match *placemarker {
            Some(ws) if after_paste => ws,
            _ => whitespace,
        };
        *placemarker = tokens.is_empty().then_some(stood_with);
        if let Some(first) = tokens.first_mut() {
            first.pos.set_whitespace(stood_with);
        }
        // Raw argument tokens, straight from the file. An argument may span
        // lines, and a token that still says it begins one would be read
        // back as starting a directive.
        result.extend(tokens.into_iter().map(clear_newline));
    }

    fn paste_tokens(
        &self,
        left: &Token,
        right: &[Token],
        pos: &Position,
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        if right.is_empty() {
            return vec![left.clone()];
        }

        let mut result = self.paste_one(left, &right[0], pos, idents);

        // Add remaining right tokens. Only `right[0]` took part in the paste,
        // so these still carry the file's line flags.
        result.extend(right.iter().skip(1).cloned().map(clear_newline));

        result
    }

    /// Paste exactly two tokens.
    ///
    /// C17 6.10.3.3p3: the result has to be a single preprocessing token, and a
    /// paste that does not produce one is a diagnosable constraint violation.
    ///
    /// The operand *types* decide whether a paste can be valid at all, before
    /// any spelling is built. Only an identifier, a pp-number or a punctuator
    /// can take part; a string or character literal can only ever be the right
    /// operand of an encoding prefix.
    fn paste_one(
        &self,
        left: &Token,
        right: &Token,
        pos: &Position,
        idents: &mut IdentTable,
    ) -> Vec<Token> {
        // `L ## "x"` and friends: the prefix and the literal are one token.
        if let Some(token) = Self::paste_encoding_prefix(left, right, pos, idents) {
            return vec![token];
        }

        if !Self::pasteable(left) || !Self::pasteable(right) {
            self.reject_paste(left, right, pos, idents);
            return vec![clear_newline(left.clone()), clear_newline(right.clone())];
        }

        let combined = format!("{}{}", show_token(left, idents), show_token(right, idents));

        // The spelling is built from two tokens that are each valid on their
        // own, so re-lexing it is a way of *constructing* the result, not of
        // deciding whether there is one. That is what the count below decides.
        let stream_id = self.paste_stream();
        let tokens: Vec<_> = {
            let mut tokenizer = Tokenizer::new(combined.as_bytes(), stream_id, idents);
            tokenizer.tokenize()
        }
        .into_iter()
        .filter(|t| !matches!(t.typ, TokenType::StreamBegin | TokenType::StreamEnd))
        .map(|mut t| {
            // The result stands where its left operand stood, spaced as that
            // operand was: the invocation's own spacing belongs to the first
            // token of the expansion, which `paste_one` need not produce.
            t.pos = *pos;
            t.pos.set_newline(false);
            t.pos.set_whitespace(left.pos.whitespace());
            t
        })
        .collect();

        if tokens.len() == 1 {
            return tokens;
        }

        // Zero tokens means the spelling lexed as a comment (`/` ## `/`); more
        // than one means it never joined.
        self.reject_paste(left, right, pos, idents);
        vec![clear_newline(left.clone()), clear_newline(right.clone())]
    }

    /// Whether a token can be an operand of `##` at all.
    fn pasteable(token: &Token) -> bool {
        matches!(
            token.typ,
            TokenType::Ident | TokenType::Number | TokenType::Special
        )
    }

    /// `L`, `u`, `U` or `u8` pasted onto a literal, which C17 6.4.5 spells as
    /// one token.
    fn paste_encoding_prefix(
        left: &Token,
        right: &Token,
        pos: &Position,
        idents: &IdentTable,
    ) -> Option<Token> {
        if left.typ != TokenType::Ident {
            return None;
        }
        let TokenValue::Ident(id) = &left.value else {
            return None;
        };
        let prefix = idents.get_opt(*id)?;
        let value = match (prefix, &right.value) {
            ("L", TokenValue::String(s)) => TokenValue::WideString(s.clone()),
            ("u", TokenValue::String(s)) => TokenValue::Utf16String(s.clone()),
            ("U", TokenValue::String(s)) => TokenValue::Utf32String(s.clone()),
            ("u8", TokenValue::String(s)) => TokenValue::String(s.clone()),
            ("L", TokenValue::Char(c)) => TokenValue::WideChar(c.clone()),
            ("u", TokenValue::Char(c)) => TokenValue::Utf16Char(c.clone()),
            ("U", TokenValue::Char(c)) => TokenValue::Utf32Char(c.clone()),
            _ => return None,
        };
        let typ = match &value {
            TokenValue::WideString(_) => TokenType::WideString,
            TokenValue::Utf16String(_) => TokenType::Utf16String,
            TokenValue::Utf32String(_) => TokenType::Utf32String,
            TokenValue::String(_) => TokenType::String,
            TokenValue::WideChar(_) => TokenType::WideChar,
            TokenValue::Utf16Char(_) => TokenType::Utf16Char,
            _ => TokenType::Utf32Char,
        };
        let mut token = Token::with_value(typ, *pos, value);
        token.pos.set_newline(false);
        token.pos.set_whitespace(left.pos.whitespace());
        // `u8"..."` is a narrow string in every respect but its spelling, so
        // the prefix lives on the spelling flag rather than in the token type.
        if prefix == "u8" {
            token.spelling = Spelling::Utf8Prefix;
        }
        Some(token)
    }

    /// Report a `##` whose result is not a single preprocessing token.
    ///
    /// The operands are then emitted side by side, unpasted, which is what gcc
    /// does and keeps the rest of the line meaningful. In assembly that is
    /// all that happens, as with gcc's `-lang-asm`: the assembler's syntax is
    /// not C's, and `.L__sym_size_##name` with `name` a `.macro` parameter
    /// `\name` means exactly those characters side by side.
    fn reject_paste(&self, left: &Token, right: &Token, pos: &Position, idents: &IdentTable) {
        if self.lexer_mode == LexerMode::Assembly {
            return;
        }
        crate::diag::error_args(
            *pos,
            "pasting \"{0}\" and \"{1}\" does not give a valid preprocessing token",
            &[&show_token(left, idents), &show_token(right, idents)],
        );
    }

    fn expand_object_macro(
        &mut self,
        mac: &Macro,
        pos: &Position,
        idents: &mut IdentTable,
    ) -> Option<Vec<Token>> {
        if mac.body.is_empty() {
            return Some(vec![]);
        }

        let mut result = Vec::new();
        let mut i = 0;

        while i < mac.body.len() {
            let mt = &mac.body[i];

            // Check for token pasting - prev_was_paste means we need to paste with previous result
            let prev_was_paste = i > 0 && matches!(mac.body[i - 1].value, MacroTokenValue::Paste);

            match &mt.value {
                MacroTokenValue::Paste => {
                    // Skip paste markers
                    i += 1;
                    continue;
                }
                _ => {
                    let token = self.macro_token_to_token(mt, pos, idents);

                    if prev_was_paste && !result.is_empty() {
                        // Paste with previous token
                        let prev = result.pop().unwrap();
                        let pasted = self.paste_tokens(&prev, &[token], pos, idents);
                        result.extend(pasted);
                    } else {
                        result.push(token);
                    }
                }
            }

            i += 1;
        }

        // No rescan here: the caller pushes this back in front of the cursor
        // with an `EndMacro` sentinel for `mac`; see `expand_function_macro`.
        let mut filtered = result;

        // The first token inherits the invocation's spacing and line flag; see `expand_function_macro`.
        if let Some(first) = filtered.first_mut() {
            first.pos.set_whitespace(pos.whitespace());
            first.pos.set_newline(pos.newline());
        }

        Some(filtered)
    }

    /// Every macro definition in force, as the `#define` that would make it,
    /// sorted by name.
    ///
    /// Sorted because `macros` is a `HashMap` and its iteration order differs
    /// per process: an unsorted dump would make `-dM` output differ between
    /// runs on the same input, which is not something a caller can work
    /// around.
    ///
    /// The dynamic builtins -- `__FILE__`, `__LINE__`, `__COUNTER__`,
    /// `__has_include` and the rest -- are omitted, as gcc omits them. They
    /// have no replacement list to print; what they expand to is a function of
    /// where they appear.
    pub fn macro_definitions(&self, idents: &mut IdentTable) -> Vec<String> {
        let mut names: Vec<&String> = self
            .macros
            .iter()
            .filter(|(_, mac)| mac.builtin.is_none())
            .map(|(name, _)| name)
            .collect();
        names.sort_unstable();

        names
            .into_iter()
            .map(|name| {
                // Cloned out so the table is not borrowed while rendering,
                // which needs `&mut IdentTable`.
                let mac = self.macros[name].clone();
                self.render_definition(&mac, idents)
            })
            .collect()
    }

    /// One `#define` line for one macro.
    pub(super) fn render_definition(&self, mac: &Macro, idents: &mut IdentTable) -> String {
        let mut out = format!("#define {}", mac.name);

        if mac.is_function {
            out.push('(');
            for (i, p) in mac.params.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                out.push_str(&p.name);
            }
            if mac.is_variadic {
                if !mac.params.is_empty() {
                    out.push(',');
                }
                match &mac.variadic_name {
                    // The GNU spelling names the trailing arguments.
                    Some(name) => {
                        out.push_str(name);
                        out.push_str("...");
                    }
                    None => out.push_str("..."),
                }
            }
            out.push(')');
        }

        // gcc writes a trailing space even for an empty replacement list, and
        // the space is what separates the name from the body in every other
        // case, so it is unconditional here too.
        out.push(' ');
        for (i, mt) in mac.body.iter().enumerate() {
            if i > 0 && mt.whitespace {
                out.push(' ');
            }
            out.push_str(&self.render_body_token(mac, mt, idents));
        }
        out
    }

    /// One body token, with the parameter references put back as names.
    fn render_body_token(&self, mac: &Macro, mt: &MacroToken, idents: &mut IdentTable) -> String {
        let variadic = || match &mac.variadic_name {
            Some(name) => name.clone(),
            None => "__VA_ARGS__".to_string(),
        };
        match &mt.value {
            MacroTokenValue::Param(idx) => mac
                .params
                .get(*idx)
                .map(|p| p.name.clone())
                .unwrap_or_else(variadic),
            MacroTokenValue::Stringify(idx) => format!(
                "#{}",
                mac.params
                    .get(*idx)
                    .map(|p| p.name.clone())
                    .unwrap_or_else(variadic)
            ),
            MacroTokenValue::Paste => "##".to_string(),
            MacroTokenValue::VaArgs { .. } => variadic(),
            // The group markers are flat, so the opening one carries the `(`
            // and the closing one the `)`. Without these arms both fell to the
            // catch-all below, where `macro_token_to_token` has nothing to
            // build from and `-dM` printed `a <ident?>, __VA_ARGS__<ident?>`.
            MacroTokenValue::VaOptStart { stringify, .. } => {
                if *stringify {
                    "#__VA_OPT__(".to_string()
                } else {
                    "__VA_OPT__(".to_string()
                }
            }
            MacroTokenValue::VaOptEnd => ")".to_string(),
            // An ordinary body token: round-trip it through a real token so the
            // spelling is the lexer's, not a second guess at one.
            _ => {
                let token = self.macro_token_to_token(mt, &Position::default(), idents);
                show_token(&token, idents)
            }
        }
    }

    /// Convert a macro token to a regular token
    fn macro_token_to_token(
        &self,
        mt: &MacroToken,
        pos: &Position,
        idents: &mut IdentTable,
    ) -> Token {
        let mut new_pos = *pos;
        new_pos.set_whitespace(mt.whitespace);
        new_pos.set_newline(false);

        let value = match &mt.value {
            MacroTokenValue::Number(n) => TokenValue::Number(n.clone()),
            MacroTokenValue::Ident(name) => {
                let id = idents.intern(name);
                TokenValue::Ident(id)
            }
            // The macro body collapses every string/char encoding into one
            // variant, so the original token type is what recovers it.
            MacroTokenValue::String(s) => match mt.typ {
                TokenType::WideString => TokenValue::WideString(s.clone()),
                TokenType::Utf16String => TokenValue::Utf16String(s.clone()),
                TokenType::Utf32String => TokenValue::Utf32String(s.clone()),
                TokenType::HeaderName => TokenValue::HeaderName(s.clone()),
                _ => TokenValue::String(s.clone()),
            },
            MacroTokenValue::Char(c) => match mt.typ {
                TokenType::WideChar => TokenValue::WideChar(c.clone()),
                TokenType::Utf16Char => TokenValue::Utf16Char(c.clone()),
                TokenType::Utf32Char => TokenValue::Utf32Char(c.clone()),
                _ => TokenValue::Char(c.clone()),
            },
            MacroTokenValue::Special(code) => TokenValue::Special(*code),
            _ => TokenValue::None,
        };

        let mut token = Token::with_value(mt.typ, new_pos, value);
        token.spelling = mt.spelling;
        token
    }

    pub(super) fn expand_builtin(
        &mut self,
        builtin: BuiltinMacro,
        pos: &Position,
        mac: &Macro,
        iter: &mut TokenCursor,
        idents: &mut IdentTable,
    ) -> Option<Vec<Token>> {
        match builtin {
            BuiltinMacro::Line => {
                let (_, line, _) = diag::effective_position(*pos);
                Some(vec![Token::with_value(
                    TokenType::Number,
                    *pos,
                    TokenValue::Number(line.to_string()),
                )])
            }
            BuiltinMacro::File => {
                let file = diag::effective_file(*pos).unwrap_or_else(|| self.current_file.clone());
                Some(vec![Token::with_value(
                    TokenType::String,
                    *pos,
                    TokenValue::String(self.file_macro_payload(&file)),
                )])
            }
            BuiltinMacro::Date => Some(vec![Token::with_value(
                TokenType::String,
                *pos,
                TokenValue::String(literal_payload(&self.compile_date)),
            )]),
            BuiltinMacro::Time => Some(vec![Token::with_value(
                TokenType::String,
                *pos,
                TokenValue::String(literal_payload(&self.compile_time)),
            )]),
            BuiltinMacro::Counter => {
                let val = self.counter;
                self.counter += 1;
                Some(vec![Token::with_value(
                    TokenType::Number,
                    *pos,
                    TokenValue::Number(val.to_string()),
                )])
            }
            BuiltinMacro::IncludeLevel => Some(vec![Token::with_value(
                TokenType::Number,
                *pos,
                TokenValue::Number(self.include_depth.to_string()),
            )]),
            BuiltinMacro::BaseFile => Some(vec![Token::with_value(
                TokenType::String,
                *pos,
                TokenValue::String(self.file_macro_payload(&self.base_file)),
            )]),
            BuiltinMacro::HasAttribute
            | BuiltinMacro::HasBuiltin
            | BuiltinMacro::HasFeature
            | BuiltinMacro::HasExtension => {
                // Consume the arguments
                if let Some(next) = iter.peek() {
                    if let TokenValue::Special(code) = &next.value {
                        if *code == b'(' as u32 {
                            let open_paren = iter.next()?;
                            let args = self
                                .collect_macro_args(iter, idents, pos, &mac.name, &open_paren)
                                .map(|call| call.args)
                                .unwrap_or_default();
                            let result = self.eval_has_builtin(builtin, &args, idents);
                            return Some(vec![Token::with_value(
                                TokenType::Number,
                                *pos,
                                TokenValue::Number(result.to_string()),
                            )]);
                        }
                    }
                }
                Some(vec![Token::with_value(
                    TokenType::Number,
                    *pos,
                    TokenValue::Number("0".to_string()),
                )])
            }
            BuiltinMacro::HasInclude | BuiltinMacro::HasIncludeNext => {
                // Consume the arguments
                if let Some(next) = iter.peek() {
                    if let TokenValue::Special(code) = &next.value {
                        if *code == b'(' as u32 {
                            let open_paren = iter.next()?;
                            let args = self
                                .collect_macro_args(iter, idents, pos, &mac.name, &open_paren)
                                .map(|call| call.args)
                                .unwrap_or_default();
                            let result = self.eval_has_include(
                                &args,
                                iter.active_macros(),
                                idents,
                                builtin == BuiltinMacro::HasIncludeNext,
                            );
                            return Some(vec![Token::with_value(
                                TokenType::Number,
                                *pos,
                                TokenValue::Number(if result { "1" } else { "0" }.to_string()),
                            )]);
                        }
                    }
                }
                Some(vec![Token::with_value(
                    TokenType::Number,
                    *pos,
                    TokenValue::Number("0".to_string()),
                )])
            }
        }
    }

    /// Evaluate __has_attribute, __has_builtin, etc.: 0 for no, and for
    /// yes 1 or, for `__has_attribute` of a standard attribute, gcc's
    /// version number ([`crate::kw::has_attribute`]).
    fn eval_has_builtin(
        &self,
        builtin: BuiltinMacro,
        args: &[Vec<Token>],
        idents: &IdentTable,
    ) -> i64 {
        if args.is_empty() {
            return 0;
        }

        // Try to get the first token from the argument list
        let first_tok = match args[0].first() {
            Some(tok) => tok,
            None => return 0,
        };

        // Try to get StringId directly for O(1) tag-based lookup
        let arg_id = if let TokenValue::Ident(id) = &first_tok.value {
            Some(*id)
        } else {
            None
        };

        match builtin {
            BuiltinMacro::HasAttribute => {
                let arch = self.target.arch;
                if let Some(id) = arg_id {
                    crate::kw::has_attribute(id, arch)
                } else {
                    // One table decides this. A second hardcoded list here
                    // had already drifted from it in both directions.
                    let name = self.token_to_string(first_tok, idents);
                    idents
                        .lookup(&name)
                        .map_or(0, |id| crate::kw::has_attribute(id, arch))
                }
            }
            BuiltinMacro::HasBuiltin => {
                let name = self.token_to_string(first_tok, idents);
                let known = match arg_id {
                    Some(id) => crate::builtins::is_builtin_id(id),
                    None => crate::builtins::is_builtin(name.as_str()),
                };
                i64::from(known && crate::builtins::available_on(name.as_str(), self.target))
            }
            BuiltinMacro::HasFeature | BuiltinMacro::HasExtension => {
                let name = self.token_to_string(first_tok, idents);
                // Return true for features/extensions we implement
                i64::from(matches!(
                    name.as_str(),
                    // GNU extensions
                    "statement_expressions" |
                    "statement_expressions_in_macros" |
                    "gnu_asm" |
                    // C11 features
                    "c_atomic" |
                    "c_static_assert" |
                    "c_alignas" |
                    "c_alignof" |
                    "c_thread_local" |
                    "c_generic_selections"
                ))
            }
            _ => 0,
        }
    }
}
