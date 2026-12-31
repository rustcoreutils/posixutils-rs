//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Preprocessing directives, and the include resolution that `#include`
// exists to drive.
//
// A child module of `preprocess`, so these still reach `Preprocessor`'s
// private fields and the parent's helpers exactly as they did inline.
// `pub(super)` marks only what the parent, a sibling, or the tests call.
//

use super::*;

/// Undo the escaping of a `_Pragma` operand (C99 6.10.9p1): `\\"` becomes `"`
/// and `\\\\` becomes `\\`, and nothing else changes.
/// One token of a `#pragma GCC diagnostic` line, as its checks read it.
#[derive(Debug, Clone, PartialEq, Eq)]
enum DiagPiece {
    /// An identifier: `GCC`, `diagnostic`, a kind.
    Word(String),
    /// A string literal's text.
    Str(String),
    /// Anything else.
    Other,
}

impl DiagPiece {
    fn of(t: &Token, idents: &IdentTable) -> Self {
        match &t.value {
            TokenValue::Ident(id) => DiagPiece::Word(idents.get_opt(*id).unwrap_or("").to_string()),
            TokenValue::String(payload) if t.typ == TokenType::String => {
                DiagPiece::Str(payload_text(payload))
            }
            _ => DiagPiece::Other,
        }
    }

    /// The pieces of the text of a `_Pragma` operand, destringified:
    /// words, `"..."` strings, and anything else.
    fn split(text: &str) -> Vec<Self> {
        let mut out = Vec::new();
        let mut chars = text.chars().peekable();
        while let Some(c) = chars.next() {
            if c.is_whitespace() {
                continue;
            }
            if c.is_alphabetic() || c == '_' {
                let mut w = c.to_string();
                while let Some(d) = chars.next_if(|d| d.is_alphanumeric() || *d == '_' || *d == '+')
                {
                    w.push(d);
                }
                out.push(DiagPiece::Word(w));
            } else if c == '"' {
                let mut s = String::new();
                while let Some(d) = chars.next() {
                    match d {
                        '"' => break,
                        '\\' => s.extend(chars.next()),
                        _ => s.push(d),
                    }
                }
                out.push(DiagPiece::Str(s));
            } else {
                out.push(DiagPiece::Other);
            }
        }
        out
    }

    fn len(&self) -> usize {
        match self {
            DiagPiece::Word(w) => w.chars().count(),
            DiagPiece::Str(s) => s.chars().count() + 2,
            DiagPiece::Other => 1,
        }
    }
}

/// `pos`, `n` columns on: where gcc reports what is missing after a token.
fn after(pos: Position, n: usize) -> Position {
    Position {
        col: pos.col.saturating_add(u16::try_from(n).unwrap_or(u16::MAX)),
        ..pos
    }
}

/// gcc's `-Wpragmas` warnings for `#pragma GCC diagnostic`, whose
/// `pieces` begin at `GCC`: a kind that is missing or none of gcc's, an
/// option that is missing, unknown, no warning, or C++'s, and an
/// `ignored_attributes` list gcc refuses.
///
/// c17 does not act on the pragma -- what it would change is which
/// warnings are given, and its diagnostics are gcc's -- but a name gcc would
/// warn about is a mistake in the program, which c17 reports as gcc does.
/// Only while compiling: under `-E` the line travels as written, for the
/// compile that reads it.
fn check_diagnostic_pragma(pieces: &[(DiagPiece, Position)]) {
    let [(DiagPiece::Word(gcc), gcc_pos), (DiagPiece::Word(diagnostic), diag_pos), rest @ ..] =
        pieces
    else {
        return;
    };
    if gcc != "GCC" || diagnostic != "diagnostic" {
        return;
    }
    let warn = |pos: Position, msg: &str, args: &[&str]| {
        diag::group_warning_args(PRAGMAS_WARNING, pos, msg, args)
    };
    let Some(((kind, kind_pos), operands)) = rest.split_first() else {
        warn(
            after(*diag_pos, diagnostic.len()),
            "missing 'error', 'warning', 'ignored', 'push', 'pop', or 'ignored_attributes' after '#pragma GCC diagnostic'",
            &[],
        );
        return;
    };
    let kind_name = match kind {
        DiagPiece::Word(w) => w.as_str(),
        _ => "",
    };
    // Adjacent strings are one, as in any other string context.
    let mut text: Option<String> = None;
    for (piece, _) in operands {
        match piece {
            DiagPiece::Str(s) => text.get_or_insert_with(String::new).push_str(s),
            _ => break,
        }
    }
    let option_pos = operands
        .first()
        .filter(|(p, _)| matches!(p, DiagPiece::Str(_)))
        .map_or(after(*kind_pos, kind.len()), |(_, pos)| *pos);
    let missing_pos = match operands.first() {
        Some((_, pos)) => *pos,
        None => after(*kind_pos, kind.len()),
    };
    match kind_name {
        "push" => diag::record_diagnostic_pragma(*kind_pos, diag::DiagPragmaKind::Push),
        "pop" => diag::record_diagnostic_pragma(*kind_pos, diag::DiagPragmaKind::Pop),
        "error" | "warning" | "ignored" => {
            let Some(text) = text else {
                warn(missing_pos, "missing option after '#pragma GCC diagnostic' kind", &[]);
                return;
            };
            use crate::warn_options::{pragma_option, PragmaOption};
            match pragma_option(&text) {
                PragmaOption::Warning => {
                    let action = match kind_name {
                        "ignored" => diag::DiagPragmaKind::Ignored(text),
                        "warning" => diag::DiagPragmaKind::Warning(text),
                        "error" => diag::DiagPragmaKind::Error(text),
                        _ => unreachable!(),
                    };
                    diag::record_diagnostic_pragma(*kind_pos, action);
                }
                PragmaOption::NotAWarning => warn(
                    option_pos,
                    "'{0}' is not an option that controls warnings",
                    &[&text],
                ),
                PragmaOption::CxxOnly => warn(
                    option_pos,
                    "option '{0}' is valid for C++/ObjC++ but not for C",
                    &[&text],
                ),
                PragmaOption::Unknown => {
                    warn(option_pos, "unknown option after '#pragma GCC diagnostic' kind", &[]);
                    let suggestion = if text.starts_with("-Wno-error=") {
                        Some("-Wno-error=".to_string())
                    } else {
                        crate::warn_options::suggest(&text)
                    };
                    if let Some(s) = suggestion {
                        diag::note(option_pos, &format!("did you mean '{s}'?"));
                    }
                }
            }
        }
        "ignored_attributes" => {
            let Some(text) = text else {
                warn(
                    missing_pos,
                    "missing attribute name after '#pragma GCC diagnostic ignored_attributes'",
                    &[],
                );
                return;
            };
            // Each of a comma-separated list is `vendor::` or
            // `vendor::name`.
            let good = text.split(',').all(|item| {
                item.trim()
                    .split_once("::")
                    .is_some_and(|(vendor, _)| !vendor.is_empty())
            });
            if !good {
                diag::error(*gcc_pos, "wrong argument to ignored attributes");
                diag::note(*gcc_pos, "valid format is 'ns::attr' or 'ns::'");
            }
        }
        _ => warn(
            *kind_pos,
            "expected 'error', 'warning', 'ignored', 'push', 'pop', 'ignored_attributes' after '#pragma GCC diagnostic'",
            &[],
        ),
    }
}

fn destringify(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }
        match chars.next() {
            Some('"') => out.push('"'),
            Some('\\') => out.push('\\'),
            // Any other escape is not one this operator introduced, so it
            // stands as written.
            Some(other) => {
                out.push('\\');
                out.push(other);
            }
            None => out.push('\\'),
        }
    }
    out
}

impl<'a> Preprocessor<'a> {
    /// Handle a preprocessor directive
    /// The directives that survive into an already-preprocessed file.
    ///
    /// GCC's libcpp marks these `IN_I`. Every one of them is dispatched by
    /// `handle_directive`; naming one that is not would send it to the
    /// unknown-directive arm while claiming it was supported.
    fn survives_preprocessing(id: crate::strings::StringId) -> bool {
        matches!(
            id,
            crate::kw::DEFINE
                | crate::kw::UNDEF
                | crate::kw::PRAGMA
                | crate::kw::PP_IDENT
                | crate::kw::SCCS
        )
    }

    /// Every directive `handle_directive` dispatches.
    ///
    /// Kept beside the `match` it mirrors: a directive added there and not
    /// here would silently stop being diagnosed as a stray `#` in a `.i`.
    fn is_known_directive(id: crate::strings::StringId) -> bool {
        Self::survives_preprocessing(id)
            || matches!(
                id,
                crate::kw::IFDEF
                    | crate::kw::IFNDEF
                    | crate::kw::IF
                    | crate::kw::ELIF
                    | crate::kw::ELSE
                    | crate::kw::ENDIF
                    | crate::kw::INCLUDE
                    | crate::kw::INCLUDE_NEXT
                    | crate::kw::PP_ERROR
                    | crate::kw::WARNING
                    | crate::kw::LINE
            )
    }

    pub(super) fn handle_directive(
        &mut self,
        iter: &mut TokenCursor,
        hash_token: &Token,
        output: &mut Vec<Token>,
        idents: &mut IdentTable,
    ) {
        // No assertion about the pushback being empty here: recovery unreads
        // file tokens, so something may well be pending. What the line-oriented
        // helpers below need is that this token came from the file, which the
        // caller already checked.

        // C17 6.10p7: a `#` alone on a line is the null directive and has no
        // effect. Check before consuming, because the next token belongs to the
        // *next* line: taking it unconditionally would treat that line's first
        // token as a directive name and delete the rest of the line.
        match iter.peek() {
            None => return,
            Some(next) if next.pos.newline() => return,
            Some(_) => {}
        }

        // Get the directive name
        let directive_token = match iter.next() {
            Some(t) => t,
            None => return, // Empty directive, ignore
        };

        if self.passes_through_as_text(&directive_token) {
            output.push(hash_token.clone());
            iter.unread(vec![directive_token]);
            return;
        }

        // Get directive StringId
        let directive_id = match &directive_token.typ {
            TokenType::Ident => {
                if let TokenValue::Ident(id) = &directive_token.value {
                    Some(*id)
                } else {
                    None
                }
            }
            _ => None,
        };

        let directive_id = match directive_id {
            Some(id) => id,
            None => {
                // A number where a directive name belongs is the GCC
                // linemarker `# N "file" flags` -- the form `c17 -E` writes
                // and POSIX c17, OPERANDS, makes a `.i` operand.
                if directive_token.typ == TokenType::Number && !self.is_skipping() {
                    self.handle_linemarker(iter, &directive_token, output);
                    return;
                }
                // Anything else after the `#` -- a punctuator, a literal --
                // names no directive.
                if self.reports_invalid_directives() {
                    diag::error_args(
                        directive_token.pos,
                        "invalid preprocessing directive #{0}",
                        &[&show_token(&directive_token, idents)],
                    );
                }
                self.skip_to_eol(iter);
                return;
            }
        };

        // POSIX c17, OPERANDS: the processing `c17 -E` already performed shall
        // not be repeated. That is not a wholesale skip of translation phase
        // 4 -- GCC keeps a five-directive allowlist (libcpp's `IN_I` set), and
        // `#pragma pack` in particular has to keep working or a preprocessed
        // file silently loses its layout. A *known* directive outside the
        // allowlist leaves the `#` as a stray token, which is what GCC
        // diagnoses.
        //
        // An identifier that names no directive at all is deliberately not
        // included: GCC reports `#nonsense` the same way whether the file is
        // preprocessed or not, so it goes to the unknown-directive arm below
        // in both modes rather than becoming a stray `#` in one of them.
        if self.preprocessed
            && Self::is_known_directive(directive_id)
            && !Self::survives_preprocessing(directive_id)
        {
            // One diagnostic naming the cause, rather than GCC's cascade of
            // follow-on parse errors from feeding the rest of the line to the
            // parser.
            diag::error(hash_token.pos, "stray '#' in program");
            self.skip_to_eol(iter);
            return;
        }

        // Any directive outside a guard group — other than the opening
        // `#ifndef` or `#if` when we are still `Outside` — disqualifies the
        // file from the include-guard fast path.
        if self.cond_stack.is_empty()
            && !(self.guard_state == super::IncludeGuardState::Outside
                && matches!(directive_id, crate::kw::IFNDEF | crate::kw::IF))
        {
            self.guard_state = super::IncludeGuardState::Invalid;
        }

        match directive_id {
            crate::kw::DEFINE | crate::kw::UNDEF if self.keep_definitions => {
                self.handle_definition_kept(iter, output, idents, hash_token.pos, directive_id)
            }
            crate::kw::DEFINE => self.handle_define(iter, idents, hash_token.pos),
            crate::kw::UNDEF => self.handle_undef(iter, idents, hash_token.pos),
            crate::kw::IFDEF => self.handle_ifdef(iter, idents, hash_token.pos),
            crate::kw::IFNDEF => self.handle_ifndef(iter, idents, hash_token.pos),
            crate::kw::IF => self.handle_if(iter, idents, hash_token.pos),
            crate::kw::ELIF => self.handle_elif(iter, idents, hash_token.pos),
            crate::kw::ELSE => self.handle_else(iter, hash_token.pos),
            crate::kw::ENDIF => self.handle_endif(iter, hash_token.pos),
            crate::kw::INCLUDE => self.handle_include(iter, output, idents, hash_token, false),
            crate::kw::INCLUDE_NEXT => self.handle_include(iter, output, idents, hash_token, true),
            crate::kw::PP_ERROR => self.handle_error(iter, &hash_token.pos, idents),
            crate::kw::WARNING => self.handle_warning(iter, &hash_token.pos, idents),
            crate::kw::PRAGMA => self.handle_pragma(iter, output, idents, hash_token.pos),
            crate::kw::LINE => self.handle_line(iter, output, idents, hash_token.pos),
            // `#ident` and `#sccs` carry a version string for the object file.
            // c17 records nothing, but they are directives it knows, so they
            // are consumed rather than reported as unknown -- GCC is silent
            // about both, and `survives_preprocessing` names them.
            crate::kw::PP_IDENT | crate::kw::SCCS => self.skip_to_eol(iter),
            _ => {
                // C17 6.10p1: no directive has this name.
                if self.reports_invalid_directives() {
                    let name = idents.get_opt(directive_id).unwrap_or("unknown");
                    diag::error_args(
                        directive_token.pos,
                        "invalid preprocessing directive #{0}",
                        &[name],
                    );
                }
                self.skip_to_eol(iter);
            }
        }
    }

    /// Whether a `#` line that names no directive is an error here.
    ///
    /// Not in a skipped group, whose lines are only searched for the
    /// conditionals that nest (C17 6.10.1p6); gcc is silent there. Assembly
    /// never gets this far: see [`Self::passes_through_as_text`].
    fn reports_invalid_directives(&self) -> bool {
        !self.is_skipping()
    }

    /// Whether the `#` line whose first token after the `#` is `first` is
    /// ordinary text rather than a directive.
    ///
    /// In assembly `#` also introduces a comment, so a line naming no
    /// directive is prose -- `# save the frame pointer` -- and gcc's
    /// `-lang-asm` passes it through, macro-replaced like any other line. A
    /// number is no exception: `# 7/12-bit word rotation` is a comment, and
    /// even `# 100 "foo.S"` is left for the assembler rather than taken as a
    /// linemarker, so it changes neither `__LINE__` nor where the next line
    /// is written. A skipped group's lines are only searched for the
    /// conditionals that nest (C17 6.10.1p6), and are dropped as before.
    fn passes_through_as_text(&self, first: &Token) -> bool {
        if self.lexer_mode != LexerMode::Assembly || self.is_skipping() {
            return false;
        }
        match (&first.typ, &first.value) {
            (TokenType::Ident, TokenValue::Ident(id)) => !Self::is_known_directive(*id),
            _ => true,
        }
    }

    /// Consume a `# N ["file" [flags]]` linemarker and record the attribution
    /// it establishes for the text that follows.
    ///
    /// `number` is the directive-name token, which the caller has already
    /// taken from the iterator and found to be a number rather than an
    /// identifier. C17 has no such directive; this is the GCC form that
    /// `c17 -E` itself writes, and `#line` is deliberately *not* routed here
    /// (GCC honors only this form in a preprocessed file, and so does c17).
    fn handle_linemarker(
        &mut self,
        iter: &mut TokenCursor,
        number: &Token,
        output: &mut Vec<Token>,
    ) {
        let TokenValue::Number(ref text) = number.value else {
            self.skip_to_eol(iter);
            return;
        };
        // A pp-number such as `12abc` is no line number; gcc refuses it.
        if !text.bytes().all(|b| b.is_ascii_digit()) {
            if self.reports_invalid_directives() {
                diag::error_args(
                    number.pos,
                    "\"{0}\" after # is not a positive integer",
                    &[text],
                );
            }
            self.skip_to_eol(iter);
            return;
        }
        let Ok(line) = text.parse::<u32>() else {
            self.skip_to_eol(iter);
            return;
        };

        // An optional filename follows; without one the marker renumbers the
        // current file rather than renaming it.
        let mut name = None;
        let mut end_pos = number.pos;
        if let Some(tok) = iter.peek() {
            if !tok.pos.newline() && tok.typ == TokenType::String {
                if let TokenValue::String(spelled) = &tok.value {
                    name = Some(decode_string_spelling(spelled));
                }
                end_pos = tok.pos;
                iter.next();
            }
        }

        // Flags 1 (entering) and 2 (returning) are attribution the stream
        // registry already derives, and `-E` writes them again; 4 (extern
        // "C") means nothing here. 3 carries a decision: it marks a system
        // header, whose warnings are not the user's to act on.
        let mut is_system = false;
        let (mut entering, mut returning) = (false, false);
        // Where the text stood before the marker, which an entry is made from.
        let from = number.pos;
        while let Some(tok) = iter.peek() {
            if tok.pos.newline() {
                break;
            }
            end_pos = tok.pos;
            if let TokenValue::Number(flag) = &tok.value {
                match flag.as_str() {
                    "1" => entering = true,
                    "2" => returning = true,
                    "3" => is_system = true,
                    _ => {}
                }
            }
            iter.next();
        }
        let (stream, at) = self.set_line_marker(end_pos, line, name, is_system);
        let (change, pos) = if entering {
            (FileChange::Enter { stream }, from)
        } else if returning {
            (FileChange::Return, at)
        } else {
            (FileChange::Rename, at)
        };
        self.mark_file_change(output, change, pos);
    }

    /// Skip tokens until end of line
    /// The next token, only if it is on the directive's own line.
    ///
    /// A directive's operand cannot be on the next line. There is no newline
    /// token in the stream, so a bare `next()` silently reaches into the
    /// following line and `skip_to_eol` then eats the rest of it -- deleting a
    /// line of source. The same check guards the directive *name* in
    /// `handle_directive`; this is that check applied to the operands.
    fn next_on_line(&self, iter: &mut TokenCursor) -> Option<Token> {
        match iter.peek() {
            Some(token) if !token.pos.newline() => iter.next(),
            _ => None,
        }
    }

    /// C17 6.10.3p5: `__VA_ARGS__` occurs only in the replacement list of a
    /// macro whose parameter list ends in `...`. gcc warns about any other
    /// occurrence -- a macro or parameter name, a `#if` operand, ordinary
    /// text, the body of a non-variadic or GNU-named variadic macro -- and so
    /// does this, from each of those places.
    pub(super) fn warn_stray_va_args(token: &Token, idents: &IdentTable) {
        let is_va_args = matches!(&token.value, TokenValue::Ident(id)
            if token.typ == TokenType::Ident && idents.get_opt(*id) == Some("__VA_ARGS__"));
        if is_va_args {
            diag::pedwarn_default(
                token.pos,
                &gettext("__VA_ARGS__ can only appear in the expansion of a C99 variadic macro"),
            );
        }
    }

    /// The macro name a `#define`, `#undef`, `#ifdef` or `#ifndef` operates on.
    ///
    /// `None` means the directive was malformed and has been diagnosed; the
    /// caller must not go on to define, undefine or test anything, but must
    /// still keep the conditional stack balanced where that applies.
    fn macro_name_operand(
        &self,
        iter: &mut TokenCursor,
        idents: &IdentTable,
        directive: &str,
        pos: Position,
    ) -> Option<String> {
        let Some(token) = self.next_on_line(iter) else {
            diag::error_args(pos, "no macro name given in #{0} directive", &[directive]);
            return None;
        };
        Self::warn_stray_va_args(&token, idents);
        match &token.value {
            TokenValue::Ident(id) if token.typ == TokenType::Ident => {
                Some(idents.get_opt(*id)?.to_string())
            }
            _ => {
                diag::error(token.pos, &gettext("macro names must be identifiers"));
                None
            }
        }
    }

    /// Drain the rest of the directive's line, warning if there was any.
    ///
    /// C17 6.10p1 gives `#else` and `#endif` no operands at all, and gcc warns
    /// about anything after them -- usually a stale `#endif MACRO` left from
    /// before comments were the convention -- in its `-Wendif-labels` group.
    fn warn_extra_tokens(&self, iter: &mut TokenCursor, directive: &str) {
        if iter.peek().is_some_and(|t| !t.pos.newline()) {
            let pos = iter.peek().map(|t| t.pos).unwrap_or_default();
            let template = "extra tokens at end of #{0} directive";
            if matches!(directive, "else" | "endif") {
                diag::group_pedwarn_default_args("endif-labels", pos, template, &[directive]);
            } else {
                diag::pedwarn_default_args(pos, template, &[directive]);
            }
        }
        self.skip_to_eol(iter);
    }

    /// A directive's operand tokens, written back out as the directive they
    /// came from.
    ///
    /// Spacing follows each token's own `whitespace` flag, so the line reads
    /// the way it was written rather than the way a default joiner would guess.
    fn directive_line_text(directive: &str, line: &[Token], idents: &IdentTable) -> String {
        let mut out = format!("#{directive}");
        for (i, token) in line.iter().enumerate() {
            if i == 0 || token.pos.whitespace() {
                out.push(' ');
            }
            out.push_str(&show_token(token, idents));
        }
        out
    }

    /// `#define` or `#undef` under `-dD`: handled as ever, then, if it took
    /// effect, carried into the output as the directive it was, where it
    /// stood. One that is skipped or refused is not carried, as gcc does not
    /// print it.
    fn handle_definition_kept(
        &mut self,
        iter: &mut TokenCursor,
        output: &mut Vec<Token>,
        idents: &IdentTable,
        hash_pos: Position,
        directive_id: crate::strings::StringId,
    ) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }
        let line = self.collect_to_eol(iter);
        let errors = diag::error_count();
        let mut cursor = TokenCursor::new(line.clone());
        let name = if directive_id == crate::kw::DEFINE {
            self.handle_define(&mut cursor, idents, hash_pos);
            "define"
        } else {
            self.handle_undef(&mut cursor, idents, hash_pos);
            "undef"
        };
        if diag::error_count() != errors {
            return;
        }
        let mut marker = Token::new(TokenType::Pragma, hash_pos);
        marker.value = TokenValue::String(format!(
            "{}{}",
            PRAGMA_TEXT_PREFIX,
            Self::directive_line_text(name, &line, idents)
        ));
        output.push(marker);
    }

    fn skip_to_eol(&self, iter: &mut TokenCursor) {
        while let Some(token) = iter.peek() {
            if token.pos.newline() {
                break;
            }
            iter.next();
        }
    }

    pub(super) fn handle_define(
        &mut self,
        iter: &mut TokenCursor,
        idents: &IdentTable,
        pos: Position,
    ) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        // Get macro name
        let name_pos = iter.peek().map(|t| t.pos).unwrap_or(pos);
        let Some(name) = self.macro_name_operand(iter, idents, "define", pos) else {
            self.skip_to_eol(iter);
            return;
        };

        // C17 6.10.8p4: `defined` is not available to be defined. Accepting it
        // put a macro in the table that `#if` can never see, because the
        // operator is recognised before expansion.
        if name == "defined" {
            diag::error(
                name_pos,
                &gettext("\"defined\" cannot be used as a macro name"),
            );
            self.skip_to_eol(iter);
            return;
        }

        // Check if function-like macro (immediate '(' without whitespace)
        let mut params: Vec<MacroParam> = Vec::new();
        let mut is_function = false;
        // A parameter list that does not parse defines nothing: continuing
        // with a guessed list is how `#define F(a,a) a` and
        // `#define H(x + y) x` came to be accepted.
        let mut malformed_params = false;
        let mut closed_params = false;
        let mut is_variadic = false;
        let mut variadic_name = None;

        if let Some(next) = iter.peek() {
            if !next.pos.whitespace() {
                if let TokenValue::Special(code) = &next.value {
                    if *code == b'(' as u32 {
                        is_function = true;
                        iter.next(); // consume '('

                        // Parse parameters
                        let mut param_index = 0;
                        // Whether the token just parsed was an identifier with
                        // no comma after it yet. `...` directly behind such an
                        // identifier is the GNU named-variadic spelling
                        // `#define F(a, rest...)`, where `rest` names the
                        // trailing arguments rather than being a parameter of
                        // its own.
                        let mut ident_immediately_before = false;
                        while let Some(param_tok) = self.next_on_line(iter) {
                            match &param_tok.value {
                                TokenValue::Special(c) if *c == b')' as u32 => {
                                    closed_params = true;
                                    break;
                                }
                                TokenValue::Special(c) if *c == b',' as u32 => {
                                    ident_immediately_before = false;
                                    continue;
                                }
                                TokenValue::Special(c) if *c == SpecialToken::Ellipsis as u32 => {
                                    is_variadic = true;
                                    if ident_immediately_before {
                                        // Rebind the identifier: it is the name
                                        // of the variadic part, not a positional
                                        // parameter. Leaving it in `params` made
                                        // it match only the *first* trailing
                                        // argument and pushed the __VA_ARGS__
                                        // start index one too far.
                                        if let Some(p) = params.pop() {
                                            variadic_name = Some(p.name);
                                        }
                                    }
                                    // Consume closing paren
                                    while let Some(t) = self.next_on_line(iter) {
                                        if let TokenValue::Special(c) = &t.value {
                                            if *c == b')' as u32 {
                                                closed_params = true;
                                                break;
                                            }
                                        }
                                    }
                                    break;
                                }
                                TokenValue::Ident(id) => {
                                    Self::warn_stray_va_args(&param_tok, idents);
                                    if let Some(param_name) = idents.get_opt(*id) {
                                        // C17 6.10.3p6: the parameters have to
                                        // be distinct.
                                        if params.iter().any(|p| p.name == param_name) {
                                            diag::error_args(
                                                param_tok.pos,
                                                "duplicate macro parameter \"{0}\"",
                                                &[param_name],
                                            );
                                            malformed_params = true;
                                        }
                                        params.push(MacroParam {
                                            name: param_name.to_string(),
                                            index: param_index,
                                        });
                                        param_index += 1;
                                        ident_immediately_before = true;
                                    }
                                }
                                // Anything else cannot be a parameter.
                                _ => {
                                    diag::error_args(
                                        param_tok.pos,
                                        "expected ',' or ')' in macro parameter list, found \"{0}\"",
                                        &[&self.token_to_string(&param_tok, idents)],
                                    );
                                    malformed_params = true;
                                }
                            }
                        }
                        if !closed_params {
                            diag::error(
                                name_pos,
                                &gettext("expected ')' at end of macro parameter list"),
                            );
                            malformed_params = true;
                        }
                    }
                }
            }
        }
        if malformed_params {
            // The parameter list was rejected, so the replacement list is not a
            // macro body -- it is not anything. Returning without draining the
            // line left it in the stream to be emitted as ordinary code, after
            // the directive that produced it had already been diagnosed.
            self.skip_to_eol(iter);
            return;
        }

        // C17 6.10.3p3: an object-like macro's replacement list is separated
        // from its name by white space. gcc diagnoses `#define A+1` and still
        // defines `A` as `+1`, and so does this.
        if !is_function {
            if let Some(next) = iter.peek() {
                if !next.pos.newline() && !next.pos.whitespace() {
                    diag::pedwarn_default(
                        next.pos,
                        &gettext("ISO C99 requires whitespace after the macro name"),
                    );
                }
            }
        }

        // Collect body tokens
        let body_tokens = self.collect_macro_body(iter);
        if !(is_variadic && variadic_name.is_none()) {
            for token in &body_tokens {
                Self::warn_stray_va_args(token, idents);
            }
        }
        let body = self.tokens_to_macro_body(
            &body_tokens,
            &params,
            variadic_name.as_deref(),
            is_function,
            is_variadic,
            idents,
        );

        let mac = Macro {
            name: name.clone(),
            body,
            is_function,
            params,
            is_variadic,
            variadic_name,
            builtin: None,
            predefined: false,
            defined_at: name_pos,
        };

        // C17 6.10.3p2: a macro may be redefined only by a definition of the
        // same kind, with the same parameter spelling and an identical
        // replacement list. Diagnose as a warning rather than an error: the
        // standard requires only a diagnostic, and rejecting outright would
        // break a great deal of code that redefines a macro benignly.
        if let Some(existing) = self.macros.get(&name) {
            if let Some(why) = macro_redefinition_conflict(existing, &mac) {
                let template = "'{0}' redefined: {1}";
                let args = [name.as_str(), why];
                match builtin_macro_group(&name) {
                    Some(group) => {
                        diag::group_pedwarn_default_args(group, name_pos, template, &args)
                    }
                    None => diag::pedwarn_default_args(name_pos, template, &args),
                }
                diag::note(
                    existing.defined_at,
                    &gettext("this is the location of the previous definition"),
                );
            }
        }

        self.define_macro(mac);
    }

    pub(super) fn handle_undef(
        &mut self,
        iter: &mut TokenCursor,
        idents: &IdentTable,
        pos: Position,
    ) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        let Some(name) = self.macro_name_operand(iter, idents, "undef", pos) else {
            self.skip_to_eol(iter);
            return;
        };
        // C17 6.10.8p2: the standard's predefined names may not be the
        // subject of `#undef`; gcc warns, and so does this -- for a name
        // the implementation has defined. An `__STDC_` name it has not is
        // the program's (`__STDC_WANT_LIB_EXT1__`, K.3.1.1), and quiet.
        // `defined` is refused outright, as it is for `#define`.
        if name == "defined" {
            diag::error(pos, &gettext("\"defined\" cannot be used as a macro name"));
        } else {
            let predefined = self.macros.get(&name).is_some_and(|m| m.predefined);
            if predefined && is_standard_predefined(&name) {
                let template = "undefining \"{0}\"";
                match builtin_macro_group(&name) {
                    Some(group) => diag::group_warning_args(group, pos, template, &[&name]),
                    None => diag::warning_args(pos, template, &[&name]),
                }
            }
            self.undef_macro(&name);
        }
        self.warn_extra_tokens(iter, "undef");
    }

    fn handle_ifdef(&mut self, iter: &mut TokenCursor, idents: &IdentTable, pos: Position) {
        // Nesting is tracked in a dead branch, but the operand is not
        // examined there: gcc skips it entirely, and junk inside an `#if 0`
        // is common enough that diagnosing it would reject working code.
        //
        // A malformed operand still pushes a group, so the matching `#endif`
        // closes something and one bad directive does not cascade into a run
        // of "#endif without #if". The group is skipped, since nothing was
        // established about the name.
        let name = if self.is_skipping() {
            self.skip_to_eol(iter);
            None
        } else {
            self.macro_name_operand(iter, idents, "ifdef", pos)
        };
        let take_branch = match &name {
            Some(name) => self.is_defined(name),
            None => false,
        };

        if name.is_some() {
            self.warn_extra_tokens(iter, "ifdef");
        }
        self.skip_to_eol(iter);
        self.push_conditional(take_branch, pos);
    }

    fn handle_ifndef(&mut self, iter: &mut TokenCursor, idents: &IdentTable, pos: Position) {
        // Same rule as `handle_ifdef` for a dead branch and a malformed operand.
        let name = if self.is_skipping() {
            self.skip_to_eol(iter);
            None
        } else {
            self.macro_name_operand(iter, idents, "ifndef", pos)
        };
        let take_branch = match &name {
            Some(name) => !self.is_defined(name),
            None => false,
        };

        if self.cond_stack.is_empty() && self.guard_state == super::IncludeGuardState::Outside {
            self.guard_state = match &name {
                Some(guard) => super::IncludeGuardState::Inside(guard.clone()),
                None => super::IncludeGuardState::Invalid,
            };
        }

        if name.is_some() {
            self.warn_extra_tokens(iter, "ifndef");
        }
        self.skip_to_eol(iter);
        self.push_conditional(take_branch, pos);
    }

    /// Recognize `#if !defined NAME` or `#if !defined(NAME)` with no trailing
    /// tokens, returning `NAME` for include-guard tracking.
    fn not_defined_guard(tokens: &[Token], idents: &IdentTable) -> Option<String> {
        let is_punct =
            |t: &Token, ch: u8| matches!(&t.value, TokenValue::Special(c) if *c == u32::from(ch));
        let ident = |t: &Token| match &t.value {
            TokenValue::Ident(id) => idents.get_opt(*id),
            _ => None,
        };
        match tokens {
            [bang, def, name] if is_punct(bang, b'!') && ident(def) == Some("defined") => {
                ident(name).map(str::to_string)
            }
            [bang, def, lp, name, rp]
                if is_punct(bang, b'!')
                    && ident(def) == Some("defined")
                    && is_punct(lp, b'(')
                    && is_punct(rp, b')') =>
            {
                ident(name).map(str::to_string)
            }
            _ => None,
        }
    }

    fn handle_if(&mut self, iter: &mut TokenCursor, idents: &mut IdentTable, pos: Position) {
        let tokens = self.collect_to_eol(iter);
        if self.cond_stack.is_empty() && self.guard_state == super::IncludeGuardState::Outside {
            self.guard_state = match Self::not_defined_guard(&tokens, idents) {
                Some(guard) => super::IncludeGuardState::Inside(guard),
                None => super::IncludeGuardState::Invalid,
            };
        }
        let value = if self.is_skipping() {
            false
        } else {
            // Expand macros before evaluation (per C standard)
            let expanded = self.expand_if_tokens(&tokens, idents);
            self.evaluate_expression(&expanded, idents, pos)
        };

        self.push_conditional(value, pos);
    }

    fn handle_elif(&mut self, iter: &mut TokenCursor, idents: &mut IdentTable, pos: Position) {
        let tokens = self.collect_to_eol(iter);
        if self.cond_stack.len() == 1 {
            self.guard_state = super::IncludeGuardState::Invalid;
        }

        // C17 6.10.1: a group runs `#if`, then any `#elif`s, then at most one
        // `#else`. Both are checked here: a stray `#elif`, and an `#elif`
        // after `#else`.
        let should_eval = match self.cond_stack.last() {
            None => {
                diag::error(pos, &gettext("#elif without #if"));
                return;
            }
            Some(cond) if cond.seen_else => {
                diag::error(pos, &gettext("#elif after #else"));
                return;
            }
            Some(cond) => cond.state == CondState::Skipping && !cond.had_true,
        };

        let expr_value = if should_eval {
            // Expand macros before evaluation (per C standard)
            let expanded = self.expand_if_tokens(&tokens, idents);
            self.evaluate_expression(&expanded, idents, pos)
        } else {
            false
        };

        if let Some(cond) = self.cond_stack.last_mut() {
            match cond.state {
                CondState::Active => {
                    // We were in a true branch, now skip
                    cond.state = CondState::Done;
                    cond.had_true = true;
                }
                CondState::Skipping => {
                    if !cond.had_true && expr_value {
                        // Try this branch
                        cond.state = CondState::Active;
                        cond.had_true = true;
                    }
                }
                CondState::Done => {
                    // Already found true branch, skip
                }
            }
        }
    }

    /// True when any conditional group enclosing the innermost one is
    /// skipping, so diagnostics on an inner `#else`/`#endif` are suppressed.
    fn enclosing_is_skipping(&self) -> bool {
        self.cond_stack.last().is_some_and(|c| c.enclosing_skipping)
    }

    fn handle_else(&mut self, iter: &mut TokenCursor, pos: Position) {
        if self.enclosing_is_skipping() {
            self.skip_to_eol(iter);
        } else {
            self.warn_extra_tokens(iter, "else");
        }

        if self.cond_stack.len() == 1 {
            self.guard_state = super::IncludeGuardState::Invalid;
        }
        let Some(cond) = self.cond_stack.last_mut() else {
            diag::error(pos, &gettext("#else without #if"));
            return;
        };
        if cond.seen_else {
            diag::error(pos, &gettext("#else after #else"));
            return;
        }
        cond.seen_else = true;
        {
            match cond.state {
                CondState::Active => {
                    cond.state = CondState::Done;
                    cond.had_true = true;
                }
                CondState::Skipping => {
                    if !cond.had_true {
                        cond.state = CondState::Active;
                        cond.had_true = true;
                    } else {
                        cond.state = CondState::Done;
                    }
                }
                CondState::Done => {}
            }
        }
    }

    fn handle_endif(&mut self, iter: &mut TokenCursor, pos: Position) {
        if self.enclosing_is_skipping() {
            self.skip_to_eol(iter);
        } else {
            self.warn_extra_tokens(iter, "endif");
        }
        if self.cond_stack.pop().is_none() {
            diag::error(pos, &gettext("#endif without #if"));
        } else if self.cond_stack.is_empty() {
            self.guard_state =
                match std::mem::replace(&mut self.guard_state, super::IncludeGuardState::Invalid) {
                    super::IncludeGuardState::Inside(guard) => {
                        super::IncludeGuardState::Closed(guard)
                    }
                    _ => super::IncludeGuardState::Invalid,
                };
        }
    }

    fn handle_include(
        &mut self,
        iter: &mut TokenCursor,
        output: &mut Vec<Token>,
        idents: &mut IdentTable,
        hash_token: &Token,
        is_include_next: bool,
    ) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        // Collect the include path tokens
        let path_tokens = self.collect_to_eol(iter);
        if path_tokens.is_empty() {
            diag::error(hash_token.pos, &gettext("expected filename after #include"));
            return;
        }
        // The includer resumes on the line after the directive, which may
        // have run on over spliced lines.
        let directive_lines = path_tokens
            .last()
            .map_or(0, |t| t.pos.line.saturating_sub(hash_token.pos.line));

        // Check if we need macro expansion (C99 6.10.2)
        // If the first token is not < or ", expand macros first
        let needs_expansion = match &path_tokens[0].value {
            TokenValue::Special(code) => *code != b'<' as u32,
            TokenValue::String(_) | TokenValue::HeaderName(_) => false,
            _ => true, // Identifier or other - needs expansion
        };

        let expanded_tokens = if needs_expansion {
            // Expand macros in the include path
            // Push temporary conditional to enable preprocessing
            self.cond_stack.push(Conditional {
                state: CondState::Active,
                enclosing_skipping: false,
                had_true: true,
                seen_else: false,
                pos: Position::default(),
            });
            let expanded = self.preprocess(path_tokens, idents);
            self.cond_stack.pop();
            expanded
        } else {
            path_tokens
        };

        // Determine if system include (<...>) or quoted ("...")
        let Some((filename, is_system)) = self.parse_include_path(&expanded_tokens, idents) else {
            diag::error(
                hash_token.pos,
                &gettext("#include expects \"FILENAME\" or <FILENAME>"),
            );
            return;
        };
        let header_name = matches!(
            expanded_tokens[0].value,
            TokenValue::String(_) | TokenValue::HeaderName(_)
        );
        if header_name && expanded_tokens.len() > 1 {
            diag::pedwarn_default(
                expanded_tokens[1].pos,
                &gettext("extra tokens at end of #include directive"),
            );
        }

        if filename.is_empty() {
            diag::error(hash_token.pos, &gettext("empty filename in #include"));
            return;
        }

        let site = IncludeSite {
            from: hash_token.pos,
            back: Position {
                line: hash_token.pos.line + directive_lines + 1,
                ..hash_token.pos
            },
        };

        let file_path = bytes_to_path(&filename);
        let display_name = String::from_utf8_lossy(&filename);

        // Find and include the file
        if let Some((source, pos, cached_id)) =
            self.find_include_file(&file_path, is_system, is_include_next)
        {
            match source {
                IncludeSource::File(path) => {
                    self.record_dependency(&path, pos);
                    self.include_file(&path, cached_id, output, idents, hash_token, site, pos);
                }
                IncludeSource::Builtin(content) => {
                    self.include_builtin(&display_name, content, output, idents, hash_token, site);
                }
            }
        } else {
            diag::error_args(
                hash_token.pos,
                "'{0}': file not found",
                &[display_name.as_ref()],
            );
        }
    }

    /// The header a `#include` operand names as raw source bytes, and whether
    /// it was spelled `<...>`. `None` when the operand is neither form of
    /// C17 6.10.2p2-4.
    fn parse_include_path(&self, tokens: &[Token], idents: &IdentTable) -> Option<(Vec<u8>, bool)> {
        if tokens.is_empty() {
            return None;
        }

        // A header name the lexer already recognised (C99 6.4.7): one token,
        // delimiters included, with nothing inside it reinterpreted.
        if let TokenValue::HeaderName(h) = &tokens[0].value {
            let raw: Vec<u8> = payload_bytes(h).collect();
            let is_system = raw.first() == Some(&b'<');
            let inner = match (raw.first(), raw.last()) {
                (Some(b'<'), Some(b'>')) | (Some(b'"'), Some(b'"')) if raw.len() >= 2 => {
                    &raw[1..raw.len() - 1]
                }
                _ => &raw[..],
            };
            return Some((inner.to_vec(), is_system));
        }

        // Otherwise the header name came out of a macro expansion, and has to
        // be reassembled from whatever tokens it expanded to.

        // Check for <filename>
        if let TokenValue::Special(code) = &tokens[0].value {
            if *code == b'<' as u32 {
                // System include - collect until >
                let mut filename = Vec::new();
                for token in &tokens[1..] {
                    if let TokenValue::Special(c) = &token.value {
                        if *c == b'>' as u32 {
                            break;
                        }
                        filename
                            .extend_from_slice(crate::token::lexer::show_special(*c).as_bytes());
                    } else if let TokenValue::String(s) = &token.value {
                        filename.extend(payload_bytes(s));
                    } else {
                        filename.extend_from_slice(self.token_to_string(token, idents).as_bytes());
                    }
                }
                return Some((filename, true));
            }
        }

        // Check for "filename"
        if let TokenValue::String(s) = &tokens[0].value {
            return Some((payload_bytes(s).collect(), false));
        }

        // C17 6.10.2p4: after replacement the operand has to match one of
        // the two forms. A bare `#include stdio.h` matches neither, and gcc
        // rejects it rather than guessing the delimiters.
        None
    }

    /// Note a header this translation unit depends on, found at `pos` on the
    /// search chain.
    ///
    /// It is a system header, which `-MM` leaves out, when it came from a
    /// system directory. Neither the `<>` vs `""` spelling nor being found on
    /// the chain at all is the same question: a `"..."` include can resolve
    /// out of a system directory and often does, and a `-I` header is the
    /// project's own.
    pub(super) fn record_dependency(&mut self, path: &Path, pos: Option<SearchPos>) {
        if !self.collect_dependencies {
            return;
        }
        let is_system = pos.is_some_and(SearchPos::is_system);
        // Listed once however many times it is included. Linear because the
        // list is short and its order is the output's order.
        if !self.dependencies.iter().any(|(p, _)| p == path) {
            self.dependencies.push((path.to_path_buf(), is_system));
        }
    }

    /// Find an include file, and where on the search chain it was found:
    /// `None` for one found by absolute path or beside the including file.
    pub(super) fn find_include_file(
        &mut self,
        filename: &Path,
        is_system: bool,
        is_include_next: bool,
    ) -> Option<ResolvedInclude> {
        let search_relative = !is_system && (!is_include_next || self.include_depth == 0);
        let start = if is_include_next {
            SearchPos::after(self.current_search_pos)
        } else {
            SearchPos::IQuote(0)
        };
        let resolve_key = ResolveKey {
            rel_dir: search_relative.then(|| self.current_dir.clone()),
            filename: filename.to_path_buf(),
            is_system,
            start,
        };
        if let Some(cached) = self.resolve_cache.get(&resolve_key) {
            return cached.clone();
        }

        let found = self.find_include_file_uncached(filename, is_system, search_relative, start);
        self.resolve_cache.insert(resolve_key, found.clone());
        found
    }

    fn find_include_file_uncached(
        &mut self,
        filename: &Path,
        is_system: bool,
        search_relative: bool,
        start: SearchPos,
    ) -> Option<ResolvedInclude> {
        let cache = self.header_cache.get_mut();

        // Absolute path
        if filename.is_absolute() {
            let path = filename.to_path_buf();
            if let Some(fid) = cache.stat_file(&path) {
                return Some((IncludeSource::File(path), None, Some(fid)));
            }
            return None;
        }

        // The `"..."` form searches the including file's own directory first
        // (POSIX c17, OPTIONS, -I), then proceeds as for the `<...>` form.
        // In the primary source file (`include_depth == 0`), `#include_next`
        // and `__has_include_next` have no enclosing header to advance past,
        // so gcc and clang fall back to normal search from `current_dir`.
        if search_relative {
            let relative_path = Path::new(&self.current_dir).join(filename);
            if let Some(fid) = cache.stat_file(&relative_path) {
                return Some((IncludeSource::File(relative_path), None, Some(fid)));
            }
        }

        // `-I`, the bundled headers and the system directories are one ordered
        // chain (see `SearchPos`); `#include_next` resumes just past the
        // position the current file was found at.
        let mut search_dirs = |dirs: &[String], at: fn(usize) -> SearchPos| {
            for (i, dir) in dirs.iter().enumerate() {
                let pos = at(i);
                if pos < start {
                    continue;
                }
                let path = Path::new(dir).join(filename);
                if let Some(fid) = cache.stat_file(&path) {
                    return Some((IncludeSource::File(path), Some(pos), Some(fid)));
                }
            }
            None
        };

        if !is_system {
            if let Some(found) = search_dirs(&self.iquote_include_paths, SearchPos::IQuote) {
                return Some(found);
            }
        }
        if let Some(found) = search_dirs(&self.quote_include_paths, SearchPos::Quote) {
            return Some(found);
        }

        // Bundled headers stand in for the compiler's own include directory,
        // so they come after the user's search paths — a project that ships
        // its own limits.h or stddef.h must win — and ahead of the system's,
        // to which a bundled header may forward with `#include_next`.
        if start <= SearchPos::Bundled && self.use_builtin_headers {
            if let Some(name) = filename.to_str() {
                if let Some(content) = builtin_headers::get_builtin_header(name, self.target.arch) {
                    return Some((
                        IncludeSource::Builtin(content),
                        Some(SearchPos::Bundled),
                        None,
                    ));
                }
            }
        }

        // Then the system directories. Under `-nostdinc` the list holds only
        // what `-isystem` and `-idirafter` put there.
        if let Some(found) = search_dirs(&self.system_include_paths, SearchPos::System) {
            return Some(found);
        }

        // Last, the host gcc's own include directory, for the private
        // headers it has and c17 does not bundle. It goes with the bundled
        // headers (`-nostdinc`, `-nobuiltininc`), and only a host compile
        // may use it: its headers are the host target's. Not on macOS, where
        // the host driver is clang: its headers are clang's -- its
        // <limits.h>, reached by the bundled one's `#include_next` when
        // nothing else has one, sets `MB_LEN_MAX` to 1 -- and the SDK has the
        // <unwind.h> this directory is searched for.
        if start <= SearchPos::HostCompiler
            && self.use_builtin_headers
            && self.target.is_host()
            && self.target.os != crate::target::Os::MacOS
        {
            if let Some(dir) = crate::linkargs::host_include_dir() {
                let path = Path::new(dir).join(filename);
                if let Some(fid) = cache.stat_file(&path) {
                    return Some((
                        IncludeSource::File(path),
                        Some(SearchPos::HostCompiler),
                        Some(fid),
                    ));
                }
            }
        }

        None
    }

    /// The macro guarding this file, if the file is exactly one guarded group.
    ///
    /// Requires all of: nothing before the opening directive; `#ifndef X` or
    #[allow(clippy::too_many_arguments)]
    pub(super) fn include_file(
        &mut self,
        path: &Path,
        cached_id: Option<FileIdentity>,
        output: &mut Vec<Token>,
        idents: &mut IdentTable,
        hash_token: &Token,
        site: IncludeSite,
        search_pos: Option<SearchPos>,
    ) {
        // Identify file by (dev, ino) on Unix (falling back to canonical path)
        // so `#pragma once` and include guards work across hard links.
        let file_id = cached_id.unwrap_or_else(|| {
            self.header_cache
                .get_mut()
                .stat_file(path)
                .unwrap_or_else(|| FileIdentity::of(path))
        });

        // Check for #pragma once
        if self.once_files.contains(&file_id) {
            return;
        }

        // A file already read to the end, found to be one guarded group, and
        // whose guard is still defined, would contribute nothing. Checked
        // before the file is even opened.
        if let Some(guard) = self.guarded_files.get(&file_id) {
            if self.is_defined(guard) {
                return;
            }
        }

        // Check include depth before reading or tokenizing.
        if self.include_depth >= self.max_include_depth {
            diag::error_args(
                hash_token.pos,
                "#include nested too deeply (max {0})",
                &[&self.max_include_depth.to_string()],
            );
            return;
        }

        let token_key = TokenCacheKey {
            file_id: file_id.clone(),
            lexer_mode: self.lexer_mode,
            keep_comments: self.comments.lexed(),
            trigraphs: self.trigraphs,
        };

        // Save current state
        let saved_file =
            std::mem::replace(&mut self.current_file, path.to_string_lossy().to_string());
        let saved_file_id = self.current_file_id.replace(file_id.clone());
        let saved_dir = std::mem::replace(
            &mut self.current_dir,
            path.parent()
                .map(|p| p.to_string_lossy().to_string())
                .unwrap_or_else(|| ".".to_string()),
        );
        // Save cond_stack - included files have isolated conditional state
        let saved_cond_stack = std::mem::take(&mut self.cond_stack);
        // Where this file was found, for its `#include_next`
        let saved_search_pos = std::mem::replace(&mut self.current_search_pos, search_pos);

        self.include_depth += 1;

        // Create a new stream for this file, remembering which `#include`
        // brought it in: that is what lets a diagnostic inside a header name
        // the chain that reached it.
        let stream_id = diag::init_included_stream(&self.current_file, hash_token.pos);
        // A system header, as gcc has it, is one found in a system directory,
        // or found beside a system header that included it -- whatever the
        // spelling. Its warnings are not shown, and neither `-Werror` nor
        // `-pedantic-errors` reaches it.
        let is_system = match search_pos {
            Some(pos) => pos.is_system(),
            None => diag::position_is_system(hash_token.pos),
        };
        diag::set_stream_system(stream_id, is_system);

        // Replay pre-tokenized header from cache if available; otherwise read
        // from disk and tokenize, caching clean results for reuse.
        let tokens = if let Some(cached) = self
            .header_cache
            .get_mut()
            .get_file_tokens(&token_key, idents, stream_id)
        {
            Some(cached)
        } else {
            match fs::read(path) {
                Ok(raw) => {
                    let stripped = crate::token::lexer::strip_bom(&raw);
                    let content = if self.trigraphs {
                        crate::token::lexer::replace_trigraphs(stripped)
                    } else {
                        std::borrow::Cow::Borrowed(stripped)
                    };
                    let err_before = diag::error_count();
                    let warn_before = diag::warning_count();
                    let tokens = {
                        let mut tokenizer = Tokenizer::new_with_mode(
                            content.as_ref(),
                            stream_id,
                            idents,
                            self.lexer_mode,
                        )
                        .keeping_comments(self.comments.lexed());
                        tokenizer.tokenize()
                    };
                    // Only cache headers whose lex produced zero diagnostics and
                    // contained no NUL bytes or unterminated literals (whose
                    // warnings depend on whether the includer is a system header).
                    let clean = diag::error_count() == err_before
                        && diag::warning_count() == warn_before
                        && !content.as_ref().contains(&0)
                        && !tokens.iter().any(Token::is_unterminated_literal);
                    if clean {
                        self.header_cache
                            .get_mut()
                            .insert_file_tokens(token_key, idents, &tokens);
                    }
                    Some(tokens)
                }
                Err(e) => {
                    diag::error_args(
                        hash_token.pos,
                        "cannot read '{0}': {1}",
                        &[&path.display().to_string(), &e.to_string()],
                    );
                    None
                }
            }
        };

        if let Some(tokens) = tokens {
            let (preprocessed, guard) = self.preprocess_included_file(tokens, idents);
            self.splice_included(output, preprocessed, stream_id, site);

            // The file has now been read through to the end by the real
            // conditional machinery, so a surviving guard guarantees no `#else`,
            // `#elif`, or outer token exists outside it.
            if let Some(guard) = guard {
                self.guarded_files.insert(file_id, guard);
            }
        }

        // Restore state
        self.include_depth -= 1;
        self.current_file = saved_file;
        self.current_file_id = saved_file_id;
        self.current_dir = saved_dir;
        // Whatever the file left open, it left open. The stack is swapped out
        // around an inclusion so a header cannot close one of the includer's
        // groups; what it leaves open is reported here.
        self.report_unterminated_conditionals();
        self.cond_stack = saved_cond_stack;
        self.current_search_pos = saved_search_pos;
    }

    /// Include a builtin (embedded) header
    pub(super) fn include_builtin(
        &mut self,
        name: &str,
        content: &'static str,
        output: &mut Vec<Token>,
        idents: &mut IdentTable,
        hash_token: &Token,
        site: IncludeSite,
    ) {
        // Check include depth
        if self.include_depth >= self.max_include_depth {
            diag::error_args(
                hash_token.pos,
                "#include nested too deeply (max {0})",
                &[&self.max_include_depth.to_string()],
            );
            return;
        }

        // Save current state
        let saved_file = std::mem::replace(&mut self.current_file, bundled_header_stream(name));
        let saved_file_id = self.current_file_id.take();
        let saved_dir = std::mem::replace(&mut self.current_dir, ".".to_string());
        let saved_cond_stack = std::mem::take(&mut self.cond_stack);
        // A bundled header's `#include_next` continues into the system
        // directories, which is how it forwards to the system's own.
        let saved_search_pos = self.current_search_pos.replace(SearchPos::Bundled);

        self.include_depth += 1;

        // Create a stream for this builtin header, with the `#include` that
        // asked for it; see `include_file`.
        let stream_id = diag::init_included_stream(&self.current_file, hash_token.pos);
        // The bundled headers are the compiler's own, gcc's system headers.
        diag::set_stream_system(stream_id, true);

        let builtin_key = BuiltinTokenKey {
            ptr: content.as_ptr() as usize,
            len: content.len(),
            lexer_mode: LexerMode::C,
            keep_comments: self.comments.lexed(),
        };
        let tokens = if let Some(cached) =
            self.header_cache
                .get_mut()
                .get_builtin_tokens(&builtin_key, idents, stream_id)
        {
            cached
        } else {
            let tokens = {
                let mut tokenizer = Tokenizer::new(content.as_bytes(), stream_id, idents)
                    .keeping_comments(self.comments.lexed());
                tokenizer.tokenize()
            };
            self.header_cache
                .get_mut()
                .insert_builtin_tokens(builtin_key, idents, &tokens);
            tokens
        };

        let preprocessed = self.preprocess(tokens, idents);
        self.splice_included(output, preprocessed, stream_id, site);

        // Restore state
        self.include_depth -= 1;
        self.current_file = saved_file;
        self.current_file_id = saved_file_id;
        self.current_dir = saved_dir;
        // Whatever the file left open, it left open. The stack is swapped out
        // around an inclusion so a header cannot close one of the includer's
        // groups; what it leaves open is reported here.
        self.report_unterminated_conditionals();
        self.cond_stack = saved_cond_stack;
        self.current_search_pos = saved_search_pos;
    }

    /// Put an included file's tokens in the includer's output, without the
    /// file's own stream markers, and -- for `-E`, which writes line markers
    /// for them -- between the entry into stream `stream` and the return
    /// from it, at `site`.
    fn splice_included(
        &self,
        output: &mut Vec<Token>,
        included: Vec<Token>,
        stream: u32,
        site: IncludeSite,
    ) {
        self.mark_file_change(output, FileChange::Enter { stream }, site.from);
        output.extend(
            included
                .into_iter()
                .filter(|t| !matches!(t.typ, TokenType::StreamBegin | TokenType::StreamEnd)),
        );
        self.mark_file_change(output, FileChange::Return, site.back);
    }

    fn handle_error(&mut self, iter: &mut TokenCursor, pos: &Position, idents: &IdentTable) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        let tokens = self.collect_to_eol(iter);
        let msg = self.tokens_to_message(&tokens, idents);
        diag::error_args(*pos, "#error {0}", &[&msg.to_string()]);
    }

    fn handle_warning(&mut self, iter: &mut TokenCursor, pos: &Position, idents: &IdentTable) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        let tokens = self.collect_to_eol(iter);
        let msg = self.tokens_to_message(&tokens, idents);
        // gcc's `-Wcpp` is the group of `#warning`.
        diag::group_warning_args("cpp", *pos, "#warning {0}", &[&msg.to_string()]);
    }

    /// The macro name in `#pragma push_macro("FOO")`.
    ///
    /// The argument is a string literal, not an identifier, which is what lets
    /// it name something that is not currently a macro at all.
    fn pragma_macro_name(iter: &mut TokenCursor) -> Option<String> {
        if !matches!(iter.peek()?.value, TokenValue::Special(c) if c == b'(' as u32) {
            return None;
        }
        iter.next();
        let name = match &iter.peek()?.value {
            // `payload_text`, not `literal_payload`. A literal's payload is
            // already one `char` per source byte; `literal_payload` is the
            // encoder that produces that form, so applying it here encodes an
            // encoded payload and doubles every byte of 0x80 or more. The name
            // is then looked up in the macro table, which is keyed by the
            // identifier as the lexer interned it -- so a `#pragma
            // push_macro("café")` saved nothing and the matching pop restored
            // nothing.
            TokenValue::String(s) => crate::token::lexer::payload_text(s),
            _ => return None,
        };
        iter.next();
        if !matches!(iter.peek()?.value, TokenValue::Special(c) if c == b')' as u32) {
            return None;
        }
        iter.next();
        Some(name)
    }

    fn handle_pragma(
        &mut self,
        iter: &mut TokenCursor,
        output: &mut Vec<Token>,
        idents: &IdentTable,
        hash_pos: Position,
    ) {
        if self.preprocess_only {
            diag::without_warnings(|| self.handle_pragma_line(iter, output, idents, hash_pos));
        } else {
            self.handle_pragma_line(iter, output, idents, hash_pos);
        }
    }

    /// [`Self::handle_pragma`], with its warnings given.
    fn handle_pragma_line(
        &mut self,
        iter: &mut TokenCursor,
        output: &mut Vec<Token>,
        idents: &IdentTable,
        hash_pos: Position,
    ) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        // Take the whole line up front. The recognisers below consume from it,
        // and whatever they do not act on still has to be reproduced verbatim,
        // which needs the tokens as they were written.
        let line = self.collect_to_eol(iter);
        let verbatim = Self::directive_line_text("pragma", &line, idents);
        // The words and strings, for `#pragma GCC diagnostic`'s checks.
        let pieces: Vec<(DiagPiece, Position)> = line
            .iter()
            .map(|t| (DiagPiece::of(t, idents), t.pos))
            .collect();
        let emit_verbatim = |output: &mut Vec<Token>| {
            let mut marker = Token::new(TokenType::Pragma, hash_pos);
            marker.value = TokenValue::String(format!("{}{}", PRAGMA_TEXT_PREFIX, verbatim));
            output.push(marker);
        };
        let iter = &mut TokenCursor::new(line);

        // Check for #pragma once and #pragma STDC
        if let Some(token) = iter.peek() {
            if let TokenValue::Ident(id) = &token.value {
                if let Some(name) = idents.get_opt(*id) {
                    // The pragmas the parser acts on travel under `-E` as
                    // written, as gcc's do, for the compile that reads them
                    // to act on and diagnose.
                    if self.preprocess_only
                        && matches!(name, "pack" | "scalar_storage_order" | "GCC")
                    {
                        emit_verbatim(output);
                        return;
                    }
                    if name == "pack" {
                        let pos = token.pos;
                        iter.next(); // consume "pack"
                        if let Some(action) = self.parse_pack_pragma(iter, idents, pos) {
                            self.push_parser_pragma(output, LayoutPragma::Pack(action), pos);
                        }
                        self.skip_to_eol(iter);
                        return;
                    } else if name == "scalar_storage_order" {
                        // Layout too, and carried the same way. Read from
                        // the line's text, which spells `big-endian` whole
                        // where its tokens are `big`, `-` and `endian`.
                        let pos = token.pos;
                        let body = verbatim.strip_prefix("#pragma").unwrap_or(&verbatim);
                        if let Some(pragma) = parse_pragma_text(body, pos) {
                            self.push_parser_pragma(output, pragma, pos);
                        }
                        self.skip_to_eol(iter);
                        return;
                    } else if name == "GCC" {
                        // `GCC visibility` is the parser's, and travels the
                        // same way; every other `GCC` pragma, and a
                        // visibility one that does nothing, as its text.
                        let pos = token.pos;
                        let body = verbatim.strip_prefix("#pragma").unwrap_or(&verbatim);
                        match parse_pragma_text(body, pos) {
                            Some(pragma) => self.push_parser_pragma(output, pragma, pos),
                            None => {
                                check_diagnostic_pragma(&pieces);
                                emit_verbatim(output);
                            }
                        }
                        return;
                    } else if name == "push_macro" || name == "pop_macro" {
                        // MSVC's, adopted by gcc and clang and relied on by
                        // real headers: save the current definition of a macro
                        // and restore it later. The name arrives as a string
                        // literal, `#pragma push_macro("FOO")`.
                        let pushing = name == "push_macro";
                        iter.next(); // consume push_macro / pop_macro
                        if let Some(macro_name) = Self::pragma_macro_name(iter) {
                            if pushing {
                                let saved = self.macros.get(&macro_name).cloned();
                                self.pushed_macros
                                    .entry(macro_name)
                                    .or_default()
                                    .push(saved);
                            } else if let Some(stack) = self.pushed_macros.get_mut(&macro_name) {
                                // An unmatched pop is ignored, as gcc ignores
                                // it: there is nothing to restore, and the
                                // current definition is not the pragma's to
                                // discard.
                                if let Some(saved) = stack.pop() {
                                    match saved {
                                        Some(mac) => {
                                            self.macros.insert(macro_name, mac);
                                        }
                                        None => {
                                            self.macros.remove(&macro_name);
                                        }
                                    }
                                }
                            }
                        }
                        // Acted on here, and not reproduced: a `.i` carrying
                        // it would push and pop a second time against the
                        // already-resolved text.
                        self.skip_to_eol(iter);
                        return;
                    } else if name == "once" {
                        let id = self.current_file_id.clone().unwrap_or_else(|| {
                            super::FileIdentity::of(Path::new(&self.current_file))
                        });
                        self.once_files.insert(id);
                        // Acted on, and still reproduced: a `.i` that had lost
                        // its `#pragma once` would be included twice.
                        emit_verbatim(output);
                        return;
                    } else if name == "STDC" {
                        let pos = token.pos;
                        iter.next(); // consume "STDC"

                        // Expect pragma name: FP_CONTRACT, FENV_ACCESS, or CX_LIMITED_RANGE
                        let valid_pragma = if let Some(tok) = iter.peek() {
                            if let TokenValue::Ident(id2) = &tok.value {
                                if let Some(pname) = idents.get_opt(*id2) {
                                    matches!(
                                        pname,
                                        "FP_CONTRACT" | "FENV_ACCESS" | "CX_LIMITED_RANGE"
                                    )
                                } else {
                                    false
                                }
                            } else {
                                false
                            }
                        } else {
                            false
                        };

                        if valid_pragma {
                            iter.next(); // consume pragma name

                            // Expect ON, OFF, or DEFAULT
                            let valid_arg = if let Some(tok) = iter.peek() {
                                if let TokenValue::Ident(id3) = &tok.value {
                                    if let Some(aname) = idents.get_opt(*id3) {
                                        matches!(aname, "ON" | "OFF" | "DEFAULT")
                                    } else {
                                        false
                                    }
                                } else {
                                    false
                                }
                            } else {
                                false
                            };

                            if valid_arg {
                                iter.next(); // consume ON/OFF/DEFAULT
                            } else {
                                diag::warning(
                                    pos,
                                    &gettext("expected ON, OFF, or DEFAULT for #pragma STDC"),
                                );
                            }
                        } else {
                            diag::warning(
                                pos,
                                &gettext("expected FP_CONTRACT, FENV_ACCESS, or CX_LIMITED_RANGE after #pragma STDC"),
                            );
                        }

                        emit_verbatim(output);
                        return;
                    }
                }
            }
        }

        // Anything the preprocessor does not act on -- `#pragma GCC ...`,
        // OpenMP, a vendor pragma -- is carried through unchanged rather than
        // discarded. `#pragma weak` travels this way too, and the compiler
        // reads it from the carried text (`pragma_weak_names`).
        emit_verbatim(output);
    }

    /// Handle the `_Pragma` operator (C99 6.10.9): `_Pragma("string")` is
    /// equivalent to `#pragma string`.
    pub(super) fn handle_pragma_operator(
        &mut self,
        iter: &mut TokenCursor,
        output: &mut Vec<Token>,
        pragma_pos: Position,
        idents: &mut IdentTable,
    ) {
        // C17 6.10.9p1: the operand is `( string-literal )`. Each token is
        // looked at before it is taken: one that does not belong to the
        // operator -- the end of the stream above all, which every caller
        // needs to see -- stays where it is. Each is macro-replaced first, as
        // gcc does: the Linux kernel writes `_Pragma(__diag_str(...))`.
        let is_punct =
            |t: &Token, c: u8| matches!(&t.value, TokenValue::Special(code) if *code == c as u32);
        self.expand_ahead(iter, idents);
        if !iter.peek().is_some_and(|t| is_punct(t, b'(')) {
            Self::pragma_operand_error(pragma_pos);
            return;
        }
        iter.next();
        self.expand_ahead(iter, idents);
        if !iter.peek().is_some_and(|t| t.typ == TokenType::String) {
            Self::pragma_operand_error(pragma_pos);
            return;
        }
        let token = iter.next().expect("peeked");

        // C99 6.10.9p1: destringify and re-tokenize as a `#pragma`. Only the
        // pragmas c17 acts on need that treatment; the rest stay no-ops. It
        // matters for `pack`, which changes layout -- and a `_Pragma` that
        // was quietly dropped while the `#pragma` spelling was honoured would
        // be the same wrong struct in the spelling nobody tested.
        if let TokenValue::String(body) = &token.value {
            let pos = token.pos;
            // Under `-E` every one travels as its text; see `handle_pragma`.
            let quiet = self.preprocess_only;
            let mut act = || match parse_pragma_text(body, pos).filter(|_| !quiet) {
                Some(pragma) => self.push_parser_pragma(output, pragma, pos),
                None if quiet => {
                    let mut marker = Token::new(TokenType::Pragma, pos);
                    marker.value = TokenValue::String(format!(
                        "{}#pragma {}",
                        PRAGMA_TEXT_PREFIX,
                        destringify(&payload_text(body))
                    ));
                    output.push(marker);
                }
                // Not one c17 acts on, so it travels as the directive it
                // stands for. C99 6.10.9p1 makes `_Pragma("x")` mean
                // `#pragma x`, and the operand is a string literal, so the
                // escaping the lexer kept has to come back off.
                None => {
                    // A `GCC diagnostic` one is checked, every report at
                    // the `_Pragma`, as gcc gives them.
                    let text = destringify(&payload_text(body));
                    let at = pragma_pos;
                    let pieces: Vec<(DiagPiece, Position)> = DiagPiece::split(&text)
                        .into_iter()
                        .map(|p| (p, at))
                        .collect();
                    check_diagnostic_pragma(&pieces);
                    let mut marker = Token::new(TokenType::Pragma, pos);
                    marker.value = TokenValue::String(format!(
                        "{}#pragma {}",
                        PRAGMA_TEXT_PREFIX,
                        destringify(&payload_text(body))
                    ));
                    output.push(marker);
                }
            };
            if quiet {
                diag::without_warnings(act);
            } else {
                act();
            }
        }

        self.expand_ahead(iter, idents);
        if iter.peek().is_some_and(|t| is_punct(t, b')')) {
            iter.next();
        } else {
            Self::pragma_operand_error(pragma_pos);
        }
    }

    /// Hand `pragma` to the parser, which acts on it: as a marker in the
    /// stream, because that is the only ordering that survives include
    /// splicing.
    ///
    /// A `#pragma GCC visibility pop` with nothing pushed is gcc's warning,
    /// given here where the pragma stands; the parser pops nothing for it.
    fn push_parser_pragma(&mut self, output: &mut Vec<Token>, pragma: LayoutPragma, pos: Position) {
        match pragma {
            LayoutPragma::Visibility(VisibilityPragma::Push(_)) => self.visibility_depth += 1,
            LayoutPragma::Visibility(VisibilityPragma::Pop) => match self.visibility_depth {
                0 => diag::group_warning(
                    PRAGMAS_WARNING,
                    pos,
                    &gettext("no matching push for '#pragma GCC visibility pop'"),
                ),
                _ => self.visibility_depth -= 1,
            },
            LayoutPragma::Pack(_) | LayoutPragma::StorageOrder(_) | LayoutPragma::FenvAccess(_) => {
            }
        }
        let mut marker = Token::new(TokenType::Pragma, pos);
        marker.value = TokenValue::String(pragma.encode());
        output.push(marker);
    }

    fn pragma_operand_error(pos: Position) {
        diag::error(
            pos,
            &gettext("_Pragma takes a parenthesized string literal"),
        );
    }

    fn handle_line(
        &mut self,
        iter: &mut TokenCursor,
        output: &mut Vec<Token>,
        idents: &mut IdentTable,
        directive_pos: Position,
    ) {
        if self.is_skipping() {
            self.skip_to_eol(iter);
            return;
        }

        let raw_tokens = self.collect_to_eol(iter);
        let directive_end = raw_tokens.last().map_or(directive_pos, |t| t.pos);
        // Macro-replaced as ordinary text (C17 6.10.4p5), not as a `#if`
        // operand: an identifier left over is no line number, not a zero.
        let tokens = self.preprocess(raw_tokens, idents);
        if tokens.is_empty() {
            diag::error(directive_pos, &gettext("#line requires a line number"));
            return;
        }

        // C17 6.10.4p3: the operand is a digit sequence in [1, 2147483647].
        let line_num = match &tokens[0].value {
            TokenValue::Number(n) if !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()) => {
                Self::line_number_operand(n, tokens[0].pos)
            }
            TokenValue::Number(n) => {
                diag::error_args(
                    tokens[0].pos,
                    "#line requires a decimal line number, found '{0}'",
                    &[&n.to_string()],
                );
                return;
            }
            _ => {
                diag::error(
                    tokens[0].pos,
                    &gettext("#line requires a decimal line number"),
                );
                return;
            }
        };

        // Only a string literal may follow, and nothing may follow that.
        if tokens.len() > 1 && !matches!(&tokens[1].value, TokenValue::String(_)) {
            diag::error(
                tokens[1].pos,
                &gettext("#line filename must be a string literal"),
            );
            return;
        }
        // gcc warns and still takes the line number and file name.
        if tokens.len() > 2 {
            diag::pedwarn_default(
                tokens[2].pos,
                &gettext("extra tokens at end of #line directive"),
            );
        }

        // The same mapping a linemarker establishes (C17 6.10.4p3-p4), so
        // diagnostics, `__LINE__`/`__FILE__`, the builtins that report a
        // position and the debug line table all follow it. A file's name
        // keeps the system-header status it had.
        let name = tokens.get(1).and_then(|t| match &t.value {
            TokenValue::String(s) => Some(decode_string_spelling(s)),
            _ => None,
        });
        let is_system = diag::position_is_system(directive_pos);
        let (_, at) = self.set_line_marker(directive_end, line_num, name, is_system);
        // gcc's `-E` marks the change whether or not it moves the text.
        self.mark_file_change(output, FileChange::Rename, at);
    }

    /// The line number a `#line` digit sequence names, as gcc reads it.
    ///
    /// 6.10.4p3 bounds it to [1, 2147483647], but going outside is undefined
    /// rather than a constraint violation: gcc says so only under
    /// `-pedantic`, and keeps the number. One too large for its 32-bit line
    /// counter it warns about by default and wraps, and so does this.
    fn line_number_operand(digits: &str, pos: Position) -> u32 {
        let wide = digits.parse::<u64>().ok();
        let wrapped = digits.bytes().fold(0u32, |v, b| {
            v.wrapping_mul(10).wrapping_add(u32::from(b - b'0'))
        });
        let message = gettext("line number out of range");
        match wide {
            Some(n) if (1..=2147483647).contains(&n) => {}
            Some(n) if n <= u64::from(u32::MAX) => diag::cpp_pedwarn(pos, &message),
            _ => diag::pedwarn_default(pos, &message),
        }
        wrapped
    }

    /// `__has_include` / `__has_include_next`: whether the `#include` or
    /// `#include_next` of the operand would find a file.
    pub(super) fn eval_has_include(
        &mut self,
        args: &[Vec<Token>],
        active: &[StringId],
        idents: &mut IdentTable,
        is_include_next: bool,
    ) -> bool {
        if args.is_empty() {
            return false;
        }
        let arg = &args[0];
        let needs_expansion = !arg.is_empty()
            && !matches!(
                arg[0].value,
                TokenValue::String(_) | TokenValue::HeaderName(_)
            )
            && !matches!(arg[0].value, TokenValue::Special(c) if c == b'<' as u32);
        let expanded;
        let path_tokens = if needs_expansion {
            self.cond_stack.push(Conditional {
                state: CondState::Active,
                enclosing_skipping: false,
                had_true: true,
                seen_else: false,
                pos: Position::default(),
            });
            expanded = self.preprocess_with_active(arg.clone(), active, idents);
            self.cond_stack.pop();
            &expanded
        } else {
            arg
        };

        let Some((filename, is_system)) = self.parse_include_path(path_tokens, idents) else {
            return false;
        };
        let file_path = bytes_to_path(&filename);
        self.find_include_file(&file_path, is_system, is_include_next)
            .is_some()
    }
}

/// Convert raw header-name bytes into a filesystem `PathBuf` without UTF-8 loss on Unix.
fn bytes_to_path(bytes: &[u8]) -> PathBuf {
    #[cfg(unix)]
    {
        use std::ffi::OsStr;
        use std::os::unix::ffi::OsStrExt;
        PathBuf::from(OsStr::from_bytes(bytes))
    }
    #[cfg(not(unix))]
    {
        PathBuf::from(String::from_utf8_lossy(bytes).as_ref())
    }
}
