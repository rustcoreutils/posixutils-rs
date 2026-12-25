//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// GCC asm labels on declarations and extended asm statements
//

use super::ast::{AsmOperand, ExternalDecl, LabelId, Stmt};
use super::bind::DeclScope;
use super::parser::{ParseError, ParseResult, Parser};
use crate::arch::asm_constraints::{GlobalHold, PinnedGp};
use crate::diag;
use crate::strings::StringId;
use crate::symbol::{Namespace, SymbolId};
use crate::token::lexer::Position;
use crate::token::lexer::{payload_bytes, payload_text, TokenType, TokenValue};
use crate::token::literal;
use crate::types::{TypeId, TypeKind};
use gettextrs::gettext;

impl Parser<'_> {
    /// Check if current token is __asm or __asm__
    pub(super) fn is_asm_keyword(&self) -> bool {
        self.current_ident()
            .is_some_and(|id| crate::kw::has_tag(id, crate::kw::ASM_KW))
    }

    /// Parse `__asm("name")` / `__asm__("name")` on a declaration: a GCC asm
    /// label, which renames the symbol the declaration refers to.
    ///
    /// `extern int myfn(int) __asm__("realfn");` still declares `myfn` for the
    /// source to use, but every emitted reference names `realfn`. The label is
    /// left in [`Parser::pending_asm_label`] for the declarator to claim.
    ///
    /// The label is a string *sequence*, not a single literal: glibc spells it
    /// `__ASMNAME(cname)`, which expands to
    /// `__STRING(__USER_LABEL_PREFIX__) cname` — two adjacent literals, `""`
    /// and `"stpncpy"` on ELF. They concatenate as in any other C string
    /// context.
    pub(super) fn parse_asm_label(&mut self) {
        if !self.is_asm_keyword() {
            return;
        }
        self.advance(); // consume __asm/__asm__

        // Expect '('
        if !self.is_special(b'(') {
            diag::error(self.current_pos(), &gettext("expected '(' after 'asm'"));
            return;
        }
        self.advance(); // consume '('

        // Collect adjacent string literals (glibc `__ASMNAME` expands to two).
        let mut label = String::new();
        let mut saw_string = false;
        while let TokenValue::String(s) = &self.current().value {
            let elements = literal::parse_string_literal(s);
            label.push_str(&payload_text(&literal::literal_bytes(&elements)));
            saw_string = true;
            self.advance();
        }
        if !saw_string {
            diag::error(
                self.current_pos(),
                &gettext("expected string literal in 'asm' label"),
            );
        }
        if self.is_special(b')') {
            self.advance();
        } else {
            diag::error(
                self.current_pos(),
                &gettext("expected ')' after 'asm' label"),
            );
            let mut depth = 1usize;
            while depth > 0 && !self.is_eof() {
                if self.is_special(b'(') {
                    depth += 1;
                } else if self.is_special(b')') {
                    depth -= 1;
                }
                self.advance();
            }
        }

        // An empty label is not a rename. `__asm__("")` would ask for a
        // nameless symbol, which is not something GCC accepts either.
        if !label.is_empty() {
            self.pending_asm_label = Some(label);
        }
    }

    /// Record, on whichever symbol is now bound to `name`, the facts about it
    /// that accumulate across every declaration in the translation unit.
    ///
    /// Two of them so far -- the GCC asm label and whether anything said
    /// `extern` -- and they share this helper because they share the problem
    /// that makes them awkward: a redeclaration, and in particular a
    /// definition, binds a *fresh* symbol that would not otherwise inherit
    /// what earlier declarations established, and the declaration that settles
    /// the question is allowed to come afterwards.
    ///
    /// Consuming the pending asm label means a declaration list gives each
    /// declarator only the label written on it: in `int a __asm__("x"), b;`
    /// only `a` is renamed.
    pub(super) fn settle_declaration_facts(
        &mut self,
        name: StringId,
        storage_class: crate::types::StorageClass,
    ) {
        // C99 6.7.4p6 asks whether *any* declaration of this name says
        // `extern`, including ones not yet parsed, so accumulate rather than
        // overwrite. See `Symbol::has_extern_decl`.
        if storage_class.contains(crate::types::StorageClass::EXTERN) {
            self.declared_extern_fns.insert(name);
        }
        if !storage_class.contains(crate::types::StorageClass::INLINE) {
            self.declared_non_inline_fns.insert(name);
        }
        if let Some(id) = self.symbols.lookup_id(name, Namespace::Ordinary) {
            let sym = self.symbols.get_mut(id);
            sym.has_extern_decl |= self.declared_extern_fns.contains(&name);
            sym.has_non_inline_decl |= self.declared_non_inline_fns.contains(&name);
        }
        self.settle_asm_label(name);
    }

    /// Give the symbol now bound to `name` its asm label: the one this
    /// declaration wrote, which is then recorded for every later declaration
    /// of the name, or else the one an earlier declaration wrote.
    ///
    /// Asked of every declaration with linkage, at block scope too. C99
    /// 6.7.4p7 asks the *file-scope* declarations whether a function is
    /// `inline` or `extern`, so a block-scope one leaves those facts alone --
    /// but it names the same object or function, under the same assembler
    /// name: `extern int x __asm__("y");` inside a function reads `y`, and a
    /// block-scope redeclaration of a labelled function still calls the
    /// label.
    pub(super) fn settle_asm_label(&mut self, name: StringId) {
        let label = match self.pending_asm_label.take() {
            Some(label) => {
                self.declared_asm_labels.insert(name, label.clone());
                Some(label)
            }
            None => self.declared_asm_labels.get(&name).cloned(),
        };
        if let (Some(label), Some(id)) = (label, self.symbols.lookup_id(name, Namespace::Ordinary))
        {
            self.symbols.get_mut(id).asm_label = Some(label);
        }
    }

    /// Bind a `register` declarator to the register its asm label names: a
    /// GNU register variable, `register long x asm("r10")`.
    ///
    /// The label is no assembler name -- nothing is emitted under it. At
    /// block scope the variable is an ordinary automatic one, and the
    /// binding pins it as an inline-asm register operand; at file scope it
    /// has no storage and is the register itself, so it may have no
    /// initializer. A plain `register` declaration has no label and binds
    /// nothing.
    ///
    /// c17 binds a local in any general register it can hand an asm operand
    /// -- every one but the stack and frame pointers -- and a global in any
    /// register its own generated code leaves to the allocator, which every
    /// function of the unit then leaves alone; see
    /// [`PinnedGp::global_hold`].
    pub(super) fn bind_register_variable(
        &mut self,
        symbol: Option<SymbolId>,
        name: StringId,
        typ: TypeId,
        scope: DeclScope,
        initialized: bool,
        pos: Position,
    ) {
        let Some(label) = self.pending_asm_label.take() else {
            return;
        };
        let spelled = self.idents.get_opt(name).unwrap_or("").to_string();
        let global = scope == DeclScope::File;
        if global && initialized {
            diag::error(pos, &gettext("global register variable has initial value"));
        }
        let Some(reg) = PinnedGp::named(&label, self.types.target().arch) else {
            diag::error_args(pos, "invalid register name for '{0}'", &[&spelled]);
            return;
        };
        let scalar = self.types.is_integer(typ) || self.types.kind(typ) == TypeKind::Pointer;
        if !scalar || self.types.value_bits(typ).get() > 64 {
            diag::error_args(
                pos,
                "data type of '{0}' isn't suitable for a general register",
                &[&spelled],
            );
            return;
        }
        match reg.global_hold() {
            _ if !global => {}
            GlobalHold::Reserved | GlobalHold::FramePointer => {}
            GlobalHold::CallClobbered => diag::warning(
                pos,
                &gettext("call-clobbered register used for global register variable"),
            ),
            GlobalHold::Unavailable => {
                diag::error_args(
                    pos,
                    "global register variable '{0}' in '{1}' is not supported; \
                     code c17 generates uses that register itself",
                    &[&spelled, &label],
                );
                return;
            }
        }
        if !global && (reg.is_stack_pointer() || reg.is_frame_pointer()) {
            diag::error_args(
                pos,
                "local register variable '{0}' in '{1}' is not supported; c17 \
                 cannot hand an asm operand the stack or frame pointer",
                &[&spelled, &label],
            );
            return;
        }
        if let Some(id) = symbol {
            self.symbols.get_mut(id).hard_register = Some(reg);
        }
    }

    /// Parse GCC extended inline assembly statement
    /// Format: __asm__ [volatile] [goto] ( "template" [: outputs [: inputs [: clobbers [: goto_labels]]]] );
    pub(super) fn parse_asm_statement(&mut self) -> ParseResult<Stmt> {
        let pos = self.current_pos();
        self.advance(); // consume __asm/__asm__

        // Parse optional qualifiers: 'volatile', '__volatile__', 'inline', '__inline__', 'goto'
        let mut is_volatile = false;
        let mut _is_goto = false;
        while let Some(name_id) = self.current_ident() {
            match name_id {
                crate::kw::VOLATILE | crate::kw::GNU_VOLATILE | crate::kw::GNU_VOLATILE2 => {
                    is_volatile = true;
                    self.advance();
                }
                crate::kw::INLINE | crate::kw::GNU_INLINE | crate::kw::GNU_INLINE2 => {
                    self.advance();
                }
                crate::kw::GOTO => {
                    _is_goto = true;
                    self.advance();
                }
                _ => break,
            }
        }

        self.expect_special(b'(')?;

        // Parse template string (may be multiple concatenated strings)
        let mut template = self.parse_asm_string_literal()?;

        // Basic asm, with no colon, is emitted as written: gcc substitutes
        // nothing into it, so `%eax`, `%%` and an x86 `{` all reach the
        // assembler unchanged.
        let has_operands = self.is_special(b':');
        if !has_operands {
            template = crate::arch::basic_asm_template(&template, self.types.target().arch);
        }

        // Parse outputs (after first ':')
        let outputs = if self.is_special(b':') {
            self.advance();
            self.parse_asm_operands()?
        } else {
            vec![]
        };

        // Parse inputs (after second ':')
        let inputs = if self.is_special(b':') {
            self.advance();
            self.parse_asm_operands()?
        } else {
            vec![]
        };

        // Parse clobbers (after third ':')
        let clobbers = if self.is_special(b':') {
            self.advance();
            self.parse_asm_clobbers()?
        } else {
            vec![]
        };

        // Parse goto labels (after fourth ':')
        let goto_labels = if self.is_special(b':') {
            self.advance();
            self.parse_asm_goto_labels()?
        } else {
            vec![]
        };

        self.expect_special(b')')?;
        self.expect_special(b';')?;

        let (outputs, inputs) = self.resolve_asm_operand_names(pos, outputs, inputs, &goto_labels);
        if has_operands {
            self.check_template_operand_names(pos, &template, &outputs, &inputs, &goto_labels);
        }

        // Every asm is already treated as volatile: `Opcode::Asm` is a memory
        // access, so DCE never deletes one and no pass reorders it past
        // another memory operation. The qualifier has nothing left to add.
        let _ = is_volatile;

        Ok(Stmt::Asm {
            pos,
            template,
            outputs,
            inputs,
            clobbers,
            goto_labels,
        })
    }

    /// The operands with every `[name]` in a constraint rewritten as the
    /// number of the operand it names, as gcc does before it reads the
    /// constraint: `"[sum]"` is the matching constraint `"0"` when `sum` is
    /// output 0. Names number outputs, then inputs, then `asm goto` labels.
    ///
    /// A name given twice is reported, and so is a constraint naming an
    /// operand that does not exist, in gcc's words. The template's
    /// `%[name]` is substituted where the operands are, in the backend.
    fn resolve_asm_operand_names(
        &self,
        pos: Position,
        outputs: Vec<AsmOperand>,
        inputs: Vec<AsmOperand>,
        labels: &[LabelId],
    ) -> (Vec<AsmOperand>, Vec<AsmOperand>) {
        let names: Vec<Option<&str>> = outputs
            .iter()
            .chain(&inputs)
            .map(|op| op.name.map(|n| self.str(n)))
            .chain(labels.iter().map(|l| Some(self.str(l.name))))
            .collect();
        let mut seen = std::collections::HashSet::new();
        for name in names.iter().flatten() {
            if !seen.insert(*name) {
                diag::error_args(pos, "duplicate 'asm' operand name '{0}'", &[name]);
            }
        }
        let resolve = |mut op: AsmOperand| {
            match resolve_operand_names(&op.constraint, &names) {
                Ok(c) => op.constraint = c,
                Err(e) => diag::error(pos, &e.to_string()),
            }
            op
        };
        let outputs = outputs.into_iter().map(resolve).collect();
        let inputs = inputs.into_iter().map(resolve).collect();
        (outputs, inputs)
    }

    /// Report each `%[name]` and `%l[name]` of an extended asm's template
    /// that names no operand or label, or has no `]`, in gcc's words.
    ///
    /// Here, as the statement is parsed, because gcc does it then: a
    /// `static inline` function no one calls is reported too, where the
    /// backend's substitution never sees it. Everything else about a
    /// template -- an operand number out of range, a modifier, `%l` naming
    /// an operand -- gcc decides when it writes the function, as c17 does.
    fn check_template_operand_names(
        &self,
        pos: Position,
        template: &str,
        outputs: &[AsmOperand],
        inputs: &[AsmOperand],
        labels: &[LabelId],
    ) {
        let names: Vec<Option<&str>> = outputs
            .iter()
            .chain(inputs)
            .map(|op| op.name.map(|n| self.str(n)))
            .chain(labels.iter().map(|l| Some(self.str(l.name))))
            .collect();
        for err in template_name_errors(template, &names) {
            diag::error(pos, &err.to_string());
        }
    }

    /// Parse GNU basic asm at file scope: `asm ( string-literal ) ;`, the
    /// `__asm` and `__asm__` spellings alike.
    ///
    /// Only the basic form exists here, as in gcc: no qualifier -- `volatile`,
    /// `inline` and `goto` are errors where the `(` belongs -- and no operands,
    /// whose first `:` gcc reads as a missing `)`. The text is the assembler's
    /// verbatim; nothing is substituted into it, so `%` stays as written.
    pub(super) fn parse_file_scope_asm(&mut self) -> ParseResult<ExternalDecl> {
        let pos = self.current_pos();
        self.advance(); // consume asm / __asm / __asm__
        if !self.is_special(b'(') {
            return Err(ParseError::new(
                format!("expected '(' before {}", self.describe_current()),
                self.current_pos(),
            ));
        }
        self.advance(); // consume '('
        match self.peek() {
            TokenType::String => {}
            TokenType::WideString | TokenType::Utf16String | TokenType::Utf32String => {
                return Err(ParseError::new(
                    "a wide string is invalid in this context",
                    self.current_pos(),
                ));
            }
            _ => {
                return Err(ParseError::new(
                    format!("expected string literal before {}", self.describe_current()),
                    self.current_pos(),
                ));
            }
        }
        let text = self.parse_asm_string_literal()?;
        if !self.is_special(b')') {
            return Err(ParseError::new(
                format!("expected ')' before {}", self.describe_current()),
                self.current_pos(),
            ));
        }
        self.advance(); // consume ')'
        self.expect_special(b';')?;
        Ok(ExternalDecl::Asm { pos, text })
    }

    /// The current token as gcc names it after "before": `'volatile'`,
    /// `':' token`, `numeric constant`.
    fn describe_current(&self) -> String {
        match &self.current().value {
            TokenValue::Ident(id) => format!("'{}'", self.idents.get_opt(*id).unwrap_or("?")),
            TokenValue::Special(v) => {
                format!("'{}' token", crate::token::lexer::show_special(*v))
            }
            _ => match self.peek() {
                TokenType::Number => "numeric constant".to_string(),
                TokenType::Char
                | TokenType::WideChar
                | TokenType::Utf16Char
                | TokenType::Utf32Char => "character constant".to_string(),
                TokenType::StreamEnd => "end of input".to_string(),
                _ => "string constant".to_string(),
            },
        }
    }

    /// Parse an asm template string (handles string concatenation)
    fn parse_asm_string_literal(&mut self) -> ParseResult<String> {
        let mut result = String::new();

        if self.peek() != TokenType::String {
            return Err(ParseError::new(
                "expected string literal in asm template",
                self.current_pos(),
            ));
        }

        // The first string, then any adjacent ones it concatenates with.
        loop {
            let token = self.consume();
            if let TokenValue::String(s) = &token.value {
                let elements = literal::parse_string_literal(s);
                literal::check_elements(&elements, literal::CHAR_UNIT_BITS, token.pos);
                result.push_str(&literal::literal_bytes(&elements));
            }
            if self.peek() != TokenType::String {
                break;
            }
        }

        // Decode the Latin-1 byte payload to UTF-8 text without corrupting
        // raw non-UTF-8 bytes (such as `\377` inside `.ascii "A\377B"`):
        // valid UTF-8 sequences stay intact, while invalid bytes inside
        // double-quoted assembler string literals are re-escaped as 3-digit
        // octal escapes so GNU/LLVM `as` emits the exact byte.
        let raw: Vec<u8> = payload_bytes(&result).collect();
        match String::from_utf8(raw) {
            Ok(s) => Ok(s),
            Err(e) => {
                let bytes = e.into_bytes();
                let mut out = String::with_capacity(bytes.len());
                let mut in_quotes = false;
                let mut escaped = false;
                let mut i = 0;
                while i < bytes.len() {
                    if let Some(chunk) = std::str::from_utf8(&bytes[i..]).ok().or_else(|| {
                        let err = std::str::from_utf8(&bytes[i..]).unwrap_err();
                        (err.valid_up_to() > 0)
                            .then(|| std::str::from_utf8(&bytes[i..i + err.valid_up_to()]).unwrap())
                    }) {
                        for b in chunk.bytes() {
                            if escaped {
                                escaped = false;
                            } else if b == b'\\' && in_quotes {
                                escaped = true;
                            } else if b == b'"' {
                                in_quotes = !in_quotes;
                            }
                        }
                        out.push_str(chunk);
                        i += chunk.len();
                    } else {
                        let b = bytes[i];
                        if in_quotes {
                            use std::fmt::Write;
                            let _ = write!(out, "\\{:03o}", b);
                        } else {
                            out.push('\u{FFFD}');
                        }
                        escaped = false;
                        i += 1;
                    }
                }
                Ok(out)
            }
        }
    }

    /// Parse asm operand list: [name] "constraint" (expr), ...
    fn parse_asm_operands(&mut self) -> ParseResult<Vec<AsmOperand>> {
        let mut operands = Vec::new();

        // Allow empty operand list
        if self.is_special(b':') || self.is_special(b')') {
            return Ok(operands);
        }

        loop {
            // Parse optional symbolic name: [name]
            let name = if self.is_special(b'[') {
                self.advance(); // consume '['
                let name = self.expect_identifier()?;
                self.expect_special(b']')?;
                Some(name)
            } else {
                None
            };

            // Parse constraint string
            if self.peek() != TokenType::String {
                return Err(ParseError::new(
                    "expected constraint string in asm operand",
                    self.current_pos(),
                ));
            }
            let constraint = self.parse_asm_string_literal()?;

            // Parse expression in parentheses
            self.expect_special(b'(')?;
            let expr = self.parse_expression()?;
            self.expect_special(b')')?;

            operands.push(AsmOperand {
                name,
                constraint,
                expr,
            });

            // Check for more operands
            if self.is_special(b',') {
                self.advance();
            } else {
                break;
            }
        }

        Ok(operands)
    }

    /// Parse asm clobber list: "clobber", ...
    fn parse_asm_clobbers(&mut self) -> ParseResult<Vec<String>> {
        let mut clobbers = Vec::new();

        // Allow empty clobber list
        if self.is_special(b':') || self.is_special(b')') {
            return Ok(clobbers);
        }

        loop {
            if self.peek() != TokenType::String {
                return Err(ParseError::new(
                    "expected clobber string in asm statement",
                    self.current_pos(),
                ));
            }
            let clobber = self.parse_asm_string_literal()?;
            clobbers.push(clobber);

            if self.is_special(b',') {
                self.advance();
            } else {
                break;
            }
        }

        Ok(clobbers)
    }

    /// Parse asm goto label list: label1, label2, ...
    fn parse_asm_goto_labels(&mut self) -> ParseResult<Vec<LabelId>> {
        let mut labels = Vec::new();

        // Allow empty label list
        if self.is_special(b')') {
            return Ok(labels);
        }

        loop {
            if self.peek() != TokenType::Ident {
                return Err(ParseError::new(
                    "expected label identifier in asm goto",
                    self.current_pos(),
                ));
            }
            let token = self.consume();
            if let TokenValue::Ident(label_id) = &token.value {
                labels.push(self.resolve_label(*label_id));
            }

            if self.is_special(b',') {
                self.advance();
            } else {
                break;
            }
        }

        Ok(labels)
    }
}

/// Why a `[name]` in an asm constraint names no operand.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum OperandNameError {
    /// `[` with no `]` after it.
    MissingCloseBrace,
    /// A name no operand or label of the statement has.
    Undefined(String),
}

impl std::fmt::Display for OperandNameError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            OperandNameError::MissingCloseBrace => {
                f.write_str(&gettext("missing close brace for named operand"))
            }
            OperandNameError::Undefined(name) => f.write_str(&gettextrs::gettext_args(
                "undefined named operand '{0}'",
                &[name],
            )),
        }
    }
}

/// What is wrong with each `%[name]` and `%x[name]` of `template` -- a name
/// not among `names`, or no `]` -- in order, as gcc's scan finds them: a
/// `%` followed by `[`, or by one letter and `[`; `%%` is skipped whole.
pub(super) fn template_name_errors(
    template: &str,
    names: &[Option<&str>],
) -> Vec<OperandNameError> {
    let mut errors = Vec::new();
    let bytes = template.as_bytes();
    let mut i = 0;
    while let Some(off) = template[i..].find('%') {
        let p = i + off;
        let next = bytes.get(p + 1).copied();
        let open = if next == Some(b'[') {
            p + 1
        } else if next.is_some_and(|c| c.is_ascii_alphabetic()) && bytes.get(p + 2) == Some(&b'[') {
            p + 2
        } else {
            i = p + 1 + usize::from(next == Some(b'%'));
            continue;
        };
        let after = &template[open + 1..];
        let Some(close) = after.find(']') else {
            errors.push(OperandNameError::MissingCloseBrace);
            break;
        };
        let name = &after[..close];
        if !names.contains(&Some(name)) {
            errors.push(OperandNameError::Undefined(name.to_string()));
        }
        i = open + 1 + close + 1;
    }
    errors
}

/// `constraint` with each `[name]` replaced by the number of the operand
/// `names` gives it -- `names` lists the statement's operand names in gcc's
/// numbering: outputs, inputs, then labels. A name may sit anywhere in the
/// constraint (`"r[sum]"` is `"r0"`), as in gcc.
pub(super) fn resolve_operand_names(
    constraint: &str,
    names: &[Option<&str>],
) -> Result<String, OperandNameError> {
    let mut out = String::with_capacity(constraint.len());
    let mut rest = constraint;
    while let Some(open) = rest.find('[') {
        out.push_str(&rest[..open]);
        let after = &rest[open + 1..];
        let close = after.find(']').ok_or(OperandNameError::MissingCloseBrace)?;
        let name = &after[..close];
        let number = names
            .iter()
            .position(|n| *n == Some(name))
            .ok_or_else(|| OperandNameError::Undefined(name.to_string()))?;
        out.push_str(&number.to_string());
        rest = &after[close + 1..];
    }
    out.push_str(rest);
    Ok(out)
}
