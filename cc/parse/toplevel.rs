//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Translation-unit and external-declaration parsing: function definitions
// and _Static_assert
//

use super::ast::{
    ExprKind, ExternalDecl, FunctionAttrs, FunctionDef, ParamStyle, Parameter, Stmt,
    TranslationUnit,
};
use super::bind::{DeclScope, DeclSpecs};
use super::declaration::{Redeclared, SpecContext};
use super::linkage::Declared;
use super::parser::{
    DeclaratorContext, EnclosingFunction, ParamList, ParseError, ParseResult, ParsedDeclarator,
    Parser, RawParam,
};
use crate::diag;
use crate::strings::StringId;
use crate::symbol::{DeclaredAt, Linkage, Symbol, SymbolId};
use crate::token::lexer::{payload_text, Position, TokenType};
use crate::types::{ArrayExtent, StorageClass, Type, TypeId, TypeKind};
use gettextrs::gettext;
use std::collections::HashMap;

impl Parser<'_> {
    pub fn parse_translation_unit(&mut self) -> ParseResult<TranslationUnit> {
        let mut tu = TranslationUnit::default();

        self.skip_stream_tokens();

        while !self.is_eof() {
            // Try to determine if this is a function definition or a declaration
            // Both start with type specifier + declarator
            let external_decl = self.parse_external_decl()?;
            self.report_reverse_atomic_members();
            tu.add(external_decl);
        }

        self.check_deferred_incomplete_definitions();
        self.complete_tentative_arrays(&mut tu);

        Ok(tu)
    }

    /// C17 6.9.2p2: an array defined without its extent -- `static int a[];`
    /// -- may be completed by a later declaration in the unit, and only one
    /// still incomplete at its end is an array of one element, which gcc
    /// assumes with a warning. The warning is given here, at the object's
    /// last definition, since the declaration itself cannot know what
    /// follows it.
    ///
    /// Every declarator of the object then takes its final type, since any
    /// of them may be the one whose storage is emitted: `int a[]; int a[3];`
    /// reserved the first declaration's size, and `a[2]` overlapped the next
    /// object.
    fn complete_tentative_arrays(&mut self, tu: &mut TranslationUnit) {
        let recorded = std::mem::take(&mut self.tentative_arrays);
        if recorded.is_empty() {
            return;
        }
        // Each object once, in declaration order, at its last definition.
        let mut last: HashMap<SymbolId, Position> = HashMap::new();
        let mut order: Vec<SymbolId> = Vec::new();
        for (id, pos) in recorded {
            if last.insert(id, pos).is_none() {
                order.push(id);
            }
        }
        for &id in &order {
            let typ = self.symbols.get(id).typ;
            if !self.types.is_incomplete_array(typ) {
                continue;
            }
            let name = self.symbols.get(id).name;
            let spelled = self.idents.get_opt(name).unwrap_or("");
            // A block-scope `extern` may have given the object its extent.
            let completed = match self.linked_type(name) {
                Some((linked, late)) if !self.types.is_incomplete_array(linked) => {
                    if late
                        && self.types.array_extent(linked)
                            != ArrayExtent::Known(crate::units::ElemCount::new(1))
                    {
                        diag::error_args(
                            last[&id],
                            "type of array '{0}' completed incompatibly with implicit initialization",
                            &[spelled],
                        );
                    }
                    linked
                }
                _ => {
                    diag::warning_args(
                        last[&id],
                        "array '{0}' assumed to have one element",
                        &[spelled],
                    );
                    let elem = self.types.base_type(typ).unwrap_or(self.types.int_id);
                    self.types.intern(Type::array(elem, 1))
                }
            };
            self.symbols.get_mut(id).typ = completed;
        }
        for item in &mut tu.items {
            let ExternalDecl::Declaration(decl) = item else {
                continue;
            };
            for d in &mut decl.declarators {
                if last.contains_key(&d.symbol) && self.types.is_incomplete_array(d.typ) {
                    d.typ = self.symbols.get(d.symbol).typ;
                }
            }
        }
    }

    /// C17 6.7p7: an object's type must be complete where the object is
    /// *defined*. At file scope that cannot be judged where the declaration
    /// appears, because 6.9.2p3 lets a tentative definition be completed later
    /// in the translation unit -- `struct U; struct U u; struct U { int a; };`
    /// is legal, and forward-declare-then-complete is everywhere in CPython and
    /// glibc. So file-scope definitions are collected as they are parsed and
    /// judged here, when nothing more can complete them.
    fn check_deferred_incomplete_definitions(&mut self) {
        for (typ, pos) in std::mem::take(&mut self.tentative_definitions) {
            // A qualified spelling -- `volatile struct S` -- is its own
            // `TypeId`, completed along with the tag (`complete_struct`), so
            // `struct S; volatile struct S vs; struct S { int a; };` is
            // complete by now.
            if self.types.is_composite_complete(typ)
                || self.report_sve_use(typ, super::target_types::SveUse::StaticObject, pos)
            {
                continue;
            }
            let named = self.types.format_type(typ, Some(self.idents));
            diag::error_args(
                pos,
                "storage size of an object of type '{0}' is not known",
                &[&named],
            );
        }
    }

    /// Check if current token is _Static_assert or static_assert
    pub(super) fn is_static_assert(&self) -> bool {
        self.current_ident()
            .is_some_and(|id| crate::kw::has_tag(id, crate::kw::ASSERT_KW))
    }

    /// Parse _Static_assert(constant-expression, string-literal);
    /// C11: _Static_assert(expr, msg)
    /// C23: static_assert(expr) or static_assert(expr, msg)
    pub(super) fn parse_static_assert(&mut self) -> ParseResult<()> {
        let pos = self.current_pos();
        self.advance(); // consume _Static_assert / static_assert
        self.expect_special(b'(')?;

        // Parse constant expression
        let expr = self.parse_conditional_expr()?;

        self.check_integer_constant(&expr);
        let value = self.eval_const_expr(&expr);

        // Check for optional message (C23 allows omitting it)
        let message = if self.is_special(b',') {
            self.advance(); // consume ','
                            // A string literal, which translation phase 6 has already made of
                            // any adjacent ones: `"a" "b"` is one literal, as the
                            // `BUILD_BUG_ON`-style macros that paste a message together rely
                            // on. Any encoding prefix is allowed; only a narrow message is
                            // shown.
            if !matches!(
                self.peek(),
                TokenType::String
                    | TokenType::WideString
                    | TokenType::Utf16String
                    | TokenType::Utf32String
            ) {
                return Err(ParseError::new(
                    "expected string literal in _Static_assert",
                    self.current_pos(),
                ));
            }
            match self.parse_string_literal_run()?.kind {
                ExprKind::StringLit(bytes) => payload_text(&bytes),
                _ => String::new(),
            }
        } else {
            self.strict_extension(pos, "ISO C17 requires a message in _Static_assert");
            String::new()
        };

        self.expect_special(b')')?;
        self.expect_special(b';')?;

        // Check if assertion failed
        if let Some(v) = value {
            if v == 0 {
                // Assertion failed
                let msg = if message.is_empty() {
                    "static assertion failed".to_string()
                } else {
                    format!("static assertion failed: {}", message)
                };
                return Err(ParseError::new(msg, pos));
            }
        } else {
            // Could not evaluate at compile time
            return Err(ParseError::new(
                "expression in static assertion is not constant",
                pos,
            ));
        }

        Ok(())
    }

    /// Parse a function body, recording what the variadic builtins in it
    /// need to know of the function (see [`EnclosingFunction`]).
    fn parse_function_body(
        &mut self,
        name: StringId,
        attrs: &mut FunctionAttrs,
        typ: TypeId,
        last_param: Option<StringId>,
    ) -> ParseResult<Stmt> {
        self.apply_layout_pragmas();
        let file_fenv = self.fenv_access;
        let func = self.types.fn_type(typ);
        let is_variadic = func.is_some_and(|f| f.variadic);
        let outer = std::mem::replace(
            &mut self.enclosing_function,
            EnclosingFunction {
                variadic: is_variadic,
                forwarding: is_variadic && attrs.always_inline,
                last_param,
                conv: func.map_or(crate::abi::CallingConv::C, |f| f.conv),
                return_type: func.map(|f| f.ret),
                name: Some(name),
            },
        );
        let outer_undeclared = std::mem::take(&mut self.undeclared_reported);
        let body = self.parse_block_stmt_no_scope();
        attrs.fenv_access = self.fenv_access;
        self.fenv_access = file_fenv;
        self.enclosing_function = outer;
        self.undeclared_reported = outer_undeclared;
        body
    }

    /// Record the attributes pending for a function declarator under its name.
    ///
    /// A function's attributes are gathered across all of its declarations
    /// and read back by name -- by its definition, by `__alignof__`, and by
    /// the type of a later declaration, which is what makes a prototype's
    /// `noreturn` reach a call through a redeclaration.
    pub(super) fn accumulate_fn_attrs(&mut self, name: StringId) -> FunctionAttrs {
        // An `aligned` written before the declaration specifiers or after the
        // declarator arrives on the object channels, since the parser cannot
        // yet tell it is declaring a function; the `_Alignas` keyword on the
        // same channel has already been refused by `reject_alignas_in`. Fold
        // both in here, where it is known to be one.
        let declared_align = self
            .pending
            .spec
            .alignas
            .max(self.pending.declarator_align.take());
        self.pending.spec.fn_attrs.align = self.pending.spec.fn_attrs.align.max(declared_align);
        // A function may carry every one of them.
        self.pending.spec.fn_attrs.function_only.clear();
        let pending = self.pending.spec.fn_attrs.clone();
        let pos = self.current_pos();
        let seen = self.declared_fn_attrs.entry(name).or_default();
        if let Err(kept) = seen.stack_protect.combine(pending.stack_protect) {
            Self::warn_stack_protect_conflict(kept, pos);
        }
        seen.merge(&pending);
        seen.clone()
    }

    /// Clear all `pending_*` declaration attribute state from a single source
    /// of truth (`take_pending_decl_attrs`) so no attribute can leak across
    /// declarations.
    pub(super) fn reset_pending_declaration_state(&mut self) {
        let _ = self.take_pending_decl_attrs();
    }

    pub(crate) fn parse_external_decl(&mut self) -> ParseResult<ExternalDecl> {
        let ext = self.skip_gnu_extension();
        self.with_gnu_extension(ext, |p| {
            // `__label__` declares labels local to a block; at file scope gcc
            // reads it as a misplaced keyword where a declarator should begin.
            if p.current_ident() == Some(crate::kw::GNU_LABEL) {
                return Err(ParseError::new(
                    gettext("expected identifier or '(' before '__label__'"),
                    p.current_pos(),
                ));
            }
            if p.at_attribute_declaration() {
                return p.parse_file_attribute_declaration();
            }
            // GNU basic asm: no declaration starts with `asm`, which is only
            // ever an asm label after a declarator.
            if p.is_asm_keyword() {
                return p.parse_file_scope_asm();
            }
            p.parse_declaration(DeclScope::File)
        })
    }

    /// Define the function the first declarator of an external declaration
    /// declares: its K&R declaration list if it has one, then its body.
    ///
    /// `typ` is the declarator's function type, already carrying `noreturn`;
    /// `attrs` the function's attributes accumulated over every declaration of
    /// its name.
    /// Remember where the parameters of the function `name` are declared,
    /// unless an earlier declaration has already said, as gcc's notes keep
    /// the first that lists them.
    pub(super) fn record_param_positions(&mut self, name: StringId, params: &[RawParam]) {
        let recorded = self.param_positions.entry(name).or_default();
        if recorded.is_empty() {
            recorded.extend(params.iter().map(|p| p.pos));
        }
    }

    pub(super) fn define_function(
        &mut self,
        specs: &DeclSpecs,
        name: StringId,
        pos: Position,
        typ: TypeId,
        param_list: Option<ParamList>,
        mut attrs: FunctionAttrs,
    ) -> ParseResult<FunctionDef> {
        super::target_attr::resolve_target_conflict(&mut attrs, pos);
        let (param_style, mut params) = match param_list {
            Some(ParamList::Prototype { params, .. }) => (ParamStyle::Prototype, params),
            Some(ParamList::Identifiers(ids)) => {
                let raw = ids
                    .into_iter()
                    .map(|(id, id_pos)| RawParam {
                        name: Some(id),
                        pos: id_pos,
                        typ: self.types.int_id,
                        storage_class: StorageClass::empty(),
                        vm_dims: Vec::new(),
                        discarded_dims: Vec::new(),
                        symbol: None,
                    })
                    .collect();
                (ParamStyle::IdentifierList, raw)
            }
            Some(ParamList::Unspecified) => (ParamStyle::IdentifierList, Vec::new()),
            // A typedef function definition has no parameter list (already
            // diagnosed in `bind.rs`); preserve the typedef's prototype bit.
            None => {
                let style = if self.types.fn_type(typ).is_some_and(|f| f.params.is_some()) {
                    ParamStyle::Prototype
                } else {
                    ParamStyle::IdentifierList
                };
                (style, Vec::new())
            }
        };
        self.record_param_positions(name, &params);
        let return_type = self
            .types
            .base_type(typ)
            .expect("a function type has a return type");
        // C17 6.9.1p3: a definition returns `void` or a complete object
        // type, since its `return` makes one.
        if self.types.kind(return_type) != TypeKind::Void
            && self.type_name_is_incomplete(return_type)
            && self.types.sve_name(return_type).is_none()
        {
            diag::error(pos, &gettext("return type is an incomplete type"));
        }

        let prior_proto = if param_style == ParamStyle::IdentifierList {
            self.symbols
                .lookup(name, crate::symbol::Namespace::Ordinary)
                .and_then(|prior| self.types.fn_type(prior.typ).and_then(|f| f.params.clone()))
        } else {
            None
        };

        let form = match param_style {
            ParamStyle::Prototype => Redeclared::Declaration,
            ParamStyle::IdentifierList => Redeclared::IdentifierListDefinition,
        };
        self.check_redeclaration(name, typ, pos, form);
        // A GNU inline-only body emits nothing, so a real definition may
        // follow it.
        let linkage = self.declare_linkage(Declared {
            name,
            typ,
            pos,
            name_pos: pos,
            storage: specs.storage_class,
            scope: DeclScope::File,
            defines: true,
            gnu_extern_inline: attrs.gnu_inline_only(specs.storage_class),
        });
        self.settle_visibility(name, linkage, true, &mut attrs.symbol.visibility);
        let ident = self.idents.get_opt(name).unwrap_or("").to_string();
        attrs.symbol.call_diagnostics.name_function(&ident);
        // After the definition the name has the composite type of it and any
        // earlier declaration (C17 6.2.7p4): `int (*fp(void))[6] { .. }`
        // keeps the extent an earlier `int (*fp(void))[];` lacked, and an
        // earlier one supplies what the definition left out. The body itself
        // is checked against the definition's own type.
        let symbol_typ = self.composite_with_prior_declaration(name, typ, true, form);
        let _ = self.symbols.declare(
            Symbol::function(name, symbol_typ, self.symbols.depth())
                .with_linkage(linkage)
                .with_storage_class(specs.storage_class)
                .declared_at(DeclaredAt::at(pos, true)),
        );
        // A weak definition may be replaced at link time, so gcc leaves the
        // builtin in place of it; so does this.
        if !attrs.symbol.weak {
            self.defined_functions.insert(name);
        }
        // A definition binds a fresh symbol, so the facts accumulated over
        // every declaration of the name are settled onto it -- without them
        // its C99 6.7.4p6 inline classification is computed from declarations
        // it never saw.
        self.settle_declaration_facts(name, specs.storage_class);

        // Enter the function's scope before parsing K&R parameter declarations
        // (C17 6.2.1p4) so tags declared there stay visible in the body without
        // leaking into file scope.
        self.symbols.enter_scope();
        let body_res = (|| -> ParseResult<(TypeId, Vec<Parameter>, Stmt)> {
            let typ = self.parse_old_style_parameters(typ, param_style, &mut params, pos)?;
            if !self.report_sve_definition(name, typ, pos) {
                self.check_parameters_complete(&params, pos);
            }
            self.check_identifier_list_against_prototype(prior_proto.as_deref(), &params, pos);

            // Bind the parameters in the function scope: each re-declares the
            // symbol its parameter list made (skipping any K&R parameter
            // already bound while parsing the K&R declaration list so it is
            // visible to subsequent VLA parameter dimensions, and declaring
            // any undeclared K&R parameter that defaulted to `int`).
            let params: Vec<Parameter> = params
                .iter()
                .map(|raw| {
                    let symbol = match (raw.symbol, raw.name) {
                        (Some(id), _) if self.symbols.current_scope_symbols().contains(&id) => {
                            Some(id)
                        }
                        (Some(id), _) => Some(self.symbols.redeclare(id, raw.typ)),
                        (None, Some(param_name)) => {
                            let sym = Symbol::parameter(param_name, raw.typ, self.symbols.depth())
                                .with_storage_class(raw.storage_class)
                                .with_variably_modified_array(!raw.vm_dims.is_empty())
                                .declared_at(DeclaredAt::at(raw.pos, true));
                            self.symbols.declare(sym).ok()
                        }
                        (None, None) => None,
                    };
                    Parameter {
                        symbol,
                        typ: raw.typ,
                        vm_dims: raw.vm_dims.clone(),
                        discarded_dims: raw.discarded_dims.clone(),
                    }
                })
                .collect();
            let last_param = params
                .last()
                .and_then(|p| p.symbol)
                .map(|id| self.symbols.get(id).name);
            // Parse body without creating another scope
            let body = self.parse_function_body(name, &mut attrs, typ, last_param)?;
            Ok((typ, params, body))
        })();
        self.symbols.leave_scope();
        let (typ, params, body) = body_res?;

        // When a prior prototype in scope already matches every parameter's
        // unpromoted type (e.g. `void func(float a); void func(a) float a;`),
        // callers pass unpromoted types according to the prototype rather than
        // default argument promotions, so the definition must receive them as
        // prototyped too (matching gcc).
        let param_style = if param_style == ParamStyle::IdentifierList
            && prior_proto.as_deref().is_some_and(|proto| {
                proto.len() == params.len()
                    && proto.iter().zip(&params).all(|(&declared, param)| {
                        let declared = self.types.decayed(declared);
                        self.types.types_compatible(declared, param.typ)
                    })
            }) {
            ParamStyle::Prototype
        } else {
            param_style
        };

        Ok(FunctionDef {
            return_type,
            name,
            params,
            param_style,
            body,
            pos: specs.pos,
            // The linkage, not the specifier: `static int f(void);` makes
            // a later `int f(void) {..}` static too (C17 6.2.2p5, p4).
            is_static: linkage == Linkage::Internal,
            storage_class: specs.storage_class,
            calling_conv: self
                .types
                .fn_type(typ)
                .map_or(crate::abi::CallingConv::C, |f| f.conv),
            attrs,
        })
    }

    /// C17 6.9.1p7: in a definition, each parameter has a complete object
    /// type after adjustment, since the function body has an object for it.
    /// A prototype that is not a definition may name an incomplete type.
    fn check_parameters_complete(&self, params: &[RawParam], pos: Position) {
        for (i, raw) in params.iter().enumerate() {
            // An unnamed `void` among other parameters was already diagnosed in
            // `parse_parameter_list`; a named `void` parameter (`void f(void x) {}`)
            // only warned at prototype parse time and must error here (C17 6.9.1p7).
            if (self.types.kind(raw.typ) == TypeKind::Void && raw.name.is_none())
                || !self.type_name_is_incomplete(raw.typ)
            {
                continue;
            }
            let n = (i + 1).to_string();
            let name = raw
                .name
                .and_then(|id| self.idents.get_opt(id))
                .unwrap_or("");
            diag::error_args(
                pos,
                "parameter {0} ('{1}') has incomplete type",
                &[&n, name],
            );
        }
    }

    /// C17 6.7.6.3p15, 6.9.1p7: a definition with an identifier list after a
    /// prototype takes as many parameters as the prototype, each of a type
    /// compatible with the prototype's once the default argument promotions
    /// are applied -- `int f(int); int f(a) double a; { ... }` called `f`
    /// with an `int` and read a `double`. gcc's errors.
    fn check_identifier_list_against_prototype(
        &mut self,
        proto: Option<&[TypeId]>,
        params: &[RawParam],
        pos: Position,
    ) {
        let Some(proto) = proto else {
            return;
        };
        if proto.len() != params.len() {
            diag::error(pos, &gettext("number of arguments doesn't match prototype"));
            return;
        }
        for (declared, raw) in proto.iter().zip(params) {
            let declared = self.types.decayed(*declared);
            let promoted = self.types.default_argument_promote(raw.typ);
            if self.types.types_compatible(declared, raw.typ)
                || self.types.types_compatible(declared, promoted)
            {
                continue;
            }
            let spelled = raw
                .name
                .and_then(|n| self.idents.get_opt(n))
                .unwrap_or("")
                .to_string();
            diag::error_args(pos, "argument '{0}' doesn't match prototype", &[&spelled]);
        }
    }

    /// K&R (old-style) parameter declarations, between the declarator and the
    /// body: `int add(a, b) int a; int b; { ... }`.
    ///
    /// The identifier list gave every name an implicit `int`; the declarations
    /// give them their real types. A prototype's type records its parameter
    /// types, so it is rebuilt from the patched ones; an identifier list's
    /// records none (C17 6.7.6.3p14).
    fn parse_old_style_parameters(
        &mut self,
        typ: TypeId,
        param_style: ParamStyle,
        params: &mut [RawParam],
        fn_pos: Position,
    ) -> ParseResult<TypeId> {
        let mut declared = false;
        // C17 6.9.1p1/p6: a declaration-list may follow only an identifier-list
        // (or empty `()`), never a prototype.
        let identifier_list = param_style == ParamStyle::IdentifierList;
        let mut proto_rejected = false;
        let mut seen: Vec<StringId> = Vec::new();
        while self.is_declaration_start() {
            if !identifier_list && !proto_rejected {
                diag::error(
                    fn_pos,
                    &gettext("old-style parameter declarations in prototyped function definition"),
                );
                proto_rejected = true;
            }
            declared = true;
            let knr_pos = self.current_pos();
            let knr_specs = self.parse_declaration_specifiers(SpecContext::Parameter)?;
            if !knr_specs.explicit {
                self.check_implicit_int(knr_specs.explicit, knr_pos);
            }
            self.ignore_written_storage_order(knr_specs.written_order);
            let knr_type = knr_specs.ty;
            let knr_storage = knr_specs.storage_class;
            let knr_vm_dims = knr_specs.vm_dims;
            let knr_base_id = match knr_specs.id {
                Some(id) => id,
                None => self.types.intern(knr_type),
            };
            loop {
                let ParsedDeclarator {
                    name: decl_name,
                    typ: mut decl_typ,
                    mut vla,
                    param_array_quals,
                    ..
                } = self.parse_declarator(knr_base_id, DeclaratorContext::OldStyleParameter)?;
                vla.extend(knr_vm_dims.iter().cloned());
                self.check_parameter_specifiers(knr_storage, decl_name, knr_pos);
                self.reject_address_space(decl_typ, "parameter", decl_name, knr_pos);
                // Match prototype parameter attribute handling: K&R
                // declarations may carry attributes like `__attribute__((unused))`.
                self.skip_extensions();
                self.drop_pending_symbol_attrs(decl_name, knr_pos);
                self.reject_parameter_alignment(decl_name, knr_pos);
                decl_typ = self.apply_pending_type_attrs(decl_typ);
                // C99 6.7.5.3: array/function params adjusted to pointers;
                // a vector is passed by value.
                match self.types.get(decl_typ).data {
                    crate::types::TypeData::Array { of, .. } => {
                        decl_typ = self
                            .types
                            .intern(Type::pointer_with_modifiers(of, param_array_quals));
                    }
                    crate::types::TypeData::Function(_) => {
                        decl_typ = self.types.intern(Type::pointer(decl_typ));
                    }
                    _ => {}
                }
                let (vm_dims, discarded_dims) = self.split_param_vm_dims(decl_typ, &vla);
                // The identifier list gave this name an implicit `int`; its
                // real type arrives here, so this is the only place the
                // stack-slot bound can be asked of it.
                // `parse_parameter_list_inner` never saw it.
                self.check_stack_object_size(decl_typ, self.current_pos(), "a by-value parameter")?;
                if identifier_list {
                    let spelled = self.idents.get_opt(decl_name).unwrap_or("").to_string();
                    if !params.iter().any(|p| p.name == Some(decl_name)) {
                        diag::error_args(
                            knr_pos,
                            "declaration for parameter '{0}' but no such parameter",
                            &[&spelled],
                        );
                    } else if seen.contains(&decl_name) {
                        diag::error_args(knr_pos, "redefinition of parameter '{0}'", &[&spelled]);
                    } else if self.types.kind(decl_typ) == TypeKind::Void {
                        diag::error_args(
                            knr_pos,
                            "parameter '{0}' declared with void type",
                            &[&spelled],
                        );
                    }
                    seen.push(decl_name);
                }
                if identifier_list {
                    for param in params.iter_mut() {
                        if param.name == Some(decl_name) {
                            param.typ = decl_typ;
                            param.storage_class = knr_storage;
                            param.vm_dims = vm_dims.clone();
                            param.discarded_dims = discarded_dims.clone();
                            // Bind immediately in the function scope so later K&R
                            // parameter declarations (e.g. `int a[n][n];`) can
                            // reference earlier parameters (C17 6.2.1p4).
                            if let Some(id) = param.symbol {
                                self.symbols.get_mut(id).storage_class = knr_storage;
                                if !self.symbols.current_scope_symbols().contains(&id) {
                                    self.symbols.redeclare(id, decl_typ);
                                }
                            } else {
                                let sym =
                                    Symbol::parameter(decl_name, decl_typ, self.symbols.depth())
                                        .with_storage_class(knr_storage)
                                        .with_variably_modified_array(!param.vm_dims.is_empty())
                                        .declared_at(DeclaredAt::at(param.pos, true));
                                if let Ok(sym_id) = self.symbols.declare(sym) {
                                    param.symbol = Some(sym_id);
                                }
                            }
                        }
                    }
                }
                if !self.is_special(b',') {
                    break;
                }
                self.advance();
            }
            self.expect_special(b';')?;
        }

        // An identifier the declarations left out is `int`, the C89 rule
        // gcc keeps with a warning. C17 6.9.1p6 requires the declaration,
        // but as a semantic rule, not a constraint.
        if identifier_list {
            for param in params.iter() {
                let Some(name) = param.name.filter(|n| !seen.contains(n)) else {
                    continue;
                };
                let spelled = self.idents.get_opt(name).unwrap_or("").to_string();
                diag::group_pedwarn_default_args(
                    "implicit-int",
                    self.current_pos(),
                    "type of '{0}' defaults to 'int'",
                    &[&spelled],
                );
            }
        }

        let mut func = self.types.get(typ).clone();
        let Some(ft) = func.fn_type_mut() else {
            return Ok(typ);
        };
        if !declared || ft.params.is_none() {
            return Ok(typ);
        }
        ft.params = Some(params.iter().map(|p| p.typ).collect());
        Ok(self.types.intern(func))
    }
}
