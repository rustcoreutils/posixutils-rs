//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Post-parse AST statement-constraint pass.
//
// Checks C17 statement semantics on the parsed AST before `-fsyntax-only`,
// `--dump-ast`, or IR lowering runs:
//   - stray `break`, `continue`, `case`, `default`
//   - duplicate and undefined labels (`goto`, `&&label`, `asm goto`)
//   - jumps into variably modified scopes and statement expressions
//   - non-integer `switch` controlling expressions
//   - non-constant, out-of-range, empty-range, and duplicate/overlapping
//     `case` labels, and multiple `default` labels
//   - non-pointer computed `goto *expr`
//   - variable length array initializers
//   - `&&label` references outside any function
//

use std::collections::{BTreeMap, HashMap, HashSet};

use super::ast::{
    BinaryOp, BlockItem, Declaration, Expr, ExprKind, ExternalDecl, ForInit, FunctionDef, Label,
    LabelId, Stmt, TranslationUnit, UnaryOp,
};
use crate::constexpr::{ConstEnv, ConstScope};
use crate::diag::{self, error};
use crate::float::{FloatVal, FpRounding};
use crate::strings::{StringId, StringTable};
use crate::symbol::{SymbolId, SymbolTable};
use crate::token::lexer::Position;
use crate::types::{TypeId, TypeKind, TypeTable};
use gettextrs::gettext;

/// Warning group for case values truncated by conversion to the promoted
/// switch controlling type (`-Wswitch-outside-range`).
const CASE_RANGE_WARNING: &str = "switch-outside-range";

/// Check all statement-level semantic constraints across a parsed translation
/// unit. Called directly after parsing so `-fsyntax-only` and AST-dump modes
/// reject invalid statements without needing IR lowering.
pub(crate) fn check_translation_unit(
    tu: &TranslationUnit,
    symbols: &SymbolTable,
    types: &TypeTable,
    strings: &StringTable,
    fp_rounding: FpRounding,
) {
    let checker = StmtChecker {
        symbols,
        types,
        strings,
        fp_rounding,
    };
    for item in &tu.items {
        match item {
            ExternalDecl::FunctionDef(func) => checker.check_function(func),
            ExternalDecl::Declaration(decl) => checker.check_file_scope_decl(decl),
            ExternalDecl::Asm { .. } => {}
        }
    }
}

/// AST statement constraint checker.
struct StmtChecker<'a> {
    symbols: &'a SymbolTable,
    types: &'a TypeTable,
    strings: &'a StringTable,
    fp_rounding: FpRounding,
}

impl ConstEnv for StmtChecker<'_> {
    fn fp_rounding(&self) -> FpRounding {
        self.fp_rounding
    }

    fn deferred_builtin(&self, _settled: i128, _scope: ConstScope) -> Option<i128> {
        None
    }

    fn types(&self) -> &TypeTable {
        self.types
    }

    fn ident_value(&self, sym: SymbolId, _scope: ConstScope) -> Option<i128> {
        let symbol = self.symbols.get(sym);
        if symbol.is_enum_constant() {
            symbol.enum_value
        } else {
            None
        }
    }

    fn float_ident_value(&self, _sym: SymbolId, _scope: ConstScope) -> Option<FloatVal> {
        None
    }

    fn subobject_value(&self, _expr: &Expr, _scope: ConstScope) -> Option<i128> {
        None
    }

    fn float_subobject_value(&self, _expr: &Expr, _scope: ConstScope) -> Option<FloatVal> {
        None
    }
}

impl StmtChecker<'_> {
    fn eval_const_expr(&self, expr: &Expr) -> Option<i128> {
        crate::constexpr::eval(self, ConstScope::Standard, expr)
    }

    fn expr_type(&self, expr: &Expr) -> TypeId {
        expr.typ.unwrap_or(self.types.int_id)
    }

    /// Reject `&&label` anywhere in a file-scope declaration.
    fn check_file_scope_decl(&self, decl: &Declaration) {
        for d in &decl.declarators {
            for e in &d.vla_sizes {
                self.check_file_scope_expr(e);
            }
            if let Some(init) = &d.init {
                self.check_file_scope_expr(init);
            }
        }
    }

    fn check_file_scope_expr(&self, expr: &Expr) {
        match &expr.kind {
            ExprKind::LabelAddr(label) => {
                diag::error_args(
                    expr.pos,
                    "label '{0}' referenced outside of any function",
                    &[self.strings.get(label.name)],
                );
            }
            ExprKind::StmtExpr { stmts, result } => {
                for item in stmts {
                    match item {
                        BlockItem::Declaration(decl) => self.check_file_scope_decl(decl),
                        BlockItem::Statement(s) => self.check_file_scope_stmt(s),
                    }
                }
                self.check_file_scope_expr(result);
            }
            _ => {
                for operand in expr.operands() {
                    self.check_file_scope_expr(operand);
                }
            }
        }
    }

    fn check_file_scope_stmt(&self, stmt: &Stmt) {
        match stmt {
            Stmt::Block(items) => {
                for item in items {
                    match item {
                        BlockItem::Declaration(decl) => self.check_file_scope_decl(decl),
                        BlockItem::Statement(s) => self.check_file_scope_stmt(s),
                    }
                }
            }
            Stmt::Labeled { labels, stmt } => {
                for label in labels {
                    if let Label::Case(lo, hi) = label {
                        self.check_file_scope_expr(lo);
                        if let Some(hi) = hi {
                            self.check_file_scope_expr(hi);
                        }
                    }
                }
                self.check_file_scope_stmt(stmt);
            }
            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                self.check_file_scope_expr(cond);
                self.check_file_scope_stmt(then_stmt);
                if let Some(e) = else_stmt {
                    self.check_file_scope_stmt(e);
                }
            }
            Stmt::Switch { expr, body }
            | Stmt::While { cond: expr, body }
            | Stmt::DoWhile { body, cond: expr } => {
                self.check_file_scope_expr(expr);
                self.check_file_scope_stmt(body);
            }
            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                match init {
                    Some(ForInit::Declaration(decl)) => self.check_file_scope_decl(decl),
                    Some(ForInit::Expression(e)) => self.check_file_scope_expr(e),
                    None => {}
                }
                for e in cond.iter().chain(post) {
                    self.check_file_scope_expr(e);
                }
                self.check_file_scope_stmt(body);
            }
            Stmt::Expr(e) | Stmt::Return(Some(e)) | Stmt::GotoIndirect { target: e, .. } => {
                self.check_file_scope_expr(e);
            }
            Stmt::Asm {
                outputs, inputs, ..
            } => {
                for op in outputs.iter().chain(inputs) {
                    self.check_file_scope_expr(&op.expr);
                }
            }
            Stmt::Empty
            | Stmt::Return(None)
            | Stmt::Break(_)
            | Stmt::Continue(_)
            | Stmt::Goto { .. } => {}
        }
    }

    fn check_function(&self, func: &FunctionDef) {
        self.check_jumps_and_labels(&func.body);
        self.check_stmt(&func.body);
    }

    /// Diagnose duplicate labels, undefined label references, jumps into
    /// protected scopes (VM declarations and statement expressions), and
    /// stray `break`/`continue`/`case`/`default`.
    fn check_jumps_and_labels(&self, body: &Stmt) {
        let w = JumpScopeWalk::of(body);

        // 6.8.1p3: a label name is unique within the function it appears in.
        let (first_label, duplicates) = w.resolve_labels();
        for i in duplicates {
            let (label, _, pos) = &w.labels[i];
            let spelled = self.strings.get(label.name).to_string();
            diag::error_args(*pos, "duplicate label '{0}'", &[&spelled]);
            // gcc gives a label the type `void` in its note.
            if let Some(&first) = first_label.get(label) {
                diag::note_args(
                    w.labels[first].2,
                    "previous definition of '{0}' with type 'void'",
                    &[&spelled],
                );
            }
        }

        // Every referenced label (`goto`, `&&label`, `asm goto`) must be
        // defined somewhere in the function body.
        for &(label, pos) in &w.label_refs {
            if !first_label.contains_key(&label) {
                let name = self.strings.get(label.name).to_string();
                diag::error_args(pos, "label '{0}' used but not defined", &[&name]);
            }
        }

        // A `goto` or `asm goto` is illegal when its label sits inside a
        // protected scope the jump itself is not already in.
        for jump in &w.gotos {
            let Some(&i) = first_label.get(&jump.label) else {
                continue;
            };
            let (label, to, label_pos) = &w.labels[i];
            let pos = jump.pos.unwrap_or(*label_pos);
            for id in w.entered(&jump.from, to) {
                let label = Some((label.name, *label_pos));
                self.report_protected_jump(&w.scopes[id], label, pos);
            }
        }
        for (id, pos) in w.bad_cases() {
            self.report_protected_jump(&w.scopes[id], None, pos);
        }

        for (pos, what) in &w.stray_jumps {
            let message = match *what {
                "break" => "break statement not within loop or switch",
                "continue" => "continue statement not within a loop",
                "case" => "case label not within a switch statement",
                _ => "'default' label not within a switch statement",
            };
            error(*pos, &gettext(message));
        }
    }

    fn report_protected_jump(
        &self,
        scope: &JumpScope,
        label: Option<(StringId, Position)>,
        pos: Position,
    ) {
        let by_switch = label.is_none();
        match scope {
            JumpScope::VariablyModified(symbol) => {
                let message = if by_switch {
                    "switch jumps into scope of identifier with variably modified type"
                } else {
                    "jump into scope of identifier with variably modified type"
                };
                error(pos, &gettext(message));
                if let Some((name, at)) = label {
                    let spelled = self.strings.get(name);
                    diag::note_args(at, "label '{0}' defined here", &[spelled]);
                }
                let symbol = self.symbols.get(*symbol);
                diag::note_args(
                    symbol.declared.pos,
                    "'{0}' declared here",
                    &[self.strings.get(symbol.name)],
                );
            }
            JumpScope::Cleanup(_) => {}
            JumpScope::StmtExpr => {
                let message = if by_switch {
                    "switch jumps into statement expression"
                } else {
                    "jump into statement expression"
                };
                error(pos, &gettext(message));
            }
        }
    }

    fn check_stmt(&self, stmt: &Stmt) {
        match stmt {
            Stmt::Block(items) => {
                for item in items {
                    match item {
                        BlockItem::Declaration(decl) => self.check_local_decl(decl),
                        BlockItem::Statement(s) => self.check_stmt(s),
                    }
                }
            }
            Stmt::Labeled { labels, stmt } => {
                for label in labels {
                    if let Label::Case(lo, hi) = label {
                        self.check_expr(lo);
                        if let Some(hi) = hi {
                            self.check_expr(hi);
                        }
                    }
                }
                self.check_stmt(stmt);
            }
            Stmt::Switch { expr, body } => {
                self.check_expr(expr);
                self.check_switch(expr, body);
                self.check_stmt(body);
            }
            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                self.check_expr(cond);
                self.check_stmt(then_stmt);
                if let Some(e) = else_stmt {
                    self.check_stmt(e);
                }
            }
            Stmt::While { cond, body } | Stmt::DoWhile { body, cond } => {
                self.check_expr(cond);
                self.check_stmt(body);
            }
            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                match init {
                    Some(ForInit::Declaration(decl)) => self.check_local_decl(decl),
                    Some(ForInit::Expression(e)) => self.check_expr(e),
                    None => {}
                }
                for e in cond.iter().chain(post) {
                    self.check_expr(e);
                }
                self.check_stmt(body);
            }
            Stmt::GotoIndirect { target, pos } => {
                self.check_expr(target);
                let target_typ = self.expr_type(target);
                if self.types.kind(target_typ) != TypeKind::Pointer {
                    let named = self.types.format_type(target_typ, Some(self.strings));
                    diag::error_args(
                        *pos,
                        "computed goto must be a pointer, not '{0}'",
                        &[&named],
                    );
                }
            }
            Stmt::Expr(e) | Stmt::Return(Some(e)) => self.check_expr(e),
            Stmt::Asm {
                outputs, inputs, ..
            } => {
                for op in outputs.iter().chain(inputs) {
                    self.check_expr(&op.expr);
                }
            }
            Stmt::Empty
            | Stmt::Return(None)
            | Stmt::Break(_)
            | Stmt::Continue(_)
            | Stmt::Goto { .. } => {}
        }
    }

    fn check_local_decl(&self, decl: &Declaration) {
        for d in &decl.declarators {
            for e in &d.vla_sizes {
                self.check_expr(e);
            }
            // C99 6.7.8 / C17 6.7.9p3: VLAs cannot have initializers, whereas a
            // fixed-size array of pointers to a VLA (e.g. `int (*a[3])[n] = ...`)
            // is variably modified rather than a VLA itself and may be initialized.
            if !d.vla_sizes.is_empty()
                && self.types.kind(d.typ) == TypeKind::Array
                && self.types.variable_array_levels(d.typ) > 0
                && d.init.is_some()
            {
                error(d.pos, "variable length arrays cannot have initializers");
            }
            if let Some(init) = &d.init {
                self.check_expr(init);
            }
        }
    }

    fn check_expr(&self, expr: &Expr) {
        match &expr.kind {
            ExprKind::StmtExpr { stmts, result } => {
                for item in stmts {
                    match item {
                        BlockItem::Declaration(decl) => self.check_local_decl(decl),
                        BlockItem::Statement(s) => self.check_stmt(s),
                    }
                }
                self.check_expr(result);
            }
            _ => {
                for operand in expr.operands() {
                    self.check_expr(operand);
                }
            }
        }
    }

    fn check_switch(&self, expr: &Expr, body: &Stmt) {
        let expr_type = self.expr_type(expr);
        // C17 6.8.4.2p1: the controlling expression shall have integer type.
        if !self.types.is_integer(expr_type) {
            let named = self.types.format_type(expr_type, Some(self.strings));
            diag::error_args(
                expr.pos,
                "switch quantity is not an integer: '{0}'",
                &[&named],
            );
        }
        let cmp_type = self.types.integer_promote(expr_type);
        let conv = CaseConv::of(self.types, cmp_type);
        let mut case_values = CaseSet::new(conv);
        let mut has_default = None;
        self.collect_cases_from_stmt(body, &mut case_values, &mut has_default);
    }

    fn expr_is_runtime(&self, expr: &Expr) -> bool {
        match &expr.kind {
            ExprKind::Ident(sym) => !self.symbols.get(*sym).is_enum_constant(),
            ExprKind::Call { .. }
            | ExprKind::Assign { .. }
            | ExprKind::PostInc(_)
            | ExprKind::PostDec(_)
            | ExprKind::Member { .. }
            | ExprKind::Arrow { .. }
            | ExprKind::Index { .. }
            | ExprKind::CompoundLiteral { .. }
            | ExprKind::FuncName
            | ExprKind::VmTypeName { .. } => true,
            ExprKind::Unary { op, operand } => {
                matches!(op, UnaryOp::PreInc | UnaryOp::PreDec | UnaryOp::Deref)
                    || self.expr_is_runtime(operand)
            }
            ExprKind::Binary {
                op: BinaryOp::Shl | BinaryOp::Shr,
                right,
                ..
            } if self.eval_const_expr(right).is_some_and(|count| count < 0) => true,
            ExprKind::Binary { left, right, .. } => {
                self.expr_is_runtime(left) || self.expr_is_runtime(right)
            }
            ExprKind::Conditional {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                self.expr_is_runtime(cond)
                    || self.expr_is_runtime(then_expr)
                    || self.expr_is_runtime(else_expr)
            }
            ExprKind::CondElvis {
                cond, else_expr, ..
            } => self.expr_is_runtime(cond) || self.expr_is_runtime(else_expr),
            ExprKind::Cast { expr: inner, .. } => self.expr_is_runtime(inner),
            ExprKind::SizeofType(typ, dims) => {
                super::ast::sizeof_type_is_runtime(self.types, *typ, dims)
            }
            _ => false,
        }
    }

    fn report_unfoldable_case(&self, expr: &Expr) {
        if self.expr_is_runtime(expr) {
            error(expr.pos, "case label is not an integer constant expression");
        } else {
            error(
                expr.pos,
                "case label is a constant expression this compiler cannot evaluate",
            );
        }
    }

    fn convert_case_label(&self, expr: &Expr, val: i128, conv: CaseConv) -> i128 {
        let converted = conv.convert(val);
        if converted == val {
            return val;
        }
        let own = expr.typ.filter(|&t| self.types.is_integer(t)).map_or_else(
            || CaseConv::new(128, false),
            |t| CaseConv::of(self.types, t),
        );
        if own.convert(converted) != val {
            diag::group_warning(
                CASE_RANGE_WARNING,
                expr.pos,
                &format!(
                    "overflow converting case value to switch condition type \
                     ({val} to {converted})"
                ),
            );
        }
        converted
    }

    fn collect_case_label(&self, expr: &Expr, high: Option<&Expr>, case_values: &mut CaseSet) {
        let Some(raw_lo) = self.eval_const_expr(expr) else {
            self.report_unfoldable_case(expr);
            return;
        };
        let raw_hi = match high {
            None => Some(raw_lo),
            Some(hi_expr) => match self.eval_const_expr(hi_expr) {
                Some(h) => Some(h),
                None => {
                    self.report_unfoldable_case(hi_expr);
                    None
                }
            },
        };
        let Some(raw_hi) = raw_hi else { return };

        let conv = case_values.conv();
        let lo = self.convert_case_label(expr, raw_lo, conv);
        let hi = match high {
            None => lo,
            Some(hi_expr) => self.convert_case_label(hi_expr, raw_hi, conv),
        };

        if conv.lt(hi, lo) {
            diag::warning(expr.pos, "empty range specified");
            return;
        }
        if let Some((lo2, _)) = case_values.overlap(lo, hi) {
            let (what, earlier) = match high {
                Some(_) => (
                    "duplicate (or overlapping) case value",
                    "this is the first entry overlapping that value",
                ),
                None => ("duplicate case value", "previously used here"),
            };
            error(expr.pos, &gettext(what));
            diag::note(case_values.written_at(lo2), &gettext(earlier));
        }
        case_values.insert(lo, hi, expr.pos);
    }

    fn collect_default_label(&self, pos: Position, first: &mut Option<Position>) {
        match *first {
            Some(earlier) => {
                error(pos, &gettext("multiple default labels in one switch"));
                diag::note(earlier, &gettext("this is the first default label"));
            }
            None => *first = Some(pos),
        }
    }

    fn collect_cases_from_stmt(
        &self,
        stmt: &Stmt,
        case_values: &mut CaseSet,
        has_default: &mut Option<Position>,
    ) {
        match stmt {
            Stmt::Labeled { labels, stmt } => {
                for label in labels {
                    match label {
                        Label::Case(expr, high) => {
                            self.collect_case_label(expr, high.as_ref(), case_values)
                        }
                        Label::Default(pos) => self.collect_default_label(*pos, has_default),
                        Label::Named { .. } => {}
                    }
                }
                self.collect_cases_from_stmt(stmt, case_values, has_default);
            }
            Stmt::Block(items) => {
                for item in items {
                    if let BlockItem::Statement(s) = item {
                        self.collect_cases_from_stmt(s, case_values, has_default);
                    }
                }
            }
            Stmt::DoWhile { body, .. } | Stmt::While { body, .. } | Stmt::For { body, .. } => {
                self.collect_cases_from_stmt(body, case_values, has_default);
            }
            Stmt::If {
                then_stmt,
                else_stmt,
                ..
            } => {
                self.collect_cases_from_stmt(then_stmt, case_values, has_default);
                if let Some(e) = else_stmt {
                    self.collect_cases_from_stmt(e, case_values, has_default);
                }
            }
            Stmt::Switch { .. } => {}
            _ => {}
        }
    }
}

/// A scope that no jump may enter from outside it.
pub(crate) enum JumpScope {
    /// The scope of an identifier with a variably modified type, from its
    /// declarator to the end of its block (C17 6.8.6.1p1).
    VariablyModified(SymbolId),
    /// A GNU statement expression.
    StmtExpr,
    /// The scope of a variable with `__attribute__((cleanup))`, from the end
    /// of its declarator to the end of its block.
    Cleanup(SymbolId),
}

impl JumpScope {
    fn forbids_entry(&self) -> bool {
        !matches!(self, JumpScope::Cleanup(_))
    }
}

/// What the jump-scope walk tells the lowering about a function's labels.
pub(crate) struct LabelScopes {
    /// Every label the body writes, evaluated or not.
    pub(crate) written: HashSet<LabelId>,
    /// For each label, the variables with a cleanup in whose scope it lies,
    /// outermost first.
    pub(crate) cleanups: HashMap<LabelId, Vec<SymbolId>>,
}

/// A `goto`, or one label of an `asm goto`, as the walk found it.
struct JumpRecord {
    label: LabelId,
    /// The scopes enclosing the jump.
    from: Vec<usize>,
    /// Where the jump was written. An `asm goto` records none for its
    /// labels, and is reported at the label it names instead.
    pos: Option<Position>,
}

/// Walks a function body recording, for every label and every jump, which
/// [`JumpScope`]s enclose it.
pub(crate) struct JumpScopeWalk {
    open: Vec<usize>,
    scopes: Vec<JumpScope>,
    labels: Vec<(LabelId, Vec<usize>, Position)>,
    gotos: Vec<JumpRecord>,
    label_refs: Vec<(LabelId, Position)>,
    bad_case_ids: Vec<(usize, Position)>,
    loop_depth: u32,
    switch_depth: u32,
    stray_jumps: Vec<(Position, &'static str)>,
}

impl JumpScopeWalk {
    /// The walk of one function body.
    pub(crate) fn of(body: &Stmt) -> Self {
        let mut w = JumpScopeWalk {
            open: Vec::new(),
            scopes: Vec::new(),
            labels: Vec::new(),
            gotos: Vec::new(),
            label_refs: Vec::new(),
            bad_case_ids: Vec::new(),
            loop_depth: 0,
            switch_depth: 0,
            stray_jumps: Vec::new(),
        };
        w.walk(body, None);
        w
    }

    /// Compute label cleanup scopes and written label set without emitting
    /// diagnostics (used by IR lowering after `stmt_check` has already
    /// validated the AST).
    pub(crate) fn label_scopes(&self) -> LabelScopes {
        let (first_label, _) = self.resolve_labels();
        let cleanups = first_label
            .iter()
            .map(|(&label, &i)| (label, self.cleanup_vars(&self.labels[i].1)))
            .collect();
        let written = self.labels.iter().map(|(label, _, _)| *label).collect();
        LabelScopes { written, cleanups }
    }

    fn resolve_labels(&self) -> (HashMap<LabelId, usize>, Vec<usize>) {
        let mut first = HashMap::with_capacity(self.labels.len());
        let mut duplicates = Vec::new();
        for (i, (label, _, _)) in self.labels.iter().enumerate() {
            if first.contains_key(label) {
                duplicates.push(i);
            } else {
                first.insert(*label, i);
            }
        }
        (first, duplicates)
    }

    fn bad_cases(&self) -> Vec<(usize, Position)> {
        let mut out: Vec<(usize, Position)> = Vec::new();
        for (id, pos) in &self.bad_case_ids {
            let once_per_scope = matches!(self.scopes[*id], JumpScope::VariablyModified(_));
            if !once_per_scope || !out.iter().any(|(seen, _)| seen == id) {
                out.push((*id, *pos));
            }
        }
        out
    }

    fn entered(&self, from: &[usize], to: &[usize]) -> Vec<usize> {
        let mut out: Vec<usize> = Vec::new();
        let entered = to
            .iter()
            .filter(|id| !from.contains(id) && self.scopes[**id].forbids_entry());
        for &id in entered {
            let same_kind = |other: &usize| {
                std::mem::discriminant(&self.scopes[*other])
                    == std::mem::discriminant(&self.scopes[id])
            };
            if !out.iter().any(same_kind) {
                out.push(id);
            }
        }
        out.sort_by_key(|id| matches!(self.scopes[*id], JumpScope::StmtExpr));
        out
    }

    fn walk_items(&mut self, items: &[BlockItem], switch_scopes: Option<&[usize]>) {
        let depth = self.open.len();
        for item in items {
            match item {
                BlockItem::Declaration(decl) => self.walk_decl(decl, switch_scopes),
                BlockItem::Statement(s) => self.walk(s, switch_scopes),
            }
        }
        self.open.truncate(depth);
    }

    fn walk(&mut self, stmt: &Stmt, switch_scopes: Option<&[usize]>) {
        match stmt {
            Stmt::Block(items) => self.walk_items(items, switch_scopes),

            Stmt::Labeled { labels, stmt } => {
                for label in labels {
                    match label {
                        Label::Named { label, pos } => {
                            self.labels.push((*label, self.open.clone(), *pos));
                        }
                        Label::Case(low, high) => {
                            self.walk_case(low.pos, "case", switch_scopes);
                            self.walk_expr(low, switch_scopes);
                            if let Some(high) = high {
                                self.walk_expr(high, switch_scopes);
                            }
                        }
                        Label::Default(pos) => self.walk_case(*pos, "default", switch_scopes),
                    }
                }
                self.walk(stmt, switch_scopes);
            }
            Stmt::Goto { label, pos } => {
                self.label_refs.push((*label, *pos));
                self.gotos.push(JumpRecord {
                    label: *label,
                    from: self.open.clone(),
                    pos: Some(*pos),
                });
            }

            Stmt::Break(pos) => {
                if self.loop_depth == 0 && self.switch_depth == 0 {
                    self.stray_jumps.push((*pos, "break"));
                }
            }
            Stmt::Continue(pos) => {
                if self.loop_depth == 0 {
                    self.stray_jumps.push((*pos, "continue"));
                }
            }

            Stmt::Switch { expr, body } => {
                self.walk_expr(expr, switch_scopes);
                let outer = self.open.clone();
                self.switch_depth += 1;
                self.walk(body, Some(&outer));
                self.switch_depth -= 1;
            }

            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                self.walk_expr(cond, switch_scopes);
                self.walk(then_stmt, switch_scopes);
                if let Some(e) = else_stmt {
                    self.walk(e, switch_scopes);
                }
            }
            Stmt::While { cond, body } | Stmt::DoWhile { body, cond } => {
                self.walk_expr(cond, switch_scopes);
                self.loop_depth += 1;
                self.walk(body, switch_scopes);
                self.loop_depth -= 1;
            }
            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                let depth = self.open.len();
                match init {
                    Some(ForInit::Declaration(decl)) => self.walk_decl(decl, switch_scopes),
                    Some(ForInit::Expression(e)) => self.walk_expr(e, switch_scopes),
                    None => {}
                }
                for e in cond.iter().chain(post) {
                    self.walk_expr(e, switch_scopes);
                }
                self.loop_depth += 1;
                self.walk(body, switch_scopes);
                self.loop_depth -= 1;
                self.open.truncate(depth);
            }

            Stmt::Expr(e) | Stmt::Return(Some(e)) | Stmt::GotoIndirect { target: e, .. } => {
                self.walk_expr(e, switch_scopes)
            }
            Stmt::Asm {
                pos,
                outputs,
                inputs,
                goto_labels,
                ..
            } => {
                for operand in outputs.iter().chain(inputs) {
                    self.walk_expr(&operand.expr, switch_scopes);
                }
                for label in goto_labels {
                    self.label_refs.push((*label, *pos));
                    self.gotos.push(JumpRecord {
                        label: *label,
                        from: self.open.clone(),
                        pos: None,
                    });
                }
            }

            Stmt::Empty | Stmt::Return(None) => {}
        }
    }

    fn walk_case(
        &mut self,
        label_pos: Position,
        what: &'static str,
        switch_scopes: Option<&[usize]>,
    ) {
        if self.switch_depth == 0 {
            self.stray_jumps.push((label_pos, what));
        }

        if let Some(outer) = switch_scopes {
            let mut stmt_expr_seen = false;
            let entered = self
                .open
                .iter()
                .filter(|id| !outer.contains(id) && self.scopes[**id].forbids_entry());
            for &id in entered {
                if matches!(self.scopes[id], JumpScope::StmtExpr) {
                    if stmt_expr_seen {
                        continue;
                    }
                    stmt_expr_seen = true;
                }
                self.bad_case_ids.push((id, label_pos));
            }
        }
    }

    fn walk_expr(&mut self, expr: &Expr, switch_scopes: Option<&[usize]>) {
        match &expr.kind {
            ExprKind::LabelAddr(label) => {
                self.label_refs.push((*label, expr.pos));
            }
            ExprKind::StmtExpr { stmts, result } => {
                let depth = self.open.len();
                self.open.push(self.scopes.len());
                self.scopes.push(JumpScope::StmtExpr);
                self.walk_items(stmts, switch_scopes);
                self.walk_expr(result, switch_scopes);
                self.open.truncate(depth);
            }
            _ => {
                for operand in expr.operands() {
                    self.walk_expr(operand, switch_scopes);
                }
            }
        }
    }

    fn walk_decl(&mut self, decl: &Declaration, switch_scopes: Option<&[usize]>) {
        for d in &decl.declarators {
            for e in &d.vla_sizes {
                self.walk_expr(e, switch_scopes);
            }
            if !d.vla_sizes.is_empty() {
                self.open.push(self.scopes.len());
                self.scopes.push(JumpScope::VariablyModified(d.symbol));
            }
            if let Some(init) = &d.init {
                self.walk_expr(init, switch_scopes);
            }
            if d.cleanup.is_some() {
                self.open.push(self.scopes.len());
                self.scopes.push(JumpScope::Cleanup(d.symbol));
            }
        }
    }

    fn cleanup_vars(&self, open: &[usize]) -> Vec<SymbolId> {
        open.iter()
            .filter_map(|&id| match self.scopes[id] {
                JumpScope::Cleanup(var) => Some(var),
                _ => None,
            })
            .collect()
    }
}

/// Conversion applied to `case` label constants for a `switch` statement's
/// promoted controlling type (C17 6.8.4.2p5).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct CaseConv {
    bits: u32,
    unsigned: bool,
}

impl CaseConv {
    pub(crate) fn new(bits: u32, unsigned: bool) -> Self {
        Self { bits, unsigned }
    }

    pub(crate) fn of(types: &TypeTable, typ: TypeId) -> Self {
        Self::new(types.effective_integer_bits(typ), types.is_unsigned(typ))
    }

    pub(crate) fn unsigned(self) -> bool {
        self.unsigned
    }

    pub(crate) fn convert(self, v: i128) -> i128 {
        if self.bits == 0 || self.bits >= 128 {
            return v;
        }
        let shift = 128 - self.bits;
        let truncated = ((v as u128) << shift) >> shift;
        if self.unsigned {
            truncated as i128
        } else {
            ((truncated << shift) as i128) >> shift
        }
    }

    pub(crate) fn lt(self, a: i128, b: i128) -> bool {
        if self.unsigned {
            (a as u128) < (b as u128)
        } else {
            a < b
        }
    }

    pub(crate) fn contains(self, lo: i128, hi: i128, v: i128) -> bool {
        !self.lt(v, lo) && !self.lt(hi, v)
    }
}

/// Each case range's position among a switch's labels, keyed by the range as
/// the controlling type sees it.
pub(crate) struct CaseIndex {
    conv: CaseConv,
    by_range: HashMap<(i128, i128), usize>,
}

impl CaseIndex {
    pub(crate) fn of(set: &CaseSet) -> Self {
        let mut by_range = HashMap::new();
        for (idx, range) in set.ranges().iter().enumerate() {
            by_range.entry(*range).or_insert(idx);
        }
        Self {
            conv: set.conv(),
            by_range,
        }
    }

    pub(crate) fn lookup(&self, lo: i128, hi: i128) -> Option<usize> {
        let key = (self.conv.convert(lo), self.conv.convert(hi));
        self.by_range.get(&key).copied()
    }
}

/// A switch's case ranges, in source order, with logarithmic overlap lookup.
pub(crate) struct CaseSet {
    ranges: Vec<(i128, i128)>,
    by_lo: BTreeMap<i128, (i128, i128, i128, Position)>,
    conv: CaseConv,
}

impl CaseSet {
    pub(crate) fn new(conv: CaseConv) -> Self {
        Self {
            ranges: Vec::new(),
            by_lo: BTreeMap::new(),
            conv,
        }
    }

    pub(crate) fn conv(&self) -> CaseConv {
        self.conv
    }

    pub(crate) fn ranges(&self) -> &[(i128, i128)] {
        &self.ranges
    }

    fn key(&self, v: i128) -> i128 {
        if self.conv.unsigned {
            v ^ i128::MIN
        } else {
            v
        }
    }

    pub(crate) fn overlap(&self, lo: i128, hi: i128) -> Option<(i128, i128)> {
        let (lo, hi) = (self.conv.convert(lo), self.conv.convert(hi));
        let (lo_key, hi_key) = (self.key(lo), self.key(hi));
        if let Some((_, &(end, lo2, hi2, _))) = self.by_lo.range(..=lo_key).next_back() {
            if end >= lo_key {
                return Some((lo2, hi2));
            }
        }
        let (_, &(_, lo2, hi2, _)) = self.by_lo.range(lo_key..=hi_key).next()?;
        Some((lo2, hi2))
    }

    pub(crate) fn insert(&mut self, lo: i128, hi: i128, pos: Position) {
        let (lo, hi) = (self.conv.convert(lo), self.conv.convert(hi));
        self.ranges.push((lo, hi));
        let (lo_key, hi_key) = (self.key(lo), self.key(hi));
        self.by_lo.entry(lo_key).or_insert((hi_key, lo, hi, pos));
    }

    pub(crate) fn written_at(&self, lo: i128) -> Position {
        self.by_lo
            .get(&self.key(lo))
            .map_or_else(Position::default, |&(.., pos)| pos)
    }
}

#[cfg(test)]
mod tests {
    use super::{check_translation_unit, CaseConv, CaseIndex, CaseSet, JumpScope, JumpScopeWalk};
    use crate::float::FpRounding;
    use crate::parse::ast::ExternalDecl;
    use crate::parse::parser::Parser;
    use crate::strings::StringTable;
    use crate::symbol::SymbolTable;
    use crate::target::Target;
    use crate::token::lexer::Tokenizer;
    use crate::types::TypeTable;

    fn wide(unsigned: bool) -> CaseConv {
        CaseConv::new(128, unsigned)
    }

    #[test]
    fn case_conv_matches_c_integer_conversion() {
        let int = CaseConv::new(32, false);
        let uint = CaseConv::new(32, true);
        assert_eq!(int.convert(0x1_0000_0000), 0);
        assert_eq!(int.convert(0x8000_0000), i32::MIN as i128);
        assert_eq!(int.convert(-1), -1);
        assert_eq!(uint.convert(-1), u32::MAX as i128);
        assert_eq!(uint.convert(0x1_0000_0005), 5);
        assert_eq!(CaseConv::new(8, false).convert(255), -1);
        assert_eq!(CaseConv::new(8, true).convert(-1), 255);
        assert_eq!(CaseConv::new(64, true).convert(-1), u64::MAX as i128);
        assert_eq!(CaseConv::new(128, true).convert(-1), -1);
        assert_eq!(CaseConv::new(128, false).convert(i128::MIN), i128::MIN);
    }

    #[test]
    fn case_index_finds_labels_regardless_of_raw_spelling() {
        let mut set = CaseSet::new(CaseConv::new(32, false));
        let p = crate::token::lexer::Position::default();
        set.insert(0, 0, p);
        set.insert(1, 5, p);
        let idx = CaseIndex::of(&set);
        assert_eq!(idx.lookup(0x1_0000_0000, 0x1_0000_0000), Some(0));
        assert_eq!(idx.lookup(1, 5), Some(1));
        assert_eq!(idx.lookup(1, 1), None);
    }

    #[test]
    fn case_set_detects_overlaps_and_unsigned_order() {
        let mut set = CaseSet::new(wide(true));
        let p = crate::token::lexer::Position::default();
        set.insert(0, 10, p);
        assert_eq!(set.overlap(5, 15), Some((0, 10)));
        assert_eq!(set.overlap(11, 20), None);
    }

    fn walk_of(src: &str) -> JumpScopeWalk {
        let mut strings = StringTable::new();
        let tokens = Tokenizer::new(src.as_bytes(), 0, &mut strings).tokenize();
        let mut symbols = SymbolTable::new();
        let mut types = TypeTable::new(&Target::host());
        let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        let tu = parser.parse_translation_unit().expect("parses");
        let func = tu
            .items
            .iter()
            .find_map(|item| match item {
                ExternalDecl::FunctionDef(f) => Some(f),
                _ => None,
            })
            .expect("one function");
        JumpScopeWalk::of(&func.body)
    }

    fn goto_enters_stmt_expr(src: &str) -> bool {
        let w = walk_of(src);
        let (first, _) = w.resolve_labels();
        w.gotos.iter().any(|jump| {
            let (_, to, _) = &w.labels[first[&jump.label]];
            w.entered(&jump.from, to)
                .iter()
                .any(|id| matches!(w.scopes[*id], JumpScope::StmtExpr))
        })
    }

    #[test]
    fn a_goto_into_a_statement_expression_enters_it() {
        for src in [
            "int f(int x) { goto L; return ({ L: x; }); }",
            "int f(int x) { int a = ({ goto N; 1; }); int b = ({ N: 2; }); return a + b; }",
            "int f(int x) { return ({ goto L; ({ L: 1; }); }); }",
            "int f(int x) { goto L; return ({ { L: x; } 1; }); }",
            "int f(int x) { asm goto (\"\" :::: R); return ({ R: x; }); }",
        ] {
            assert!(goto_enters_stmt_expr(src), "{src}");
        }
    }

    #[test]
    fn a_goto_out_of_or_within_a_statement_expression_enters_nothing() {
        for src in [
            "int f(int x) { int y = ({ if (x) goto out; x; }); return y; out: return -1; }",
            "int f(int x) { return ({ int r = 0; goto M; r = 5; M: r; }); }",
            "int f(int x) { return ({ int r = ({ if (x) goto P; 1; }); P: r; }); }",
            "int f(int x) { L: x = ({ if (x) goto L; x; }); return x; }",
        ] {
            assert!(!goto_enters_stmt_expr(src), "{src}");
        }
    }

    #[test]
    fn a_case_inside_a_statement_expression_is_reached_by_its_switch() {
        let w = walk_of(
            "int f(int x) { switch (x) { case 0: x = ({ case 1: x; case 2: x; }); } return x; }",
        );
        let bad = w.bad_cases();
        assert_eq!(bad.len(), 2);
        assert!(bad
            .iter()
            .all(|(id, _)| matches!(w.scopes[*id], JumpScope::StmtExpr)));

        let w = walk_of(
            "int f(int x) { return ({ int r = 0; switch (x) { case 1: r = 1; break; default: r = 2; } r; }); }",
        );
        assert!(w.bad_cases().is_empty());
    }

    #[test]
    fn a_loop_condition_is_outside_its_loop() {
        let w = walk_of("int f(int x) { while (({ if (x) break; 1; })) x--; return x; }");
        assert_eq!(w.stray_jumps.len(), 1);
        let w = walk_of("int f(int x) { for (;;) { x = ({ if (x) break; x; }); } return x; }");
        assert!(w.stray_jumps.is_empty());
    }

    #[test]
    fn labels_resolve_to_the_first_of_each_name() {
        let w = walk_of(
            "int f(int x) { A: x++; B: x++; A: x++; ({ B: x; }); A: goto B; C: return x; }",
        );
        let (first, duplicates) = w.resolve_labels();
        let mut firsts: Vec<usize> = first.values().copied().collect();
        firsts.sort_unstable();
        assert_eq!(firsts, [0, 1, 5]);
        assert_eq!(duplicates, [2, 3, 4]);
        assert_eq!(first[&w.gotos[0].label], 1);
    }

    #[test]
    fn check_translation_unit_catches_statement_constraints_before_lowering() {
        let src = "void f(int x, double d) {\n\
                   break;\n\
                   goto nowhere;\n\
                   switch (d) { case 1: case 1: ; }\n\
                   L: L: ;\n\
                   int n = x;\n\
                   int a[n] = {1};\n\
                   goto *3;\n\
                   }\n\
                   void *g = &&outside;\n";
        let mut strings = StringTable::new();
        let tokens = Tokenizer::new(src.as_bytes(), 0, &mut strings).tokenize();
        let mut symbols = SymbolTable::new();
        let mut types = TypeTable::new(&Target::host());
        let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        let tu = parser.parse_translation_unit().expect("parses");
        let before = crate::diag::error_count();
        check_translation_unit(&tu, &symbols, &types, &strings, FpRounding::ToNearest);
        let added = crate::diag::error_count() - before;
        assert!(
            added >= 8,
            "expected at least 8 statement constraint errors, got {added}"
        );
    }
}
