//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT

//! Statement linearization

use super::asm_operand::AddrWalk;
use super::linearize::*;
use super::linearize_cleanup::ScopeExit;
use super::linearize_emit::Controlling;
use super::{
    AsmConstraint, AsmData, BasicBlockId, GlobalStorage, Initializer, Instruction, Opcode, PseudoId,
};
use crate::arch::asm_constraints::{AsmAccess, AsmOperandClass, AsmRegClass, PinnedGp};
use crate::constexpr::ConstScope;
use crate::diag::{error, Position};
use crate::float::FloatVal;
use crate::ir::Access;
use crate::parse::ast::{
    AsmOperand, BinaryOp, BlockItem, Declaration, Expr, ExprKind, ForInit, InitElement, Label,
    LabelId, Stmt, UnaryOp,
};
use crate::parse::expr_check::register_address_refusal;
pub(crate) use crate::parse::stmt_check::{
    CaseConv, CaseIndex, CaseSet, JumpScopeWalk, LabelScopes,
};
use crate::symbol::SymbolId;
use crate::token::lexer::payload_bytes;
use crate::types::TypeTable;
use crate::units::{Bits, ByteSize};

use crate::types::{TypeId, TypeKind, TypeModifiers};

/// Base object identified by pure (`&self`) static address evaluation without
/// interning string literals into the module.
#[derive(PartialEq, Eq)]
enum PureStaticBase {
    Global(String),
    StringLit(String),
    FuncName(crate::strings::StringId),
    Utf16StringLit(Vec<u16>),
    Utf32StringLit(Vec<u32>),
}

/// Whether [`Linearizer::store_string_units`] owes the destination's tail a
/// zero fill.
///
/// C17 6.7.9p21 zeroes every element a string initializer does not reach, and
/// exactly one of the two spellings already has that covered: the braced form
/// reaches the array through an initializer list, and each list is preceded by
/// a whole-object [`Linearizer::emit_aggregate_zero`]. Zeroing again there
/// would double the stores at `-O0`, where no `dse` runs to remove them.
#[derive(Clone, Copy)]
pub(crate) enum StringTail {
    /// The destination is already zero: the caller zeroed the whole aggregate
    /// before walking the initializer list.
    AlreadyZero,
    /// Nothing has written the destination yet, so the tail is this call's to
    /// fill.
    Zero,
}

/// Which construct a jump leaves, for `unwind_vla_marks`.
///
/// `break` leaves the innermost loop *or* switch; `continue` leaves the
/// innermost loop, which may be several switches out. The two ask different
/// nesting counters, and conflating them left a VLA unreclaimed on
/// `continue` from inside a `switch`.
#[derive(Clone, Copy)]
enum JumpKind {
    Break,
    Continue,
}

/// A `for` loop whose body is being lowered: what
/// [`Linearizer::open_for`] set up and [`Linearizer::close_for`] finishes.
#[must_use = "an opened `for` loop must be finished with close_for"]
struct OpenFor {
    /// The scope the init clause declares into, ended after `exit_bb`.
    scope: Scope,
    /// The block the back edge goes to.
    cond_bb: BasicBlockId,
    /// Where the body falls out to, and the `continue` target.
    post_bb: BasicBlockId,
    /// Where the loop ends, and the `break` target.
    exit_bb: BasicBlockId,
}

/// One initializer from a struct or union initializer list that has already
/// been stored into the object being initialized.
///
/// The automatic path emits a store per list entry and lets a later store land
/// on an earlier one, which is all C17 6.7.9p19 needs *while* the later store
/// covers every byte it supersedes. It does not when the later initializer
/// fills only part of the subobject it names, and it does not when the two
/// entries name different members of a union -- a union holds one member at a
/// time, so the member left behind does not show through the new one. Both
/// need the superseded bytes cleared, and deciding which bytes those are is
/// what this records.
struct WrittenInit {
    /// The bytes it wrote that no later entry has since cleared.
    live: std::ops::Range<usize>,
    /// The first byte of the subobject it initialized, and that subobject's
    /// type. Together they say whether a later entry names a member of this
    /// one -- in which case the rest of this one survives -- or reaches its
    /// bytes only by passing through a union.
    origin: usize,
    typ: TypeId,
    /// The member each union inside that subobject came to hold, which
    /// decides whether a later entry naming something inside one of them
    /// names the *same* member -- and so leaves the rest of it standing.
    held: UnionMembers,
    /// The member each enclosing union was named through to reach this entry
    /// (so a later entry naming a different member of the same union with a
    /// disjoint byte span still resets these bytes, `LINB-1`).
    named: UnionMembers,
    /// Set when the entry is a bit-field, to its bit offset. Two bit-fields
    /// sharing a carrier byte are different objects and neither supersedes
    /// the other, however their bytes overlap.
    bits: Option<u32>,
}

/// Grow `reset` to also cover `range`.
///
/// Every range joined here overlaps the range of the entry being stored, so
/// the union of them all is contiguous and one fill covers it.
fn widen_reset(reset: &mut Option<std::ops::Range<usize>>, range: std::ops::Range<usize>) {
    *reset = Some(match reset.take() {
        Some(cur) => cur.start.min(range.start)..cur.end.max(range.end),
        None => range,
    });
}

impl<'a> super::linearize::Linearizer<'a> {
    pub(crate) fn linearize_stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Empty => {}

            Stmt::Expr(expr) => {
                self.with_full_expr_temps(|lin| lin.linearize_discarded(expr));
            }

            Stmt::Block(items) => {
                // Entering the scope also captures the stack pointer, and
                // leaving it puts the pointer back -- a VLA's storage lives
                // until control leaves the scope of its declaration (C17
                // 6.2.4p7). See `Scope`.
                let scope = self.push_scope();
                for item in items {
                    match item {
                        BlockItem::Declaration(decl) => self.linearize_local_decl(decl),
                        BlockItem::Statement(s) => self.linearize_stmt(s),
                    }
                }
                self.pop_scope(scope);
            }

            Stmt::If {
                cond,
                then_stmt,
                else_stmt,
            } => {
                self.linearize_if(cond, then_stmt, else_stmt.as_deref());
            }

            Stmt::While { cond, body } => {
                self.linearize_while(cond, body);
            }

            Stmt::DoWhile { body, cond } => {
                self.linearize_do_while(body, cond);
            }

            Stmt::For {
                init,
                cond,
                post,
                body,
            } => {
                self.linearize_for(init.as_ref(), cond.as_ref(), post.as_ref(), body);
            }

            Stmt::Return(expr) => {
                // The parser has checked the value against the declared
                // return type (C17 6.8.6.4).
                if let Some(e) = expr {
                    let expr_typ = self.expr_type(e);
                    // Get the function's actual return type for proper conversion
                    let func_ret_type = self
                        .state
                        .current_func
                        .as_ref()
                        .map(|f| f.return_type)
                        .unwrap_or(expr_typ);

                    if let (Some(vec), None) =
                        (self.state.vector_return, self.state.struct_return_ptr)
                    {
                        // A vector returned in a register, as its carrier's
                        // bits; one returned in memory takes the sret path.
                        let addr = self.vector_addr(e);
                        let conv = self.state.current_calling_conv;
                        let val = self.vector_return_value(addr, vec, func_ret_type, conv);
                        let size = self.types.value_bits(func_ret_type);
                        self.emit_return(Instruction::ret_typed(Some(val), func_ret_type, size));
                    } else if let Some(sret_ptr) = self.state.struct_return_ptr {
                        self.emit_sret_return(e, sret_ptr, func_ret_type);
                    } else if let Some(ret_type) = self.state.reg_aggregate_return_type {
                        self.emit_reg_aggregate_return(e, ret_type);
                    } else if self.types.kind(func_ret_type) == TypeKind::Void {
                        // GNU C `return f();` in a void function, `f` void
                        // too: the expression runs for its effects and the
                        // function returns nothing. Returning the call's
                        // result pseudo instead handed every consumer a
                        // value that has no definition once the inliner
                        // splices `f` (a void callee builds no return phi),
                        // and a callee mixing such a return with a plain
                        // one gave its inlined copy a return phi missing
                        // the plain one's edge.
                        self.linearize_expr(e);
                        self.emit_return(Instruction::ret(None));
                    } else {
                        // Converted as if by assignment (C17 6.8.6.4p3).
                        let converted_val = self.linearize_converted(e, func_ret_type);
                        let converted_val = self.outlive_cleanups(converted_val, func_ret_type, 0);
                        // Function types decay to pointers when returned
                        let typ_size = if self.types.kind(func_ret_type) == TypeKind::Function {
                            Bits::new(self.target.pointer_width)
                        } else {
                            self.types.value_bits(func_ret_type)
                        };
                        self.emit_return(Instruction::ret_typed(
                            Some(converted_val),
                            func_ret_type,
                            typ_size,
                        ));
                    }
                } else {
                    self.emit_return(Instruction::ret(None));
                }
                self.start_unreachable_block();
            }

            Stmt::Break(_) => {
                if let Some(&target) = self.state.break_targets.last() {
                    if self.state.current_bb.is_some() {
                        self.leave_scopes(ScopeExit::Break);
                        self.unwind_vla_marks(JumpKind::Break);
                        self.end_lifetimes_for_break();
                        self.link_to_merge_if_needed(target);
                        self.start_unreachable_block();
                    }
                }
            }

            Stmt::Continue(_) => {
                if let Some(&target) = self.state.continue_targets.last() {
                    if self.state.current_bb.is_some() {
                        self.leave_scopes(ScopeExit::Continue);
                        self.unwind_vla_marks(JumpKind::Continue);
                        self.end_lifetimes_for_continue();
                        self.link_to_merge_if_needed(target);
                        self.start_unreachable_block();
                    }
                }
            }

            // GNU computed goto. The target address is not statically known,
            // so every label whose address was taken in this function is
            // linked as a successor -- the same conservative edge set `asm
            // goto` uses, and the reason DCE does not delete those blocks.
            Stmt::GotoIndirect { target, .. } => {
                let addr = self.linearize_expr(target);
                // A computed `goto` leaves scopes exactly as a named one
                // does, and left out here it left a loop body's VLA behind
                // every time round. Which scopes it leaves depends on which
                // label it reaches, which is not known until every label is
                // placed -- and then only as a set. See
                // `GotoTarget::AnyAddressTaken`.
                self.defer_vla_restore(GotoTarget::AnyAddressTaken);
                let (dispatch_bb, slot) = self.indirect_dispatch_block();
                // Hand the address over in the hidden local and branch to the
                // one dispatch block, which is the only place that fans out to
                // the labels. See `Linearizer::indirect_dispatch`.
                let void_ptr = self.types.void_ptr_id;
                self.emit(Instruction::store(addr, slot, 0, void_ptr, self.ptr_bits()));
                self.emit(Instruction::br(dispatch_bb));
                if let Some(current) = self.state.current_bb {
                    self.link_bb(current, dispatch_bb);
                }
                self.state.current_bb = None;
            }

            Stmt::Goto { label, pos } => {
                let target = self.refer_to_label(*label, *pos);
                if self.state.current_bb.is_some() {
                    self.leave_scopes(ScopeExit::Goto(*label));
                    self.release_vla_scopes_for_goto(target);
                    self.link_to_merge_if_needed(target);
                }

                // Set current_bb to None - any subsequent code until a label is dead
                // emit() will safely skip when current_bb is None
                self.state.current_bb = None;
            }

            Stmt::Labeled { labels, stmt } => {
                for label in labels {
                    match label {
                        Label::Case(expr, high) => self.enter_case_label(expr, high.as_ref()),
                        Label::Default(_) => self.enter_default_label(),
                        Label::Named { label, .. } => self.place_label(*label),
                    }
                }
                // Then the statement the labels prefix, which is where their
                // code actually is.
                self.linearize_stmt(stmt);
            }

            Stmt::Switch { expr, body } => {
                self.linearize_switch(expr, body);
            }

            Stmt::Asm {
                pos,
                template,
                outputs,
                inputs,
                clobbers,
                goto_labels,
            } => {
                // The statement's own position until an operand gives one.
                self.state.current_pos = Some(*pos);
                self.linearize_asm(template, outputs, inputs, clobbers, goto_labels);
            }
        }
    }

    pub(crate) fn linearize_local_decl(&mut self, decl: &Declaration) {
        for declarator in &decl.declarators {
            let typ = declarator.typ;

            // A typedef declares a name, not an object, so nothing is
            // allocated for it. Falling through would matter most for a
            // variably modified typedef: the VLA arm below tests only
            // `vla_sizes`, so it would allocate the array itself.
            if declarator
                .storage_class
                .contains(crate::types::StorageClass::TYPEDEF)
            {
                // C17 6.7.7p3: a variably modified typedef's size expressions
                // are evaluated "each time the declaration of the typedef name
                // is reached in the order of execution" -- here, once, however
                // many objects the name goes on to declare. Each is spilled to
                // a hidden local that `ExprKind::VmTypedefExtent` reads back.
                //
                // A pointer to a VLA is sized by its pointee's extents, as an
                // object declared `int (*p)[n]` is below; asking only an
                // array typedef left `typedef int (*P)[n]; P p;` with no
                // extents, and `p + 1` a step of 0.
                if !declarator.vla_sizes.is_empty() {
                    let name = self.symbol_name(declarator.symbol);
                    let groups = self.record_vm_groups(typ, &declarator.vla_sizes, &name);
                    // Keep only the extents that were *variable*.
                    //
                    // `record_vm_groups` reports one entry per array level,
                    // constant levels included, but the parser mints an
                    // `ExprKind::VmTypedefExtent(sym, k)` per *size
                    // expression* -- one per variable level, since a constant
                    // one has no expression to evaluate. So `k` counts
                    // variable extents and the vector counted all of them, and
                    // the two disagreed the moment a constant extent appeared:
                    // `typedef int T[2][n]; T a;` read `dims[0]`, found the
                    // constant 2, and gave `a` the extent 2 instead of `n` --
                    // `sizeof a` 16 against gcc's 80, with every write past
                    // `a[0][3]` landing outside the object.
                    //
                    // Filtering here rather than widening the index keeps the
                    // meaning the parser already gives it: the k-th variable
                    // extent of this typedef.
                    let variable: Vec<VmDim> = groups
                        .into_iter()
                        .flat_map(|g| g.dims)
                        .filter(|d| matches!(d, VmDim::Sym(_)))
                        .collect();
                    self.state
                        .vm_typedef_dims
                        .insert(declarator.symbol, variable);
                }
                continue;
            }

            // An object of an SVE type: its size is the machine's, which
            // only SVE code knows, so it gets no storage -- an object
            // nothing uses needs none, as in gcc -- and any use of it is
            // reported (`sve_object_used`). A static or `extern` one, or an
            // initialized one, the parser has already refused.
            if self.types.sve_name(typ).is_some() {
                self.state.sve_locals.insert(declarator.symbol);
                continue;
            }

            // Check if this is a static local variable
            if declarator
                .storage_class
                .contains(crate::types::StorageClass::STATIC)
            {
                // Static local: create a global with unique name
                self.linearize_static_local(declarator);
                continue;
            }

            // C17 6.2.2p4: an identifier declared `extern` inside a function
            // refers to an object with external linkage; it declares no
            // storage of its own. A function declared in a block has external
            // linkage too (6.2.2p5), spelled `extern` or not.
            //
            // Falling through to the automatic-storage path below gave both a
            // stack slot and, worse, an entry in `self.state.locals`, which is what
            // every later reference consults -- so `extern int g;` read the
            // frame instead of `g`, and writes through it never reached the
            // object. Leaving the name out of `self.state.locals` is the whole fix:
            // `linearize_ident` and the store paths already treat an unknown
            // name as a global.
            //
            // The file-scope twin in `linearize_init.rs` has always done this.
            let is_block_scope_function = self.types.kind(typ) == TypeKind::Function;
            if declarator
                .storage_class
                .contains(crate::types::StorageClass::EXTERN)
                || is_block_scope_function
            {
                // Mirror the file-scope path: record the reference so codegen
                // reaches the object the way an undefined symbol must be
                // reached -- through the GOT on macOS, and through the TLS
                // sequence for `extern _Thread_local`. A name this unit also
                // defines is not external, so it is left alone.
                let name = self.symbol_name(declarator.symbol).to_string();
                // Its attributes are the symbol's, as at file scope: a
                // visibility given here hides the reference, and a
                // definition later in the unit inherits them.
                if self.module.has_global(&name) {
                    self.module
                        .set_symbol_attrs(&name, declarator.symbol_attrs.clone());
                } else if !self.module.has_emitted_function(&name) {
                    self.module
                        .set_declared_symbol_attrs(&name, declarator.symbol_attrs.clone());
                } else {
                    self.module
                        .add_call_diagnostics(&name, &declarator.symbol_attrs.call_diagnostics);
                }
                if !is_block_scope_function && !self.module.has_global(&name) {
                    self.module.extern_symbols.insert(name.clone());
                    self.module.extern_object_align.insert(
                        name.clone(),
                        declarator
                            .explicit_align
                            .unwrap_or(self.types.align(typ).bytes() as u32),
                    );
                    self.module.extern_object_types.insert(name.clone(), typ);
                    if declarator
                        .storage_class
                        .contains(crate::types::StorageClass::THREAD_LOCAL)
                    {
                        self.module.extern_tls_symbols.insert(name);
                    }
                }
                continue;
            }

            // Check if this is a VLA (Variable Length Array).
            //
            // Run-time extents alone do not make one: in `int (*p)[n]` they
            // belong to the *pointee*, and `p` is an ordinary pointer, sized
            // at compile time and initializable like any other. Only a
            // declarator that is itself the array is allocated here.
            if !declarator.vla_sizes.is_empty()
                && self.types.kind(typ) == TypeKind::Array
                && self.types.variable_array_levels(typ) > 0
            {
                self.linearize_vla_decl(declarator);
                self.register_cleanup(declarator);
                continue;
            }

            // Create a symbol pseudo for this local variable (its address)
            // Use unique name (name.id) to distinguish shadowed variables
            let sym_id = self.alloc_pseudo();
            let name_str = self.symbol_name(declarator.symbol);
            let unique_name = format!("{}.{}", name_str, sym_id.0);
            // The current block is the declaration block, for scope-aware phi
            // placement.
            self.named_local(
                sym_id,
                unique_name,
                typ,
                self.state.current_bb,
                declarator.explicit_align,
            );

            // Track in linearizer's locals map using SymbolId as key
            self.insert_local(declarator.symbol, LocalVarInfo::frame(sym_id, typ));
            if let Some(func) = &mut self.state.current_func {
                func.declared_locals.push(typ);
            }

            // A pointer to a variably-modified array: the extents are the
            // pointee's, and they are what one index step off the pointer
            // has to advance by. C99 6.7.5.2p5 evaluates them where the
            // declaration appears, which is here -- before any initializer.
            //
            // This is the same shape as a variably-modified *parameter*,
            // which is adjusted to exactly this pointer type; see
            // `linearize_function`.
            self.record_pointee_extents(declarator.symbol, declarator.typ, &declarator.vla_sizes);

            if declarator.init.is_none() && !declarator.symbol_attrs.uninitialized {
                self.auto_var_init(sym_id, 0, self.types.byte_size(typ), typ);
            }

            // If there's an initializer, emit Store(s)
            if let Some(init) = &declarator.init {
                self.with_full_expr_temps(|lin| {
                    if let ExprKind::InitList { elements } = &init.kind {
                        // Handle initializer list for arrays and structs
                        // C99 6.7.8p19: uninitialized members must be zero-initialized
                        // Zero the entire aggregate first, then apply explicit initializers
                        let type_kind = lin.types.kind(typ);
                        if matches!(
                            type_kind,
                            TypeKind::Struct | TypeKind::Union | TypeKind::Array | TypeKind::Vector
                        ) {
                            lin.emit_aggregate_zero(sym_id, typ);
                        }
                        lin.linearize_init_list(sym_id, typ, elements);
                    } else if let Some(units) = Self::string_literal_units(&init.kind) {
                        // A string literal initializing an automatic object. An
                        // array gets the code units copied in; a pointer gets the
                        // literal's address.
                        //
                        // All four encodings share this path. `u"..."` and
                        // `U"..."` had no arm at all, so they fell through to the
                        // scalar case below and stored the literal's *address*
                        // into the array's first element.
                        if lin.types.kind(typ) == TypeKind::Array {
                            // Nothing has zeroed this local -- the `InitList` arm
                            // above calls `emit_aggregate_zero` and this one never
                            // did -- so the elements past the literal are
                            // `store_string_units`' to fill.
                            lin.store_string_units(
                                sym_id,
                                0,
                                typ,
                                &init.kind,
                                &units,
                                StringTail::Zero,
                            );
                        } else {
                            // Pointer initialized with a string literal — store the address
                            let val = lin.linearize_expr(init);
                            let init_type = lin.expr_type(init);
                            let converted = lin.emit_convert(val, init_type, typ);
                            let size = lin.types.value_bits(typ);
                            lin.emit(Instruction::store(converted, sym_id, 0, typ, size));
                        }
                    } else if lin.types.is_complex(typ) || lin.types.is_vector(typ) {
                        lin.store_addressed_value_at(sym_id, 0, typ, init);
                    } else {
                        // An aggregate that does not travel by value: the
                        // initializer yields its address, and it is block-copied
                        // -- by nothing at all when it is zero-sized.
                        let type_kind = lin.types.kind(typ);
                        if matches!(type_kind, TypeKind::Struct | TypeKind::Union)
                            && !lin.aggregate_travels_by_value(typ)
                        {
                            let value_addr = lin.linearize_expr(init);
                            let type_size_bytes = lin.types.byte_size(typ);

                            let vol = lin.block_volatility(typ, lin.expr_type(init));
                            lin.emit_block_copy(sym_id, value_addr, type_size_bytes, vol);
                        } else {
                            // Simple scalar initializer, converted as if by
                            // assignment (C17 6.7.9p11).
                            let converted = lin.linearize_converted(init, typ);
                            let size = lin.types.value_bits(typ);
                            lin.emit(Instruction::store(converted, sym_id, 0, typ, size));
                        }
                    }
                });
                // A declaration whose variably-modified type was inferred from
                // its initializer (`__auto_type p = (int (*)[++i])0;` or
                // `__auto_type xx = *({ ... });`) has no declarator `vla_sizes`;
                // inherit the runtime extents recorded while evaluating `init`.
                if declarator.vla_sizes.is_empty() && self.types.total_vm_variable_levels(typ) > 0 {
                    self.inherit_vm_groups(declarator.symbol, typ, init);
                }
            }
            self.register_cleanup(declarator);
        }
    }

    /// Copy variably-modified array extents from `init` onto `symbol`,
    /// adjusting each group's `start_depth` by `init`'s index/dereference
    /// depth and trimming any decayed outer array levels below `min_depth`.
    fn inherit_vm_groups(&mut self, symbol: SymbolId, typ: TypeId, init: &Expr) {
        if !self
            .state
            .locals
            .get(&symbol)
            .is_some_and(|info| info.vm_groups.is_empty())
        {
            return;
        }
        let Some((src_sym, depth)) = init.vm_index_base(self.types, &|sym, d| {
            let Some(groups) = self.vm_groups_of(sym) else {
                return false;
            };
            // Prefer an arm whose recorded groups supply runtime dims for
            // every variable array level of `typ` (e.g. `c ? qi : qv`).
            let mut cur = typ;
            let mut off = 0isize;
            loop {
                match self.types.kind(cur) {
                    TypeKind::Pointer | TypeKind::Function => {
                        let Some(next) = self.types.base_type(cur) else {
                            break;
                        };
                        cur = next;
                        off += 1;
                    }
                    TypeKind::Array => {
                        if self.types.array_extent(cur) == crate::types::ArrayExtent::Variable {
                            let has_sym = Self::vm_dims_at(groups, d + off)
                                .and_then(|(dims, _)| dims.first())
                                .is_some_and(|dim| matches!(dim, super::linearize::VmDim::Sym(_)));
                            if !has_sym {
                                return false;
                            }
                        }
                        let Some(next) = self.types.base_type(cur) else {
                            break;
                        };
                        cur = next;
                        off += 1;
                    }
                    _ => break,
                }
            }
            true
        }) else {
            return;
        };
        let Some(src_groups) = self.vm_groups_of(src_sym) else {
            return;
        };
        // A non-array local (e.g. a pointer inferred from a decayed VLA via
        // `__auto_type p = vla;`) has no array level at depth 0; keeping a
        // decayed level at depth <= 0 would miscompute `(&p) + 1` stride.
        let min_depth = isize::from(self.types.kind(typ) != TypeKind::Array);
        let shifted: Vec<super::linearize::VmArrayGroup> = src_groups
            .iter()
            .filter_map(|g| {
                let new_start = g.start_depth - depth;
                if new_start >= min_depth {
                    Some(super::linearize::VmArrayGroup {
                        start_depth: new_start,
                        dims: g.dims.clone(),
                        elem_type: g.elem_type,
                    })
                } else {
                    let trim = (min_depth - new_start) as usize;
                    (trim < g.dims.len()).then(|| super::linearize::VmArrayGroup {
                        start_depth: min_depth,
                        dims: g.dims[trim..].to_vec(),
                        elem_type: g.elem_type,
                    })
                }
            })
            .collect();
        if let Some(info) = self.state.locals.get_mut(&symbol) {
            info.vm_groups = shifted;
        }
    }

    /// Record the extents of the pointee of `symbol`, a pointer to a VLA of
    /// type `typ` sized by `vla_sizes`, on its local: what one index step off
    /// the pointer has to advance by. Nothing when there are no size
    /// expressions.
    pub(crate) fn record_pointee_extents(
        &mut self,
        symbol: SymbolId,
        typ: TypeId,
        vla_sizes: &[Expr],
    ) {
        if vla_sizes.is_empty() {
            return;
        }
        let name = self.symbol_name(symbol);
        let groups = self.record_vm_groups(typ, vla_sizes, &name);
        if !groups.is_empty() {
            if let Some(info) = self.state.locals.get_mut(&symbol) {
                info.vm_groups = groups;
            }
        }
    }

    /// Evaluate the size expressions of a type-name's value
    /// ([`ExprKind::VmTypeName`]) and record its extents under `symbol`, as
    /// a declared pointer's are recorded under its name.
    ///
    /// The entry holds extents and nothing else -- no identifier names
    /// `symbol`, so no slot is ever read through it.
    pub(crate) fn record_type_name_extents(
        &mut self,
        symbol: SymbolId,
        typ: TypeId,
        dims: &[Expr],
    ) {
        self.insert_local(symbol, LocalVarInfo::new(LocalBinding::ExtentsOnly, typ));
        self.record_pointee_extents(symbol, typ, dims);
    }

    /// Linearize a VLA (Variable Length Array) declaration
    ///
    /// VLAs are allocated on the stack at runtime using Alloca.
    /// The size is computed as: product of all dimension sizes * sizeof(element_type)
    ///
    /// Unlike regular arrays where the symbol is the address of stack memory,
    /// for VLAs we store the Alloca result (pointer) and then access it through
    /// a pointer load. We create a pointer variable to hold the VLA address.
    ///
    /// We also create hidden local variables to store the dimension sizes
    /// so that sizeof(vla) can be computed at runtime.
    pub(crate) fn linearize_vla_decl(&mut self, declarator: &crate::parse::ast::InitDeclarator) {
        let typ = declarator.typ;
        let ulong_type = self.types.ulong_id;

        // Walk every array level, pairing the run-time size expressions with
        // the levels that actually need one -- a level with a constant extent
        // takes none, so `int a[n][4][m]` consumes `n` then `m`. The element
        // type is the innermost non-array type, which makes one uniform
        // product of extents serve both the total element count and any row
        // size computed later.
        let decl_name = self.symbol_name(declarator.symbol);
        let groups = self.record_vm_groups(typ, &declarator.vla_sizes, &decl_name);
        let (dims, elem_type) = groups
            .first()
            .filter(|g| g.start_depth == 0)
            .map(|g| (g.dims.as_slice(), g.elem_type))
            .unwrap_or((&[], self.types.int_id));

        let elem_size = self.types.byte_size(elem_type).to_i64();

        // Total element count is the product of every extent. An array
        // declarator always has at least one level, so the empty product this
        // falls back on is unreachable -- but a compiler that answers "one
        // element" beats one that panics.
        let num_elements = self
            .vm_extent_product(dims)
            .unwrap_or_else(|| self.emit_const(1, ulong_type));

        // Create a hidden local variable to store the total number of elements
        // This is needed for sizeof(vla) to work at runtime
        let size_sym_id = self.alloc_pseudo();
        let vla_name = self.symbol_name(declarator.symbol);
        let size_var_name = format!("__vla_size_{}.{}", vla_name, size_sym_id.0);
        self.synthetic_local(
            size_sym_id,
            size_var_name,
            ulong_type,
            self.state.current_bb,
            None,
        );

        // Store num_elements into the hidden size variable
        let ulong_bits = self.types.value_bits(ulong_type);
        let store_size_insn =
            Instruction::store(num_elements, size_sym_id, 0, ulong_type, ulong_bits);
        self.emit(store_size_insn);

        // Compute total size in bytes: num_elements * sizeof(element)
        let elem_size_const = self.emit_const(elem_size as i128, self.types.long_id);
        let total_size = self.alloc_pseudo();
        let mul_insn = Instruction::new(Opcode::Mul)
            .with_target(total_size)
            .with_src(num_elements)
            .with_src(elem_size_const)
            .with_size(ulong_bits)
            .with_type(ulong_type);
        self.emit(mul_insn);

        // Capture the stack pointer before this array is allocated, so
        // whatever later leaves the array's scope can put it back. One mark
        // per declaration rather than per block: a label between two VLAs
        // must release only the one that follows it.
        self.push_vla_mark();

        // Emit Alloca instruction to allocate stack space aligned to the
        // larger of the element type's alignment, the VLA type's alignment,
        // and any explicit `_Alignas` / `__attribute__((aligned))`.
        let vla_align = self
            .types
            .align(typ)
            .bytes()
            .max(self.types.align(elem_type).bytes())
            .max(u64::from(declarator.explicit_align.unwrap_or(0)));
        let alloca_result = self.alloc_pseudo();
        let alloca_insn = Instruction::new(Opcode::Alloca)
            .with_target(alloca_result)
            .with_src(total_size)
            .with_type_and_size(self.types.void_ptr_id, self.ptr_bits())
            .with_alloca_align(vla_align);
        self.emit(alloca_insn);
        if !declarator.symbol_attrs.uninitialized {
            self.auto_var_init_vla(alloca_result, total_size);
        }

        // Create a symbol pseudo for the VLA pointer variable
        // This symbol stores the pointer to the VLA memory (like a pointer variable)
        let sym_id = self.alloc_pseudo();
        let sym_name = self.symbol_name(declarator.symbol);
        let unique_name = format!("{}.{}", sym_name, sym_id.0);

        // Create a pointer type for the VLA (pointer to element type)
        let ptr_type = self.types.pointer_to_or_void(elem_type);

        // Register as a pointer variable, not as the array type. The VLA's
        // explicit alignment applies to the allocated elements above, not to
        // the hidden pointer slot holding their address.
        self.named_local(sym_id, unique_name, ptr_type, self.state.current_bb, None);

        // Store the Alloca result (pointer) into the VLA symbol
        let store_insn = Instruction::store(alloca_result, sym_id, 0, ptr_type, self.ptr_bits());
        self.emit(store_insn);

        // Track in linearizer's locals map with pointer type and VLA size info
        // This makes arr[i] behave like ptr[i] - load ptr, then offset
        self.insert_local(
            declarator.symbol,
            LocalVarInfo {
                vla_size_sym: Some(size_sym_id),
                vla_elem_type: Some(elem_type),
                vm_groups: groups,
                ..LocalVarInfo::new(
                    LocalBinding::Frame {
                        sym: sym_id,
                        // The slot holds the `alloca` result, not the elements.
                        storage: Storage::Indirect(ptr_type),
                    },
                    ptr_type,
                )
            },
        );
    }

    /// Linearize a static local variable declaration
    ///
    /// Static locals have static storage duration but no linkage.
    /// They are implemented as globals with unique names like `funcname.varname.N`.
    /// Initialization happens once at program start (compile-time).
    pub(crate) fn linearize_static_local(
        &mut self,
        declarator: &crate::parse::ast::InitDeclarator,
    ) {
        // A later `target_clones` version shares the object the first one
        // defined: one static, whichever version runs.
        let shared = self
            .clone_statics
            .as_ref()
            .and_then(|statics| statics.get(&declarator.symbol))
            .cloned();
        if let Some(global) = shared {
            self.insert_local(
                declarator.symbol,
                LocalVarInfo::new(LocalBinding::Static { global }, declarator.typ),
            );
            self.record_pointee_extents(declarator.symbol, declarator.typ, &declarator.vla_sizes);
            return;
        }
        let name_str = self.symbol_name(declarator.symbol);

        // C99 6.7.4p3: an inline definition shall not define a modifiable
        // object with static storage duration. gcc only warns, in its own
        // words -- an error under `-pedantic-errors`.
        if self.state.current_func_is_inline_definition {
            let is_const = self
                .types
                .modifiers(declarator.typ)
                .contains(TypeModifiers::CONST);
            if !is_const {
                if let Some(pos) = self.state.current_pos {
                    crate::diag::pedwarn_default_args(
                        pos,
                        "'{0}' is static but declared in inline function '{1}' which is not static",
                        &[name_str.as_str(), self.state.current_func_name.as_str()],
                    );
                }
            }
        }

        // Generate unique global name: funcname.varname.counter
        let global_name = format!(
            "{}.{}.{}",
            self.state.current_func_name, name_str, self.static_local_counter
        );
        self.static_local_counter += 1;
        if let Some(func) = &mut self.state.current_func {
            func.static_locals.push(global_name.clone());
        }
        if let Some(statics) = &mut self.clone_statics {
            statics.insert(declarator.symbol, global_name.clone());
        }

        // The name is bound in this scope like any local, so an inner
        // declaration shadows it and leaving the scope ends it.
        self.insert_local(
            declarator.symbol,
            LocalVarInfo::new(
                LocalBinding::Static {
                    global: global_name.clone(),
                },
                declarator.typ,
            ),
        );

        // A static pointer to a VLA -- the one variably modified type static
        // storage allows (C17 6.7.6.2p2) -- still steps by its pointee's
        // extents, evaluated each time the declaration is reached.
        self.record_pointee_extents(declarator.symbol, declarator.typ, &declarator.vla_sizes);

        // Determine initializer (static locals are initialized at compile time)
        let init = declarator.init.as_ref().map_or(Initializer::None, |e| {
            self.ast_init_to_ir(e, declarator.typ)
        });

        // Add as a global - static locals always have internal linkage
        // Const at the object level for section selection (see linearize_init.rs)
        let is_const = super::linearize_init::is_const_object_type(self.types, declarator.typ);
        // Thread-local storage is the declaration's storage class, not
        // anything about the type: a structure's type is its tag's and never
        // carries one, so asking the type made `static _Thread_local struct S
        // s;` one object shared by every thread.
        let storage = GlobalStorage {
            // Static locals always have internal linkage.
            is_static: true,
            is_const,
            is_thread_local: declarator
                .storage_class
                .contains(crate::types::StorageClass::THREAD_LOCAL),
            is_tentative: false,
        };
        self.module.define_global(
            self.types,
            &global_name,
            declarator.typ,
            init,
            declarator.explicit_align,
            storage,
        );
        // Its `section`, `used` and the rest are the object's, exactly as
        // at file scope: Linux puts its `__dyndbg` descriptors and
        // `.data.once` flags in named sections from inside functions.
        if declarator.symbol_attrs.section.is_some() {
            let shown = self
                .str(self.symbols.get(declarator.symbol).name)
                .to_string();
            self.record_section_definition(&global_name, declarator.pos, shown);
        }
        self.module
            .set_symbol_attrs(&global_name, declarator.symbol_attrs.clone());
    }

    /// Linearize an initializer list for arrays or structs
    pub(crate) fn linearize_init_list(
        &mut self,
        base_sym: PseudoId,
        typ: TypeId,
        elements: &[InitElement],
    ) {
        self.linearize_init_list_at_offset(base_sym, 0, typ, elements);
    }

    /// Linearize an initializer list at a given base offset
    pub(crate) fn linearize_init_list_at_offset(
        &mut self,
        base_sym: PseudoId,
        base_offset: i64,
        typ: TypeId,
        elements: &[InitElement],
    ) {
        // A vector initialized by one vector value -- `v4si arr[2] = {a, b}`
        // reaches here once per element -- takes it whole, as a struct does
        // a struct value; read as a list, it was the first lane.
        if let [only] = elements {
            let whole = only.designators.is_empty()
                && self.types.is_vector(typ)
                && only.value.typ.is_some_and(|t| self.types.is_vector(t));
            if whole {
                self.store_addressed_value_at(base_sym, base_offset, typ, &only.value);
                return;
            }
        }
        match self.types.kind(typ) {
            TypeKind::Array | TypeKind::Vector => {
                // `qualified_with` already puts an array's qualifiers on its
                // element type (C17 6.7.3p10), so the element is the subobject.
                let elem_type = self.types.base_type(typ).unwrap_or(self.types.int_id);

                // `char b[] = {"hi"}` initializes *this* array with the
                // string (C17 6.7.9p14). Read as an ordinary element list it
                // was one element, so nothing was copied in. The nested form,
                // `char names[3][4] = {"Sun", "Mon"}`, was already handled
                // below; only the outermost level was missing.
                if self.types.kind(typ) == TypeKind::Array && self.types.is_integer(elem_type) {
                    if let [only] = elements {
                        if only.designators.is_empty() {
                            if let Some(units) = Self::string_literal_units(&only.value.kind) {
                                // Every initializer list is preceded by a
                                // whole-object zero, so the tail is done.
                                self.store_string_units(
                                    base_sym,
                                    base_offset,
                                    typ,
                                    &only.value.kind,
                                    &units,
                                    StringTail::AlreadyZero,
                                );
                                return;
                            }
                        }
                    }
                }

                let elem_size = self.types.byte_size(elem_type).to_usize();
                let elem_is_aggregate = matches!(
                    self.types.kind(elem_type),
                    TypeKind::Array | TypeKind::Vector | TypeKind::Struct | TypeKind::Union
                );

                let groups = self.group_array_init_elements(elements, typ);
                for element_index in groups.indices {
                    let Some(list) = groups.element_lists.get(&element_index) else {
                        continue;
                    };
                    let offset = base_offset + element_index * elem_size as i64;
                    // A string literal initializing an array element --
                    // `char arr[3][4] = {"Sun", "Mon", "Tue"}` -- is inline
                    // data, not one element. Recursing into it would treat the
                    // literal as the pointer it decays to everywhere else.
                    //
                    // Shared with the other three string-store paths rather
                    // than counted a third way here. Written out, this loop
                    // recognized all four literal kinds and then handled only
                    // `StringLit`, dropping a wide element and leaving it
                    // zero; stepped the destination by raw *bytes* where a
                    // wide element is 2 or 4 bytes wide; and had no capacity
                    // clamp at all, so `char s[1][3] = {"hello"}` stored five
                    // bytes into a three-byte object -- two of them past the
                    // whole local, not merely into the next row.
                    // Only treat `elem_type` itself as the string destination
                    // when it is a 1-D character/integer array (not e.g.
                    // `char[2][3]`, where `"abc"` is a brace-elided
                    // initializer for `elem_type[0]` and must recurse).
                    let string_element = (list.len() == 1
                        && list[0].designators.is_empty()
                        && self.types.kind(elem_type) == TypeKind::Array
                        && self
                            .types
                            .base_type(elem_type)
                            .is_some_and(|e| self.types.is_integer(e)))
                    .then(|| Self::string_literal_units(&list[0].value.kind))
                    .flatten();
                    if let Some(units) = string_element {
                        self.store_string_units(
                            base_sym,
                            offset,
                            elem_type,
                            &list[0].value.kind,
                            &units,
                            StringTail::AlreadyZero,
                        );
                        continue;
                    }
                    if elem_is_aggregate {
                        self.linearize_init_list_at_offset(base_sym, offset, elem_type, list);
                        continue;
                    }
                    let Some(last) = list.last() else {
                        continue;
                    };
                    if self.types.is_complex(elem_type) || self.types.is_vector(elem_type) {
                        // A complex element is two halves, and a vector one
                        // its lanes, not the scalar the store below assumes.
                        // `elem_is_aggregate` is false for them, so they
                        // reach here.
                        self.store_addressed_value_at(base_sym, offset, elem_type, &last.value);
                        continue;
                    }
                    let converted = self.linearize_converted(&last.value, elem_type);
                    let elem_size = self.types.value_bits(elem_type);
                    self.emit(Instruction::store(
                        converted, base_sym, offset, elem_type, elem_size,
                    ));
                }
            }
            TypeKind::Struct | TypeKind::Union => {
                // If the initializer is a single expression of the same struct
                // type (e.g., `Py_complex in[1] = {a}` where `a` is Py_complex),
                // do a block copy instead of field-by-field initialization.
                if elements.len() == 1
                    && elements[0].designators.is_empty()
                    && elements[0].value.typ.is_some()
                {
                    let expr_type = self.expr_type(&elements[0].value);
                    let expr_kind = self.types.kind(expr_type);
                    if (expr_kind == TypeKind::Struct || expr_kind == TypeKind::Union)
                        && self.types.byte_size(expr_type) == self.types.byte_size(typ)
                    {
                        let src_addr = self.linearize_lvalue(&elements[0].value);
                        let target_size_bytes = self.types.byte_size(typ);
                        let vol = self.block_volatility(typ, expr_type);
                        self.emit_block_copy_at_offset(
                            base_sym,
                            base_offset,
                            src_addr,
                            target_size_bytes,
                            vol,
                        );
                        return;
                    }
                }

                // What every member inherits from the object.
                let object_quals = self.types.qualifiers(typ);
                if let Some(composite) = self.types.composite(typ) {
                    let members: Vec<_> = composite.members.clone();
                    let is_union = self.types.kind(typ) == TypeKind::Union;

                    let mut visits =
                        self.walk_struct_init_fields(typ, &members, is_union, elements);
                    self.admit_fam_visits(&mut visits, &members, InitStorage::Automatic);

                    // C17 6.7.9p19 resolves two initializers for overlapping
                    // storage by subobject. Storing them in list order is
                    // enough only where the later store covers every byte it
                    // supersedes; where it does not, the bytes it leaves have
                    // to be cleared first. See [`WrittenInit`].
                    let mut written: Vec<WrittenInit> = Vec::new();

                    for visit in visits {
                        let held = self.held_union_members(visit.typ, &visit.kind, visit.offset);
                        if let Some(reset) = self.init_override_reset(&mut written, &visit, held) {
                            let access = Access::of(self.types, typ);
                            self.emit_block_zero(
                                base_sym,
                                base_offset + reset.start as i64,
                                ByteSize::from_usize(reset.end - reset.start),
                                access,
                            );
                        }

                        let offset = base_offset + visit.offset as i64;
                        let field_type = visit.typ;
                        // Placed in the object being initialized, not in the
                        // aggregate the visit walked.
                        let bitfield = visit.bitfield.map(|bf| crate::types::Bitfield {
                            offset: ByteSize::new(offset as u64),
                            ..bf
                        });
                        // The member as a subobject of this object: a store
                        // into a `volatile` object is a volatile access even
                        // where the member was not declared so.
                        let inherits_volatile =
                            (object_quals | visit.quals).contains(TypeModifiers::VOLATILE);
                        let outer_volatile_object = self.state.volatile_init_object;
                        if inherits_volatile {
                            self.state.volatile_init_object = Some(base_sym);
                        }

                        match visit.kind {
                            StructFieldVisitKind::BraceElision(sub_elements) => {
                                self.linearize_init_list_at_offset(
                                    base_sym,
                                    offset,
                                    field_type,
                                    &sub_elements,
                                );
                            }
                            StructFieldVisitKind::Expr(expr) => {
                                if let Some(bf) = bitfield {
                                    // C17 6.7.9p11 initializes a member by
                                    // converting to the *member's* type, not the
                                    // storage unit's: for `_Bool` that is the
                                    // conversion normalizing to 0/1 (6.3.1.2), so
                                    // `struct { _Bool f:1; } v = {2};` stores 1.
                                    let member_val = self.linearize_converted_into(
                                        &expr,
                                        field_type,
                                        Some(bf.bit_width),
                                    );
                                    self.emit_bitfield_store(base_sym, bf, member_val, field_type);
                                } else {
                                    self.linearize_struct_field_init(
                                        base_sym, offset, field_type, &expr,
                                    );
                                }
                            }
                        }
                        self.state.volatile_init_object = outer_volatile_object;
                    }
                }
            }
            _ => {
                if let Some(element) = elements.first() {
                    // Unwrap any residual nested scalar braces defensively.
                    let mut val_expr = &*element.value;
                    while let ExprKind::InitList { elements: inner } = &val_expr.kind {
                        let Some(first) = inner.first() else {
                            return;
                        };
                        val_expr = &first.value;
                    }
                    // `double _Complex z = {1.0};` lands here rather than on
                    // the complex arm of `linearize_local_decl`, because the
                    // braces make it an initializer list first.
                    if self.types.is_complex(typ) || self.types.is_vector(typ) {
                        self.store_addressed_value_at(base_sym, base_offset, typ, val_expr);
                        return;
                    }
                    let converted = self.linearize_converted(val_expr, typ);
                    let typ_size = self.types.value_bits(typ);
                    self.emit(Instruction::store(
                        converted,
                        base_sym,
                        base_offset,
                        typ,
                        typ_size,
                    ));
                }
            }
        }
    }

    /// Record that `visit` is about to be stored, and answer which bytes of
    /// the object must be cleared first for C17 6.7.9p19 to hold.
    ///
    /// Nothing at all, for the usual case where the entry overlaps none of
    /// those already stored. Otherwise the entry's own bytes -- so that the
    /// part of the subobject it does not fill reads as zero rather than as
    /// the initializer it replaces -- together with the bytes of any earlier
    /// entry it invalidates: all of one it wholly contains, all of one it is
    /// not a subobject of, and, where it reaches an earlier entry's bytes only
    /// by naming a member of a union inside it, that union's bytes.
    ///
    /// A bit-field is stored by reading its carrier and writing it back, so
    /// its own bytes are not storage it owns and clearing them would blank the
    /// members sharing the carrier. It therefore never clears its own span --
    /// only what an earlier entry it supersedes requires, which is how a
    /// bit-field naming a second member of a union still resets it.
    fn init_override_reset(
        &self,
        written: &mut Vec<WrittenInit>,
        visit: &StructFieldVisit,
        held: UnionMembers,
    ) -> Option<std::ops::Range<usize>> {
        if visit.field_size == 0 {
            return None;
        }
        let bits = visit.bitfield.map(|bf| bf.bit_offset);
        let span = match visit.bitfield {
            // Only the bytes the field's own bits reach; its access span is
            // wider and covers bytes other members own.
            Some(bf) => {
                let r = bf.own_bytes();
                (r.start as usize)..(r.end as usize)
            }
            None => visit.offset..visit.offset + visit.field_size,
        };
        let mut reset: Option<std::ops::Range<usize>> = None;

        for entry in written.iter() {
            if entry.live.start >= span.end || span.start >= entry.live.end {
                // Disjoint byte spans for different members of the same union
                // still supersede each other (`LINB-1`).
                if entry.held.conflicts_with(&visit.unions)
                    || entry.named.conflicts_with(&visit.unions)
                {
                    widen_reset(&mut reset, entry.live.clone());
                }
                continue;
            }
            // Two bit-fields are different objects even when they share a
            // carrier byte, and the same one written twice needs no clearing:
            // the second store reads the carrier back and replaces its bits.
            if bits.is_some() && entry.bits.is_some() {
                continue;
            }
            if bits.is_none() {
                widen_reset(&mut reset, span.clone());

                // Wholly superseded: the entry's own bytes are all inside the
                // ones being cleared and rewritten.
                if span.start <= entry.live.start && entry.live.end <= span.end {
                    continue;
                }
            }

            let entry_end = entry.origin + self.types.byte_size(entry.typ).to_usize();
            let inner = span
                .start
                .checked_sub(entry.origin)
                .filter(|_| span.end <= entry_end);
            let unions = UnionFold::new(&entry.held, &visit.unions, entry.origin);
            let place = match inner {
                None => SubobjectPlace::NotASubobject,
                Some(inner) if bits.is_some() => {
                    self.classify_bitfield_carrier(entry.typ, inner, span.end - span.start, unions)
                }
                Some(inner) => self.classify_subobject(entry.typ, inner, visit.field_size, unions),
            };
            match place {
                // A member of the earlier entry's object: the rest of that
                // object is a different subobject and stands.
                SubobjectPlace::Member => {}
                SubobjectPlace::ThroughUnion { offset, size } => {
                    widen_reset(
                        &mut reset,
                        entry.origin + offset..entry.origin + offset + size,
                    );
                }
                // The carrier the earlier entry wrote is shared: the bits this
                // one names are replaced in place and its neighbours' stand.
                SubobjectPlace::BitfieldCarrier { .. } => {}
                SubobjectPlace::NotASubobject => {
                    widen_reset(&mut reset, entry.live.clone());
                }
            }
        }

        if let Some((from, to)) = reset.as_ref().map(|range| (range.start, range.end)) {
            // Whatever the fill covers is gone; the bytes an entry keeps on
            // either side of it are still its own.
            *written = written
                .drain(..)
                .flat_map(|entry| {
                    let (origin, typ, held, named, bits) =
                        (entry.origin, entry.typ, entry.held, entry.named, entry.bits);
                    [
                        entry.live.start..entry.live.end.min(from),
                        entry.live.start.max(to)..entry.live.end,
                    ]
                    .into_iter()
                    .filter(|live| live.start < live.end)
                    .map(move |live| WrittenInit {
                        live,
                        origin,
                        typ,
                        held: held.clone(),
                        named: named.clone(),
                        bits,
                    })
                })
                .collect();
        }

        written.push(WrittenInit {
            live: span,
            origin: visit.offset,
            typ: visit.typ,
            held,
            named: visit.unions.clone(),
            bits,
        });
        reset
    }

    /// Store a complex value into `base_sym` at `offset`, as two halves, or
    /// a GNU vector value, as its bytes.
    ///
    /// Both live in memory and travel by *address*, so storing one the way a
    /// scalar member is stored would write the address instead of the value.
    ///
    /// The initializer's base precision need not match the object's -- and
    /// usually does not, because `I` is `__builtin_complex(0.0, 1.0)`, a
    /// *double* complex, so `float _Complex f = 2.0f + 3.0f*I;` is a
    /// conversion, and so is a real initializer. Both are converted by
    /// [`Self::linearize_converted`] before the halves are copied.
    pub(crate) fn store_addressed_value_at(
        &mut self,
        base_sym: PseudoId,
        offset: i64,
        typ: TypeId,
        init: &Expr,
    ) {
        if self.types.is_vector(typ) {
            let value_addr = self.vector_addr(init);
            let bytes = self.types.byte_size(typ);
            let vol = self.block_volatility(typ, self.expr_type(init));
            self.emit_block_copy_at_offset(base_sym, offset, value_addr, bytes, vol);
            return;
        }
        let value_addr = self.linearize_converted(init, typ);
        self.copy_complex(base_sym, offset, value_addr, typ);
    }

    pub(crate) fn linearize_struct_field_init(
        &mut self,
        base_sym: PseudoId,
        offset: i64,
        field_type: TypeId,
        value: &Expr,
    ) {
        if let ExprKind::InitList {
            elements: nested_elems,
        } = &value.kind
        {
            self.linearize_init_list_at_offset(base_sym, offset, field_type, nested_elems);
        } else if matches!(
            &value.kind,
            ExprKind::StringLit(_)
                | ExprKind::WideStringLit(_)
                | ExprKind::Utf16StringLit(_)
                | ExprKind::Utf32StringLit(_)
        ) {
            if self.types.kind(field_type) == TypeKind::Array {
                // One `char` per C byte, so the units are the scalar values --
                // `bytes()` gives Rust's UTF-8 encoding of them, which for
                // anything at or above 0x80 is one byte too many *and*
                // disagrees with the null terminator, placed by counting
                // `chars`. `struct { char t[4]; int g; }` initialized with
                // "\xc2\x80" wrote c3 82 00 80 where gcc writes c2 80 00 00.
                //
                // Shared with the two other string-store paths rather than
                // counted a third way here.
                if let Some(units) = Self::string_literal_units(&value.kind) {
                    // Reached only from an initializer list, which the caller
                    // zeroed whole before walking it.
                    self.store_string_units(
                        base_sym,
                        offset,
                        field_type,
                        &value.kind,
                        &units,
                        StringTail::AlreadyZero,
                    );
                }
            } else {
                let converted = self.linearize_converted(value, field_type);
                let size = self.types.value_bits(field_type);
                self.emit(Instruction::store(
                    converted, base_sym, offset, field_type, size,
                ));
            }
        } else if self.types.is_complex(field_type) || self.types.is_vector(field_type) {
            self.store_addressed_value_at(base_sym, offset, field_type, value);
        } else if self.types.checked_value_bits(field_type).is_none() {
            // A member too large for a value width -- past 512 MiB -- is
            // copied by its byte size from where the value lives, as an
            // aggregate is everywhere else; a store's width would not hold
            // it.
            let src_addr = self.linearize_converted(value, field_type);
            let bytes = self.types.byte_size(field_type);
            let vol = self.block_volatility(field_type, self.expr_type(value));
            self.emit_block_copy_at_offset(base_sym, offset, src_addr, bytes, vol);
        } else {
            let (actual_type, actual_size) = if self.types.kind(field_type) == TypeKind::Array {
                let elem_type = self.types.base_type(field_type).unwrap_or(field_type);
                (elem_type, self.types.value_bits(elem_type))
            } else {
                (field_type, self.types.value_bits(field_type))
            };
            let converted = self.linearize_converted(value, actual_type);
            self.emit(Instruction::store(
                converted,
                base_sym,
                offset,
                actual_type,
                actual_size,
            ));
        }
    }

    pub(crate) fn linearize_if(&mut self, cond: &Expr, then_stmt: &Stmt, else_stmt: Option<&Stmt>) {
        let cond_val = self.with_full_expr_temps(|lin| lin.controlling_value(cond));

        let then_bb = self.alloc_bb();
        let else_bb = self.alloc_bb();
        let merge_bb = self.alloc_bb();

        let false_bb = if else_stmt.is_some() {
            else_bb
        } else {
            merge_bb
        };
        // Block creation order is emission order. Keep evaluation and
        // edge identities intact, but place the likely successor first.
        if cond.unlikely {
            self.get_or_create_bb(false_bb);
        }
        self.branch_on(cond_val, then_bb, false_bb);

        // Then block
        self.switch_bb(then_bb);
        self.linearize_stmt(then_stmt);
        self.link_to_merge_if_needed(merge_bb);

        // Else block
        if let Some(else_s) = else_stmt {
            self.switch_bb(else_bb);
            self.linearize_stmt(else_s);
            self.link_to_merge_if_needed(merge_bb);
        }

        // Merge block
        self.switch_bb(merge_bb);
    }

    pub(crate) fn linearize_while(&mut self, cond: &Expr, body: &Stmt) {
        let cond_bb = self.alloc_bb();
        let body_bb = self.alloc_bb();
        let exit_bb = self.alloc_bb();

        // Jump to condition
        if let Some(current) = self.state.current_bb {
            if !self.is_terminated() {
                self.emit(Instruction::br(cond_bb));
                self.link_bb(current, cond_bb);
            }
        }

        // Condition block
        self.switch_bb(cond_bb);
        // From the block the condition ended in, which short-circuit
        // operators can make a different one from cond_bb.
        self.branch_on_condition(cond, body_bb, exit_bb);

        // Body block
        self.state.break_targets.push(exit_bb);
        self.state.continue_targets.push(cond_bb);

        self.switch_bb(body_bb);
        self.linearize_stmt(body);
        if !self.is_terminated() {
            // After linearizing body, current_bb may be different from body_bb
            // (e.g., if body contains nested loops). Link the CURRENT block to cond_bb.
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(cond_bb));
                self.link_bb(current, cond_bb);
            }
        }

        self.state.break_targets.pop();
        self.state.continue_targets.pop();

        // Exit block
        self.switch_bb(exit_bb);
    }

    pub(crate) fn linearize_do_while(&mut self, body: &Stmt, cond: &Expr) {
        let body_bb = self.alloc_bb();
        let cond_bb = self.alloc_bb();
        let exit_bb = self.alloc_bb();

        // Jump to body
        if let Some(current) = self.state.current_bb {
            if !self.is_terminated() {
                self.emit(Instruction::br(body_bb));
                self.link_bb(current, body_bb);
            }
        }

        // Body block
        self.state.break_targets.push(exit_bb);
        self.state.continue_targets.push(cond_bb);

        self.switch_bb(body_bb);
        self.linearize_stmt(body);
        if !self.is_terminated() {
            // After linearizing body, current_bb may be different from body_bb
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(cond_bb));
                self.link_bb(current, cond_bb);
            }
        }

        self.state.break_targets.pop();
        self.state.continue_targets.pop();

        // Condition block
        self.switch_bb(cond_bb);
        // From the block the condition ended in, which short-circuit
        // operators can make a different one from cond_bb.
        self.branch_on_condition(cond, body_bb, exit_bb);

        // Exit block
        self.switch_bb(exit_bb);
    }

    /// Lower everything a `for` loop needs before its body: the init clause,
    /// the four blocks, the condition and the jump targets. Leaves the body
    /// block current, for the caller to lower the body into.
    ///
    /// The returned [`OpenFor`] goes back to [`Self::close_for`].
    fn open_for(&mut self, init: Option<&ForInit>, cond: Option<&Expr>) -> OpenFor {
        // C99 for-loop declarations (e.g., for (int i = 0; ...)) are scoped
        // to the loop -- and so is a VLA declared there, which the scope
        // releases at `exit_bb`. That is the right place for it: `break` and
        // `continue` both land inside this scope, so neither may release it.
        let scope = self.push_scope();

        // Init
        if let Some(init) = init {
            match init {
                ForInit::Declaration(decl) => self.linearize_local_decl(decl),
                ForInit::Expression(expr) => {
                    self.with_full_expr_temps(|lin| {
                        lin.linearize_expr(expr);
                    });
                }
            }
        }

        let cond_bb = self.alloc_bb();
        let body_bb = self.alloc_bb();
        let post_bb = self.alloc_bb();
        let exit_bb = self.alloc_bb();

        // Jump to condition
        if let Some(current) = self.state.current_bb {
            if !self.is_terminated() {
                self.emit(Instruction::br(cond_bb));
                self.link_bb(current, cond_bb);
            }
        }

        // Condition block
        self.switch_bb(cond_bb);
        if let Some(cond_expr) = cond {
            // From the block the condition ended in, which short-circuit
            // operators can make a different one from cond_bb.
            self.branch_on_condition(cond_expr, body_bb, exit_bb);
        } else {
            // No condition = always true
            self.emit(Instruction::br(body_bb));
            self.link_bb(cond_bb, body_bb);
            // No link to exit_bb since we always enter the body
        }

        // Body block
        self.state.break_targets.push(exit_bb);
        self.state.continue_targets.push(post_bb);
        self.switch_bb(body_bb);

        OpenFor {
            scope,
            cond_bb,
            post_bb,
            exit_bb,
        }
    }

    /// Close the loop [`Self::open_for`] opened, once its body is lowered:
    /// the back edge through the post-expression, then the exit block, then
    /// the loop's scope.
    fn close_for(&mut self, open: OpenFor, post: Option<&Expr>) {
        let OpenFor {
            scope,
            cond_bb,
            post_bb,
            exit_bb,
        } = open;

        if !self.is_terminated() {
            // After linearizing body, current_bb may be different from body_bb
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(post_bb));
                self.link_bb(current, post_bb);
            }
        }

        self.state.break_targets.pop();
        self.state.continue_targets.pop();

        // Post block
        self.switch_bb(post_bb);
        if let Some(post_expr) = post {
            self.with_full_expr_temps(|lin| {
                lin.linearize_expr(post_expr);
            });
        }
        // From the block the post-expression ended in, which `&&`, `||` and
        // `?:` can make a different one from post_bb. Linking the back edge
        // from post_bb itself recorded an edge out of a block that no longer
        // holds the branch, and left the merge block that does hold it with an
        // unrecorded successor -- the loop then never terminated.
        if let Some(current) = self.state.current_bb {
            self.emit(Instruction::br(cond_bb));
            self.link_bb(current, cond_bb);
        }

        // Exit block
        self.switch_bb(exit_bb);

        // Drop the for-loop-scoped declarations and release their storage.
        self.pop_scope(scope);
    }

    pub(crate) fn linearize_for(
        &mut self,
        init: Option<&ForInit>,
        cond: Option<&Expr>,
        post: Option<&Expr>,
        body: &Stmt,
    ) {
        let open = self.open_for(init, cond);
        self.linearize_stmt(body);
        self.close_for(open, post);
    }

    pub(crate) fn linearize_switch(&mut self, expr: &Expr, body: &Stmt) {
        // Linearize the switch expression (non-integer controlling expressions
        // were already diagnosed by `parse::stmt_check`).
        let expr_type = self.expr_type(expr);
        // C17 6.8.4.2p5: the integer promotions are performed on the
        // controlling expression, and each case constant is converted to the
        // *promoted* type. Comparing at the operand's own narrow width made a
        // label collide with a value it does not equal: `switch ((signed
        // char) -1)` matched `case 255:`, because both are 0xFF in eight bits,
        // where the promoted comparison is -1 against 255.
        let cmp_type = self.types.integer_promote(expr_type);
        let switch_val = self.with_full_expr_temps(|lin| {
            let val = lin.linearize_expr(expr);
            lin.emit_convert(val, expr_type, cmp_type)
        });
        let size = self.types.value_bits(cmp_type);

        let exit_bb = self.alloc_bb();

        // Push exit block for break handling
        self.state.break_targets.push(exit_bb);

        // Collect case labels and create basic blocks for each. C17 6.8.4.2p5
        // converts every label to `cmp_type`, and `conv` is that conversion:
        // the collector applies it, and the body's lowering below reaches the
        // labels back through the same value, so the two cannot drift apart.
        let conv = CaseConv::of(self.types, cmp_type);
        let (case_values, has_default) = self.collect_switch_cases(body, conv);
        let case_bbs: Vec<BasicBlockId> = case_values
            .ranges()
            .iter()
            .map(|_| self.alloc_bb())
            .collect();
        let default_bb = if has_default {
            Some(self.alloc_bb())
        } else {
            None
        };

        // Default goes to default_bb if present, otherwise exit_bb
        let default_target = default_bb.unwrap_or(exit_bb);

        if let Some(selector) = self.eval_const_expr(expr) {
            // A constant selector takes one edge, as a constant condition does
            // (`branch_on`): the labels it does not select are reached only by
            // falling into them, and a block nothing reaches is not emitted.
            // Selector and labels are both converted to the promoted type, and
            // the range test runs in that type's signedness -- a plain signed
            // `i128` comparison answered differently from the runtime lowering
            // of the very same switch.
            let selector = conv.convert(selector);
            let target = case_values
                .ranges()
                .iter()
                .position(|&(lo, hi)| conv.contains(lo, hi, selector))
                .map_or(default_target, |idx| case_bbs[idx]);
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(target));
                self.link_bb(current, target);
            }
        } else if size > Bits::new(64) {
            // The `Switch` instruction carries its labels as `i64` and both
            // backends compare in one general register, so a controlling
            // expression wider than that had its high half ignored:
            // `switch ((__int128)1 << 64)` matched `case 0:`. A wide switch
            // is lowered to explicit comparisons instead, which go through
            // the ordinary 128-bit compare path and are right at any width.
            self.emit_wide_switch(
                switch_val,
                cmp_type,
                conv,
                case_values.ranges(),
                &case_bbs,
                default_target,
            );
        } else {
            // Build switch instruction with case -> block mapping. The labels
            // have been converted to `cmp_type`, which is at most 64 bits
            // here, so the cast keeps every bit of each one.
            let switch_cases: Vec<(i64, i64, BasicBlockId)> = case_values
                .ranges()
                .iter()
                .zip(case_bbs.iter())
                .map(|((lo, hi), bb)| (*lo as i64, *hi as i64, *bb))
                .collect();

            // Emit switch instruction (preserving `cmp_type` so backends know
            // the switch's signedness for binary-search lowering).
            self.emit(
                Instruction::switch_insn(
                    switch_val,
                    switch_cases.clone(),
                    Some(default_target),
                    size,
                )
                .with_type(cmp_type),
            );

            // Link CFG edges from current block to all case/default/exit blocks
            if let Some(current) = self.state.current_bb {
                self.link_bb_many(current, switch_cases.iter().map(|&(_, _, bb)| bb));
                self.link_bb(current, default_target);
                if default_bb.is_none() {
                    self.link_bb(current, exit_bb);
                }
            }
        }

        // Control leaves here for a case label, so a statement standing before
        // the first one is unreachable -- C17 6.8.4.2 gives it no edge from the
        // switch. It was being lowered into the block the switch itself
        // terminates and ran unconditionally: `switch (x) { n = 5; case 1: ; }`
        // set `n` whatever `x` was. `None` is the same "nothing to emit into"
        // state `goto` leaves behind, and the first `case` restores a live
        // block via `switch_bb`.
        self.state.current_bb = None;

        // The body is ordinary code; its `case` and `default` labels find
        // their blocks through the context pushed here, wherever they sit in
        // it. The index carries the collector's own conversion, so a label is
        // found under exactly the key the collector filed it under.
        self.state.switch_stack.push(SwitchCtx {
            index: CaseIndex::of(&case_values),
            case_bbs,
            default_bb,
        });
        self.linearize_stmt(body);
        self.state.switch_stack.pop();

        // If not terminated after body, jump to exit
        if !self.is_terminated() {
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(exit_bb));
                self.link_bb(current, exit_bb);
            }
        }

        self.state.break_targets.pop();

        // Exit block
        self.switch_bb(exit_bb);
    }

    /// Collect case values from a switch body.
    /// Returns (case_values, has_default)
    ///
    /// C17 6.8.4 makes the body one statement, which need not be a compound
    /// one. `switch (x) while (n < 3) { case 1: n++; }` is legal, and matching
    /// only `Stmt::Block` here collected no cases from it -- so the switch was
    /// emitted with an empty table and every value took the default edge.
    /// The body is walked as any statement is, compound or not.
    pub(crate) fn collect_switch_cases(&self, body: &Stmt, conv: CaseConv) -> (CaseSet, bool) {
        let mut case_values = CaseSet::new(conv);
        let mut default = None;
        self.collect_cases_from_stmt(body, &mut case_values, &mut default);
        (case_values, default.is_some())
    }

    /// The block every computed `goto` in this function branches through,
    /// creating it on first use along with the hidden local that carries the
    /// target address to it.
    ///
    /// Its successors are the address-taken labels, and they are linked once
    /// the whole function has been walked -- the set is not complete until
    /// then, since `&&label` may appear after the `goto *` that reaches it.
    fn indirect_dispatch_block(&mut self) -> (BasicBlockId, PseudoId) {
        if let Some(existing) = self.state.indirect_dispatch {
            return existing;
        }
        let void_ptr = self.types.void_ptr_id;
        let slot = self.alloc_pseudo();
        self.synthetic_local(
            slot,
            format!("__goto_target.{}", slot.0),
            void_ptr,
            None,
            None,
        );

        let dispatch_bb = self.alloc_bb();
        let saved = self.state.current_bb;
        self.switch_bb(dispatch_bb);
        let loaded = self.alloc_pseudo();
        self.emit(Instruction::load(
            loaded,
            slot,
            0,
            void_ptr,
            self.ptr_bits(),
        ));
        self.emit(Instruction::indirect_br(loaded));
        self.state.current_bb = saved;

        self.state.indirect_dispatch = Some((dispatch_bb, slot));
        (dispatch_bb, slot)
    }

    /// 6.8.6.1p1: every label a `goto`, `&&label` or `asm goto` names has to
    /// be defined in the function.
    ///
    /// The block `get_or_create_label` minted for a missing one stays empty
    /// and unterminated, so control fell out of the function through whatever
    /// Place unreachable blocks for labels written only inside unevaluated
    /// operands (e.g. `sizeof(({ L: x; }))`). Undefined labels have already
    /// been diagnosed by `parse::stmt_check`.
    pub(crate) fn check_label_references(&mut self) {
        for (label, _pos) in std::mem::take(&mut self.state.label_refs) {
            if self.state.defined_labels.contains(&label) {
                continue;
            }
            if self.state.written_labels.contains(&label) {
                self.place_unevaluated_label(label);
            }
        }
    }

    /// Give a label written inside an operand that is never evaluated -- the
    /// statement expression of `sizeof(({ L: x; }))` -- a block of its own,
    /// which nothing reaches.
    ///
    /// The label exists, so "used but not defined" is the wrong complaint: a
    /// `goto` to it has already been reported as a jump into a statement
    /// expression, which is gcc's one error, and gcc accepts `&&L`, whose
    /// address has to name some block.
    fn place_unevaluated_label(&mut self, label: LabelId) {
        let resume = self.state.current_bb;
        let label_bb = self.get_or_create_label(label);
        self.switch_bb(label_bb);
        self.emit(Instruction::new(Opcode::Unreachable).with_type(self.types.void_id));
        self.state.defined_labels.insert(label);
        self.state.current_bb = resume;
    }

    /// Link the dispatch block to every label whose address was taken.
    ///
    /// Called once the function body is walked, because `&&label` may appear
    /// after the `goto *` that can reach it.
    ///
    /// Every such block is also marked `addr_taken`, dispatch or not. Without
    /// a `goto *` the address was stored for someone else, or only compared,
    /// and no edge reaches the block at all: it still has to survive DCE, or
    /// the symbol the address refers to is never emitted and the link fails
    /// on an undefined `.L` label. With one, the edges can disappear with the
    /// dispatch while the address lives on; and the mark is what tells the
    /// inliner which symbols name blocks it has to rename.
    pub(crate) fn finish_indirect_dispatch(&mut self) {
        for bb in self.state.addr_taken_labels.clone() {
            self.get_or_create_bb(bb).addr_taken = true;
            if let Some((dispatch_bb, _)) = self.state.indirect_dispatch {
                self.link_bb(dispatch_bb, bb);
            }
        }
    }

    /// The jumps whose target a function body may not reach from where they
    /// are written.
    ///
    /// C17 6.8.6.1p1: a `goto` shall not jump from outside the scope of an
    /// identifier having a variably modified type to inside it, and 6.8.4.2p2
    /// the same for a `switch` reaching a `case` inside such a scope. Entering
    /// the scope without executing the declaration leaves the object's size
    /// never computed: the array is whatever the stack held.
    ///
    /// gcc holds a statement expression to the same rule, since a jump into
    /// one arrives in the middle of evaluating the expression around it.
    ///
    /// Jumping *out* of either, within one, or to a label that precedes the
    /// declaration are all fine, and all are exercised by the accept-side
    /// tests. Reported at the jump, where gcc points; a variably modified
    /// Answers the name of every label the body writes, evaluated or not,
    /// and which cleanup scopes each label lies in. Diagnostics for duplicate
    /// labels, stray jumps, and protected-scope entry have already been
    /// emitted by `parse::stmt_check`.
    pub(crate) fn check_jumps_into_protected_scopes(&self, body: &Stmt) -> LabelScopes {
        JumpScopeWalk::of(body).label_scopes()
    }

    // Both switch passes must agree with statement checking, even when
    // the selector itself runs under dynamic rounding.
    fn case_bounds(&self, expr: &Expr, high: Option<&Expr>) -> Option<(i128, i128)> {
        let bound = |e: &Expr| {
            crate::constexpr::eval(self, ConstScope::Standard, e).or_else(|| {
                crate::diag::error_args(e.pos, "cannot evaluate case label", &[]);
                None
            })
        };
        let lo = bound(expr)?;
        Some((
            lo,
            match high {
                Some(e) => bound(e)?,
                None => lo,
            },
        ))
    }

    /// Record one `case` label's converted range for its switch (constraint
    /// diagnostics were already emitted by `parse::stmt_check`).
    fn collect_case_label(&self, expr: &Expr, high: Option<&Expr>, case_values: &mut CaseSet) {
        let Some((raw_lo, raw_hi)) = self.case_bounds(expr, high) else {
            return;
        };
        let conv = case_values.conv();
        let lo = conv.convert(raw_lo);
        let hi = conv.convert(raw_hi);
        if conv.lt(hi, lo) {
            return;
        }
        case_values.insert(lo, hi, expr.pos);
    }

    fn collect_default_label(&self, pos: Position, first: &mut Option<Position>) {
        if first.is_none() {
            *first = Some(pos);
        }
    }

    pub(crate) fn collect_cases_from_stmt(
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
            // Recurse into nested statements for Duff's device pattern
            // (case labels inside loops/blocks within a switch)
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
            // Stop at inner switch — its case labels belong to it
            Stmt::Switch { .. } => {}
            // The rest hold statements only inside statement expressions,
            // which no switch jump may enter; their lowering hides the
            // enclosing switches as well.
            _ => {}
        }
    }

    /// Copy a string literal's code units into an array object, followed by
    /// its null terminator.
    ///
    /// Shared by every way a string can initialize an array: written directly
    /// (`char b[] = "hi"`), enclosed in braces (`char b[] = {"hi"}`, C17
    /// 6.7.9p14), as a struct member (`struct { char t[4]; } s = {"hi"}`), or
    /// as an element of a nested array (`char n[2][4] = {"ab", "cd"}`).
    ///
    /// `tail` says whether the elements the literal does not reach are this
    /// call's to zero; see [`StringTail`].
    pub(crate) fn store_string_units(
        &mut self,
        base_sym: PseudoId,
        base_offset: i64,
        arr_typ: TypeId,
        kind: &ExprKind,
        units: &[i128],
        tail: StringTail,
    ) {
        let default_elem = match kind {
            ExprKind::StringLit(_) => self.types.char_id,
            _ => self.types.int_id,
        };
        let elem_type = self.types.base_type(arr_typ).unwrap_or(default_elem);
        let elem_size = self.types.value_bits(elem_type);
        let elem_bytes = i64::from(elem_size.bytes_exact());

        // C17 6.7.9p14 lets an array be exactly as long as the string, in
        // which case the terminating null is dropped rather than written --
        // `char b[2] = "hi"` holds two characters and no terminator. Writing
        // it unconditionally put one byte past the end of the object.
        //
        // An array with no size yet takes it from this initializer, so it
        // always has room.
        let capacity = self
            .types
            .array_extent(arr_typ)
            .known()
            .map_or(units.len() + 1, |n| n.to_usize());

        for (i, unit) in units.iter().enumerate().take(capacity) {
            let val = self.emit_const(*unit, elem_type);
            self.emit(Instruction::store(
                val,
                base_sym,
                base_offset + (i as i64) * elem_bytes,
                elem_type,
                elem_size,
            ));
        }
        // The first element past everything the literal and its terminator
        // wrote. When the literal fills the array exactly, that is the whole
        // array; when the terminator was dropped, nothing is left either.
        let written = if units.len() < capacity {
            let null_val = self.emit_const(0, elem_type);
            self.emit(Instruction::store(
                null_val,
                base_sym,
                base_offset + (units.len() as i64) * elem_bytes,
                elem_type,
                elem_size,
            ));
            units.len() + 1
        } else {
            capacity
        };

        // C17 6.7.9p21: the members not initialized explicitly are
        // initialized as a static object would be, i.e. to zero. One
        // terminator is not the rest of the array -- `char b[8] = "hi"` wrote
        // three bytes and left five holding whatever the frame held, which on
        // first entry is zero because the backend zeroes the whole frame, and
        // on re-execution is the last iteration's data.
        //
        // Routed through the shared block fill, so the bound that keeps
        // `char b[1 << 20] = "x"` from becoming a million stores is the one
        // every other block operation uses.
        if matches!(tail, StringTail::Zero) {
            let start = base_offset + (written as i64) * elem_bytes;
            let bytes = self
                .types
                .byte_size(elem_type)
                .checked_mul((capacity - written) as u64)
                .expect("the rest of an array is no larger than the array");
            let access = Access::of(self.types, arr_typ);
            self.emit_block_zero(base_sym, start, bytes, access);
        }
    }

    /// The code units a string literal contributes to an array initializer,
    /// or `None` if this is not a string literal.
    ///
    /// A narrow literal's parsed form is a literal payload, one C byte per
    /// Rust `char`, so its units are [`payload_bytes`] — iterating `bytes()`
    /// UTF-8-encodes anything at or above 0x80, which turned
    /// `char a[] = "\x80"` into the two bytes 0xC2 0x80 and left the array one
    /// byte short of what `sizeof` reported.
    pub(crate) fn string_literal_units(kind: &ExprKind) -> Option<Vec<i128>> {
        match kind {
            ExprKind::StringLit(s) => Some(payload_bytes(s).map(i128::from).collect()),
            ExprKind::Utf16StringLit(u) => Some(u.iter().map(|c| *c as i128).collect()),
            ExprKind::WideStringLit(u) | ExprKind::Utf32StringLit(u) => {
                Some(u.iter().map(|c| *c as i128).collect())
            }
            _ => None,
        }
    }

    /// Does this expression *provably* depend on a runtime value?
    ///
    /// The complement of "constant" is not "unfoldable": `eval_const_expr` is a
    /// partial evaluator, so treating everything it declines as a constraint
    /// violation turned each of its gaps into a rejection of valid code. This
    /// answers the narrower question, and answers `false` when unsure — a
    /// conservative direction, because the caller's fallback blames the
    /// compiler rather than the program.
    /// The value of a `const`-qualified object whose own initializer already
    /// folded to a constant, if this identifier names one.
    ///
    /// C makes no such object a constant expression -- that is a C++ rule --
    /// but gcc folds it in a static initializer, silently and even under
    /// `-pedantic`, so `const int c = 5; int w = c;` compiles everywhere. The
    /// qualifier alone is not enough: `const int c;` and `extern const int c;`
    /// have no visible value and gcc rejects both, which returning `None` here
    /// leaves to the caller's diagnostic.
    ///
    /// The already-emitted global is the record consulted, so this answers only
    /// for an object defined earlier in the translation unit -- which is what
    /// "visible value" means.
    fn const_object_value(&self, symbol_id: crate::symbol::SymbolId) -> Option<i128> {
        let global_name = self.global_name_of(symbol_id)?;
        let global = self.module.global(&global_name).filter(|g| g.is_const)?;
        match &global.init {
            crate::ir::Initializer::Int(v) => Some(*v),
            _ => None,
        }
    }

    /// The scalar initializer an element or member of a `const` object was
    /// given -- `a[1]`, `s.m`, `t.v[2].m` -- when the object's own
    /// initializer folded, as [`Self::const_object_value`] answers for the
    /// object named whole. gcc folds these in a static initializer too.
    ///
    /// Without it, `const int a[2] = {1, 2}; int w = a[1];` was initialized
    /// with the element's *address*: eight bytes of relocation over a
    /// four-byte `int`.
    fn const_subobject_init(&self, expr: &Expr) -> Option<&crate::ir::Initializer> {
        let (symbol_id, offset) = self.const_subobject_place(expr)?;
        let global_name = self.global_name_of(symbol_id)?;
        let global = self.module.global(&global_name).filter(|g| g.is_const)?;
        let size = self.types.byte_size(expr.typ?);
        let whole = self.types.byte_size(global.typ);
        initializer_leaf(&global.init, offset, size, whole)
    }

    /// The object `expr` designates a subobject of, and the subobject's byte
    /// offset in it. Only a path of constant subscripts into arrays and of
    /// members that are not bit-fields qualifies.
    fn const_subobject_place(&self, expr: &Expr) -> Option<(crate::symbol::SymbolId, ByteSize)> {
        match &expr.kind {
            ExprKind::Ident(symbol_id) => Some((*symbol_id, ByteSize::ZERO)),
            ExprKind::Index { array, index }
                if matches!(
                    self.types.kind(array.typ?),
                    TypeKind::Array | TypeKind::Vector
                ) =>
            {
                let (symbol_id, base) = self.const_subobject_place(array)?;
                let i = crate::constexpr::eval(self, ConstScope::StaticInitializer, index)?;
                let step = self.types.byte_size(expr.typ?);
                let at = step.checked_mul(u64::try_from(i).ok()?)?;
                Some((symbol_id, base.checked_add(at)?))
            }
            ExprKind::Member {
                expr: inner,
                member,
            } => {
                let info = self.types.find_member(inner.typ?, *member)?;
                if info.bitfield.is_some() {
                    return None;
                }
                let (symbol_id, base) = self.const_subobject_place(inner)?;
                Some((symbol_id, base.offset_by(info.offset)))
            }
            _ => None,
        }
    }

    /// [`Self::const_object_value`] for a floating `const` object.
    fn const_object_float_value(&self, symbol_id: crate::symbol::SymbolId) -> Option<FloatVal> {
        let global_name = self.global_name_of(symbol_id)?;
        let global = self.module.global(&global_name).filter(|g| g.is_const)?;
        match &global.init {
            crate::ir::Initializer::Float(v) => Some(*v),
            crate::ir::Initializer::Int(v) => Some(FloatVal::from_i128(*v)),
            _ => None,
        }
    }

    /// Fold a runtime integer expression under this function's FP policy.
    pub(crate) fn eval_const_expr(&self, expr: &Expr) -> Option<i128> {
        crate::constexpr::eval(self, self.runtime_scope(), expr)
    }

    /// `eval_const_expr`, plus the `const`-object folding gcc performs in a
    /// *static initializer* and nowhere else.
    ///
    /// `const int c = 5; int w = c + 1;` compiles everywhere and was rejected
    /// here. The folding must not reach `eval_const_expr`'s other callers: C
    /// makes a `const` object no kind of constant expression, so `int a[c];`
    /// is a VLA and `case c:` an error, in gcc as here.
    pub(crate) fn eval_const_init_expr(&self, expr: &Expr) -> Option<i128> {
        crate::constexpr::eval(self, ConstScope::StaticInitializer, expr)
    }

    /// The byte offset `array[index]` adds to the address of `array`.
    ///
    /// Shared by the pure and committing static-address walks, using checked
    /// arithmetic so huge indices cannot wrap or panic.
    pub(crate) fn index_byte_offset(&self, array: &Expr, index: &Expr) -> Option<i64> {
        let idx = i64::try_from(self.eval_const_init_expr(index)?).ok()?;
        let elem_type = self.types.base_type(array.typ?)?;
        let step = self.types.byte_size(elem_type).to_i64();
        idx.checked_mul(step)
    }

    /// Whether a value of type `typ` can carry a relocatable address without
    /// losing information: pointers and integers at least pointer-wide.
    pub(crate) fn can_hold_address(&self, typ: TypeId) -> bool {
        match self.types.kind(typ) {
            TypeKind::Pointer => true,
            _ if self.types.is_integer(typ) => {
                self.types.value_bits(typ) >= Bits::new(self.target.pointer_width)
            }
            _ => false,
        }
    }

    /// Is this expression an *address value*, whatever its type says?
    ///
    /// True for `&obj`, string/func/label addresses, decaying arrays and
    /// functions, non-narrowing casts of an address, and address +/- integer.
    /// False for object reads (including reads of pointer variables like `t.p`
    /// or `s.b`), which are runtime values rather than link-time addresses.
    pub(crate) fn is_address_valued(&self, expr: &Expr) -> bool {
        match &expr.kind {
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                ..
            }
            | ExprKind::StringLit(_)
            | ExprKind::WideStringLit(_)
            | ExprKind::Utf16StringLit(_)
            | ExprKind::Utf32StringLit(_)
            | ExprKind::FuncName
            | ExprKind::LabelAddr(_) => true,
            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } if expr.typ.is_some_and(|t| self.types.decays(t)) => self.is_address_valued(operand),
            ExprKind::Ident(_)
            | ExprKind::Member { .. }
            | ExprKind::Arrow { .. }
            | ExprKind::Index { .. }
            | ExprKind::CompoundLiteral { .. } => expr.typ.is_some_and(|t| self.types.decays(t)),
            ExprKind::Cast {
                cast_type,
                expr: inner,
            } => self.can_hold_address(*cast_type) && self.is_address_valued(inner),
            ExprKind::Binary { op, left, right } => {
                let (l, r) = (self.is_address_valued(left), self.is_address_valued(right));
                match op {
                    BinaryOp::Add => l != r,
                    BinaryOp::Sub => l && !r,
                    _ => false,
                }
            }
            _ => false,
        }
    }

    /// Scale `int_val` by `ptr_expr`'s arithmetic pointee size and apply it to
    /// `base_offset` with checked 64-bit arithmetic.
    pub(crate) fn checked_ptr_byte_offset(
        &self,
        ptr_expr: &Expr,
        base_offset: i64,
        int_val: i128,
        is_sub: bool,
    ) -> Option<i64> {
        let count = i64::try_from(int_val).ok()?;
        let pointee_size = ptr_expr
            .typ
            .and_then(|t| self.types.arithmetic_pointee(t))
            .map(|t| self.types.byte_size(t).to_i64())
            .unwrap_or(1);
        let delta = count.checked_mul(pointee_size)?;
        if is_sub {
            base_offset.checked_sub(delta)
        } else {
            base_offset.checked_add(delta)
        }
    }

    /// Pure (`&self`) static address evaluation for an rvalue expression.
    /// Does not intern literals or mint compound-literal globals, so it can be
    /// called speculatively from `ConstEnv` without polluting the module.
    fn eval_pure_rvalue_address(&self, expr: &Expr) -> Option<(PureStaticBase, i64)> {
        match &expr.kind {
            ExprKind::StringLit(lit) => Some((PureStaticBase::StringLit(lit.clone()), 0)),
            ExprKind::Utf16StringLit(units) => {
                Some((PureStaticBase::Utf16StringLit(units.clone()), 0))
            }
            ExprKind::WideStringLit(units) | ExprKind::Utf32StringLit(units) => {
                Some((PureStaticBase::Utf32StringLit(units.clone()), 0))
            }
            ExprKind::FuncName => {
                Some((PureStaticBase::FuncName(self.state.current_func_ident), 0))
            }
            ExprKind::Cast {
                cast_type,
                expr: inner,
            } => {
                if !self.can_hold_address(*cast_type) {
                    return None;
                }
                self.eval_pure_rvalue_address(inner)
            }
            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } if expr.typ.is_some_and(|t| self.types.decays(t)) => {
                self.eval_pure_rvalue_address(operand)
            }
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => self.eval_pure_lvalue_address(operand),
            ExprKind::Ident(_)
            | ExprKind::Member { .. }
            | ExprKind::Arrow { .. }
            | ExprKind::Index { .. }
                if expr.typ.is_some_and(|t| self.types.decays(t)) =>
            {
                self.eval_pure_lvalue_address(expr)
            }
            ExprKind::Binary {
                op: op @ (BinaryOp::Add | BinaryOp::Sub),
                left,
                right,
            } => {
                let (ptr_expr, int_expr, is_sub) = if self.is_address_valued(left) {
                    (left.as_ref(), right.as_ref(), *op == BinaryOp::Sub)
                } else if self.is_address_valued(right) && *op == BinaryOp::Add {
                    (right.as_ref(), left.as_ref(), false)
                } else {
                    return None;
                };
                let (name, base_offset) = self.eval_pure_rvalue_address(ptr_expr)?;
                let int_val = self.eval_const_init_expr(int_expr)?;
                let offset =
                    self.checked_ptr_byte_offset(ptr_expr, base_offset, int_val, is_sub)?;
                Some((name, offset))
            }
            _ => None,
        }
    }

    /// Pure (`&self`) static address evaluation for an lvalue designator
    /// (the operand of `&`, or the base of `.` / `[]`).
    fn eval_pure_lvalue_address(&self, expr: &Expr) -> Option<(PureStaticBase, i64)> {
        match &expr.kind {
            ExprKind::StringLit(lit) => Some((PureStaticBase::StringLit(lit.clone()), 0)),
            ExprKind::Utf16StringLit(units) => {
                Some((PureStaticBase::Utf16StringLit(units.clone()), 0))
            }
            ExprKind::WideStringLit(units) | ExprKind::Utf32StringLit(units) => {
                Some((PureStaticBase::Utf32StringLit(units.clone()), 0))
            }
            ExprKind::FuncName => {
                Some((PureStaticBase::FuncName(self.state.current_func_ident), 0))
            }
            ExprKind::Ident(symbol_id) => {
                Some((PureStaticBase::Global(self.global_name_of(*symbol_id)?), 0))
            }
            ExprKind::Member { expr: base, member } => {
                let (name, base_offset) = self.eval_pure_lvalue_address(base)?;
                let (at, _) = crate::constexpr::member_at(self, base.typ?, *member)?;
                Some((name, base_offset.checked_add(at as i64)?))
            }
            ExprKind::Arrow { expr: base, member } => {
                let (name, base_offset) = self.eval_pure_rvalue_address(base)?;
                let pointee = self.types.base_type(base.typ?)?;
                let (at, _) = crate::constexpr::member_at(self, pointee, *member)?;
                Some((name, base_offset.checked_add(at as i64)?))
            }
            ExprKind::Index { array, index } => {
                let arr_is_ptr = array.typ.is_some_and(|t| {
                    matches!(
                        self.types.kind(t),
                        TypeKind::Pointer | TypeKind::Array | TypeKind::Vector
                    )
                });
                let (arr_expr, idx_expr) = if arr_is_ptr {
                    (array.as_ref(), index.as_ref())
                } else {
                    (index.as_ref(), array.as_ref())
                };
                let (name, base_offset) = if matches!(
                    self.types.kind(arr_expr.typ?),
                    TypeKind::Array | TypeKind::Vector
                ) {
                    self.eval_pure_lvalue_address(arr_expr)?
                } else {
                    self.eval_pure_rvalue_address(arr_expr)?
                };
                let elem_off = self.index_byte_offset(arr_expr, idx_expr)?;
                Some((name, base_offset.checked_add(elem_off)?))
            }
            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } => self.eval_pure_rvalue_address(operand),
            ExprKind::Cast {
                cast_type,
                expr: inner,
            } => {
                if !self.can_hold_address(*cast_type) {
                    return None;
                }
                self.eval_pure_lvalue_address(inner)
            }
            _ => None,
        }
    }

    /// Pure constant difference between two addresses into the same static
    /// object, in elements (for pointer operands) or bytes (for integer casts).
    pub(crate) fn pure_static_address_difference(&self, left: &Expr, right: &Expr) -> Option<i128> {
        let (lname, loff) = self.eval_pure_rvalue_address(left)?;
        let (rname, roff) = self.eval_pure_rvalue_address(right)?;
        if lname != rname {
            return None;
        }
        let bytes = i128::from(loff) - i128::from(roff);
        let is_ptr = |t: Option<TypeId>| {
            t.is_some_and(|t| matches!(self.types.kind(t), TypeKind::Pointer | TypeKind::Array))
        };
        if !is_ptr(left.typ) || !is_ptr(right.typ) {
            return Some(bytes);
        }
        let elem = left
            .typ
            .and_then(|t| self.types.arithmetic_pointee(t))
            .map(|t| i128::from(self.types.byte_size(t).to_i64()))
            .unwrap_or(1)
            .max(1);
        Some(bytes / elem)
    }

    /// Evaluate an rvalue static address expression, interning string literals
    /// and compound literals on demand once committed to an address result.
    pub(crate) fn eval_static_rvalue_address(&mut self, expr: &Expr) -> Option<(String, i64)> {
        match &expr.kind {
            ExprKind::StringLit(lit) => {
                let lit = lit.clone();
                Some((self.module.add_string(lit), 0))
            }
            ExprKind::Utf16StringLit(units) => {
                let units = units.clone();
                Some((self.module.add_utf16_string(units), 0))
            }
            ExprKind::WideStringLit(units) | ExprKind::Utf32StringLit(units) => {
                let units = units.clone();
                Some((self.module.add_utf32_string(units), 0))
            }
            ExprKind::FuncName => Some((self.func_name_label(), 0)),
            ExprKind::CompoundLiteral { typ, elements } if self.types.decays(*typ) => {
                let name = format!(".CL{}", self.compound_literal_counter);
                self.compound_literal_counter += 1;
                let typ = *typ;
                let elements = elements.clone();
                let init = self.new_static_object_init(&elements, typ);
                self.module.add_global(&name, typ, init);
                Some((name, 0))
            }
            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } if expr.typ.is_some_and(|t| self.types.decays(t)) => {
                self.eval_static_rvalue_address(operand)
            }
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => self.eval_static_lvalue_address(operand),
            ExprKind::Ident(_)
            | ExprKind::Member { .. }
            | ExprKind::Arrow { .. }
            | ExprKind::Index { .. }
                if expr.typ.is_some_and(|t| self.types.decays(t)) =>
            {
                self.eval_static_lvalue_address(expr)
            }
            ExprKind::Cast {
                cast_type,
                expr: inner,
            } => {
                if !self.can_hold_address(*cast_type) {
                    return None;
                }
                self.eval_static_rvalue_address(inner)
            }
            ExprKind::Binary {
                op: op @ (BinaryOp::Add | BinaryOp::Sub),
                left,
                right,
            } => {
                let (ptr_expr, int_expr, is_sub) = if self.is_address_valued(left) {
                    (left.as_ref(), right.as_ref(), *op == BinaryOp::Sub)
                } else if self.is_address_valued(right) && *op == BinaryOp::Add {
                    (right.as_ref(), left.as_ref(), false)
                } else {
                    return None;
                };
                let (name, base_offset) = self.eval_static_rvalue_address(ptr_expr)?;
                let int_val = self.eval_const_init_expr(int_expr)?;
                let byte_offset =
                    self.checked_ptr_byte_offset(ptr_expr, base_offset, int_val, is_sub)?;
                Some((name, byte_offset))
            }
            _ => None,
        }
    }

    /// Evaluate an lvalue static address expression (operand of `&`, base of
    /// `.` or array `[]`), interning string/compound literals as needed.
    pub(crate) fn eval_static_lvalue_address(&mut self, expr: &Expr) -> Option<(String, i64)> {
        match &expr.kind {
            ExprKind::StringLit(lit) => {
                let lit = lit.clone();
                Some((self.module.add_string(lit), 0))
            }
            ExprKind::Utf16StringLit(units) => {
                let units = units.clone();
                Some((self.module.add_utf16_string(units), 0))
            }
            ExprKind::WideStringLit(units) | ExprKind::Utf32StringLit(units) => {
                let units = units.clone();
                Some((self.module.add_utf32_string(units), 0))
            }
            ExprKind::FuncName => Some((self.func_name_label(), 0)),
            ExprKind::CompoundLiteral { typ, elements } => {
                let name = format!(".CL{}", self.compound_literal_counter);
                self.compound_literal_counter += 1;
                let typ = *typ;
                let elements = elements.clone();
                let init = self.new_static_object_init(&elements, typ);
                self.module.add_global(&name, typ, init);
                Some((name, 0))
            }
            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } => self.eval_static_rvalue_address(operand),
            ExprKind::Ident(symbol_id) => Some((self.global_name_of(*symbol_id)?, 0)),
            ExprKind::Member { expr: base, member } => {
                let (name, base_offset) = self.eval_static_lvalue_address(base)?;
                let (at, _) = crate::constexpr::member_at(self, base.typ?, *member)?;
                Some((name, base_offset.checked_add(at as i64)?))
            }
            ExprKind::Arrow { expr: base, member } => {
                let (name, base_offset) = self.eval_static_rvalue_address(base)?;
                let pointee = self.types.base_type(base.typ?)?;
                let (at, _) = crate::constexpr::member_at(self, pointee, *member)?;
                Some((name, base_offset.checked_add(at as i64)?))
            }
            ExprKind::Index { array, index } => {
                let arr_is_ptr = array.typ.is_some_and(|t| {
                    matches!(
                        self.types.kind(t),
                        TypeKind::Pointer | TypeKind::Array | TypeKind::Vector
                    )
                });
                let (arr_expr, idx_expr) = if arr_is_ptr {
                    (array.as_ref(), index.as_ref())
                } else {
                    (index.as_ref(), array.as_ref())
                };
                let (name, base_offset) = if matches!(
                    self.types.kind(arr_expr.typ?),
                    TypeKind::Array | TypeKind::Vector
                ) {
                    self.eval_static_lvalue_address(arr_expr)?
                } else {
                    self.eval_static_rvalue_address(arr_expr)?
                };
                let elem_off = self.index_byte_offset(arr_expr, idx_expr)?;
                Some((name, base_offset.checked_add(elem_off)?))
            }
            ExprKind::Cast {
                cast_type,
                expr: inner,
            } => {
                if !self.can_hold_address(*cast_type) {
                    return None;
                }
                self.eval_static_lvalue_address(inner)
            }
            _ => None,
        }
    }

    /// Lower a `switch` whose controlling expression is wider than a general
    /// register into explicit comparisons.
    ///
    /// The `Switch` instruction carries its labels as `i64` and both backends
    /// compare the value in one register, so a `__int128` controlling
    /// expression had its high half ignored -- `switch ((__int128)1 << 64)`
    /// matched `case 0:`. Comparing explicitly goes through the ordinary
    /// 128-bit compare path, which is right at any width, and keeps the case
    /// constants at full precision too.
    ///
    /// Leaves the cursor on a block that falls into `default_target`, and
    /// links every edge it creates.
    fn emit_wide_switch(
        &mut self,
        switch_val: PseudoId,
        cmp_type: TypeId,
        conv: CaseConv,
        case_values: &[(i128, i128)],
        case_bbs: &[BasicBlockId],
        default_target: BasicBlockId,
    ) {
        // `>=` and `<=` for a range, in the controlling type's own signedness
        // -- the same `conv` that converted the labels, so the comparison and
        // the constants it compares are describing one type.
        let (ge, le) = if conv.unsigned() {
            (Opcode::SetAe, Opcode::SetBe)
        } else {
            (Opcode::SetGe, Opcode::SetLe)
        };

        for (&(lo, hi), &case_bb) in case_values.iter().zip(case_bbs.iter()) {
            debug_assert_eq!(
                (conv.convert(lo), conv.convert(hi)),
                (lo, hi),
                "a case label reaches lowering already converted to the controlling type"
            );
            let next = self.alloc_bb();
            let cond = if lo == hi {
                let k = self.emit_const(lo, cmp_type);
                self.emit_compare(Opcode::SetEq, switch_val, k, cmp_type)
            } else {
                // A GNU `case lo ... hi:` range.
                let lo_k = self.emit_const(lo, cmp_type);
                let hi_k = self.emit_const(hi, cmp_type);
                let at_least = self.emit_compare(ge, switch_val, lo_k, cmp_type);
                let at_most = self.emit_compare(le, switch_val, hi_k, cmp_type);
                let int_typ = self.types.int_id;
                let int_bits = self.types.value_bits(int_typ);
                self.emit_int_binop(Opcode::And, at_least, at_most, int_typ, int_bits)
            };
            self.branch_on(Controlling::Value(cond), case_bb, next);
            self.switch_bb(next);
        }

        self.link_to_merge_if_needed(default_target);
    }

    /// Start the block of the `case` label `expr` (or `expr ... high`), in
    /// the innermost `switch` being lowered.
    ///
    /// The endpoints are the label's raw constants; `CaseIndex::lookup`
    /// converts them to the promoted controlling type with the very
    /// conversion the collector used, which is what keeps this lookup from
    /// missing and dropping the case body into the wrong block. With no
    /// `switch` open the label is stray, which
    /// `check_jumps_into_protected_scopes` reports; the statement it labels
    /// is still lowered, so the rest of the function is not lost behind it.
    fn enter_case_label(&mut self, expr: &Expr, high: Option<&Expr>) {
        let Some((lo, hi)) = self.case_bounds(expr, high) else {
            return;
        };
        let Some(ctx) = self.state.switch_stack.last() else {
            return;
        };
        let Some(idx) = ctx.index.lookup(lo, hi) else {
            return;
        };
        self.fall_into_case_block(ctx.case_bbs[idx]);
    }

    /// Start the block of a `default` label, in the innermost `switch` being
    /// lowered. As for `case`, a stray one has been reported already.
    fn enter_default_label(&mut self) {
        if let Some(bb) = self
            .state
            .switch_stack
            .last()
            .and_then(|ctx| ctx.default_bb)
        {
            self.fall_into_case_block(bb);
        }
    }

    /// Make `bb`, a `case` or `default` label's block, current, falling
    /// through into it from the code before the label if that code does not
    /// already end in a jump.
    fn fall_into_case_block(&mut self, bb: BasicBlockId) {
        if !self.is_terminated() {
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(bb));
                self.link_bb(current, bb);
            }
        }
        self.switch_bb(bb);
    }

    // Inline assembly linearization

    /// What each operand's constraint allows on the target being compiled,
    /// outputs then inputs. Classified here once and stored on the operand,
    /// so liveness, the allocator and the backend all read the same answer.
    ///
    /// A constraint c17 cannot honour is reported here, at its operand --
    /// one it does not model, or one at odds with its side of the colon, with
    /// gcc's wording for the latter. Such an operand is then given a plain
    /// register class so the statement can still be linearized; the error
    /// stops the compilation.
    fn asm_operand_classes(
        &self,
        outputs: &[AsmOperand],
        inputs: &[AsmOperand],
    ) -> (Vec<AsmOperandClass>, Vec<AsmOperandClass>) {
        let classify = |op: &AsmOperand, is_output: bool| {
            let reason = match AsmOperandClass::parse(&op.constraint, self.target.arch) {
                Err(e) => Err(e.message(&op.constraint)),
                Ok(class) => asm_operand_misuse(&class, is_output, outputs.len())
                    .map_or(Ok(class), |why| Err(why.to_string())),
            };
            let plain = || {
                let plain = if is_output { "=r" } else { "r" };
                AsmOperandClass::parse(plain, self.target.arch).expect("a register class")
            };
            match reason {
                Err(msg) => {
                    error(op.expr.pos, &msg);
                    plain()
                }
                // A memory operand is its object's address, which a
                // `register` object has none of.
                Ok(class) if class.is_memory_only() => {
                    match register_address_refusal(self.types, self.symbols, &op.expr) {
                        Some((sym, msg)) => {
                            let name = self.str(self.symbols.get(sym).name);
                            crate::diag::error_args(op.expr.pos, msg, &[name]);
                            plain()
                        }
                        None => class,
                    }
                }
                Ok(class) => class,
            }
        };
        (
            outputs.iter().map(|op| classify(op, true)).collect(),
            inputs.iter().map(|op| classify(op, false)).collect(),
        )
    }

    /// Report a matching constraint gcc refuses: one naming an output that
    /// another input is already tied to, a `"+"` output -- whose own hidden
    /// input it would replace -- a memory output, which has no register to
    /// share, or a flag output, which is no operand an input can be. Each
    /// output is one operand, read once -- but a second tie reading the same
    /// non-volatile frame local as the first is that one value again, which
    /// gcc accepts at every level. Such a repeat is marked in the answer, and
    /// puts nothing more in the output's register.
    ///
    /// A refused tie is then dropped, leaving the input an operand of its
    /// own, so the statement is still linearized whole; the error stops the
    /// compilation. Kept, a second tie wrote its value over the first's in
    /// the output's pseudo, which then had two definitions.
    fn check_matching_constraints(
        &self,
        inputs: &[AsmOperand],
        output_classes: &[AsmOperandClass],
        input_classes: &mut [AsmOperandClass],
    ) -> Vec<bool> {
        let mut first_tie: Vec<Option<&Expr>> = vec![None; output_classes.len()];
        let mut repeats = vec![false; inputs.len()];
        for (i, (op, class)) in inputs.iter().zip(input_classes).enumerate() {
            let Some(out) = class.tied.filter(|&i| i < output_classes.len()) else {
                continue;
            };
            let target = &output_classes[out];
            let why = if target.flag.is_some() {
                // The input takes the output's constraint, and `@` cannot
                // begin an input's.
                Some("invalid punctuation '@' in constraint")
            } else if let Some(first) = first_tie[out] {
                repeats[i] = self.same_local_value(first, &op.expr);
                (!repeats[i]).then_some("inconsistent operand constraints in an 'asm'")
            } else if target.access == AsmAccess::ReadWrite || target.is_memory_only() {
                Some("inconsistent operand constraints in an 'asm'")
            } else {
                None
            };
            first_tie[out].get_or_insert(&op.expr);
            if let Some(why) = why {
                error(op.expr.pos, why);
                class.tied = None;
                class.reg = Some(AsmRegClass::General);
            }
        }
        repeats
    }

    /// Whether `a` and `b` read one value: both name the same non-volatile
    /// object in this function's frame, which nothing between two operands
    /// of one statement can change.
    fn same_local_value(&self, a: &Expr, b: &Expr) -> bool {
        let (ExprKind::Ident(x), ExprKind::Ident(y)) = (&a.kind, &b.kind) else {
            return false;
        };
        let in_frame = matches!(
            self.state.locals.get(x).map(|local| &local.binding),
            Some(LocalBinding::Frame { .. })
        );
        let volatile = self
            .types
            .modifiers(self.symbols.get(*x).typ)
            .contains(TypeModifiers::VOLATILE);
        x == y && in_frame && !volatile
    }

    /// Pin each operand that is a register variable to its register, when
    /// its class offers a general one -- gcc's one documented guarantee for a
    /// local register variable, and what glibc's syscall wrappers stand on:
    /// `register long _a4 asm("r10") = arg4;` then `"r"(_a4)`.
    ///
    /// Decided here, from the operand expression, and carried in the
    /// operand's class: by the time the optimizer has promoted the variable,
    /// substituted its value and inlined the function, nothing else could
    /// tell which value was the variable.
    ///
    /// The register cannot also be a clobber, which the template may write
    /// before it reads the operand. gcc refuses the same.
    fn pin_register_variables(
        &self,
        ops: &[AsmOperand],
        classes: &mut [AsmOperandClass],
        clobbers: &[String],
    ) {
        for (op, class) in ops.iter().zip(classes) {
            let ExprKind::Ident(sym) = op.expr.kind else {
                continue;
            };
            let Some(reg) = self.symbols.get(sym).hard_register else {
                continue;
            };
            let pinned = class.pinned_to(reg);
            if pinned.reg == class.reg {
                continue;
            }
            *class = pinned;
            let arch = self.target.arch;
            if clobbers
                .iter()
                .any(|c| PinnedGp::named(c, arch) == Some(reg))
            {
                crate::diag::error_args(
                    op.expr.pos,
                    "'asm' specifier for variable '{0}' conflicts with 'asm' clobber list",
                    &[self.str(self.symbols.get(sym).name)],
                );
            }
        }
    }

    /// The value in the register a file-scope register variable is, read by
    /// an empty asm whose one output is pinned there -- for Linux's
    /// `current_stack_pointer` on x86-64, a `mov %rsp, ...`.
    pub(crate) fn emit_register_read(&mut self, reg: PinnedGp, typ: TypeId) -> PseudoId {
        let pseudo = self.alloc_reg_pseudo();
        let output = self.register_operand(pseudo, reg, AsmAccess::Write, typ);
        self.emit(Instruction::asm(AsmData {
            template: String::new(),
            outputs: vec![output],
            inputs: Vec::new(),
            clobbers: Vec::new(),
            goto_labels: Vec::new(),
        }));
        pseudo
    }

    /// Store `val` into the register a file-scope register variable is: an
    /// empty asm whose one input is pinned there.
    pub(crate) fn emit_register_write(&mut self, reg: PinnedGp, val: PseudoId, typ: TypeId) {
        let input = self.register_operand(val, reg, AsmAccess::Read, typ);
        self.emit(Instruction::asm(AsmData {
            template: String::new(),
            outputs: Vec::new(),
            inputs: vec![input],
            clobbers: Vec::new(),
            goto_labels: Vec::new(),
        }));
    }

    /// An asm operand of type `typ` in `reg` and nowhere else.
    fn register_operand(
        &self,
        pseudo: PseudoId,
        reg: PinnedGp,
        access: AsmAccess,
        typ: TypeId,
    ) -> AsmConstraint {
        AsmConstraint {
            pseudo,
            name: None,
            matching_output: None,
            constraint: if access == AsmAccess::Read { "r" } else { "=r" }.to_string(),
            class: AsmOperandClass::in_register(reg, access),
            size: self.types.value_bits(typ),
            offset: 0,
            addr_space: crate::types::AddressSpace::Generic,
        }
    }

    /// The register a file-scope register variable `sym` is, if it is one.
    pub(crate) fn global_register(&self, sym: SymbolId) -> Option<PinnedGp> {
        self.symbols.get(sym).global_register()
    }

    /// An immediate-only operand that is a constant expression, as the
    /// constant: gcc's front end folds it at every level, so `"i"(~MASK)` or
    /// `"i"(-1.0)` at -O0 must not reach the backend as an instruction
    /// computing it. `None` for any other operand, which is linearized as
    /// usual and left for `ir::asm_operand::resolve_immediates` to judge.
    fn asm_constant_operand(
        &mut self,
        expr: &Expr,
        typ: TypeId,
        class: &AsmOperandClass,
    ) -> Option<PseudoId> {
        if !class.is_immediate_only() {
            return None;
        }
        // As `linearize_expr` would: the statement takes its position from
        // its operands, and a diagnostic about this one is reported there.
        self.state.current_pos = Some(expr.pos);
        if self.types.is_integer(typ) {
            let v = crate::constexpr::eval(self, ConstScope::Standard, expr)?;
            return Some(self.emit_const(v, typ));
        }
        let fmt = self
            .types
            .fp_format(typ)
            .filter(|_| self.types.is_float(typ))?;
        let v = crate::constexpr::eval_as_float(self, ConstScope::Standard, expr, typ)?;
        Some(self.emit_fconst(v.round_to_format(fmt), typ))
    }

    /// Linearize an inline assembly statement
    pub(crate) fn linearize_asm(
        &mut self,
        template: &str,
        outputs: &[AsmOperand],
        inputs: &[AsmOperand],
        clobbers: &[String],
        goto_labels: &[LabelId],
    ) {
        let mut ir_outputs = Vec::new();
        let mut ir_inputs = Vec::new();
        // Track which outputs need no post-asm processing — true for
        // memory-class outputs (`=m`/`+m`/`=o`/`+o`/...), where the asm
        // wrote the new value directly through the memory operand and
        // no follow-up store is required.
        let mut skip_post_handling: Vec<bool> = Vec::new();

        // Pre-scan inputs to learn which outputs will be tied to a matching
        // input (e.g. `"0"(x)`).  When a `+r` output IS tied to a matching
        // input, the tied input later emits a Copy that overwrites the
        // output's pseudo with the input's value — which makes the read-
        // half load redundant *and* an SSA violation (the optimizer-stage
        // validator I1 rejects two definitions of the same pseudo).
        // Bare `+r` with no tied input must still load the lvalue's
        // current value (only producer of the initial register contents),
        // so the load is gated on whether any input matches this output.
        let (mut output_classes, mut input_classes) = self.asm_operand_classes(outputs, inputs);
        self.pin_register_variables(outputs, &mut output_classes, clobbers);
        self.pin_register_variables(inputs, &mut input_classes, clobbers);
        let repeated_ties =
            self.check_matching_constraints(inputs, &output_classes, &mut input_classes);
        let tied_inputs: Vec<bool> = {
            let mut out_has_tied_input = vec![false; outputs.len()];
            for class in &input_classes {
                if let Some(idx) = class.tied {
                    if idx < out_has_tied_input.len() {
                        out_has_tied_input[idx] = true;
                    }
                }
            }
            out_has_tied_input
        };

        // Where each non-parameter output operand lives, resolved **once**.
        // A `+r` operand is read before the asm and written after it, and both
        // sides used to call `linearize_lvalue` on the operand expression --
        // so `asm("" : "+r"(*bar()))` called `bar` twice. Same rule as any
        // other read-modify-write (see `RmwPlace`).
        let mut output_places: Vec<super::linearize_emit::RmwPlace> =
            Vec::with_capacity(outputs.len());
        // For each output, the unsigned type a flag output wider than a
        // register, or an aggregate, is stored back as.
        let mut flag_carriers: Vec<Option<TypeId>> = Vec::with_capacity(outputs.len());

        // Process output operands
        for (output_idx, op) in outputs.iter().enumerate() {
            let class = output_classes[output_idx];
            let is_memory = class.is_memory_only();
            let is_readwrite = class.access == AsmAccess::ReadWrite;
            let place = self.resolve_rmw_place(&op.expr);

            // Get symbolic name if present
            let name = op.name.map(|n| self.str(n).to_string());

            let typ = self.asm_operand_type(&op.expr, is_memory);
            let size = self.asm_operand_width(typ);

            // For memory-class outputs (`=m`/`+m`/...): the asm operand
            // is the ADDRESS of the lvalue, not a register holding a
            // value. The asm performs the read/write through that
            // address with its own `ldr`/`str` (or x86 equivalents), so
            // no initial Load or post-asm Store is needed at the IR
            // level. Just use the lvalue address as the asm operand
            // pseudo directly.
            if is_memory {
                // A memory operand is the lvalue's address. A bit-field has
                // no address at all and keeps the old path's behaviour.
                let addr = match Self::rmw_place_address(&place) {
                    Some(addr) => addr,
                    None => self.linearize_lvalue(&op.expr),
                };
                let (addr, offset) = self.asm_memory_operand(addr);
                let space = self.types.address_space(self.expr_type(&op.expr));
                output_places.push(place);

                if is_readwrite {
                    // `+m` — also add as matching input so the same
                    // operand number works on both sides.
                    ir_inputs.push(AsmConstraint {
                        pseudo: addr,
                        name: name.clone(),
                        matching_output: Some(ir_outputs.len()),
                        constraint: op.constraint.clone(),
                        class,
                        size,
                        offset,
                        addr_space: space,
                    });
                }

                ir_outputs.push(AsmConstraint {
                    pseudo: addr,
                    name,
                    matching_output: None,
                    constraint: op.constraint.clone(),
                    class,
                    size,
                    offset,
                    addr_space: space,
                });

                skip_post_handling.push(true);
                flag_carriers.push(None);
                continue;
            }

            // A flag output is written 0 or 1 at its own width, which has to
            // be an integer mode's: gcc takes any object it lays out as an
            // integer -- an integer or a pointer, `__int128`, and a small
            // struct, union or array (`TypeTable::integer_mode_bits`). One
            // wider than a register, or no scalar, is written as an `int`
            // and stored back as the unsigned integer of its width.
            let mut size = size;
            let mut carrier = None;
            if class.flag.is_some() {
                let scalar = (self.types.is_integer(typ) && !self.types.is_complex(typ))
                    || self.types.kind(typ) == TypeKind::Pointer;
                // The object's own type: a small vector is handled at its
                // integer carrier, but whether gcc takes it is its mode's.
                match self.types.integer_mode_bits(self.expr_type(&op.expr)) {
                    Some(bits) if !scalar || bits > 64 => {
                        carrier = Some(self.unsigned_of_width(bits));
                        size = self.types.value_bits(self.types.int_id);
                    }
                    Some(_) => {}
                    None => error(op.expr.pos, "invalid type for 'asm' flag output"),
                }
            }
            flag_carriers.push(carrier);

            // Non-memory output (register or value class): allocate a
            // fresh pseudo defined exclusively by the `Opcode::Asm`
            // instruction (preserving strict SSA I1).
            let pseudo = self.alloc_pseudo();

            // For read-write outputs ("+r"), evaluate the initial value into
            // its own input pseudo and tie it to this output via
            // `matching_output` — unless an explicit tied input (e.g.
            // `"0"(x)`) will supply the input value for this output.
            if is_readwrite && !tied_inputs[output_idx] {
                // Through the resolved place, so the operand expression
                // runs once for the read and the write.
                let val = self.load_rmw_place(&place, typ);

                // Per GCC convention, '+' creates a hidden input tied to the
                // output and numbered after all explicit inputs.
                ir_inputs.push(AsmConstraint {
                    pseudo: val,
                    name: name.clone(),
                    matching_output: Some(ir_outputs.len()),
                    constraint: op.constraint.clone(),
                    class,
                    size,
                    offset: 0,
                    addr_space: crate::types::AddressSpace::Generic,
                });
            }

            ir_outputs.push(AsmConstraint {
                pseudo,
                name,
                matching_output: None,
                constraint: op.constraint.clone(),
                class,
                size,
                offset: 0,
                addr_space: crate::types::AddressSpace::Generic,
            });

            skip_post_handling.push(false);
            output_places.push(place);
        }

        // Process input operands. Track the first tied input pseudo for each
        // output so a repeated tie (two inputs matching the same output) reuses
        // the input value rather than referencing the output's SSA pseudo.
        let mut first_tied_input: Vec<Option<PseudoId>> = vec![None; ir_outputs.len()];
        for ((op, &class), &repeated_tie) in inputs.iter().zip(&input_classes).zip(&repeated_ties) {
            let is_memory = class.is_memory_only();
            let matching = class.tied;

            // Get symbolic name if present
            let name = op.name.map(|n| self.str(n).to_string());

            // A value operand is the expression's value, and an array or a
            // function there has decayed to a pointer (C17 6.3.2.1p3-4): its
            // width is the pointer's, not the array's. A memory operand is the
            // object itself and keeps the object's size.
            let declared = self.expr_type(&op.expr);
            let typ = self.asm_operand_type(&op.expr, is_memory);
            let typ = match self.types.kind(typ) {
                _ if typ != declared => typ,
                TypeKind::Array if !is_memory => {
                    let elem = self.types.base_type(typ).unwrap_or(typ);
                    self.types.pointer_to_or_void(elem)
                }
                TypeKind::Function if !is_memory => self.types.pointer_to_or_void(typ),
                _ => typ,
            };
            let size = self.asm_operand_width(typ);

            // For matching constraints (like "0"), keep the input value in its
            // own SSA pseudo and record `matching_output`; the allocator
            // coalesces dead tied inputs with the output register and codegen
            // emits any needed prologue move into the output's register.
            let mut memory_offset = 0;
            let mut memory_space = crate::types::AddressSpace::Generic;
            let pseudo = if let Some(match_idx) = matching {
                if repeated_tie {
                    first_tied_input
                        .get(match_idx)
                        .and_then(|&p| p)
                        .unwrap_or_else(|| self.asm_value(&op.expr, typ))
                } else if match_idx < ir_outputs.len() {
                    let val = self.asm_value(&op.expr, typ);
                    first_tied_input[match_idx] = Some(val);
                    val
                } else {
                    self.asm_value(&op.expr, typ)
                }
            } else if is_memory {
                // For memory operands, get the address -- or the object
                // itself, when the address is a constant one.
                let addr = self.linearize_lvalue(&op.expr);
                let (pseudo, offset) = self.asm_memory_operand(addr);
                memory_offset = offset;
                memory_space = self.types.address_space(declared);
                pseudo
            } else if let Some(k) = self.asm_constant_operand(&op.expr, typ, &class) {
                k
            } else {
                // For register operands, evaluate the expression
                self.asm_value(&op.expr, typ)
            };

            ir_inputs.push(AsmConstraint {
                pseudo,
                name,
                matching_output: matching,
                constraint: op.constraint.clone(),
                class,
                size,
                offset: memory_offset,
                addr_space: memory_space,
            });
        }

        // Process goto labels - map label names to BasicBlockIds. The AST
        // keeps no position per label, so a missing one is reported at the
        // statement.
        let pos = self.state.current_pos.unwrap_or_default();
        let ir_goto_labels: Vec<(BasicBlockId, String)> = goto_labels
            .iter()
            .map(|&label| {
                let bb = self.refer_to_label(label, pos);
                // The template names the label as written: `%l[name]`.
                (bb, self.str(label.name).to_string())
            })
            .collect();

        // An `asm goto` with outputs leaves them valid on every path, the
        // label edges as well as the fall-through (gcc's documented rule, and
        // what the Linux kernel's user-access helpers rely on). The write-back
        // below ran only on the fall-through, so a jump reached its label
        // with every output unstored. Each label edge now gets a block of its
        // own that writes the outputs back and then jumps to the label.
        let writes_back = skip_post_handling.iter().any(|skip| !skip);
        // An `asm goto` has two kinds of exit and each must release the VLA
        // scopes it leaves. The fall-through is released by the enclosing
        // scope's own end, but a label edge branches straight past it -- so
        // the release goes in the edge block, which therefore has to exist
        // even when there is nothing to write back.
        let releases_vlas = self.state.vla_marks.iter().any(|m| m.mark.is_some());
        let needs_edge_block = writes_back || releases_vlas;
        let label_edges: Vec<(BasicBlockId, BasicBlockId, String)> = ir_goto_labels
            .iter()
            .map(|(target, name)| {
                let edge = if needs_edge_block {
                    self.alloc_bb()
                } else {
                    *target
                };
                (edge, *target, name.clone())
            })
            .collect();

        // Create the asm data
        let asm_data = AsmData {
            template: template.to_string(),
            outputs: ir_outputs.clone(),
            inputs: ir_inputs,
            clobbers: clobbers.to_vec(),
            goto_labels: label_edges
                .iter()
                .map(|(edge, _, name)| (*edge, name.clone()))
                .collect(),
        };

        // Emit the asm instruction
        self.emit(Instruction::asm(asm_data));

        // For asm goto: add edges to all possible label targets
        // The asm may jump to any of these labels, so control flow can go there
        if !label_edges.is_empty() {
            if let Some(current) = self.state.current_bb {
                // After the asm instruction, we need a basic block for fall-through
                // and edges to all goto targets
                let fall_through = self.alloc_bb();

                // Add edges to all goto label targets
                for (edge, _, _) in &label_edges {
                    self.link_bb(current, *edge);
                }

                // Add edge to fall-through (normal case when asm doesn't jump)
                self.link_bb(current, fall_through);

                // Emit an explicit branch to the fallthrough block
                // This is necessary because the asm goto acts as a conditional terminator
                // Without this, code would fall through to whatever block comes next in layout
                self.emit(Instruction::br(fall_through));

                if needs_edge_block {
                    for (edge, target, _) in &label_edges {
                        self.switch_bb(*edge);
                        if writes_back {
                            self.emit_asm_output_writeback(
                                outputs,
                                &ir_outputs,
                                &skip_post_handling,
                                &output_places,
                                &flag_carriers,
                            );
                        }
                        // The jump leaves this scope; the fall-through does
                        // not. Same rule as a plain `goto` to the label.
                        self.release_vla_scopes_for_goto(*target);
                        self.emit(Instruction::br(*target));
                        self.link_bb(*edge, *target);
                    }
                }

                // Switch to fall-through block for subsequent instructions
                self.state.current_bb = Some(fall_through);
            }
        }

        self.emit_asm_output_writeback(
            outputs,
            &ir_outputs,
            &skip_post_handling,
            &output_places,
            &flag_carriers,
        );
    }

    /// Store an asm statement's register outputs back to their destinations.
    fn emit_asm_output_writeback(
        &mut self,
        outputs: &[AsmOperand],
        ir_outputs: &[AsmConstraint],
        skip_post_handling: &[bool],
        output_places: &[super::linearize_emit::RmwPlace],
        flag_carriers: &[Option<TypeId>],
    ) {
        // store(value, addr, ...) - value first, then address
        for (i, op) in outputs.iter().enumerate() {
            // Memory-class outputs (`=m`/`+m`/...) need no post-asm
            // handling — the asm wrote the new value directly through
            // the memory operand.
            if skip_post_handling[i] {
                continue;
            }

            let out_pseudo = ir_outputs[i].pseudo;

            // A flag output written as an `int`, widened to its object's
            // width and stored over the whole object.
            if let Some(carrier) = flag_carriers[i] {
                let int = self.types.int_id;
                let wide = self.emit_convert(out_pseudo, int, carrier);
                self.store_rmw_place(&output_places[i], wide, carrier);
                continue;
            }

            let typ = self.asm_operand_type(&op.expr, false);
            // Back through the place the read came from, so the operand
            // expression is not evaluated a second time.
            self.store_rmw_place(&output_places[i], out_pseudo, typ);
        }
    }

    /// The unsigned integer type `bits` wide, for a flag output's object.
    fn unsigned_of_width(&self, bits: u32) -> TypeId {
        let t = self.types;
        [
            t.uchar_id,
            t.ushort_id,
            t.uint_id,
            t.ulonglong_id,
            t.uint128_id,
        ]
        .into_iter()
        .find(|&u| t.value_bits(u) == Bits::new(bits))
        .unwrap_or(t.uint_id)
    }

    /// The width an asm operand of type `typ` is given. An object too large
    /// to have a value width can only be a memory operand, which is reached
    /// through its address and given none.
    fn asm_operand_width(&self, typ: TypeId) -> Bits {
        self.types.checked_value_bits(typ).unwrap_or(Bits::ZERO)
    }

    /// The type a register operand of expression `e` is handled at: its own,
    /// or for a GNU vector its carrier (`Abi::vector_carrier`) -- the value in
    /// the register, where the IR otherwise keeps a vector at an address. A
    /// sixteen-byte vector in an `"x"` operand was handed over as its address
    /// in a general register, and read back eight bytes wide.
    ///
    /// A vector of four bytes or fewer is the unsigned integer of its own
    /// size, whatever the convention passes it as: Darwin passes a
    /// one-byte `v1qi` as an `unsigned int`, and an output operand of that
    /// type stored four bytes into one.
    fn asm_operand_type(&self, e: &Expr, is_memory: bool) -> TypeId {
        let typ = self.expr_type(e);
        if is_memory || !self.types.is_vector(typ) {
            return typ;
        }
        let bytes = self.types.byte_size(typ);
        if bytes <= crate::units::ByteSize::new(4) {
            return crate::abi::small_vector_bits(bytes, self.types);
        }
        self.vector_carrier(typ, crate::abi::CallingConv::C)
    }

    /// The value of the register operand `e`, at its operand type `typ`
    /// ([`Self::asm_operand_type`]).
    fn asm_value(&mut self, e: &Expr, typ: TypeId) -> PseudoId {
        if self.types.is_vector(self.expr_type(e)) && !self.types.is_vector(typ) {
            let addr = self.vector_addr(e);
            return self.vector_to_carrier(addr, self.expr_type(e), typ);
        }
        self.linearize_expr(e)
    }

    /// A memory operand's address as the object it names and a constant byte
    /// offset into it, when it is one: a local, a parameter, a static or a
    /// global, reached through members and constant subscripts.
    ///
    /// The operand then names the object's `Sym`, so the backend addresses the
    /// object where it lives and no register is spent on it -- see
    /// [`AsmConstraint::offset`]. Anything else keeps its address pseudo: a
    /// pointer computed at run time, a VLA's storage, a function.
    ///
    /// The address arithmetic `linearize_lvalue` emitted is left alone. It
    /// may have readers besides the operand -- `"=m"(*(q = &arr[2]))` stores
    /// it into `q` before the asm -- and this cannot see every reader, so
    /// dropping it wrote an undefined register into `q`. Once the operand no
    /// longer names it, DCE removes whatever nothing else reads.
    fn asm_memory_operand(&self, addr: PseudoId) -> (PseudoId, i64) {
        let Some(bb_id) = self.state.current_bb else {
            return (addr, 0);
        };
        let func = self.state.current_func.as_ref().expect("inside a function");
        let Some(bb) = func.get_block(bb_id) else {
            return (addr, 0);
        };
        let defs: std::collections::HashMap<PseudoId, &Instruction> = bb
            .insns
            .iter()
            .filter_map(|insn| insn.target().map(|t| (t, insn)))
            .collect();
        let walk = AddrWalk { func, defs: &defs };
        // Storage an operand can be addressed in: a local, or a global that
        // is not a function.
        let data_object = |sym: PseudoId, symaddr: &Instruction| {
            func.local_of(sym).is_some()
                || symaddr
                    .typ()
                    .and_then(|t| self.types.base_type(t))
                    .is_some_and(|t| self.types.kind(t) != TypeKind::Function)
        };
        walk.object(addr, &data_object).unwrap_or((addr, 0))
    }

    /// Capture the stack pointer ahead of a VLA's allocation.
    ///
    /// One mark per declaration, not per block: a label sitting between two
    /// VLAs must release only the one declared after it, and a block-wide
    /// mark cannot express that.
    ///
    /// The nesting depths are read *before* the construct being lowered
    /// pushes its own break or continue target, and that is deliberate. A
    /// VLA declared in a `for` init clause, or in the controlling expression
    /// of a `switch`, is allocated once, outside the loop or switch, and its
    /// scope encloses the exit the jump lands on -- so a `break` or
    /// `continue` inside must *not* release it. `continue` especially: the
    /// storage is still live on the next iteration. The construct's own
    /// scope, which ends after its exit block, is what releases it.
    fn push_vla_mark(&mut self) {
        if self.state.current_bb.is_none() {
            return;
        }
        let mark = self.alloc_reg_pseudo();
        self.emit(
            Instruction::new(Opcode::StackSave)
                .with_target(mark)
                .with_type_and_size(self.types.void_ptr_id, self.ptr_bits()),
        );
        self.state.vla_marks.push(super::linearize::VlaMark {
            mark: Some(mark),
            break_depth: self.state.break_targets.len(),
            continue_depth: self.state.continue_targets.len(),
        });
    }

    /// Give every forward `goto` the VLA restore its label turned out to need.
    ///
    /// Deferred because a label's depth is known only once it has been placed.
    /// A jump recorded at depth `G` to a label at depth `L` leaves the scopes
    /// `L..G`, and the stack as it stood on entry to the first of them is the
    /// mark at index `L` -- the same rule the backward case applies directly.
    /// `L == G` means the label is still inside every scope the jump is in,
    /// which C17 6.8.6.1p1 permits and which must emit nothing: restoring
    /// there would free a VLA still in scope at the label.
    ///
    /// The restore goes *before* the branch, so the insertions into one block
    /// are applied back to front and the earlier indices stay valid.
    pub(crate) fn resolve_forward_goto_vla_restores(&mut self) {
        if !self.state.pending_goto_vla.is_empty() {
            let mut pending = std::mem::take(&mut self.state.pending_goto_vla);
            pending.sort_by_key(|p| (p.bb.0, std::cmp::Reverse(p.at)));
            let void_ptr = self.types.void_ptr_id;
            let ptr_bits = self.ptr_bits();
            for p in pending {
                let Some(depth) = self.goto_target_vla_depth(&p.target) else {
                    continue;
                };
                let Some(Some(mark)) = p.marks.get(depth).copied() else {
                    continue;
                };
                if self.state.pinned_vla_marks.contains(&mark) {
                    continue;
                }
                let insn = Instruction::new(Opcode::StackRestore)
                    .with_src(mark)
                    .with_type_and_size(void_ptr, ptr_bits);
                if let Some(func) = self.state.current_func.as_mut() {
                    if let Some(bb) = func.get_block_mut(p.bb) {
                        if p.at <= bb.insns.len() {
                            bb.insns.insert(p.at, insn);
                        }
                    }
                }
            }
        }

        // Remove any `StackRestore` emitted lexically before a
        // `__builtin_alloca` inside the same VLA scope (e.g. a loop exit or
        // backward `goto` linearized before the `alloca`).
        if !self.state.pinned_vla_marks.is_empty() {
            if let Some(func) = self.state.current_func.as_mut() {
                for bb in &mut func.blocks {
                    bb.insns.retain(|insn| {
                        !(insn.op == Opcode::StackRestore
                            && insn
                                .src
                                .first()
                                .is_some_and(|m| self.state.pinned_vla_marks.contains(m)))
                    });
                }
            }
        }
    }

    /// How many VLA scopes a jump is *inside* at the label it reaches, or
    /// `None` if that cannot be said -- an undefined label, diagnosed
    /// elsewhere, or a computed `goto` in a function that takes no label's
    /// address.
    fn goto_target_vla_depth(&self, target: &GotoTarget) -> Option<usize> {
        match target {
            GotoTarget::Label(bb) => self.state.label_vla_depth.get(bb).copied(),
            // See [`GotoTarget::AnyAddressTaken`]: the deepest candidate is
            // the only depth that releases nothing another candidate still
            // needs.
            GotoTarget::AnyAddressTaken => self
                .state
                .addr_taken_labels
                .iter()
                .filter_map(|bb| self.state.label_vla_depth.get(bb).copied())
                .max(),
        }
    }

    /// Release everything the scope allocated and forget its marks.
    ///
    /// Called only from [`Linearizer::pop_scope`], so that leaving a
    /// declaration scope and leaving a VLA scope are the same act.
    pub(crate) fn close_vla_scope(&mut self, scope: &Scope) {
        let entry = scope.vla_entry;
        if self.state.vla_marks.len() <= entry {
            return;
        }
        // The first mark the scope took is the stack as it stood on entry,
        // so one restore undoes all of them -- unless a `__builtin_alloca`
        // executed while this scope was live and pinned it (`mark == None`).
        if let Some(mark) = self.state.vla_marks[entry].mark {
            if !self.is_terminated() && self.state.current_bb.is_some() {
                self.emit_stack_restore(mark);
            }
        }
        self.state.vla_marks.truncate(entry);
    }

    /// Release every VLA scope a jump to the block `target` leaves.
    ///
    /// A backward jump -- the label is already linearized, so it has a
    /// recorded depth -- leaves the scope of every VLA declared after it, and
    /// that storage has to go back. Otherwise `lab: int x[n]; ... goto lab;`
    /// grows the stack every time round until the program dies.
    ///
    /// A *forward* jump cannot be decided here: its label has no depth
    /// recorded yet, and whether it stays inside the scope of the VLAs in
    /// force or leaves it is exactly what decides between no restore and one.
    /// It is recorded and resolved in
    /// [`Self::resolve_forward_goto_vla_restores`].
    ///
    /// Leaving it to "the scope's own exit does the restoring" was wrong: the
    /// branch *terminates* the block, so `close_vla_scope` emits nothing and
    /// then drops the marks, and the enclosing scope has no mark of its own
    /// to undo them with. A `goto` out of a loop body's inner block grew the
    /// stack every time round.
    ///
    /// Every jump that names a label goes through here: a `goto`, and each
    /// label edge of an `asm goto`.
    fn release_vla_scopes_for_goto(&mut self, target: BasicBlockId) {
        if let Some(&depth) = self.state.label_vla_depth.get(&target) {
            if let Some(mark) = self.state.vla_marks.get(depth).and_then(|m| m.mark) {
                self.emit_stack_restore(mark);
            }
        } else {
            self.defer_vla_restore(GotoTarget::Label(target));
        }
    }

    /// Record a restore whose depth is not yet known, to be placed by
    /// [`Self::resolve_forward_goto_vla_restores`] at the end of the
    /// function. The restore goes where the current block ends now, which is
    /// ahead of the branch the caller is about to emit.
    fn defer_vla_restore(&mut self, target: GotoTarget) {
        if self.state.vla_marks.is_empty() {
            return;
        }
        let Some(current) = self.state.current_bb else {
            return;
        };
        let at = self
            .state
            .current_func
            .as_ref()
            .and_then(|f| f.get_block(current))
            .map_or(0, |b| b.insns.len());
        let marks = self.state.vla_marks.iter().map(|m| m.mark).collect();
        self.state
            .pending_goto_vla
            .push(crate::ir::linearize::PendingGotoVla {
                target,
                bb: current,
                at,
                marks,
            });
    }

    /// Put the stack pointer back to what `mark` captured.
    fn emit_stack_restore(&mut self, mark: PseudoId) {
        self.emit(
            Instruction::new(Opcode::StackRestore)
                .with_src(mark)
                .with_type_and_size(self.types.void_ptr_id, self.ptr_bits()),
        );
    }

    /// Release every VLA allocated inside the loop or switch being left.
    ///
    /// A mark taken at a nesting depth at or beyond the current one was taken
    /// inside the construct being left, so restoring to the **outermost**
    /// such mark undoes everything it allocated in one move. Without this a
    /// `continue` past a VLA declaration skipped the block's own restore and
    /// the loop grew the stack anyway.
    ///
    /// The marks stay recorded: the block that owns each one still drops it
    /// when its own linearization ends.
    fn unwind_vla_marks(&mut self, leaving: JumpKind) {
        let found = match leaving {
            // A `break` leaves the innermost loop *or switch*, so it undoes
            // what was allocated inside that one.
            JumpKind::Break => {
                let depth = self.state.break_targets.len();
                self.state
                    .vla_marks
                    .iter()
                    .find(|m| m.break_depth >= depth)
                    .and_then(|m| m.mark)
            }
            // A `continue` leaves the innermost *loop*, which may be several
            // switches out -- so it undoes everything allocated since the
            // loop began, not just since the switch did.
            JumpKind::Continue => {
                let depth = self.state.continue_targets.len();
                self.state
                    .vla_marks
                    .iter()
                    .find(|m| m.continue_depth >= depth)
                    .and_then(|m| m.mark)
            }
        };
        if let Some(mark) = found {
            self.emit_stack_restore(mark);
        }
    }

    /// Define `label` here: fall into its block and continue there.
    ///
    /// Every named label is placed through this, which is what records it as
    /// defined -- `&&lbl` naming a label between the case labels of a
    /// `switch` included.
    fn place_label(&mut self, label: LabelId) {
        self.state.defined_labels.insert(label);
        let label_bb = self.get_or_create_label(label);

        // If current block is not terminated, branch to label
        if !self.is_terminated() {
            if let Some(current) = self.state.current_bb {
                self.emit(Instruction::br(label_bb));
                self.link_bb(current, label_bb);
            }
        }

        self.switch_bb(label_bb);
        // Remember how many VLA marks were in force here. A backward
        // jump to this label leaves the scope of every VLA declared
        // *after* it, and the first such declaration's mark is the
        // stack as it stood at the label -- so that mark is what the
        // jump restores.
        //
        // Recorded as an index rather than captured at the label,
        // because a label can be reachable only by the jump itself:
        // `if (0) { lab: ; }` never runs a capture placed there, and
        // restoring from it read an uninitialized register. The mark
        // this index names is always written first, since the
        // declaration that creates it lies between the label and the
        // jump.
        if self.state.func_has_vla {
            self.state
                .label_vla_depth
                .insert(label_bb, self.state.vla_marks.len());
        }
    }

    /// The block for `label`, named by a `goto`, `&&label` or `asm goto` at
    /// `pos`. Recorded so `check_label_references` can insist the label
    /// exists.
    fn refer_to_label(&mut self, label: LabelId, pos: Position) -> BasicBlockId {
        self.state.label_refs.push((label, pos));
        self.get_or_create_label(label)
    }

    /// The assembler symbol for `&&name` at `pos`, or `None` outside a
    /// function, which is diagnosed here.
    ///
    /// The label becomes a branch target for every computed `goto` in the
    /// function, and the CFG has to say so or DCE deletes the block.
    pub(crate) fn take_label_address(&mut self, label: LabelId, pos: Position) -> Option<String> {
        self.state.current_func.as_ref()?;
        let bb = self.refer_to_label(label, pos);
        self.state.addr_taken_labels.push(bb);
        if let Some(func) = &mut self.state.current_func {
            func.takes_label_addr = true;
        }
        Some(bb.label_symbol(&self.state.current_func_name))
    }

    pub(crate) fn get_or_create_label(&mut self, label: LabelId) -> BasicBlockId {
        if let Some(&bb) = self.state.label_map.get(&label) {
            bb
        } else {
            let bb = self.alloc_bb();
            self.state.label_map.insert(label, bb);
            // The block shows the label as written. Two local labels of one
            // spelling show alike, but they are two blocks.
            let name = self.str(label.name).to_string();
            let block = self.get_or_create_bb(bb);
            block.label = Some(name);
            bb
        }
    }
}

/// The linearizer's half of the shared C17 6.6 walk.
///
/// [`crate::constexpr`] owns the walk; what differs from the parser's half is
/// the `const`-object folding gcc performs in a static initializer.
impl crate::constexpr::ConstEnv for Linearizer<'_> {
    /// A static initializer needs an answer; the linearizer's other folds --
    /// a constant `?:` condition, chiefly -- are optimizations, and one of
    /// those is exactly the shape `__builtin_constant_p` is written in.
    fn deferred_builtin(&self, settled: i128, scope: ConstScope) -> Option<i128> {
        matches!(scope, ConstScope::StaticInitializer).then_some(settled)
    }

    fn types(&self) -> &TypeTable {
        self.types
    }

    fn ident_value(&self, sym: crate::symbol::SymbolId, scope: ConstScope) -> Option<i128> {
        let symbol = self.symbols.get(sym);
        if symbol.is_enum_constant() {
            return symbol.enum_value;
        }
        match scope {
            ConstScope::StaticInitializer => self.const_object_value(sym),
            _ => None,
        }
    }

    fn subobject_value(&self, expr: &Expr, scope: ConstScope) -> Option<i128> {
        let typ = expr.typ?;
        match (scope, self.const_subobject_init(expr)?) {
            (ConstScope::StaticInitializer, crate::ir::Initializer::Int(v)) => {
                let bytes = self.types.byte_size(typ).to_usize();
                if bytes > 1 && self.types.reverses_storage(typ) {
                    let width = bytes * 8;
                    let kept = if width >= 128 {
                        *v as u128
                    } else {
                        (*v as u128) & ((1u128 << width) - 1)
                    };
                    return Some((kept.swap_bytes() >> (128 - width)) as i128);
                }
                Some(*v)
            }
            _ => None,
        }
    }

    fn float_subobject_value(&self, expr: &Expr, scope: ConstScope) -> Option<FloatVal> {
        let typ = expr.typ?;
        let init = self.const_subobject_init(expr)?;
        if scope != ConstScope::StaticInitializer {
            return None;
        }
        if self.types.reverses_storage(typ) {
            if let crate::ir::Initializer::Int(v) = init {
                let bytes = self.types.byte_size(typ).to_usize();
                let fmt = self.types.fp_format(typ)?;
                let width = bytes * 8;
                let kept = if width >= 128 {
                    *v as u128
                } else {
                    (*v as u128) & ((1u128 << width) - 1)
                };
                let native = kept.swap_bytes() >> (128 - width);
                return Some(FloatVal::from_bits(fmt, native));
            }
        }
        match init {
            crate::ir::Initializer::Float(v) => Some(*v),
            crate::ir::Initializer::Int(v) => Some(FloatVal::from_i128(*v)),
            _ => None,
        }
    }

    fn static_address_difference(
        &self,
        left: &Expr,
        right: &Expr,
        scope: ConstScope,
    ) -> Option<i128> {
        if scope == ConstScope::StaticInitializer {
            self.pure_static_address_difference(left, right)
        } else {
            None
        }
    }

    /// A `const` floating object folds only in a static initializer, as its
    /// integer counterpart in [`Self::ident_value`] does.
    fn float_ident_value(
        &self,
        sym: crate::symbol::SymbolId,
        scope: ConstScope,
    ) -> Option<FloatVal> {
        match scope {
            ConstScope::StaticInitializer => self.const_object_float_value(sym),
            _ => None,
        }
    }
}

/// Why an operand's class cannot stand on its side of the colon, in gcc's
/// words, or `None` when it can.
///
/// An output must be written (`=` or `+`) and be somewhere a value can be
/// written: a register, memory or a flag, never only a constant. An input is only
/// read, so `=`, `+` and `&` make no sense there, and a matching constraint
/// must name an output that exists.
fn asm_operand_misuse(
    class: &AsmOperandClass,
    is_output: bool,
    num_outputs: usize,
) -> Option<&'static str> {
    if is_output {
        if class.access == AsmAccess::Read {
            Some("output operand constraint lacks '='")
        } else if class.tied.is_some() {
            Some("matching constraint not valid in output operand")
        } else if class.reg.is_none() && class.mem.is_none() && class.flag.is_none() {
            Some("impossible constraint in 'asm'")
        } else {
            None
        }
    } else {
        match class.access {
            AsmAccess::Write => Some("input operand constraint contains '='"),
            AsmAccess::ReadWrite => Some("input operand constraint contains '+'"),
            AsmAccess::Read if class.early_clobber => Some("input operand constraint contains '&'"),
            AsmAccess::Read if class.tied.is_some_and(|n| n >= num_outputs) => {
                Some("matching constraint references invalid operand number")
            }
            AsmAccess::Read => None,
        }
    }
}

/// A `switch` whose body is being lowered: where each of its labels starts.
///
/// [`Linearizer::linearize_switch`] pushes one on `switch_stack` around its
/// body, and the ordinary `Stmt::Labeled` arm places a `case` or `default`
/// label against the innermost -- so a label inside a loop, `if` or block in
/// the body belongs to this switch, and one inside a nested switch to that.
pub(crate) struct SwitchCtx {
    /// The labels `collect_switch_cases` found, by range.
    pub(crate) index: CaseIndex,
    /// Each label's block, parallel to the collected ranges.
    pub(crate) case_bbs: Vec<BasicBlockId>,
    /// The `default` label's block, if there is one.
    pub(crate) default_bb: Option<BasicBlockId>,
}

/// The scalar initializer of `size` bytes at `offset` in `init`, which spans
/// `span` bytes, or `None` when none is there to read. A subobject the
/// initializer leaves out is zero, but has no entry to answer with.
fn initializer_leaf(
    init: &crate::ir::Initializer,
    offset: ByteSize,
    size: ByteSize,
    span: ByteSize,
) -> Option<&crate::ir::Initializer> {
    use crate::ir::Initializer;
    match init {
        Initializer::Int(_) | Initializer::Float(_) => {
            (offset.is_zero() && size == span).then_some(init)
        }
        Initializer::Array {
            elem_size,
            elements,
            ..
        } => {
            let (start, element) = elements
                .iter()
                .find(|(start, _)| (*start..start.offset_by(*elem_size)).contains(&offset))?;
            initializer_leaf(element, offset.checked_sub(*start)?, size, *elem_size)
        }
        Initializer::Struct { fields, .. } => {
            let (start, field_size, field) = fields
                .iter()
                .find(|(start, len, _)| (*start..start.offset_by(*len)).contains(&offset))?;
            initializer_leaf(field, offset.checked_sub(*start)?, size, *field_size)
        }
        _ => None,
    }
}

#[cfg(test)]
mod asm_operand_tests {
    use crate::ir::linearize::test_linearize::linearize_source;
    use crate::ir::Opcode;
    use crate::target::Target;

    /// A register operand of array or function type is the pointer it
    /// decays to, sixty-four bits wide; a memory operand keeps the object's
    /// size.
    #[test]
    fn an_array_value_operand_is_pointer_wide() {
        let module = linearize_source(
            "long a[4];\n\
             int g(void);\n\
             void f(void) {\n\
             __asm__ volatile(\"\" : : \"r\"(a), \"r\"(g), \"m\"(a));\n\
             }\n",
            &Target::host(),
        );
        let f = module.functions.iter().find(|f| f.name == "f").unwrap();
        let asm = f
            .blocks
            .iter()
            .flat_map(|b| &b.insns)
            .find(|i| i.op == Opcode::Asm)
            .unwrap();
        let sizes: Vec<u32> = asm
            .extra()
            .asm_data
            .as_ref()
            .unwrap()
            .inputs
            .iter()
            .map(|c| c.size.get())
            .collect();
        assert_eq!(sizes, [64, 64, 256]);
    }
}
