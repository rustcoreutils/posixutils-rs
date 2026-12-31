//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Lowering for `_Atomic` objects accessed through *ordinary operators*.
//
// C17 6.5.16.2p3 makes `x += 1` on an atomic object a single atomic
// read-modify-write, and 6.7.3 makes every access to one atomic. The
// `<stdatomic.h>` builtins already lowered correctly; ordinary operators did
// not, so `_Atomic int g; g += 1;` emitted a plain load and a plain store with
// no lock prefix and no barrier -- code that reads as synchronized and races
// silently.
//
// Everything here funnels through `atomic_lvalue`, which is also where a type
// too large to operate on lock-free is rejected rather than silently degraded.
//

use super::linearize::Linearizer;
use super::linearize_emit::{compound_assign_arith_type, compound_assign_opcode, CompoundAssign};
use super::{FenceScope, Instruction, MemoryOrder, Opcode, PseudoId};
use crate::abi::CallingConv;
use crate::diag;
use crate::float::FloatVal;
use crate::parse::ast::{AssignOp, BinaryOp, Expr, ExprKind};
use crate::target::AtomicWidth;
use crate::types::{TypeId, TypeKind};
use crate::units::ByteSize;

/// An `_Atomic` lvalue: its address and element type.
///
/// Whether an operation lowers to a hardware atomic instruction (`AtomicWidth`)
/// or to `libatomic` (`__atomic_load`, `__atomic_store`, `__atomic_exchange`,
/// `__atomic_compare_exchange`) is decided in one place by
/// [`Linearizer::atomic_hardware_access`].
pub(crate) struct AtomicLvalue {
    pub addr: PseudoId,
    pub elem_typ: TypeId,
}

/// C17 6.5.16.2p3 / 7.17.3p12: an operator on an atomic object is
/// sequentially consistent. Only the `_explicit` builtins choose otherwise.
pub(crate) const OPERATOR_ORDER: MemoryOrder = MemoryOrder::SeqCst;

/// What an order argument orders, which decides the orders it may name.
///
/// gcc answers an order the access cannot have -- a release load, an
/// acquire store, a release failure order -- with seq-cst and a warning
/// (`-Winvalid-memory-model`), and so does this.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum OrderedAccess {
    Load,
    Store,
    ReadModifyWrite,
    /// The failure order of a compare-exchange: the failed attempt is a
    /// load, so it admits exactly a load's orders.
    CasFailure,
    Fence,
}

impl OrderedAccess {
    fn admits(self, order: MemoryOrder) -> bool {
        match self {
            Self::Load | Self::CasFailure => {
                !matches!(order, MemoryOrder::Release | MemoryOrder::AcqRel)
            }
            Self::Store => matches!(
                order,
                MemoryOrder::Relaxed | MemoryOrder::Release | MemoryOrder::SeqCst
            ),
            Self::ReadModifyWrite | Self::Fence => true,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Load => "an atomic load",
            Self::Store => "an atomic store",
            Self::ReadModifyWrite => "an atomic read-modify-write",
            Self::CasFailure => "the failure of an atomic compare-exchange",
            Self::Fence => "an atomic fence",
        }
    }
}

/// An order argument as written: a valid order, or one that is not.
enum RequestedOrder {
    Valid(MemoryOrder),
    /// Not an integer constant: gcc's `get_memmodel` makes it seq-cst,
    /// without a diagnostic.
    NonConstant,
    /// Out of range or not admitted for the access; already diagnosed.
    Invalid,
}

/// How strong an order is, for comparing a compare-exchange's two orders:
/// the C11 enumeration's own sequence, with `consume` promoted to `acquire`
/// as gcc promotes it before it compares.
fn strength(order: MemoryOrder) -> u8 {
    if order == MemoryOrder::Consume {
        MemoryOrder::Acquire as u8
    } else {
        order as u8
    }
}

/// The order of the atomic load that seeds a CAS loop run at `order`: the
/// half of it a load can have. The compare-exchange checks the value
/// anyway, so this only keeps an operator's seed load the seq-cst load gcc
/// emits.
fn seed_load_order(order: MemoryOrder) -> MemoryOrder {
    match order {
        MemoryOrder::Release => MemoryOrder::Relaxed,
        MemoryOrder::AcqRel => MemoryOrder::Acquire,
        other => other,
    }
}

/// Combine a compare-exchange's validated success and failure orders into the
/// single order a hardware CAS instruction runs at.
fn combine_cas_orders(succ: MemoryOrder, fail: MemoryOrder) -> MemoryOrder {
    if strength(fail) > strength(succ) {
        MemoryOrder::SeqCst
    } else if fail.acquires() && !succ.acquires() {
        MemoryOrder::AcqRel
    } else {
        succ
    }
}

/// `-Winvalid-memory-model`, gcc's name for the group.
const MEMORY_MODEL_WARNING: &str = "invalid-memory-model";

/// The spelling gcc's diagnostics use for an order.
fn order_name(order: MemoryOrder) -> String {
    format!("memory_order_{order}")
}

impl Linearizer<'_> {
    /// The memory order `expr` asks of `access`, as gcc reads it: an order
    /// that is not an integer constant, or one the access cannot have, is
    /// seq-cst.
    pub(crate) fn atomic_order(&self, expr: &Expr, access: OrderedAccess) -> MemoryOrder {
        match self.requested_order(expr, access) {
            RequestedOrder::Valid(order) => order,
            RequestedOrder::NonConstant | RequestedOrder::Invalid => MemoryOrder::SeqCst,
        }
    }

    /// The validated `(success, failure)` memory orders a compare-exchange
    /// runs at, by gcc's rules: a failure order stronger than the success
    /// order, or an invalid one, promotes both to seq-cst.
    pub(crate) fn cas_orders(&self, success: &Expr, failure: &Expr) -> (MemoryOrder, MemoryOrder) {
        let succ = self.atomic_order(success, OrderedAccess::ReadModifyWrite);
        let RequestedOrder::Valid(fail) = self.requested_order(failure, OrderedAccess::CasFailure)
        else {
            return (MemoryOrder::SeqCst, MemoryOrder::SeqCst);
        };
        if fail as u8 > succ as u8 {
            diag::group_warning_args(
                MEMORY_MODEL_WARNING,
                failure.pos,
                "failure memory model '{0}' cannot be stronger than success memory \
                 model '{1}' for an atomic compare-exchange",
                &[&order_name(fail), &order_name(succ)],
            );
        }
        if strength(fail) > strength(succ) {
            (MemoryOrder::SeqCst, MemoryOrder::SeqCst)
        } else {
            (succ, fail)
        }
    }

    /// Classify an order argument, diagnosing one gcc diagnoses.
    fn requested_order(&self, expr: &Expr, access: OrderedAccess) -> RequestedOrder {
        let Some(value) = self.eval_const_expr(expr) else {
            return RequestedOrder::NonConstant;
        };
        let (order, shown) = match MemoryOrder::from_value(value) {
            Some(order) if access.admits(order) => return RequestedOrder::Valid(order),
            Some(order) => (Some(order), format!("'{}'", order_name(order))),
            None => (None, value.to_string()),
        };
        let template = if access == OrderedAccess::CasFailure && order.is_some() {
            "invalid failure memory model {0} for an atomic compare-exchange"
        } else {
            "invalid memory model {0} for {1}"
        };
        diag::group_warning_args(
            MEMORY_MODEL_WARNING,
            expr.pos,
            template,
            &[&shown, access.name()],
        );
        RequestedOrder::Invalid
    }

    /// True when `typ` is `_Atomic`-qualified.
    pub(crate) fn is_atomic_type(&self, typ: TypeId) -> bool {
        self.types.is_atomic(typ)
    }

    /// Lock-free hardware access plan for an atomic object of type `typ`, if
    /// its width is one of `{1, 2, 4, 8}` bytes (`AtomicWidth`).
    ///
    /// Returns `(width, access_typ, via_temp)`:
    /// - `width`: the exact hardware width (`AtomicWidth`).
    /// - `access_typ`: the scalar type the hardware atomic instruction moves
    ///   (an unsigned integer surrogate for structs, unions, complex numbers,
    ///   vectors, and `_Float16`; `typ` itself for ordinary scalars).
    /// - `via_temp`: `true` when values of `typ` travel by storage address or
    ///   cannot cross directly between FP and GP atomic registers (`_Float16`),
    ///   so the surrogate integer is bridged through a stack temporary.
    ///
    /// Returns `None` for any width outside `{1, 2, 4, 8}` bytes (3-byte
    /// structs, 12-byte structs, 16-byte `__int128` / `long double` /
    /// `_Complex double`, 24-byte structs, etc.), which lower to `libatomic`
    /// calls instead.
    fn atomic_hardware_access(&self, typ: TypeId) -> Option<(AtomicWidth, TypeId, bool)> {
        let bytes = self.types.byte_size(typ);
        let width = AtomicWidth::of(bytes)?;
        let kind = self.types.kind(typ);
        let via_temp = self.value_is_storage(typ) || kind == TypeKind::Float16;
        let needs_surrogate = via_temp || matches!(kind, TypeKind::Struct | TypeKind::Union);
        let access_typ = if needs_surrogate {
            self.bitfield_storage_type(bytes.to_usize())
        } else {
            typ
        };
        Some((width, access_typ, via_temp))
    }

    /// Recognize an `_Atomic` lvalue and produce its address.
    ///
    /// Returns `None` only for non-atomic expressions (or reverse-storage-order
    /// atomic array elements). Every `_Atomic` object — lock-free or
    /// `libatomic`-backed — enters the atomic lowering here; non-lock-free
    /// objects never silently degrade to plain non-atomic loads or stores.
    pub(crate) fn atomic_lvalue(&mut self, expr: &Expr) -> Option<AtomicLvalue> {
        let typ = expr.typ?;
        if !self.is_atomic_type(typ) {
            return None;
        }

        // Only these forms designate an object whose address we can take.
        if !matches!(
            expr.kind,
            ExprKind::Ident(_)
                | ExprKind::Member { .. }
                | ExprKind::Arrow { .. }
                | ExprKind::Index { .. }
                | ExprKind::Unary {
                    op: crate::parse::ast::UnaryOp::Deref,
                    ..
                }
        ) {
            return None;
        }

        // An atomic operation works on the object's address, and a scalar
        // stored in reverse order (`scalar_storage_order`) has none a pointer
        // can carry. The parser refuses an access to such an `_Atomic` member
        // as gcc does; an element of an `_Atomic` array member, which gcc
        // reads and writes as an ordinary reversed scalar, takes the ordinary
        // path here too, so that its bytes are swapped.
        if self.types.reverses_storage(typ) {
            return None;
        }

        let addr = self.linearize_lvalue(expr);
        Some(AtomicLvalue {
            addr,
            elem_typ: typ,
        })
    }

    /// Emit one lock-free hardware atomic instruction (`op addr, [value]`).
    ///
    /// This is the single place that constructs hardware `Opcode::Atomic*`
    /// (other than `AtomicCas`, immediately below). Every caller supplies a
    /// validated [`AtomicWidth`], and the memory order lives solely in
    /// `extra.memory_order` (not duplicated as a `src` operand).
    fn emit_hw_atomic_op(
        &mut self,
        op: Opcode,
        addr: PseudoId,
        access_typ: TypeId,
        width: AtomicWidth,
        value: Option<PseudoId>,
        order: MemoryOrder,
    ) -> PseudoId {
        let target = self.alloc_reg_pseudo();
        let mut srcs = vec![addr];
        if let Some(v) = value {
            srcs.push(v);
        }
        let mut insn = Instruction::new(op)
            .with_target(target)
            .with_type(access_typ)
            .with_atomic_width(width)
            .with_memory_order(order);
        insn.src = super::SmallOps::from(srcs);
        self.emit(insn);
        target
    }

    /// Emit one lock-free hardware `Opcode::AtomicCas`.
    fn emit_hw_atomic_cas(
        &mut self,
        addr: PseudoId,
        exp_addr: PseudoId,
        desired: PseudoId,
        width: AtomicWidth,
        order: MemoryOrder,
    ) -> PseudoId {
        let ok = self.alloc_reg_pseudo();
        let mut cas = Instruction::new(Opcode::AtomicCas)
            .with_target(ok)
            .with_type(self.types.bool_id)
            .with_atomic_width(width)
            .with_memory_order(order);
        cas.src = super::SmallOps::from([addr, exp_addr, desired]);
        self.emit(cas);
        ok
    }

    /// Stage a value of `elem_typ` into addressable memory so `libatomic` (or
    /// an integer-surrogate temp) can read its bytes through a pointer.
    fn stage_atomic_value_addr(&mut self, val: PseudoId, elem_typ: TypeId) -> PseudoId {
        if self.value_is_storage(elem_typ) {
            return self.rvalue_addr(val, elem_typ);
        }
        let tmp = self.frame_temp_addr("__aval", elem_typ);
        let bits = self.types.value_bits(elem_typ);
        self.emit(Instruction::store(val, tmp, 0, elem_typ, bits));
        tmp
    }

    /// Call `void __atomic_load(size_t size, const void *ptr, void *ret, int memorder)`.
    fn emit_libatomic_load_into(
        &mut self,
        addr: PseudoId,
        dst_addr: PseudoId,
        bytes: ByteSize,
        order: MemoryOrder,
    ) {
        let size_arg = self.emit_const(i128::from(bytes.get()), self.types.ulong_id);
        let order_arg = self.emit_const(order as i128, self.types.int_id);
        let void_ptr = self.types.void_ptr_id;
        let call = Instruction::call_with_abi(
            None,
            "__atomic_load",
            vec![size_arg, addr, dst_addr, order_arg],
            vec![self.types.ulong_id, void_ptr, void_ptr, self.types.int_id],
            self.types.void_id,
            CallingConv::C,
            self.types,
            self.target,
        );
        self.emit(call);
    }

    /// Call `void __atomic_store(size_t size, void *ptr, const void *val, int memorder)`.
    fn emit_libatomic_store(
        &mut self,
        addr: PseudoId,
        val_addr: PseudoId,
        bytes: ByteSize,
        order: MemoryOrder,
    ) {
        let size_arg = self.emit_const(i128::from(bytes.get()), self.types.ulong_id);
        let order_arg = self.emit_const(order as i128, self.types.int_id);
        let void_ptr = self.types.void_ptr_id;
        let call = Instruction::call_with_abi(
            None,
            "__atomic_store",
            vec![size_arg, addr, val_addr, order_arg],
            vec![self.types.ulong_id, void_ptr, void_ptr, self.types.int_id],
            self.types.void_id,
            CallingConv::C,
            self.types,
            self.target,
        );
        self.emit(call);
    }

    /// Call `void __atomic_exchange(size_t size, void *ptr, const void *val, void *ret, int memorder)`.
    fn emit_libatomic_exchange_into(
        &mut self,
        addr: PseudoId,
        val_addr: PseudoId,
        ret_addr: PseudoId,
        bytes: ByteSize,
        order: MemoryOrder,
    ) {
        let size_arg = self.emit_const(i128::from(bytes.get()), self.types.ulong_id);
        let order_arg = self.emit_const(order as i128, self.types.int_id);
        let void_ptr = self.types.void_ptr_id;
        let call = Instruction::call_with_abi(
            None,
            "__atomic_exchange",
            vec![size_arg, addr, val_addr, ret_addr, order_arg],
            vec![
                self.types.ulong_id,
                void_ptr,
                void_ptr,
                void_ptr,
                self.types.int_id,
            ],
            self.types.void_id,
            CallingConv::C,
            self.types,
            self.target,
        );
        self.emit(call);
    }

    /// Call `_Bool __atomic_compare_exchange(size_t size, void *ptr, void *expected,
    /// const void *desired, int success_memorder, int failure_memorder)`.
    fn emit_libatomic_cas(
        &mut self,
        addr: PseudoId,
        exp_addr: PseudoId,
        des_addr: PseudoId,
        bytes: ByteSize,
        succ: MemoryOrder,
        fail: MemoryOrder,
    ) -> PseudoId {
        let size_arg = self.emit_const(i128::from(bytes.get()), self.types.ulong_id);
        let succ_arg = self.emit_const(succ as i128, self.types.int_id);
        let fail_arg = self.emit_const(fail as i128, self.types.int_id);
        let void_ptr = self.types.void_ptr_id;
        let ok = self.alloc_reg_pseudo();
        let call = Instruction::call_with_abi(
            Some(ok),
            "__atomic_compare_exchange",
            vec![size_arg, addr, exp_addr, des_addr, succ_arg, fail_arg],
            vec![
                self.types.ulong_id,
                void_ptr,
                void_ptr,
                void_ptr,
                self.types.int_id,
                self.types.int_id,
            ],
            self.types.bool_id,
            CallingConv::C,
            self.types,
            self.target,
        );
        self.emit(call);
        ok
    }

    /// Atomically load `elem_typ` from `addr` into the memory buffer `dst_addr`.
    fn emit_atomic_load_into(
        &mut self,
        addr: PseudoId,
        dst_addr: PseudoId,
        elem_typ: TypeId,
        order: MemoryOrder,
    ) {
        self.refuse_atomic_in_segment(elem_typ);
        let bytes = self.types.byte_size(elem_typ);
        if bytes.get() == 0 {
            return;
        }
        if let Some((width, access_typ, _via_temp)) = self.atomic_hardware_access(elem_typ) {
            let raw =
                self.emit_hw_atomic_op(Opcode::AtomicLoad, addr, access_typ, width, None, order);
            self.emit(Instruction::store(
                raw,
                dst_addr,
                0,
                access_typ,
                width.bits(),
            ));
        } else {
            self.emit_libatomic_load_into(addr, dst_addr, bytes, order);
        }
    }

    /// gcc reaches an atomic object in one of x86-64's named address spaces
    /// through its segment; c17's atomic instructions have no segment to
    /// carry, so it refuses one rather than reach the generic address.
    pub(crate) fn refuse_atomic_in_segment(&self, typ: TypeId) {
        if self.types.address_space(typ) != crate::types::AddressSpace::Generic {
            diag::error(
                self.state.current_pos.unwrap_or_default(),
                "sorry, unimplemented: an atomic operation in a named address space",
            );
        }
    }

    /// Atomically read an object of `elem_typ` from `addr` at `order`.
    pub(crate) fn emit_atomic_load_at(
        &mut self,
        addr: PseudoId,
        elem_typ: TypeId,
        order: MemoryOrder,
    ) -> PseudoId {
        self.refuse_atomic_in_segment(elem_typ);
        let bytes = self.types.byte_size(elem_typ);
        if bytes.get() == 0 {
            return addr;
        }
        if let Some((width, access_typ, via_temp)) = self.atomic_hardware_access(elem_typ) {
            let raw =
                self.emit_hw_atomic_op(Opcode::AtomicLoad, addr, access_typ, width, None, order);
            if !via_temp {
                return raw;
            }
            let tmp = self.frame_temp_addr("__atmp", elem_typ);
            self.emit(Instruction::store(raw, tmp, 0, access_typ, width.bits()));
            if self.value_is_storage(elem_typ) {
                return tmp;
            }
            let res = self.alloc_reg_pseudo();
            self.emit(Instruction::load(
                res,
                tmp,
                0,
                elem_typ,
                self.types.value_bits(elem_typ),
            ));
            return res;
        }
        let ret = self.frame_temp_addr("__aret", elem_typ);
        self.emit_libatomic_load_into(addr, ret, bytes, order);
        if self.value_is_storage(elem_typ) {
            return ret;
        }
        let res = self.alloc_reg_pseudo();
        self.emit(Instruction::load(
            res,
            ret,
            0,
            elem_typ,
            self.types.value_bits(elem_typ),
        ));
        res
    }

    /// Atomically store `value` of `elem_typ` into `addr` at `order`,
    /// returning the stored value (or its detached address for storage types).
    pub(crate) fn emit_atomic_store_at(
        &mut self,
        addr: PseudoId,
        value: PseudoId,
        elem_typ: TypeId,
        order: MemoryOrder,
    ) -> PseudoId {
        self.refuse_atomic_in_segment(elem_typ);
        let bytes = self.types.byte_size(elem_typ);
        if bytes.get() == 0 {
            return value;
        }
        if let Some((width, access_typ, via_temp)) = self.atomic_hardware_access(elem_typ) {
            if !via_temp {
                self.emit_hw_atomic_op(
                    Opcode::AtomicStore,
                    addr,
                    access_typ,
                    width,
                    Some(value),
                    order,
                );
                return value;
            }
            let val_addr = self.stage_atomic_value_addr(value, elem_typ);
            let raw = self.alloc_reg_pseudo();
            self.emit(Instruction::load(
                raw,
                val_addr,
                0,
                access_typ,
                width.bits(),
            ));
            self.emit_hw_atomic_op(
                Opcode::AtomicStore,
                addr,
                access_typ,
                width,
                Some(raw),
                order,
            );
            return if self.value_is_storage(elem_typ) {
                val_addr
            } else {
                value
            };
        }
        let val_addr = self.stage_atomic_value_addr(value, elem_typ);
        self.emit_libatomic_store(addr, val_addr, bytes, order);
        if self.value_is_storage(elem_typ) {
            val_addr
        } else {
            value
        }
    }

    /// Atomically exchange `value` of `elem_typ` into `addr` at `order`,
    /// returning the previous value.
    pub(crate) fn emit_atomic_exchange_at(
        &mut self,
        addr: PseudoId,
        value: PseudoId,
        elem_typ: TypeId,
        order: MemoryOrder,
    ) -> PseudoId {
        self.refuse_atomic_in_segment(elem_typ);
        let bytes = self.types.byte_size(elem_typ);
        if bytes.get() == 0 {
            return addr;
        }
        if let Some((width, access_typ, via_temp)) = self.atomic_hardware_access(elem_typ) {
            if !via_temp {
                return self.emit_hw_atomic_op(
                    Opcode::AtomicSwap,
                    addr,
                    access_typ,
                    width,
                    Some(value),
                    order,
                );
            }
            let val_addr = self.stage_atomic_value_addr(value, elem_typ);
            let raw = self.alloc_reg_pseudo();
            self.emit(Instruction::load(
                raw,
                val_addr,
                0,
                access_typ,
                width.bits(),
            ));
            let old_raw = self.emit_hw_atomic_op(
                Opcode::AtomicSwap,
                addr,
                access_typ,
                width,
                Some(raw),
                order,
            );
            let ret = self.frame_temp_addr("__aret", elem_typ);
            self.emit(Instruction::store(
                old_raw,
                ret,
                0,
                access_typ,
                width.bits(),
            ));
            if self.value_is_storage(elem_typ) {
                return ret;
            }
            let res = self.alloc_reg_pseudo();
            self.emit(Instruction::load(
                res,
                ret,
                0,
                elem_typ,
                self.types.value_bits(elem_typ),
            ));
            return res;
        }
        let val_addr = self.stage_atomic_value_addr(value, elem_typ);
        let ret = self.frame_temp_addr("__aret", elem_typ);
        self.emit_libatomic_exchange_into(addr, val_addr, ret, bytes, order);
        if self.value_is_storage(elem_typ) {
            return ret;
        }
        let res = self.alloc_reg_pseudo();
        self.emit(Instruction::load(
            res,
            ret,
            0,
            elem_typ,
            self.types.value_bits(elem_typ),
        ));
        res
    }

    /// An atomic read of `lv`, as every ordinary rvalue use of an `_Atomic`
    /// object must be.
    pub(crate) fn emit_atomic_load(&mut self, lv: &AtomicLvalue) -> PseudoId {
        self.emit_atomic_load_at(lv.addr, lv.elem_typ, OPERATOR_ORDER)
    }

    /// An atomic store, returning the stored value so that `x = v` still has
    /// the value of `v` as an expression.
    pub(crate) fn emit_atomic_store(&mut self, lv: &AtomicLvalue, value: PseudoId) -> PseudoId {
        self.emit_atomic_store_at(lv.addr, value, lv.elem_typ, OPERATOR_ORDER)
    }

    /// The atomic opcode implementing `op` directly, if the hardware has one.
    fn atomic_opcode_for(op: Opcode) -> Option<Opcode> {
        Some(match op {
            Opcode::Add => Opcode::AtomicFetchAdd,
            Opcode::Sub => Opcode::AtomicFetchSub,
            Opcode::And => Opcode::AtomicFetchAnd,
            Opcode::Or => Opcode::AtomicFetchOr,
            Opcode::Xor => Opcode::AtomicFetchXor,
            _ => return None,
        })
    }

    /// Perform `old <op> value` atomically at `order` and return the **old**
    /// value.
    ///
    /// Uses a native hardware fetch-and-op when the width is lock-free and
    /// congruent with the C semantics, and otherwise builds a CAS retry loop
    /// (which in turn uses hardware `AtomicCas` for lock-free widths and
    /// `libatomic`'s `__atomic_compare_exchange` for wider types such as
    /// 16-byte `__int128` and `long double`).
    pub(crate) fn emit_atomic_rmw(
        &mut self,
        lv: &AtomicLvalue,
        ca: &CompoundAssign,
        value: PseudoId,
        order: MemoryOrder,
    ) -> PseudoId {
        self.refuse_atomic_in_segment(lv.elem_typ);
        if let Some((width, access_typ, via_temp)) = self.atomic_hardware_access(lv.elem_typ) {
            if !via_temp {
                if let Some(atomic_op) = self.native_rmw_opcode(ca) {
                    let value = if ca.is_ptr_arith {
                        value
                    } else {
                        self.emit_convert(value, ca.value_typ, ca.target_typ)
                    };
                    return self.emit_hw_atomic_op(
                        atomic_op,
                        lv.addr,
                        access_typ,
                        width,
                        Some(value),
                        order,
                    );
                }
            }
        }
        self.emit_atomic_cas_loop(lv, ca, value, order)
    }

    /// The native atomic instruction that computes `ca` *exactly*, if one
    /// does.
    fn native_rmw_opcode(&self, ca: &CompoundAssign) -> Option<Opcode> {
        if ca.invert || self.types.kind(ca.target_typ) == TypeKind::Bool {
            return None;
        }
        let arith_type = compound_assign_arith_type(self.types, ca);
        Self::atomic_opcode_for(compound_assign_opcode(self.types, ca.op, arith_type))
    }

    /// One compare-exchange of the `elem_typ` object at `addr` against the
    /// value at `exp_addr`, storing `desired` on success, at `(succ, fail)`.
    /// Returns whether it succeeded; on failure the observed value is written
    /// back through `exp_addr`.
    pub(crate) fn emit_atomic_cas_at(
        &mut self,
        addr: PseudoId,
        exp_addr: PseudoId,
        desired: PseudoId,
        elem_typ: TypeId,
        succ: MemoryOrder,
        fail: MemoryOrder,
    ) -> PseudoId {
        self.refuse_atomic_in_segment(elem_typ);
        let bytes = self.types.byte_size(elem_typ);
        if bytes.get() == 0 {
            return self.emit_const(1, self.types.bool_id);
        }
        if let Some((width, access_typ, via_temp)) = self.atomic_hardware_access(elem_typ) {
            let combined = combine_cas_orders(succ, fail);
            let des = if via_temp {
                let des_addr = self.stage_atomic_value_addr(desired, elem_typ);
                let raw = self.alloc_reg_pseudo();
                self.emit(Instruction::load(
                    raw,
                    des_addr,
                    0,
                    access_typ,
                    width.bits(),
                ));
                raw
            } else {
                desired
            };
            return self.emit_hw_atomic_cas(addr, exp_addr, des, width, combined);
        }
        let des_addr = self.stage_atomic_value_addr(desired, elem_typ);
        self.emit_libatomic_cas(addr, exp_addr, des_addr, bytes, succ, fail)
    }

    /// A fence at the order `order` names, against whom `scope` says.
    ///
    /// Evaluates `order` for any side effects, then stores only the resolved
    /// `MemoryOrder` in `extra.memory_order` (no duplicate `src` operand).
    pub(crate) fn emit_fence(&mut self, order: &Expr, scope: FenceScope) -> PseudoId {
        let _ = self.linearize_expr(order);
        let result = self.alloc_pseudo();
        let mut fence = Instruction::new(Opcode::Fence)
            .with_target(result)
            .with_type(self.types.void_id)
            .with_memory_order(self.atomic_order(order, OrderedAccess::Fence));
        fence.extra_mut().fence_scope = scope;
        self.emit(fence);
        result
    }

    /// The CAS retry loop described on `emit_atomic_rmw`.
    fn emit_atomic_cas_loop(
        &mut self,
        lv: &AtomicLvalue,
        ca: &CompoundAssign,
        value: PseudoId,
        order: MemoryOrder,
    ) -> PseudoId {
        let elem_typ = lv.elem_typ;
        let bits = self.types.value_bits(elem_typ);
        let fail_order = seed_load_order(order);

        let exp_addr = self.frame_temp_addr("__casexp", elem_typ);
        self.emit_atomic_load_into(lv.addr, exp_addr, elem_typ, fail_order);

        let loop_bb = self.alloc_bb();
        let done_bb = self.alloc_bb();

        let entry_bb = self.current_or_unreachable_bb();
        self.emit(Instruction::br(loop_bb));
        self.link_bb(entry_bb, loop_bb);
        self.switch_bb(loop_bb);

        let old = self.alloc_reg_pseudo();
        self.emit(Instruction::load(old, exp_addr, 0, elem_typ, bits));
        let new = self.compound_assign_value(ca, old, value);

        let ok = self.emit_atomic_cas_at(lv.addr, exp_addr, new, elem_typ, order, fail_order);

        let cas_bb = self.current_or_unreachable_bb();
        self.emit(Instruction::cbr(ok, done_bb, loop_bb));
        self.link_bb(cas_bb, done_bb);
        self.link_bb(cas_bb, loop_bb);
        self.switch_bb(done_bb);

        let result = self.alloc_reg_pseudo();
        self.emit(Instruction::load(result, exp_addr, 0, elem_typ, bits));
        result
    }

    /// Compute one step of `(*exp_addr) binop rhs` in complex type `common`
    /// and convert back to `target_typ` (returning a detached complex temp
    /// address when `target_typ` is `_Complex`, or a scalar value when
    /// `target_typ` is a real arithmetic type).
    fn atomic_complex_step(
        &mut self,
        exp_addr: PseudoId,
        target_typ: TypeId,
        common: TypeId,
        binop: BinaryOp,
        rhs: PseudoId,
    ) -> PseudoId {
        let target_is_complex = self.types.is_complex(target_typ);
        let lhs = if target_is_complex {
            self.complex_addr_at_precision(exp_addr, target_typ, common)
        } else {
            let bits = self.types.value_bits(target_typ);
            let old = self.alloc_reg_pseudo();
            self.emit(Instruction::load(old, exp_addr, 0, target_typ, bits));
            self.promote_real_value_to_complex(old, target_typ, common)
        };
        let computed = self.emit_complex_binary(binop, lhs, rhs, common);
        if target_is_complex {
            self.complex_addr_at_precision(computed, common, target_typ)
        } else {
            self.complex_to_real_at(computed, common, target_typ)
        }
    }

    /// Atomic compound assignment involving a `_Complex` operand (either
    /// `_Atomic _Complex op= rhs` or `_Atomic real op= _Complex`) via a CAS
    /// retry loop, returning the new value (detached copy address for complex
    /// targets, scalar value for real targets).
    fn emit_atomic_complex_compound_assign(
        &mut self,
        lv: &AtomicLvalue,
        binop: BinaryOp,
        value: &Expr,
    ) -> PseudoId {
        let target_typ = lv.elem_typ;
        let common = self.types.common_type(target_typ, self.expr_type(value));
        let rhs = self.linearize_converted(value, common);

        let exp_addr = self.frame_temp_addr("__casexp", target_typ);
        self.emit_atomic_load_into(lv.addr, exp_addr, target_typ, OPERATOR_ORDER);

        let loop_bb = self.alloc_bb();
        let done_bb = self.alloc_bb();

        let entry_bb = self.current_or_unreachable_bb();
        self.emit(Instruction::br(loop_bb));
        self.link_bb(entry_bb, loop_bb);
        self.switch_bb(loop_bb);

        let new_val = self.atomic_complex_step(exp_addr, target_typ, common, binop, rhs);

        let ok = self.emit_atomic_cas_at(
            lv.addr,
            exp_addr,
            new_val,
            target_typ,
            OPERATOR_ORDER,
            OPERATOR_ORDER,
        );

        let cas_bb = self.current_or_unreachable_bb();
        self.emit(Instruction::cbr(ok, done_bb, loop_bb));
        self.link_bb(cas_bb, done_bb);
        self.link_bb(cas_bb, loop_bb);
        self.switch_bb(done_bb);

        // `loop_bb` strictly dominates `done_bb` and `emit_atomic_cas_at`
        // never mutates `new_val`, so the winning iteration's value is ready.
        new_val
    }
}

impl Linearizer<'_> {
    /// Lower `target op= value` when `target` is an `_Atomic` lvalue.
    ///
    /// Returns `None` for anything non-atomic so the caller keeps its ordinary
    /// path. The value of the expression is the value stored, per C17
    /// 6.5.16p3, which for a compound assignment is the *new* value -- the
    /// read-modify-write returns the old one, so the operation is re-applied
    /// locally. That is not a second access to the object.
    pub(crate) fn try_emit_atomic_assign(
        &mut self,
        op: AssignOp,
        target: &Expr,
        value: &Expr,
    ) -> Option<PseudoId> {
        let target_typ = target.typ?;
        if !self.is_atomic_type(target_typ) {
            return None;
        }

        let lv = self.atomic_lvalue(target)?;
        if op == AssignOp::Assign {
            let converted = self.linearize_converted(value, target_typ);
            return Some(self.emit_atomic_store(&lv, converted));
        }

        let value_typ = self.expr_type(value);
        if self.types.is_complex(target_typ) || self.types.is_complex(value_typ) {
            if let Some(binop) = op.binary_op().filter(|b| {
                matches!(
                    b,
                    BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul | BinaryOp::Div
                )
            }) {
                return Some(self.emit_atomic_complex_compound_assign(&lv, binop, value));
            }
        }

        let rhs = self.linearize_expr(value);

        // Pointer arithmetic scales by the element size. The ordinary path does
        // this *after* the point we branched from, so it has to be repeated.
        let is_ptr_arith = self.types.kind(target_typ) == TypeKind::Pointer
            && self.types.is_integer(value_typ)
            && matches!(op, AssignOp::AddAssign | AssignOp::SubAssign);
        let (operand, value_typ) = if is_ptr_arith {
            let scale = self.pointer_step_bytes(target, target_typ);
            (
                self.scale_pointer_addend(scale, value_typ, rhs),
                self.types.long_id,
            )
        } else {
            (rhs, value_typ)
        };

        let ca = CompoundAssign {
            is_ptr_arith,
            ..CompoundAssign::new(op, lv.elem_typ, value_typ)
        };
        let old = self.emit_atomic_rmw(&lv, &ca, operand, OPERATOR_ORDER);
        Some(self.compound_assign_value(&ca, old, operand))
    }

    /// Scale an integer addend by the pointee stride, for `p += n` and atomic
    /// fetch-add/sub on pointer objects.
    pub(crate) fn scale_pointer_addend(
        &mut self,
        scale: PseudoId,
        value_typ: TypeId,
        rhs: PseudoId,
    ) -> PseudoId {
        let extended = self.emit_convert(rhs, value_typ, self.types.long_id);
        let scaled = self.alloc_reg_pseudo();
        self.emit(Instruction::binop(
            Opcode::Mul,
            scaled,
            extended,
            scale,
            self.types.long_id,
            self.types.value_bits(self.types.long_id),
        ));
        scaled
    }
}

impl Linearizer<'_> {
    /// Lower `++x` / `x++` / `--x` / `x--` when `x` is an `_Atomic` lvalue.
    ///
    /// `prefix` selects which value the expression has: the new one for a
    /// prefix operator, the old one for a postfix operator. Only the
    /// read-modify-write itself has to be atomic -- recomputing the new value
    /// from the old one afterwards operates on a register copy and is not a
    /// second access to the object.
    pub(crate) fn try_emit_atomic_incdec(
        &mut self,
        operand: &Expr,
        is_inc: bool,
        prefix: bool,
    ) -> Option<PseudoId> {
        let typ = operand.typ?;
        if !self.is_atomic_type(typ) {
            return None;
        }

        let lv = self.atomic_lvalue(operand)?;

        // A pointer steps by one element; everything else by one. C17
        // 6.5.3.1p2 defines `++E` as `E += 1`, so the step is the right
        // operand of a compound assignment and the same helper applies --
        // including its conversion of the result, which is what makes `++b` on
        // an `_Atomic _Bool` still yield 0 or 1.
        let is_ptr_arith = self.types.kind(typ) == TypeKind::Pointer;
        let delta = self.incdec_delta(operand, typ);
        let delta_typ = if is_ptr_arith {
            self.types.long_id
        } else {
            typ
        };
        let op = if is_inc {
            AssignOp::AddAssign
        } else {
            AssignOp::SubAssign
        };
        let ca = CompoundAssign {
            is_ptr_arith,
            ..CompoundAssign::new(op, lv.elem_typ, delta_typ)
        };

        let old = self.emit_atomic_rmw(&lv, &ca, delta, OPERATOR_ORDER);
        if !prefix {
            return Some(old);
        }
        Some(self.compound_assign_value(&ca, old, delta))
    }

    /// The amount `++`/`--` steps by: the pointee size (runtime stride for
    /// variably modified pointees) for a pointer, else 1.
    pub(crate) fn incdec_delta(&mut self, operand: &Expr, typ: TypeId) -> PseudoId {
        if self.types.kind(typ) == TypeKind::Pointer {
            return self.pointer_step_bytes(operand, typ);
        }
        if self.types.is_float(typ) {
            return self.emit_fconst(FloatVal::from_f64(1.0), typ);
        }
        self.emit_const(1, typ)
    }
}

#[cfg(test)]
mod tests {
    use super::super::linearize::test_linearize::linearize_source;
    use super::{FenceScope, MemoryOrder, Opcode};
    use crate::target::Target;

    /// The memory order recorded on every atomic instruction of `f`, in
    /// emission order. There is no preprocessor here, so orders are spelled
    /// as their values: 0 relaxed .. 5 seq-cst.
    fn orders(src: &str) -> Vec<(Opcode, MemoryOrder)> {
        let module = linearize_source(src, &Target::host());
        let func = module.functions.iter().find(|f| f.name == "f").unwrap();
        func.blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .filter(|i| i.op.name().starts_with("atomic") || i.op == Opcode::Fence)
            .map(|i| (i.op, i.extra().memory_order))
            .collect()
    }

    fn cas(success: &str, failure: &str) -> MemoryOrder {
        let src = format!(
            "int f(int *p, int *e, int o) {{ \
               return __atomic_compare_exchange_n(p, e, 1, 0, {success}, {failure}); }}"
        );
        let found = orders(&src);
        assert_eq!(found.len(), 1, "{found:?}");
        assert_eq!(found[0].0, Opcode::AtomicCas);
        found[0].1
    }

    #[test]
    fn a_read_modify_write_keeps_its_order() {
        use MemoryOrder::*;
        let src = "int f(int *p) { return __atomic_fetch_add(p, 1, 0) \
                   + __atomic_sub_fetch(p, 1, 2) + __atomic_exchange_n(p, 1, 3); }";
        assert_eq!(
            orders(src),
            [
                (Opcode::AtomicFetchAdd, Relaxed),
                (Opcode::AtomicFetchSub, Acquire),
                (Opcode::AtomicSwap, Release),
            ]
        );
    }

    /// `nand` has no native form: a seed load and a compare-exchange. The
    /// exchange runs at the order asked for; the seed load at the half of it
    /// a load can have.
    #[test]
    fn the_cas_loop_runs_at_the_order_asked_for() {
        use MemoryOrder::*;
        for (value, seed, exchange) in [
            (0, Relaxed, Relaxed),
            (3, Relaxed, Release),
            (4, Acquire, AcqRel),
            (5, SeqCst, SeqCst),
        ] {
            let src = format!("int f(int *p) {{ return __atomic_fetch_nand(p, 1, {value}); }}");
            assert_eq!(
                orders(&src),
                [(Opcode::AtomicLoad, seed), (Opcode::AtomicCas, exchange)],
                "order {value}"
            );
        }
    }

    /// An `_Atomic` operator is seq-cst (C17 6.5.16.2p3), CAS loop included.
    #[test]
    fn an_atomic_operator_is_seq_cst() {
        use MemoryOrder::*;
        let src = "_Atomic float g; void f(void) { g *= 2; }";
        assert_eq!(
            orders(src),
            [(Opcode::AtomicLoad, SeqCst), (Opcode::AtomicCas, SeqCst)]
        );
    }

    /// gcc's rules: a failure order stronger than the success order, or a
    /// release failure order, makes the exchange seq-cst; a release that
    /// acquires on failure is acq-rel; otherwise the success order stands.
    #[test]
    fn a_compare_exchange_combines_its_two_orders() {
        use MemoryOrder::*;
        assert_eq!(cas("0", "0"), Relaxed);
        assert_eq!(cas("2", "1"), Acquire);
        // consume is promoted to acquire before the orders are compared
        assert_eq!(cas("1", "2"), Consume);
        assert_eq!(cas("3", "0"), Release);
        assert_eq!(cas("3", "2"), AcqRel);
        assert_eq!(cas("0", "1"), SeqCst);
        assert_eq!(cas("2", "5"), SeqCst);
        assert_eq!(cas("5", "3"), SeqCst);
        assert_eq!(cas("4", "4"), SeqCst);
        assert_eq!(cas("4", "0"), AcqRel);
    }

    /// What gcc's `get_memmodel` does: a non-constant order, an order out of
    /// range, and an order the access cannot have are all seq-cst; a
    /// constant expression is as good as a literal.
    #[test]
    fn an_order_gcc_would_not_take_is_seq_cst() {
        use MemoryOrder::*;
        let load = |order: &str| {
            orders(&format!(
                "int f(int *p, int o) {{ return __atomic_load_n(p, {order}); }}"
            ))
        };
        assert_eq!(load("1 + 1"), [(Opcode::AtomicLoad, Acquire)]);
        assert_eq!(load("o"), [(Opcode::AtomicLoad, SeqCst)]);
        assert_eq!(load("9"), [(Opcode::AtomicLoad, SeqCst)]);
        assert_eq!(load("3"), [(Opcode::AtomicLoad, SeqCst)]);
        assert_eq!(cas("o", "0"), SeqCst);
        assert_eq!(cas("5", "o"), SeqCst);
        let store = "void f(int *p) { __atomic_store_n(p, 1, 2); __atomic_clear(p, 0); }";
        assert_eq!(
            orders(store),
            [
                (Opcode::AtomicStore, SeqCst),
                (Opcode::AtomicStore, Relaxed)
            ]
        );
        let fence = "void f(void) { __atomic_thread_fence(3); }";
        assert_eq!(orders(fence), [(Opcode::Fence, Release)]);
    }

    /// Every spelling of a fence records whom it orders against, alongside
    /// its order.
    #[test]
    fn a_fence_records_its_scope() {
        let src = "void f(void) { __atomic_thread_fence(2); __atomic_signal_fence(3); \
                   __c11_atomic_thread_fence(4); __c11_atomic_signal_fence(5); }";
        let module = linearize_source(src, &Target::host());
        let scopes: Vec<_> = module.functions[0]
            .blocks
            .iter()
            .flat_map(|b| b.insns.iter())
            .filter(|i| i.op == Opcode::Fence)
            .map(|i| (i.extra().fence_scope, i.extra().memory_order))
            .collect();
        use FenceScope::*;
        use MemoryOrder::*;
        assert_eq!(
            scopes,
            [
                (Thread, Acquire),
                (Signal, Release),
                (Thread, AcqRel),
                (Signal, SeqCst)
            ]
        );
    }
}
