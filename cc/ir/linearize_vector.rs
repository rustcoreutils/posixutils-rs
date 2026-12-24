//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// GNU `vector_size` values.
//
// A vector travels by address, as a complex value does: every expression of
// vector type linearizes to the address of storage holding its lanes -- the
// object itself for a name, a member or an element, a fresh frame temporary
// for anything computed. An operation the target computes with packed
// instructions (`arch::simd::native`) is one `Opcode::Simd` on the operands'
// whole bits, held in a register-sized carrier (binary128 or `double`); any
// other reads each operand's lanes, computes each lane with the scalar opcode
// of the lane type, and stores the result into a temporary.
//

use super::linearize::{BlockVolatility, Linearizer};
use super::{Instruction, Opcode, PseudoId, ShuffleIndices, SimdOp};
use crate::abi::{get_abi_for_conv, CallingConv};
use crate::float::FloatVal;
use crate::ir::Access;
use crate::parse::ast::{AssignOp, BinaryOp, Expr, ShuffleSelector, UnaryOp};
use crate::types::{TypeId, TypeKind};
use crate::units::Bits;

/// Which operands of a shuffle its lanes come from.
#[derive(Clone, Copy)]
enum ShuffleFrom {
    First,
    Second,
    Both,
}

/// Where an operand's lane `i` comes from.
#[derive(Clone, Copy)]
enum Lanes {
    /// A vector: lane `i` is at `addr + i * size(lane)`, of type `lane`.
    Vector { addr: PseudoId, lane: TypeId },
    /// A scalar spread across every lane, converted once.
    Splat(PseudoId),
}

impl Linearizer<'_> {
    /// The type the convention `conv` passes and returns vectors of type
    /// `vec` as (`Abi::vector_carrier`).
    pub(crate) fn vector_carrier(&self, vec: TypeId, conv: CallingConv) -> TypeId {
        get_abi_for_conv(conv, self.target).vector_carrier(vec, self.types)
    }

    /// `typ`, or the carrier of `typ` if it is a vector: what a parameter or
    /// argument of type `typ` travels as.
    pub(crate) fn abi_type(&self, typ: TypeId, conv: CallingConv) -> TypeId {
        if self.types.is_vector(typ) {
            self.vector_carrier(typ, conv)
        } else {
            typ
        }
    }

    /// `typ`, or what a vector of type `typ` is returned as
    /// (`Abi::vector_return_carrier`): what a return value of type `typ`
    /// travels as.
    pub(crate) fn abi_return_type(&self, typ: TypeId, conv: CallingConv) -> TypeId {
        if !self.types.is_vector(typ) {
            return typ;
        }
        get_abi_for_conv(conv, self.target).vector_return_carrier(typ, self.types)
    }

    /// The vector `vec` is widened to, lane by lane, to be returned under
    /// `conv` (`Abi::vector_return_widened`).
    fn vector_return_widened(&self, vec: TypeId, conv: CallingConv) -> Option<TypeId> {
        get_abi_for_conv(conv, self.target).vector_return_widened(vec, self.types)
    }

    /// The value a function returning the vector of type `vec` at `addr`
    /// returns, as its return `carrier`: the vector's bits, or those of the
    /// vector it is widened to.
    pub(crate) fn vector_return_value(
        &mut self,
        addr: PseudoId,
        vec: TypeId,
        carrier: TypeId,
        conv: CallingConv,
    ) -> PseudoId {
        let addr = match self.vector_return_widened(vec, conv) {
            Some(widened) => self.convert_vector_at(addr, vec, widened),
            None => addr,
        };
        let returned = self.vector_return_widened(vec, conv).unwrap_or(vec);
        self.vector_to_carrier(addr, returned, carrier)
    }

    /// The vector of type `vec` a call under `conv` returned as `carrier` in
    /// `result` ([`Self::vector_call_result`]), narrowed back where it was
    /// returned widened.
    pub(crate) fn vector_returned(
        &mut self,
        result: PseudoId,
        carrier: TypeId,
        vec: TypeId,
        conv: CallingConv,
    ) -> PseudoId {
        match self.vector_return_widened(vec, conv) {
            Some(widened) => {
                let wide = self.vector_from_carrier(result, carrier, widened);
                self.convert_vector_at(wide, widened, vec)
            }
            None => self.vector_call_result(result, carrier, vec),
        }
    }

    /// Whether `carrier` travels as an aggregate, by address, rather than as
    /// a value in a register.
    fn carrier_is_aggregate(&self, carrier: TypeId) -> bool {
        matches!(self.types.kind(carrier), TypeKind::Struct | TypeKind::Union)
    }

    /// A vector argument, as the convention passes it: the value of its
    /// carrier, loaded from the vector's lanes, or -- for a carrier that is
    /// an aggregate -- the vector's address under the carrier's type, copied
    /// first where the convention passes it by reference.
    pub(crate) fn lower_vector_arg(&mut self, a: &Expr, conv: CallingConv) -> (PseudoId, TypeId) {
        let vec = self.expr_type(a);
        let carrier = self.vector_carrier(vec, conv);
        let addr = self.vector_addr(a);
        if !self.carrier_is_aggregate(carrier) {
            return (self.vector_to_carrier(addr, vec, carrier), carrier);
        }
        let val = if self.passed_by_reference(carrier, conv) {
            let vol = self.block_volatility(carrier, vec);
            self.argument_copy(addr, carrier, true, vol)
        } else {
            addr
        };
        (val, carrier)
    }

    /// The bits of the vector of type `vec` at `addr`, as a value of the
    /// scalar `carrier`. An integer carrier wider than the vector -- Darwin
    /// passes a one-byte `v1qi` as an `unsigned int` -- is the vector's own
    /// bytes, zero-extended: loading the carrier's width read past the
    /// vector.
    pub(crate) fn vector_to_carrier(
        &mut self,
        addr: PseudoId,
        vec: TypeId,
        carrier: TypeId,
    ) -> PseudoId {
        let bytes = self.types.byte_size(vec);
        let narrow = bytes < self.types.byte_size(carrier) && self.types.is_integer(carrier);
        let typ = if narrow {
            crate::abi::small_vector_bits(bytes, self.types)
        } else {
            carrier
        };
        let value = self.alloc_reg_pseudo();
        let bits = self.types.value_bits(typ);
        self.emit(Instruction::load(value, addr, 0, typ, bits));
        self.emit_convert(value, typ, carrier)
    }

    /// The vector of type `vec` whose bits are `value`, of the scalar
    /// `carrier`: stored to a fresh temporary, whose address is the vector.
    pub(crate) fn vector_from_carrier(
        &mut self,
        value: PseudoId,
        carrier: TypeId,
        vec: TypeId,
    ) -> PseudoId {
        let result = self.frame_temp_addr("__vec", vec);
        let bits = self.types.value_bits(carrier);
        self.emit(Instruction::store(value, result, 0, carrier, bits));
        result
    }

    /// The vector of type `vec` a call returning its `carrier` produced in
    /// `result`: the carrier's bits, stored to a temporary, or the address
    /// of the aggregate the callee wrote through the hidden pointer.
    pub(crate) fn vector_call_result(
        &mut self,
        result: PseudoId,
        carrier: TypeId,
        vec: TypeId,
    ) -> PseudoId {
        if self.carrier_is_aggregate(carrier) {
            self.rvalue_addr(result, carrier)
        } else {
            self.vector_from_carrier(result, carrier, vec)
        }
    }

    /// `__builtin_shuffle` and `__builtin_shufflevector`: lane `k` of the
    /// result is lane `index(k)` of `first` followed by `second`. A mask
    /// lane is taken modulo the lanes the operands hold together, as gcc
    /// does; a `-1` index of `__builtin_shufflevector` gives zero.
    pub(crate) fn linearize_vector_shuffle(
        &mut self,
        first: &Expr,
        second: Option<&Expr>,
        selector: &ShuffleSelector,
        result_typ: TypeId,
    ) -> PseudoId {
        if let ShuffleSelector::Indices(indices) = selector {
            if let Some((idx, from)) = self.native_shuffle(first, second, indices, result_typ) {
                // Both operands are evaluated; the shuffle reads the ones
                // its lanes come from.
                let a = self.vector_addr(first);
                let b = second.map(|e| self.vector_addr(e));
                let operands = match (from, b) {
                    (ShuffleFrom::Both, Some(b)) => vec![a, b],
                    (ShuffleFrom::Second, Some(b)) => vec![b],
                    _ => vec![a],
                };
                let values: Vec<PseudoId> = operands
                    .iter()
                    .map(|&addr| self.carrier_of(addr, result_typ))
                    .collect();
                let (value, mut insn) = self.simd_insn(SimdOp::Shuffle, &values, result_typ);
                insn.extra_mut().shuffle = Some(idx);
                self.emit(insn);
                return self.simd_result(value, result_typ, result_typ);
            }
        }
        let (lane, count, size) = self.vector_shape(result_typ);
        let in_typ = self.expr_type(first);
        let (_, in_count, _) = self.vector_shape(in_typ);
        let a = self.vector_addr(first);
        let b = second.map(|e| self.vector_addr(e));
        let mask = match selector {
            ShuffleSelector::Mask(m) => {
                Some((self.vector_addr(m), self.vector_shape(self.expr_type(m))))
            }
            ShuffleSelector::Indices(_) => None,
        };
        let result = self.frame_temp_addr("__vec", result_typ);
        let bits = self.types.value_bits(lane);
        let long = self.types.long_id;
        for k in 0..count {
            let value = match (selector, mask) {
                (ShuffleSelector::Indices(indices), _) => match indices[k] {
                    None => self.emit_const(0, lane),
                    Some(i) => {
                        let i = i as usize;
                        // The operands may differ in length.
                        let (base, i) = if i < in_count {
                            (a, i)
                        } else {
                            (b.unwrap_or(a), i - in_count)
                        };
                        self.load_lane(base, i as i64 * size, lane)
                    }
                },
                (ShuffleSelector::Mask(_), Some((maddr, (mlane, _, msize)))) => {
                    // The index, wrapped to the lanes there are.
                    let m = self.load_lane(maddr, k as i64 * msize, mlane);
                    let m = self.emit_convert(m, mlane, long);
                    let total = if b.is_some() { 2 * in_count } else { in_count };
                    let wrap = self.emit_const(total as i128 - 1, long);
                    let idx = self.emit_binary(BinaryOp::BitAnd, m, wrap, long, long);
                    let within = self.emit_const(in_count as i128 - 1, long);
                    let lane_idx = self.emit_binary(BinaryOp::BitAnd, idx, within, long, long);
                    let stride = self.emit_const(size as i128, long);
                    let offset = self.emit_binary(BinaryOp::Mul, lane_idx, stride, long, long);
                    let from_a = self.lane_at(a, offset, lane);
                    match b {
                        None => from_a,
                        Some(b) => {
                            let from_b = self.lane_at(b, offset, lane);
                            let n = self.emit_const(in_count as i128, long);
                            let high = self.emit_binary(BinaryOp::BitAnd, idx, n, long, long);
                            let zero = self.emit_const(0, long);
                            let int = self.types.int_id;
                            let in_b = self.emit_binary(BinaryOp::Ne, high, zero, int, long);
                            let chosen = self.alloc_reg_pseudo();
                            self.emit(Instruction::select(
                                chosen, in_b, from_b, from_a, lane, bits,
                            ));
                            chosen
                        }
                    }
                }
                (ShuffleSelector::Mask(_), None) => unreachable!("a mask has an address"),
            };
            self.emit(Instruction::store(
                value,
                result,
                k as i64 * size,
                lane,
                bits,
            ));
        }
        result
    }

    /// The packed shuffle of `__builtin_shufflevector`'s constant `indices`
    /// of `first` (and `second`), when the result is the operands' own shape
    /// and the target has an instruction for it, and which operands its
    /// lanes come from: a shuffle of one operand's lanes takes that operand
    /// alone, its indices counted within it.
    fn native_shuffle(
        &self,
        first: &Expr,
        second: Option<&Expr>,
        indices: &[Option<u32>],
        result_typ: TypeId,
    ) -> Option<(ShuffleIndices, ShuffleFrom)> {
        let same_shape = |e: &Expr| {
            let t = self.expr_type(e);
            self.types.byte_size(t) == self.types.byte_size(result_typ)
                && self.types.vector_lanes(t).map(|(_, n)| n)
                    == self.types.vector_lanes(result_typ).map(|(_, n)| n)
        };
        if !same_shape(first) || !second.is_none_or(same_shape) || indices.len() > 16 {
            return None;
        }
        let n = indices.len() as u32;
        let picked = || indices.iter().flatten();
        let (from, indices): (ShuffleFrom, Vec<Option<u32>>) = if picked().all(|&i| i < n) {
            (ShuffleFrom::First, indices.to_vec())
        } else if picked().all(|&i| i >= n) {
            let within = indices.iter().map(|i| i.map(|i| i - n)).collect();
            (ShuffleFrom::Second, within)
        } else {
            (ShuffleFrom::Both, indices.to_vec())
        };
        let idx = ShuffleIndices::new(&indices);
        crate::arch::simd::native_shuffle(self.target, self.isa, &idx, result_typ, self.types)
            .then_some((idx, from))
    }

    /// `__builtin_convertvector`: each lane converted, as by a cast.
    pub(crate) fn linearize_convert_vector(
        &mut self,
        value: &Expr,
        result_typ: TypeId,
    ) -> PseudoId {
        let from_typ = self.expr_type(value);
        let src = self.vector_addr(value);
        if let Some(op) = self.native_convert(from_typ, result_typ) {
            return self.emit_simd(op, &[src], result_typ, result_typ);
        }
        self.convert_vector_at(src, from_typ, result_typ)
    }

    /// The packed conversion from vectors of `from` to `to`: between
    /// integer and floating lanes of one width, where the target has it.
    fn native_convert(&self, from: TypeId, to: TypeId) -> Option<SimdOp> {
        let (from_lane, from_n) = self.types.vector_lanes(from)?;
        let (to_lane, to_n) = self.types.vector_lanes(to)?;
        if from_n != to_n || self.types.byte_size(from_lane) != self.types.byte_size(to_lane) {
            return None;
        }
        let op = match (self.types.is_float(from_lane), self.types.is_float(to_lane)) {
            (false, true) if self.types.is_unsigned(from_lane) => SimdOp::CvtUF,
            (false, true) => SimdOp::CvtSF,
            (true, false) if self.types.is_unsigned(to_lane) => SimdOp::CvtFU,
            (true, false) => SimdOp::CvtFS,
            _ => return None,
        };
        self.simd_native(op, to).then_some(op)
    }

    /// The vector at `src`, of type `from_typ`, with each lane converted to
    /// those of `result_typ`, as by a cast.
    fn convert_vector_at(
        &mut self,
        src: PseudoId,
        from_typ: TypeId,
        result_typ: TypeId,
    ) -> PseudoId {
        let (to, count, to_size) = self.vector_shape(result_typ);
        let (from, _, from_size) = self.vector_shape(from_typ);
        let result = self.frame_temp_addr("__vec", result_typ);
        let bits = self.types.value_bits(to);
        for k in 0..count {
            let v = self.load_lane(src, k as i64 * from_size, from);
            let v = self.emit_convert(v, from, to);
            self.emit(Instruction::store(v, result, k as i64 * to_size, to, bits));
        }
        result
    }

    /// The lane of type `lane` at `addr + offset`.
    fn load_lane(&mut self, addr: PseudoId, offset: i64, lane: TypeId) -> PseudoId {
        let bits = self.types.value_bits(lane);
        let value = self.alloc_reg_pseudo();
        self.emit(Instruction::load(value, addr, offset, lane, bits));
        value
    }

    /// The lane of type `lane` at `addr` plus the run-time byte `offset`.
    fn lane_at(&mut self, addr: PseudoId, offset: PseudoId, lane: TypeId) -> PseudoId {
        let long = self.types.long_id;
        let at = self.emit_binary(BinaryOp::Add, addr, offset, long, long);
        self.load_lane(at, 0, lane)
    }

    /// `__builtin_constant_p` of the vector expression `e`, whose
    /// discardability the caller has checked: 1 when every lane is a
    /// constant, as gcc answers a vector of constants once optimized.
    ///
    /// A vector travels by address, and an address is no constant, so the
    /// question is asked of each lane -- one `ConstantP` per lane load, which
    /// load forwarding turns into the stored value for `sccp` to answer --
    /// and the answers are and-ed. A lane `sccp` never answers is 0 in
    /// `ir::lower`, and so is the whole.
    pub(crate) fn vector_constant_p(&mut self, e: &Expr) -> PseudoId {
        let int = self.types.int_id;
        let (lane, count, size) = self.vector_shape(self.expr_type(e));
        let addr = self.vector_addr(e);
        let mut answer: Option<PseudoId> = None;
        for i in 0..count {
            let value = self.load_lane(addr, i as i64 * size, lane);
            let constant = self.alloc_reg_pseudo();
            self.emit(
                Instruction::new(Opcode::ConstantP)
                    .with_target(constant)
                    .with_src(value)
                    .with_type_and_size(int, Bits::new(32)),
            );
            answer = Some(match answer {
                Some(acc) => self.emit_binary(BinaryOp::BitAnd, acc, constant, int, int),
                None => constant,
            });
        }
        answer.unwrap_or_else(|| self.emit_const(1, int))
    }

    /// The lane type, lane count and lane size in bytes of vector `typ`.
    fn vector_shape(&self, typ: TypeId) -> (TypeId, usize, i64) {
        let (lane, count) = self
            .types
            .vector_lanes(typ)
            .expect("a vector expression has a vector type");
        (lane, count, self.types.byte_size(lane).to_i64())
    }

    /// The address of the lanes of vector expression `e`.
    pub(crate) fn vector_addr(&mut self, e: &Expr) -> PseudoId {
        self.linearize_expr(e)
    }

    /// Operand `e` as lanes of type `lane` -- a vector's own, or a scalar
    /// converted to `lane` once and spread.
    fn vector_lanes_of(&mut self, e: &Expr, lane: TypeId) -> Lanes {
        let typ = self.expr_type(e);
        if let Some((own, _)) = self.types.vector_lanes(typ) {
            return Lanes::Vector {
                addr: self.vector_addr(e),
                lane: own,
            };
        }
        let value = self.linearize_expr(e);
        Lanes::Splat(self.emit_convert(value, typ, lane))
    }

    /// Lane `i` of `lanes`, as a value of type `lane`.
    fn vector_lane(&mut self, lanes: Lanes, i: usize, lane: TypeId) -> PseudoId {
        match lanes {
            Lanes::Splat(value) => value,
            Lanes::Vector { addr, lane: own } => {
                let size = self.types.value_bits(own);
                let offset = i as i64 * i64::from(size.bytes_exact());
                let value = self.alloc_reg_pseudo();
                self.emit(Instruction::load(value, addr, offset, own, size));
                self.emit_convert(value, own, lane)
            }
        }
    }

    /// `left op right` with a vector operand, whose result has type
    /// `result_typ`: a vector of the operation's type, or of masks for a
    /// comparison. Two vectors of integer lanes differing in signedness
    /// compute at the left operand's lane type, which is the result's, but
    /// compare unsigned whichever side is unsigned, as gcc does.
    pub(crate) fn linearize_vector_binary(
        &mut self,
        op: BinaryOp,
        left: &Expr,
        right: &Expr,
        result_typ: TypeId,
    ) -> PseudoId {
        let left_typ = self.expr_type(left);
        let right_typ = self.expr_type(right);
        let vector_typ = if self.types.is_vector(left_typ) {
            left_typ
        } else {
            right_typ
        };
        let (mut lane, count, _) = self.vector_shape(vector_typ);
        if op.is_comparison() {
            lane = self.comparison_lane(lane, left_typ, right_typ);
        }
        let l = self.vector_lanes_of(left, lane);
        let r = self.vector_lanes_of(right, lane);
        self.vector_binary_of(op, l, r, (lane, count), vector_typ, result_typ)
    }

    /// `l op r`, lane by lane at `lane`, for `count` lanes, into a vector of
    /// `result_typ` -- with the target's packed instruction where it has one
    /// for the operation on `vector_typ` (`arch::simd::native`). The binary
    /// operators and their compound assignments both come here.
    fn vector_binary_of(
        &mut self,
        op: BinaryOp,
        l: Lanes,
        r: Lanes,
        (lane, count): (TypeId, usize),
        vector_typ: TypeId,
        result_typ: TypeId,
    ) -> PseudoId {
        if let Some(result) = self.native_binary(op, l, r, lane, vector_typ, result_typ) {
            return result;
        }
        let (result_lane, _, result_size) = self.vector_shape(result_typ);
        let result = self.frame_temp_addr("__vec", result_typ);
        let lane_bits = self.types.value_bits(result_lane);
        for i in 0..count {
            let a = self.vector_lane(l, i, lane);
            let b = self.vector_lane(r, i, lane);
            let value = if op.is_comparison() {
                // Each lane is all ones for true, as gcc's masks are.
                let int = self.types.int_id;
                let truth = self.emit_binary(op, a, b, int, lane);
                let zero = self.emit_const(0, int);
                let mask = self.emit_binary(BinaryOp::Sub, zero, truth, int, int);
                self.emit_convert(mask, int, result_lane)
            } else {
                self.emit_binary(op, a, b, lane, lane)
            };
            let offset = i as i64 * result_size;
            self.emit(Instruction::store(
                value,
                result,
                offset,
                result_lane,
                lane_bits,
            ));
        }
        result
    }

    /// The lane type a comparison of two vectors computes at: unsigned when
    /// either operand's integer lanes are.
    fn comparison_lane(&self, lane: TypeId, left: TypeId, right: TypeId) -> TypeId {
        if !self.types.is_vector(left) || !self.types.is_vector(right) {
            return lane;
        }
        let unsigned = [left, right]
            .into_iter()
            .filter_map(|v| self.types.vector_lanes(v))
            .any(|(l, _)| self.types.is_unsigned(l));
        if !unsigned || self.types.is_float(lane) {
            return lane;
        }
        self.types
            .unsigned_of_size(self.types.byte_size(lane).to_usize())
            .unwrap_or(lane)
    }

    /// `-v`, `+v` or `~v`, lane by lane.
    pub(crate) fn linearize_vector_unary(&mut self, op: UnaryOp, operand: &Expr) -> PseudoId {
        let typ = self.expr_type(operand);
        let (lane, count, size) = self.vector_shape(typ);
        let src = self.vector_lanes_of(operand, lane);
        if op != UnaryOp::Neg && op != UnaryOp::BitNot {
            // `+v` is the value itself, at a fresh place as any result is.
            return self.vector_copy(src, typ);
        }
        if let Lanes::Vector { addr, .. } = src {
            let simd = match (op, self.types.is_float(lane)) {
                (UnaryOp::Neg, true) => SimdOp::FNeg,
                (UnaryOp::Neg, false) => SimdOp::Neg,
                _ => SimdOp::Not,
            };
            if self.simd_native(simd, typ) {
                return self.emit_simd(simd, &[addr], typ, typ);
            }
        }
        let result = self.frame_temp_addr("__vec", typ);
        let bits = self.types.value_bits(lane);
        for i in 0..count {
            let a = self.vector_lane(src, i, lane);
            let value = self.emit_unary(op, a, lane);
            self.emit(Instruction::store(
                value,
                result,
                i as i64 * size,
                lane,
                bits,
            ));
        }
        result
    }

    /// A fresh copy of the vector `src` of type `typ`.
    fn vector_copy(&mut self, src: Lanes, typ: TypeId) -> PseudoId {
        let result = self.frame_temp_addr("__vec", typ);
        if let Lanes::Vector { addr, .. } = src {
            self.copy_vector(result, addr, typ, BlockVolatility::default());
        }
        result
    }

    /// The scalar type a vector of type `typ` is held in when it is one
    /// register's worth: binary128 for sixteen bytes (an XMM or Q register),
    /// `double` for eight. `None` for any other size.
    fn register_carrier(&self, typ: TypeId) -> Option<TypeId> {
        match self.types.byte_size(typ).to_usize() {
            16 => Some(self.types.float128_id),
            8 => Some(self.types.double_id),
            _ => None,
        }
    }

    /// The packed operation for C's `op` on lanes of type `lane`, and
    /// whether it takes the operands swapped: `a < b` is `b > a`.
    fn simd_binary(&self, op: BinaryOp, lane: TypeId) -> Option<(SimdOp, bool)> {
        let float = self.types.is_float(lane);
        let unsigned = self.types.is_unsigned(lane);
        let compare = |gt, ge| match op {
            BinaryOp::Gt => (gt, false),
            BinaryOp::Ge => (ge, false),
            BinaryOp::Lt => (gt, true),
            _ => (ge, true),
        };
        Some(match (op, float) {
            (BinaryOp::Eq, false) => (SimdOp::CmpEq, false),
            (BinaryOp::Ne, false) => (SimdOp::CmpNe, false),
            (BinaryOp::Eq, true) => (SimdOp::FCmpEq, false),
            (BinaryOp::Ne, true) => (SimdOp::FCmpNe, false),
            (BinaryOp::Lt | BinaryOp::Le | BinaryOp::Gt | BinaryOp::Ge, true) => {
                compare(SimdOp::FCmpGt, SimdOp::FCmpGe)
            }
            (BinaryOp::Lt | BinaryOp::Le | BinaryOp::Gt | BinaryOp::Ge, false) if unsigned => {
                compare(SimdOp::CmpGtU, SimdOp::CmpGeU)
            }
            (BinaryOp::Lt | BinaryOp::Le | BinaryOp::Gt | BinaryOp::Ge, false) => {
                compare(SimdOp::CmpGt, SimdOp::CmpGe)
            }
            _ => (Self::simd_arith(op, float, unsigned)?, false),
        })
    }

    /// The packed arithmetic for C's `op` on lanes that are floating or not,
    /// signed or not.
    fn simd_arith(op: BinaryOp, float: bool, unsigned: bool) -> Option<SimdOp> {
        Some(match (op, float) {
            (BinaryOp::Add, false) => SimdOp::Add,
            (BinaryOp::Sub, false) => SimdOp::Sub,
            (BinaryOp::Mul, false) => SimdOp::Mul,
            (BinaryOp::BitAnd, false) => SimdOp::And,
            (BinaryOp::BitOr, false) => SimdOp::Or,
            (BinaryOp::BitXor, false) => SimdOp::Xor,
            (BinaryOp::Shl, false) => SimdOp::Shl,
            (BinaryOp::Shr, false) if unsigned => SimdOp::Lsr,
            (BinaryOp::Shr, false) => SimdOp::Asr,
            (BinaryOp::Add, true) => SimdOp::FAdd,
            (BinaryOp::Sub, true) => SimdOp::FSub,
            (BinaryOp::Mul, true) => SimdOp::FMul,
            (BinaryOp::Div, true) => SimdOp::FDiv,
            _ => return None,
        })
    }

    /// `l op r` on lanes of `lane` as packed instructions, when the target
    /// has them for vectors of `vec`: a scalar operand is spread to every
    /// lane first, but a shift count stays one scalar where the target
    /// shifts every lane by one count. A comparison gives its mask.
    fn native_binary(
        &mut self,
        op: BinaryOp,
        l: Lanes,
        r: Lanes,
        lane: TypeId,
        vec: TypeId,
        result_typ: TypeId,
    ) -> Option<PseudoId> {
        let (simd, swap) = self.simd_binary(op, lane)?;
        let (l, r) = if swap { (r, l) } else { (l, r) };
        if let (Lanes::Vector { addr, .. }, Lanes::Splat(count)) = (l, r) {
            if let Some(by_scalar) = simd.by_scalar().filter(|&s| self.simd_native(s, vec)) {
                let a = self.carrier_of(addr, vec);
                let value = self.simd_value(by_scalar, &[a, count], vec);
                return Some(self.simd_result(value, vec, result_typ));
            }
        }
        let splat = matches!(l, Lanes::Splat(_)) || matches!(r, Lanes::Splat(_));
        if !self.simd_native(simd, vec) || (splat && !self.simd_native(SimdOp::Splat, vec)) {
            return None;
        }
        let a = self.simd_operand(l, vec);
        let b = self.simd_operand(r, vec);
        let value = self.simd_value(simd, &[a, b], vec);
        Some(self.simd_result(value, vec, result_typ))
    }

    /// Operand `lanes` of a packed operation on vectors of `vec`, as the
    /// vector's carrier: loaded whole, or a scalar spread to every lane.
    fn simd_operand(&mut self, lanes: Lanes, vec: TypeId) -> PseudoId {
        match lanes {
            Lanes::Vector { addr, .. } => self.carrier_of(addr, vec),
            Lanes::Splat(value) => self.simd_value(SimdOp::Splat, &[value], vec),
        }
    }

    /// Whether the target computes `op` on vectors of type `vec` with a
    /// packed instruction.
    fn simd_native(&self, op: SimdOp, vec: TypeId) -> bool {
        crate::arch::simd::native(self.target, self.isa, op, vec, self.types)
    }

    /// `op` on the vectors at `operands`, of type `vec`, as one packed
    /// instruction, into a fresh vector of `result_typ`.
    fn emit_simd(
        &mut self,
        op: SimdOp,
        operands: &[PseudoId],
        vec: TypeId,
        result_typ: TypeId,
    ) -> PseudoId {
        let values: Vec<PseudoId> = operands
            .iter()
            .map(|&addr| self.carrier_of(addr, vec))
            .collect();
        let value = self.simd_value(op, &values, vec);
        self.simd_result(value, vec, result_typ)
    }

    /// The carrier a native vector of type `vec` is held in.
    fn native_carrier(&self, vec: TypeId) -> TypeId {
        self.register_carrier(vec)
            .expect("a native vector is one register's worth")
    }

    /// The vector of type `vec` at `addr`, loaded whole as its carrier.
    fn carrier_of(&mut self, addr: PseudoId, vec: TypeId) -> PseudoId {
        let carrier = self.native_carrier(vec);
        self.vector_to_carrier(addr, vec, carrier)
    }

    /// The `Simd(op)` instruction on `values` -- carriers, or a scalar for a
    /// splat or a shift count -- giving a vector of type `vec`.
    fn simd_value(&mut self, op: SimdOp, values: &[PseudoId], vec: TypeId) -> PseudoId {
        let (value, insn) = self.simd_insn(op, values, vec);
        self.emit(insn);
        value
    }

    /// The `Simd(op)` instruction of [`Self::simd_value`], not yet emitted,
    /// and the pseudo it defines.
    fn simd_insn(
        &mut self,
        op: SimdOp,
        values: &[PseudoId],
        vec: TypeId,
    ) -> (PseudoId, Instruction) {
        let bits = self.types.value_bits(self.native_carrier(vec));
        let value = self.alloc_reg_pseudo();
        let insn = match values[..] {
            [a] => Instruction::unop(Opcode::Simd(op), value, a, vec, bits),
            [a, b] => Instruction::binop(Opcode::Simd(op), value, a, b, vec, bits),
            _ => unreachable!("a vector operation has one or two operands"),
        };
        (value, insn)
    }

    /// The vector `value`, of type `vec` in its carrier, stored whole to a
    /// fresh vector of `result_typ`.
    fn simd_result(&mut self, value: PseudoId, vec: TypeId, result_typ: TypeId) -> PseudoId {
        let carrier = self.native_carrier(vec);
        let bits = self.types.value_bits(carrier);
        let result = self.frame_temp_addr("__vec", result_typ);
        self.emit(Instruction::store(value, result, 0, carrier, bits));
        result
    }

    /// Copy the vector of type `typ` at `src` to `dst`. A sixteen- or
    /// eight-byte one moves as one value of its register-sized carrier --
    /// a single XMM or Q (or D) register load and store -- rather than in
    /// eight-byte general-register chunks; a volatile one keeps the block
    /// copy, which accesses each byte as the object's qualifiers say.
    fn copy_vector(&mut self, dst: PseudoId, src: PseudoId, typ: TypeId, vol: BlockVolatility) {
        let bytes = self.types.byte_size(typ);
        match self.register_carrier(typ) {
            Some(carrier) if vol.is_plain() => {
                let value = self.vector_to_carrier(src, typ, carrier);
                let bits = self.types.value_bits(carrier);
                self.emit(Instruction::store(value, dst, 0, carrier, bits));
            }
            _ => self.emit_block_copy(dst, src, bytes, vol),
        }
    }

    /// A cast with a vector on either side, which reinterprets the bits of a
    /// value of the same size: a vector as another vector or as an integer,
    /// or an integer as a vector.
    pub(crate) fn linearize_vector_cast(&mut self, inner: &Expr, to: TypeId) -> PseudoId {
        let from = self.expr_type(inner);
        let bits = self.types.value_bits(to);
        if self.types.is_vector(from) {
            let addr = self.vector_addr(inner);
            if self.types.is_vector(to) {
                let result = self.frame_temp_addr("__vec", to);
                self.copy_vector(result, addr, to, BlockVolatility::default());
                return result;
            }
            let value = self.alloc_reg_pseudo();
            self.emit(Instruction::load(value, addr, 0, to, bits));
            return value;
        }
        let value = self.linearize_expr(inner);
        let result = self.frame_temp_addr("__vec", to);
        self.emit(Instruction::store(value, result, 0, from, bits));
        result
    }

    /// An assignment to a vector object: `=`, or `op=` computed lane by lane
    /// with the target as the left operand. The target is evaluated once,
    /// and the value of the assignment is a detached copy of the value stored
    /// so sibling subexpressions mutating the target cannot alias it.
    pub(crate) fn emit_vector_assign(
        &mut self,
        op: AssignOp,
        target: &Expr,
        value: &Expr,
        detach_result: bool,
    ) -> PseudoId {
        let typ = self.expr_type(target);
        let target_addr = self.linearize_lvalue(target);
        let dst_vol = BlockVolatility {
            dst: Access::of(self.types, typ),
            src: Access::default(),
        };
        match op.binary_op() {
            None => {
                // `vector_addr` already honors volatility on `value`. When the
                // assignment's value is used, copy into a detached temp first
                // so `(v = a) + vbump(&v)` cannot alias `v` and a volatile
                // target is written once without re-reading.
                let source = self.vector_addr(value);
                if !detach_result {
                    self.copy_vector(target_addr, source, typ, dst_vol);
                    return target_addr;
                }
                let copy = self.frame_temp_addr("__vassign", typ);
                self.copy_vector(copy, source, typ, BlockVolatility::default());
                self.copy_vector(target_addr, copy, typ, dst_vol);
                copy
            }
            Some(binop) => {
                let lhs_addr = self.readable_storage(target_addr, typ);
                let (lane, count, _) = self.vector_shape(typ);
                let l = Lanes::Vector {
                    addr: lhs_addr,
                    lane,
                };
                let r = self.vector_lanes_of(value, lane);
                let result = self.vector_binary_of(binop, l, r, (lane, count), typ, typ);
                self.copy_vector(target_addr, result, typ, dst_vol);
                result
            }
        }
    }

    /// `++v`, `--v`, `v++` or `v--`: every lane stepped by one. Returns a
    /// detached copy of the resulting (prefix) or prior (postfix) value.
    pub(crate) fn emit_vector_step(&mut self, operand: &Expr, inc: bool, prefix: bool) -> PseudoId {
        let typ = self.expr_type(operand);
        let (lane, count, size) = self.vector_shape(typ);
        let addr = self.linearize_lvalue(operand);
        let readable = self.readable_storage(addr, typ);
        let src = Lanes::Vector {
            addr: readable,
            lane,
        };
        let old = (!prefix).then(|| self.vector_copy(src, typ));
        let one = if self.types.is_float(lane) {
            self.emit_fconst(FloatVal::from_f64(1.0), lane)
        } else {
            self.emit_const(1, lane)
        };
        let op = if inc { BinaryOp::Add } else { BinaryOp::Sub };
        let bits = self.types.value_bits(lane);
        let next = self.frame_temp_addr("__vstep", typ);
        for i in 0..count {
            let a = self.vector_lane(src, i, lane);
            let v = self.emit_binary(op, a, one, lane, lane);
            self.emit(Instruction::store(v, next, i as i64 * size, lane, bits));
        }
        let dst_vol = BlockVolatility {
            dst: Access::of(self.types, typ),
            src: Access::default(),
        };
        self.copy_vector(addr, next, typ, dst_vol);
        old.unwrap_or(next)
    }
}
