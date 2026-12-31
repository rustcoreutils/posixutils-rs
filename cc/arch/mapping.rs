//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Architecture-independent instruction legalization (mapping) pass
//
// Runs once after optimization, to a fixpoint over its own output, driven by
// each target's native-support table. Lowers:
//   - libm opcodes the target does not compute in place -> library calls
//   - target software-float formats (e.g. `_Float16` on x86-64 / baseline AArch64)
//   - IEEE binary128 -> libgcc `__*tf*` calls
//   - `__int128` arithmetic, shifts (constant and variable), comparisons,
//     extensions, div/mod, and float conversions -> 64-bit limbs or rtlib calls
//
// Followed by `verify_mapped`, which fails closed on any illegal opcode/width
// that would otherwise reach instruction selection.
//

use std::collections::HashMap;

use crate::abi::{get_abi_for_conv, ArgClass, CallingConv};
use crate::float::{ComplexRoutineFormat, FpFormat};
use crate::ir::build::Builder;
use crate::ir::{
    CallAbiInfo, FloatCmp, Function, Instruction, Module, NanCompare, Opcode, PseudoId, PseudoKind,
};
use crate::rtlib::{Float16Abi, RtlibNames};
use crate::target::{Arch, Target, X86Isa};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::Bits;

/// Arch-neutral ISA feature bundle for per-function mapping decisions.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TargetFeatures {
    X86(X86Isa),
    Aarch64 { fp16: bool },
}

impl TargetFeatures {
    /// Extract the target-appropriate feature set for a function.
    pub fn from_target(target: &Target, func_x86_isa: X86Isa) -> Self {
        match target.arch {
            Arch::X86_64 => Self::X86(func_x86_isa),
            Arch::Aarch64 => Self::Aarch64 {
                fp16: target.aarch64_isa.fp16,
            },
        }
    }
}

/// Context passed to instruction legalization helpers.
pub struct MappingCtx<'a> {
    pub func: &'a mut Function,
    pub types: &'a TypeTable,
    pub target: &'a Target,
    pseudo_types: HashMap<PseudoId, (TypeId, Bits)>,
}

impl<'a> MappingCtx<'a> {
    /// Build a mapping context with pre-collected pseudo type/width metadata.
    pub fn new(func: &'a mut Function, types: &'a TypeTable, target: &'a Target) -> Self {
        let pseudo_types = collect_pseudo_types(func, types);
        Self {
            func,
            types,
            target,
            pseudo_types,
        }
    }

    /// Look up the known `(TypeId, Bits)` of `id` in the current function.
    pub(crate) fn pseudo_type(&self, id: PseudoId) -> Option<(TypeId, Bits)> {
        self.pseudo_types.get(&id).copied()
    }

    /// Record type/width metadata for newly emitted replacement instructions.
    fn record_insns(&mut self, insns: &[Instruction]) {
        for insn in insns {
            if let (Some(t), Some(typ)) = (insn.target(), insn.typ()) {
                self.pseudo_types.insert(t, (typ, insn.size));
            }
        }
    }
}

fn collect_pseudo_types(func: &Function, types: &TypeTable) -> HashMap<PseudoId, (TypeId, Bits)> {
    let mut map = HashMap::new();
    for p in &func.pseudos {
        if let PseudoKind::Arg(idx) = p.kind {
            if let Some(&(_, typ)) = func.params.get(idx as usize) {
                if types.is_integer(typ) {
                    map.insert(p.id, (typ, types.value_bits(typ)));
                }
            }
        }
    }
    for bb in &func.blocks {
        for insn in &bb.insns {
            if let (Some(t), Some(typ)) = (insn.target(), insn.typ()) {
                if types.is_integer(typ) {
                    map.insert(t, (typ, insn.size));
                }
            }
            if insn.op == Opcode::Asm {
                if let Some(asm) = insn.extra().asm_data.as_deref() {
                    for out in &asm.outputs {
                        if out.is_memory() {
                            continue;
                        }
                        let typ = match out.size.get() {
                            1..=8 => types.uchar_id,
                            9..=16 => types.ushort_id,
                            17..=32 => types.uint_id,
                            33..=64 => types.ulong_id,
                            65..=128 => types.uint128_id,
                            _ => continue,
                        };
                        map.entry(out.pseudo).or_insert((typ, out.size));
                    }
                }
            }
        }
    }
    map
}

/// Result of mapping a single instruction.
pub enum MappedInsn {
    /// Instruction is natively supported — keep unchanged.
    Legal,
    /// Replace with these instructions in the same basic block.
    Replace(Vec<Instruction>),
}

/// Per-architecture target legalization hooks.
///
/// The shared driver [`legalize_insn`] applies libm, target `software_float`,
/// IEEE binary128, and `__int128` rules in one fixpoint loop, so each backend
/// only declares what it computes natively and how it lowers target-specific
/// software float formats.
pub trait ArchMapper {
    /// Whether the backend computes the libm opcode `op` ([`Opcode::is_libm`])
    /// on a value in format `fmt` with its own instructions under `features`.
    fn computes_in_place(&self, op: Opcode, fmt: FpFormat, features: TargetFeatures) -> bool;

    /// Target-specific software-float lowering (e.g. `_Float16` on x86-64 or
    /// baseline AArch64 without `+fp16`). `None` when `insn` is not such an
    /// operation.
    fn software_float(&self, _insn: &Instruction, _ctx: &mut MappingCtx<'_>) -> Option<MappedInsn> {
        None
    }

    /// Map one instruction to a fixpoint using this target's legalization table.
    fn map_insn(&self, insn: &Instruction, ctx: &mut MappingCtx<'_>) -> MappedInsn
    where
        Self: Sized,
    {
        legalize_insn_fixpoint(insn, ctx, self)
    }
}

/// Whether `target` computes the libm opcode `op` in format `fmt` in place.
///
/// Asked by the linearizer too, which leaves out the `errno` guard in front
/// of an opcode that is going to be a call anyway.
pub fn computes_in_place(
    op: Opcode,
    fmt: FpFormat,
    target: &Target,
    features: TargetFeatures,
) -> bool {
    create_mapper(target).computes_in_place(op, fmt, features)
}

/// `-pg` on aarch64: `_mcount(__builtin_return_address(0))` at the top of
/// every function body, gcc's call. It is an ordinary call, which
/// clobbers the argument registers, so it is put into the IR where the
/// register allocator sees it, as gcc's is. x86-64's `mcount` preserves
/// them and is called from the prologue itself: the backend's.
///
/// `no_instrument_function` exempts a function, as in gcc.
pub fn call_profiler(
    module: &mut Module,
    types: &TypeTable,
    target: &Target,
    profiling: crate::target::Profiling,
) {
    if target.arch != Arch::Aarch64 {
        return;
    }
    let routine = profiling.routine(target);
    let void_ptr = types.void_ptr_id;
    for func in module
        .functions
        .iter_mut()
        .filter(|f| f.emit && !f.no_instrument)
    {
        let ret_addr = func.create_reg_pseudo();
        let mut read = Instruction::frame_walk(Opcode::ReturnAddress, ret_addr, 0, void_ptr);
        let mut call = Instruction::call_with_abi(
            None,
            routine,
            vec![ret_addr],
            vec![void_ptr],
            types.void_id,
            CallingConv::C,
            types,
            target,
        );
        let entry = func.entry;
        let block = func.get_block_mut(entry).expect("the entry block exists");
        let at = block
            .insns
            .iter()
            .position(|i| i.op == Opcode::Entry)
            .map_or(0, |i| i + 1);
        let pos = block.insns.get(at).and_then(|i| i.pos);
        read.pos = pos;
        call.pos = pos;
        block.insns.splice(at..at, [read, call]);
    }
}

/// Apply one legalization step to `insn` under `mapper`.
fn legalize_step(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
    mapper: &dyn ArchMapper,
) -> MappedInsn {
    // 1. Libm opcodes not computed in place -> library call.
    let operand = if insn.op.is_conversion() {
        insn.src_typ()
    } else {
        insn.typ()
    };
    let fmt = operand.and_then(|t| ctx.types.fp_format(t));
    if let Some(fmt) = fmt.filter(|_| insn.op.is_libm()) {
        let features = TargetFeatures::from_target(ctx.target, ctx.func.isa);
        if mapper.computes_in_place(insn.op, fmt, features) {
            return MappedInsn::Legal;
        }
        let callee = insn.library_callee();
        let call = if insn.op.is_conversion() {
            build_convert_rtlib_call(insn, callee, ctx.types, ctx.target)
        } else {
            build_binop_rtlib_call(insn, callee, ctx.types, ctx.target)
        };
        return MappedInsn::Replace(vec![call]);
    }

    // 2. Target software-float (`_Float16` on x86-64 or baseline AArch64).
    // Checked ahead of binary128 so `_Float16 <-> binary128` picks the direct
    // half-to-quad helper on x86-64 rather than routing through `float`.
    if let Some(mapped) = mapper.software_float(insn, ctx) {
        return mapped;
    }

    // 3. IEEE binary128 soft-float (shared across all targets).
    if let Some(mapped) = map_binary128(insn, ctx) {
        return mapped;
    }

    // 4. __int128 operations (div/mod, float conversions, limb expansions).
    if let Some(mapped) = map_int128_divmod(insn, ctx) {
        return mapped;
    }
    if let Some(mapped) = map_int128_float_convert(insn, ctx) {
        return mapped;
    }
    if let Some(mapped) = map_int128_float16_convert(insn, ctx) {
        return mapped;
    }
    if let Some(mapped) = map_int128_expand(insn, ctx) {
        return mapped;
    }

    MappedInsn::Legal
}

/// Legalize one instruction to a fixpoint: any replacement emitted by a rule
/// (e.g. `_Float16 <-> __int128` stepping through `float`) is immediately fed
/// back through [`legalize_step`] until every resulting instruction is `Legal`.
pub(crate) fn legalize_insn_fixpoint(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
    mapper: &dyn ArchMapper,
) -> MappedInsn {
    const MAX_ROUNDS: usize = 8;

    let first = legalize_step(insn, ctx, mapper);
    let MappedInsn::Replace(mut work) = first else {
        return MappedInsn::Legal;
    };
    ctx.record_insns(&work);

    for _ in 0..MAX_ROUNDS {
        let mut next = Vec::with_capacity(work.len());
        let mut changed = false;
        for item in &work {
            match legalize_step(item, ctx, mapper) {
                MappedInsn::Legal => next.push(item.clone()),
                MappedInsn::Replace(repl) => {
                    ctx.record_insns(&repl);
                    next.extend(repl);
                    changed = true;
                }
            }
        }
        work = next;
        if !changed {
            return MappedInsn::Replace(work);
        }
    }
    panic!(
        "arch::mapping: legalization failed to converge in {MAX_ROUNDS} rounds for {:?}",
        insn.op
    );
}

// Complex number rtlib name selection

/// libgcc's routine for a floating complex multiplication in `routine`.
///
/// Keyed by format, not by type: `long double` is three formats across the
/// targets, and binary128 is `__float128` on one and `long double` on
/// another, but each format has exactly one routine. There is no binary16
/// case to get wrong -- see [`ComplexRoutineFormat`].
pub fn complex_mul_name(routine: ComplexRoutineFormat) -> &'static str {
    match routine {
        ComplexRoutineFormat::Binary32 => "__mulsc3",
        ComplexRoutineFormat::Binary64 => "__muldc3",
        ComplexRoutineFormat::X87Extended => "__mulxc3",
        ComplexRoutineFormat::Binary128 => "__multc3",
    }
}

/// libgcc's routine for a floating complex division in `routine`.
pub fn complex_div_name(routine: ComplexRoutineFormat) -> &'static str {
    match routine {
        ComplexRoutineFormat::Binary32 => "__divsc3",
        ComplexRoutineFormat::Binary64 => "__divdc3",
        ComplexRoutineFormat::X87Extended => "__divxc3",
        ComplexRoutineFormat::Binary128 => "__divtc3",
    }
}

// Utility helpers

/// Whether `typ` is an IEEE binary128 value on the target `types` describes.
fn is_binary128(types: &TypeTable, typ: TypeId) -> bool {
    types.fp_format(typ) == Some(FpFormat::Binary128)
}

/// Whether a *quiet* relational comparison of two `typ` values is one
/// operation: an instruction, or a single library call.
pub(crate) fn has_quiet_relational(types: &TypeTable, typ: TypeId) -> bool {
    !is_binary128(types, typ)
}

/// Get the integer suffix for a long double↔int conversion.
pub(crate) fn int_suffix_for_longdouble(types: &TypeTable, int_type: TypeId) -> &'static str {
    let promoted = types.integer_promote(int_type);
    let size = types.value_bits(promoted);
    let is_unsigned = types.is_unsigned(promoted);
    match (is_unsigned, size <= Bits::new(32)) {
        (true, true) => "usi",
        (true, false) => "udi",
        (false, true) => "si",
        (false, false) => "di",
    }
}

/// The result type and width of the comparison `insn`, which a comparison
/// expanded from it produces too.
fn comparison_result_type(insn: &Instruction, types: &TypeTable) -> (TypeId, Bits) {
    (insn.typ().unwrap_or(types.int_id), insn.size)
}

// Limbs helper over ir::build::Builder

/// Compact builder for 64-bit limb sequences expanding 128-bit integer ops.
struct Limbs<'a> {
    b: Builder<'a>,
    u64_typ: TypeId,
    int_typ: TypeId,
}

impl<'a> Limbs<'a> {
    fn new(
        func: &'a mut Function,
        types: &'a TypeTable,
        pos: Option<crate::diag::Position>,
        out: &'a mut Vec<Instruction>,
    ) -> Self {
        Self {
            u64_typ: types.ulong_id,
            int_typ: types.int_id,
            b: Builder::new(func, types, pos, out),
        }
    }

    /// A 64-bit immediate pseudo (no `SetVal` needed for 64-bit operands).
    fn const_u64(&mut self, v: u64) -> PseudoId {
        self.b.func.create_const_pseudo(v as i64 as i128)
    }

    /// Low 64 bits of a 128-bit pseudo (folded directly if `v` is constant).
    fn lo(&mut self, v: PseudoId) -> PseudoId {
        if let Some(c) = self.b.func.const_val(v) {
            return self.const_u64(c as u64);
        }
        let dst = self.b.func.create_reg_pseudo();
        self.b.push(Instruction::unop(
            Opcode::Lo64,
            dst,
            v,
            self.u64_typ,
            Bits::new(64),
        ));
        dst
    }

    /// High 64 bits of a 128-bit pseudo (folded directly if `v` is constant).
    fn hi(&mut self, v: PseudoId) -> PseudoId {
        if let Some(c) = self.b.func.const_val(v) {
            return self.const_u64(((c as u128) >> 64) as u64);
        }
        let dst = self.b.func.create_reg_pseudo();
        self.b.push(Instruction::unop(
            Opcode::Hi64,
            dst,
            v,
            self.u64_typ,
            Bits::new(64),
        ));
        dst
    }

    /// Extract both 64-bit halves `(lo, hi)` of a 128-bit pseudo.
    fn halves(&mut self, v: PseudoId) -> (PseudoId, PseudoId) {
        (self.lo(v), self.hi(v))
    }

    /// Pack `(lo, hi)` into a 128-bit result pseudo.
    fn pair(&mut self, dst: PseudoId, lo: PseudoId, hi: PseudoId, int128_typ: TypeId) {
        self.b.push(Instruction::binop(
            Opcode::Pair64,
            dst,
            lo,
            hi,
            int128_typ,
            Bits::new(128),
        ));
    }

    /// 64-bit binary operation.
    fn bin(&mut self, op: Opcode, a: PseudoId, b: PseudoId) -> PseudoId {
        self.b.binop(op, a, b, self.u64_typ)
    }

    /// 64-bit unary operation.
    fn un(&mut self, op: Opcode, a: PseudoId) -> PseudoId {
        let dst = self.b.func.create_reg_pseudo();
        self.b
            .push(Instruction::unop(op, dst, a, self.u64_typ, Bits::new(64)));
        dst
    }

    /// 64-bit shift by constant count `n`.
    fn shift_imm(&mut self, op: Opcode, a: PseudoId, n: u32) -> PseudoId {
        let amt = self.const_u64(u64::from(n));
        self.bin(op, a, amt)
    }

    /// 64-bit comparison producing an `int` (0 or 1).
    fn cmp(&mut self, op: Opcode, a: PseudoId, b: PseudoId) -> PseudoId {
        self.b.compare(op, a, b, self.u64_typ)
    }

    /// 64-bit comparison writing into an existing destination pseudo.
    fn cmp_into(
        &mut self,
        op: Opcode,
        dst: PseudoId,
        a: PseudoId,
        b: PseudoId,
        res: (TypeId, Bits),
    ) {
        self.b.push(Instruction::compare(
            op,
            dst,
            (a, b),
            (self.u64_typ, Bits::new(64)),
            res,
        ));
    }

    /// 64-bit comparison with a caller-chosen result type/width.
    fn cmp_typed(&mut self, op: Opcode, a: PseudoId, b: PseudoId, res: (TypeId, Bits)) -> PseudoId {
        let dst = self.b.func.create_reg_pseudo();
        self.cmp_into(op, dst, a, b, res);
        dst
    }

    /// Zero-extend an `int` (0 or 1) carry/borrow bit to 64-bit `ulong`.
    fn zext_int_to_u64(&mut self, v: PseudoId) -> PseudoId {
        self.b.convert(Opcode::Zext, v, self.int_typ, self.u64_typ)
    }

    /// Narrow-to-64-bit integer extension (`Zext` or `Sext`) preserving source
    /// metadata (validator I10/I12).
    fn extend_to_u64(
        &mut self,
        op: Opcode,
        src: PseudoId,
        src_typ: Option<TypeId>,
        src_size: Bits,
    ) -> PseudoId {
        if src_size >= Bits::new(64) {
            return src;
        }
        let dst = self.b.func.create_reg_pseudo();
        let mut ext = Instruction::unop(op, dst, src, self.u64_typ, Bits::new(64));
        ext.set_src_typ(src_typ);
        ext.set_src_size(src_size);
        self.b.push(ext);
        dst
    }

    /// 64-bit conditional select (`cond ? a : b`).
    fn sel(&mut self, cond: PseudoId, a: PseudoId, b: PseudoId) -> PseudoId {
        self.b.select(cond, a, b, self.u64_typ)
    }
}

// Rtlib call builders (convenience wrappers over Instruction::call_with_abi)

/// Build a rtlib call replacing a binop (both args same type as result).
pub(crate) fn build_binop_rtlib_call(
    insn: &Instruction,
    func_name: &str,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let ret_type = insn.typ().expect("binop must have type");
    let arg_types = vec![ret_type; insn.src.len()];
    let mut call = Instruction::call_with_abi(
        insn.target(),
        func_name,
        insn.src.to_vec(),
        arg_types,
        ret_type,
        CallingConv::C,
        types,
        target,
    );
    call.pos = insn.pos;
    call
}

/// Build a rtlib call replacing a conversion (single arg, different src/dst types).
pub(crate) fn build_convert_rtlib_call(
    insn: &Instruction,
    func_name: &str,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let ret_type = insn.typ().expect("conversion must have type");
    let src_type = insn.src_typ().expect("conversion must have src_typ");
    let mut call = Instruction::call_with_abi(
        insn.target(),
        func_name,
        insn.src.to_vec(),
        vec![src_type],
        ret_type,
        CallingConv::C,
        types,
        target,
    );
    call.pos = insn.pos;
    call
}

/// Build a call to a Float16 conversion rtlib function with correct ABI.
pub(crate) fn build_f16_convert_call(
    insn: &Instruction,
    func_name: &str,
    src_type: TypeId,
    dst_type: TypeId,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let target_pseudo = insn.target().expect("conversion must have target");
    let dst_size = types.value_bits(dst_type);
    let src_kind = types.kind(src_type);
    let dst_kind = types.kind(dst_type);

    let rtlib = RtlibNames::new(target);
    let f16_abi = rtlib.float16_abi();

    let arg_type = if f16_abi == Float16Abi::Integer && src_kind == TypeKind::Float16 {
        types.ushort_id
    } else {
        src_type
    };

    let param_class = if f16_abi == Float16Abi::Integer && src_kind == TypeKind::Float16 {
        ArgClass::Extend {
            signed: false,
            size_bits: Bits::new(16),
        }
    } else {
        let abi = get_abi_for_conv(CallingConv::C, target);
        abi.classify_param(arg_type, types)
    };

    let ret_class = if f16_abi == Float16Abi::Integer && dst_kind == TypeKind::Float16 {
        ArgClass::Extend {
            signed: false,
            size_bits: Bits::new(16),
        }
    } else {
        let abi = get_abi_for_conv(CallingConv::C, target);
        abi.classify_return(dst_type, types)
    };

    let call_abi_info = Box::new(CallAbiInfo::new(vec![param_class], ret_class));

    let mut call_insn = Instruction::call(
        Some(target_pseudo),
        func_name,
        insn.src.to_vec(),
        vec![arg_type],
        dst_type,
        dst_size,
    );
    call_insn.extra_mut().abi_info = Some(call_abi_info);
    call_insn.pos = insn.pos;
    call_insn
}

/// Build a call to __extendhfsf2 (Float16 → float) with proper ABI.
fn build_f16_extend_call(
    target_pseudo: PseudoId,
    src: PseudoId,
    pos: Option<crate::diag::Position>,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let rtlib = RtlibNames::new(target);
    let f16_abi = rtlib.float16_abi();
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);

    let arg_type = if f16_abi == Float16Abi::Integer {
        types.ushort_id
    } else {
        types.float16_id
    };

    let param_class = if f16_abi == Float16Abi::Integer {
        ArgClass::Extend {
            signed: false,
            size_bits: Bits::new(16),
        }
    } else {
        let abi = get_abi_for_conv(CallingConv::C, target);
        abi.classify_param(types.float16_id, types)
    };

    let abi = get_abi_for_conv(CallingConv::C, target);
    let ret_class = abi.classify_return(float_type, types);
    let call_abi_info = Box::new(CallAbiInfo::new(vec![param_class], ret_class));

    let mut call_insn = Instruction::call(
        Some(target_pseudo),
        "__extendhfsf2",
        vec![src],
        vec![arg_type],
        float_type,
        float_size,
    );
    call_insn.extra_mut().abi_info = Some(call_abi_info);
    call_insn.pos = pos;
    call_insn
}

/// Build a call to __truncsfhf2 (float → Float16) with proper ABI.
fn build_f16_truncate_call(
    target_pseudo: PseudoId,
    src: PseudoId,
    pos: Option<crate::diag::Position>,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let rtlib = RtlibNames::new(target);
    let f16_abi = rtlib.float16_abi();
    let float_type = types.float_id;
    let float16_type = types.float16_id;
    let f16_size = types.value_bits(float16_type);

    let abi = get_abi_for_conv(CallingConv::C, target);
    let param_class = abi.classify_param(float_type, types);

    let ret_class = if f16_abi == Float16Abi::Integer {
        ArgClass::Extend {
            signed: false,
            size_bits: Bits::new(16),
        }
    } else {
        abi.classify_return(float16_type, types)
    };

    let call_abi_info = Box::new(CallAbiInfo::new(vec![param_class], ret_class));

    let mut call_insn = Instruction::call(
        Some(target_pseudo),
        "__truncsfhf2",
        vec![src],
        vec![float_type],
        float16_type,
        f16_size,
    );
    call_insn.extra_mut().abi_info = Some(call_abi_info);
    call_insn.pos = pos;
    call_insn
}

// Int128 expansion helpers (pure SSA values, no implicit CPU flag pairs)

fn expand_int128_bitwise(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (a_lo, a_hi) = l.halves(insn.src[0]);
    let (b_lo, b_hi) = l.halves(insn.src[1]);
    let r_lo = l.bin(insn.op, a_lo, b_lo);
    let r_hi = l.bin(insn.op, a_hi, b_hi);
    l.pair(result, r_lo, r_hi, insn.typ().unwrap());
}

fn expand_int128_not(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (s_lo, s_hi) = l.halves(insn.src[0]);
    let r_lo = l.un(Opcode::Not, s_lo);
    let r_hi = l.un(Opcode::Not, s_hi);
    l.pair(result, r_lo, r_hi, insn.typ().unwrap());
}

/// Expand 128-bit Neg (`0 - s`) using an explicit value-based borrow:
/// `r_lo = -s_lo`, `borrow = (s_lo != 0)`, `r_hi = -s_hi - borrow`.
fn expand_int128_neg(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (s_lo, s_hi) = l.halves(insn.src[0]);
    let zero = l.const_u64(0);
    let r_lo = l.un(Opcode::Neg, s_lo);
    let borrow_i = l.cmp(Opcode::SetNe, s_lo, zero);
    let borrow = l.zext_int_to_u64(borrow_i);
    let neg_hi = l.un(Opcode::Neg, s_hi);
    let r_hi = l.bin(Opcode::Sub, neg_hi, borrow);
    l.pair(result, r_lo, r_hi, insn.typ().unwrap());
}

/// Expand 128-bit Add using an explicit value-based carry:
/// `r_lo = a_lo + b_lo`, `carry = (r_lo <u a_lo)`, `r_hi = (a_hi + b_hi) + carry`.
fn expand_int128_add(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (a_lo, a_hi) = l.halves(insn.src[0]);
    let (b_lo, b_hi) = l.halves(insn.src[1]);
    let r_lo = l.bin(Opcode::Add, a_lo, b_lo);
    let carry_i = l.cmp(Opcode::SetB, r_lo, a_lo);
    let carry = l.zext_int_to_u64(carry_i);
    let hi_sum = l.bin(Opcode::Add, a_hi, b_hi);
    let r_hi = l.bin(Opcode::Add, hi_sum, carry);
    l.pair(result, r_lo, r_hi, insn.typ().unwrap());
}

/// Expand 128-bit Sub using an explicit value-based borrow:
/// `r_lo = a_lo - b_lo`, `borrow = (a_lo <u b_lo)`, `r_hi = (a_hi - b_hi) - borrow`.
fn expand_int128_sub(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (a_lo, a_hi) = l.halves(insn.src[0]);
    let (b_lo, b_hi) = l.halves(insn.src[1]);
    let r_lo = l.bin(Opcode::Sub, a_lo, b_lo);
    let borrow_i = l.cmp(Opcode::SetB, a_lo, b_lo);
    let borrow = l.zext_int_to_u64(borrow_i);
    let hi_diff = l.bin(Opcode::Sub, a_hi, b_hi);
    let r_hi = l.bin(Opcode::Sub, hi_diff, borrow);
    l.pair(result, r_lo, r_hi, insn.typ().unwrap());
}

/// Expand 128-bit Mul (cross-product decomposition).
fn expand_int128_mul(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (a_lo, a_hi) = l.halves(insn.src[0]);
    let (b_lo, b_hi) = l.halves(insn.src[1]);
    let low_result = l.bin(Opcode::Mul, a_lo, b_lo);
    let high_part = l.bin(Opcode::UMulHi, a_lo, b_lo);
    let cross1 = l.bin(Opcode::Mul, a_lo, b_hi);
    let cross2 = l.bin(Opcode::Mul, a_hi, b_lo);
    let sum1 = l.bin(Opcode::Add, high_part, cross1);
    let final_hi = l.bin(Opcode::Add, sum1, cross2);
    l.pair(result, low_result, final_hi, insn.typ().unwrap());
}

/// Expand 128-bit equality comparison (SetEq/SetNe).
fn expand_int128_cmp_eq(insn: &Instruction, types: &TypeTable, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (a_lo, a_hi) = l.halves(insn.src[0]);
    let (b_lo, b_hi) = l.halves(insn.src[1]);
    let xor_lo = l.bin(Opcode::Xor, a_lo, b_lo);
    let xor_hi = l.bin(Opcode::Xor, a_hi, b_hi);
    let or_res = l.bin(Opcode::Or, xor_lo, xor_hi);
    let zero = l.const_u64(0);
    l.cmp_into(
        insn.op,
        result,
        or_res,
        zero,
        comparison_result_type(insn, types),
    );
}

/// Expand 128-bit ordered comparison (SetLt..SetAe).
fn expand_int128_cmp_ord(insn: &Instruction, types: &TypeTable, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let (a_lo, a_hi) = l.halves(insn.src[0]);
    let (b_lo, b_hi) = l.halves(insn.src[1]);
    let res_type = comparison_result_type(insn, types);

    let hi_eq = l.cmp_typed(Opcode::SetEq, a_hi, b_hi, res_type);
    let hi_cmp = l.cmp_typed(insn.op, a_hi, b_hi, res_type);
    let lo_op = match insn.op {
        Opcode::SetLt | Opcode::SetB => Opcode::SetB,
        Opcode::SetLe | Opcode::SetBe => Opcode::SetBe,
        Opcode::SetGt | Opcode::SetA => Opcode::SetA,
        Opcode::SetGe | Opcode::SetAe => Opcode::SetAe,
        _ => unreachable!(),
    };
    let lo_cmp = l.cmp_typed(lo_op, a_lo, b_lo, res_type);
    l.b.push(Instruction::select(
        result, hi_eq, lo_cmp, hi_cmp, res_type.0, res_type.1,
    ));
}

fn expand_int128_zext(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let lo = l.extend_to_u64(Opcode::Zext, insn.src[0], insn.src_typ(), insn.src_size());
    let zero = l.const_u64(0);
    l.pair(result, lo, zero, insn.typ().unwrap());
}

fn expand_int128_sext(insn: &Instruction, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let lo = l.extend_to_u64(Opcode::Sext, insn.src[0], insn.src_typ(), insn.src_size());
    let hi = l.shift_imm(Opcode::Asr, lo, 63);
    l.pair(result, lo, hi, insn.typ().unwrap());
}

/// Expand constant-count 128-bit `Shl`, `Lsr`, or `Asr` in one skeleton.
fn expand_int128_const_shift(insn: &Instruction, n: u32, l: &mut Limbs<'_>) {
    let result = insn.target().expect("int128 op must have target");
    let int128_type = insn.typ().unwrap();
    let (lo, hi) = match (insn.op, n) {
        (_, 0) => l.halves(insn.src[0]),
        (Opcode::Shl, 1..=63) => {
            let (s_lo, s_hi) = l.halves(insn.src[0]);
            let hi_s = l.shift_imm(Opcode::Shl, s_hi, n);
            let carry = l.shift_imm(Opcode::Lsr, s_lo, 64 - n);
            let new_hi = l.bin(Opcode::Or, hi_s, carry);
            let new_lo = l.shift_imm(Opcode::Shl, s_lo, n);
            (new_lo, new_hi)
        }
        (Opcode::Lsr | Opcode::Asr, 1..=63) => {
            let (s_lo, s_hi) = l.halves(insn.src[0]);
            let lo_s = l.shift_imm(Opcode::Lsr, s_lo, n);
            let carry = l.shift_imm(Opcode::Shl, s_hi, 64 - n);
            let new_lo = l.bin(Opcode::Or, lo_s, carry);
            let new_hi = l.shift_imm(insn.op, s_hi, n);
            (new_lo, new_hi)
        }
        (Opcode::Shl, 64) => (l.const_u64(0), l.lo(insn.src[0])),
        (Opcode::Shl, 65..=127) => {
            let s_lo = l.lo(insn.src[0]);
            (l.const_u64(0), l.shift_imm(Opcode::Shl, s_lo, n - 64))
        }
        (Opcode::Lsr, 64) => (l.hi(insn.src[0]), l.const_u64(0)),
        (Opcode::Lsr, 65..=127) => {
            let s_hi = l.hi(insn.src[0]);
            (l.shift_imm(Opcode::Lsr, s_hi, n - 64), l.const_u64(0))
        }
        (Opcode::Asr, 64) => {
            let s_hi = l.hi(insn.src[0]);
            let sign = l.shift_imm(Opcode::Asr, s_hi, 63);
            (s_hi, sign)
        }
        (Opcode::Asr, 65..=127) => {
            let s_hi = l.hi(insn.src[0]);
            let new_lo = l.shift_imm(Opcode::Asr, s_hi, n - 64);
            let sign = l.shift_imm(Opcode::Asr, s_hi, 63);
            (new_lo, sign)
        }
        (Opcode::Asr, _) => {
            let s_hi = l.hi(insn.src[0]);
            let sign = l.shift_imm(Opcode::Asr, s_hi, 63);
            (sign, sign)
        }
        (Opcode::Shl | Opcode::Lsr, _) => {
            let zero = l.const_u64(0);
            (zero, zero)
        }
        _ => unreachable!(),
    };
    l.pair(result, lo, hi, int128_type);
}

/// Branchless variable-count 128-bit `Shl`, `Lsr`, or `Asr` expansion using
/// `Select` (valid for all defined shift counts `0 <= amt < 128`).
///
/// Shifting the cross-limb bits by `1` then `63 - amt` avoids the `amt == 0`
/// hardware pitfall where shifting a 64-bit register by `64 - 0` masks to `0`:
/// when `amt == 0`, `(x >> 1) >> 63 == 0` and `(x << 1) << 63 == 0`.
fn expand_int128_var_shift(
    insn: &Instruction,
    amt_type: Option<(TypeId, Bits)>,
    l: &mut Limbs<'_>,
) {
    let result = insn.target().expect("int128 op must have target");
    let int128_type = insn.typ().unwrap();
    let (s_lo, s_hi) = l.halves(insn.src[0]);

    let amt64 = match amt_type {
        Some((_, bits)) if bits == Bits::new(128) => l.lo(insn.src[1]),
        Some((typ, bits)) if bits < Bits::new(64) => {
            l.extend_to_u64(Opcode::Zext, insn.src[1], Some(typ), bits)
        }
        _ => insn.src[1],
    };

    let c0 = l.const_u64(0);
    let c1 = l.const_u64(1);
    let c63 = l.const_u64(63);
    let c64 = l.const_u64(64);

    let is_ge64 = l.cmp(Opcode::SetAe, amt64, c64);
    let inv = l.bin(Opcode::Sub, c63, amt64);
    let amt_m64 = l.bin(Opcode::Sub, amt64, c64);

    let (res_lo, res_hi) = match insn.op {
        Opcode::Shl => {
            let lo_lt64 = l.bin(Opcode::Shl, s_lo, amt64);
            let lo_shr1 = l.bin(Opcode::Lsr, s_lo, c1);
            let carry = l.bin(Opcode::Lsr, lo_shr1, inv);
            let hi_s = l.bin(Opcode::Shl, s_hi, amt64);
            let hi_lt64 = l.bin(Opcode::Or, hi_s, carry);
            let hi_ge64 = l.bin(Opcode::Shl, s_lo, amt_m64);
            (
                l.sel(is_ge64, c0, lo_lt64),
                l.sel(is_ge64, hi_ge64, hi_lt64),
            )
        }
        Opcode::Lsr => {
            let lo_s = l.bin(Opcode::Lsr, s_lo, amt64);
            let hi_shl1 = l.bin(Opcode::Shl, s_hi, c1);
            let carry = l.bin(Opcode::Shl, hi_shl1, inv);
            let lo_lt64 = l.bin(Opcode::Or, lo_s, carry);
            let hi_lt64 = l.bin(Opcode::Lsr, s_hi, amt64);
            let lo_ge64 = l.bin(Opcode::Lsr, s_hi, amt_m64);
            (
                l.sel(is_ge64, lo_ge64, lo_lt64),
                l.sel(is_ge64, c0, hi_lt64),
            )
        }
        Opcode::Asr => {
            let lo_s = l.bin(Opcode::Lsr, s_lo, amt64);
            let hi_shl1 = l.bin(Opcode::Shl, s_hi, c1);
            let carry = l.bin(Opcode::Shl, hi_shl1, inv);
            let lo_lt64 = l.bin(Opcode::Or, lo_s, carry);
            let hi_lt64 = l.bin(Opcode::Asr, s_hi, amt64);
            let lo_ge64 = l.bin(Opcode::Asr, s_hi, amt_m64);
            let hi_ge64 = l.bin(Opcode::Asr, s_hi, c63);
            (
                l.sel(is_ge64, lo_ge64, lo_lt64),
                l.sel(is_ge64, hi_ge64, hi_lt64),
            )
        }
        _ => unreachable!(),
    };
    l.pair(result, res_lo, res_hi, int128_type);
}

// Float16 expansion helpers

/// Expand Float16 binary arithmetic (promote-operate-truncate).
pub(crate) fn expand_float16_arith(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    target: &Target,
) -> Vec<Instruction> {
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);
    let pos = insn.pos;
    let result = insn.target().expect("binop must have target");
    let left = insn.src[0];
    let right = insn.src[1];
    let mut insns = Vec::new();

    let left_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(left_ext, left, pos, types, target));

    let right_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(right_ext, right, pos, types, target));

    let float_result = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        insn.op,
        float_result,
        left_ext,
        right_ext,
        float_type,
        float_size,
    ));

    insns.push(build_f16_truncate_call(
        result,
        float_result,
        pos,
        types,
        target,
    ));
    insns
}

/// Lower `__int128` <-> `_Float16` through `float` for targets whose half
/// conversions (`FCvtF`) are native (e.g. AArch64 with `+fp16`).
///
/// The emitted `float <-> __int128` conversion is automatically lowered to
/// `__floattisf`/`__floatuntisf`/`__fixsfti`/`__fixunssfti` by the fixpoint
/// loop in [`legalize_insn_fixpoint`].
pub(crate) fn map_int128_float16_convert(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
) -> Option<MappedInsn> {
    let types = ctx.types;
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);
    let result = insn.target()?;
    match insn.op {
        Opcode::SCvtF | Opcode::UCvtF => {
            let dst_typ = insn.typ()?;
            if types.kind(dst_typ) != TypeKind::Float16 {
                return None;
            }
            let src_typ = insn.src_typ()?;
            if types.kind(src_typ) != TypeKind::Int128 {
                return None;
            }
            let src = *insn.src.first()?;
            let as_float = ctx.func.create_reg_pseudo();

            let mut widen = Instruction::unop(insn.op, as_float, src, float_type, float_size);
            widen.set_src_typ(Some(src_typ));
            widen.set_src_size(Bits::new(128));
            widen.pos = insn.pos;

            let mut narrow = Instruction::unop(
                Opcode::FCvtF,
                result,
                as_float,
                dst_typ,
                types.value_bits(dst_typ),
            );
            narrow.set_src_typ(Some(float_type));
            narrow.set_src_size(float_size);
            narrow.pos = insn.pos;

            Some(MappedInsn::Replace(vec![widen, narrow]))
        }
        Opcode::FCvtS | Opcode::FCvtU => {
            let dst_typ = insn.typ()?;
            if types.kind(dst_typ) != TypeKind::Int128 {
                return None;
            }
            let src_typ = insn.src_typ()?;
            if types.kind(src_typ) != TypeKind::Float16 {
                return None;
            }
            let src = *insn.src.first()?;
            let as_float = ctx.func.create_reg_pseudo();

            let mut widen = Instruction::unop(Opcode::FCvtF, as_float, src, float_type, float_size);
            widen.set_src_typ(Some(src_typ));
            widen.set_src_size(types.value_bits(src_typ));
            widen.pos = insn.pos;

            let mut step = Instruction::unop(
                insn.op,
                result,
                as_float,
                dst_typ,
                types.value_bits(dst_typ),
            );
            step.set_src_typ(Some(float_type));
            step.set_src_size(float_size);
            step.pos = insn.pos;

            Some(MappedInsn::Replace(vec![widen, step]))
        }
        _ => None,
    }
}

/// Expand a `_Float16` <-> integer conversion by going through `float`.
///
/// If the integer side is `__int128`, the emitted `float <-> __int128` step is
/// automatically lowered to libgcc's `__fix*sfti`/`__float*tisf` by the
/// fixpoint loop in [`legalize_insn_fixpoint`].
pub(crate) fn expand_float16_int_convert(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    target: &Target,
) -> Vec<Instruction> {
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);
    let pos = insn.pos;
    let src = insn.src[0];
    let result = insn.target().expect("conversion must have target");
    let mut insns = Vec::new();

    match insn.op {
        Opcode::FCvtS | Opcode::FCvtU => {
            let dst_typ = insn.typ().expect("conversion must have type");
            let dst_size = types.value_bits(dst_typ);

            let as_float = func.create_reg_pseudo();
            insns.push(build_f16_extend_call(as_float, src, pos, types, target));

            let mut step = Instruction::unop(insn.op, result, as_float, dst_typ, dst_size);
            step.set_src_typ(Some(float_type));
            step.set_src_size(float_size);
            step.pos = pos;
            insns.push(step);
        }
        Opcode::SCvtF | Opcode::UCvtF => {
            let src_typ = insn.src_typ().expect("conversion must have src_typ");
            let src_size = types.value_bits(src_typ);

            let as_float = func.create_reg_pseudo();
            let mut step = Instruction::unop(insn.op, as_float, src, float_type, float_size);
            step.set_src_typ(Some(src_typ));
            step.set_src_size(src_size);
            step.pos = pos;
            insns.push(step);

            insns.push(build_f16_truncate_call(
                result, as_float, pos, types, target,
            ));
        }
        _ => {}
    }

    insns
}

/// Expand Float16 negation (promote-negate-truncate).
pub(crate) fn expand_float16_neg(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    target: &Target,
) -> Vec<Instruction> {
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);
    let pos = insn.pos;
    let result = insn.target().expect("unary must have target");
    let src = insn.src[0];
    let mut insns = Vec::new();

    let src_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(src_ext, src, pos, types, target));

    let neg_result = func.create_reg_pseudo();
    insns.push(Instruction::unop(
        Opcode::FNeg,
        neg_result,
        src_ext,
        float_type,
        float_size,
    ));

    insns.push(build_f16_truncate_call(
        result, neg_result, pos, types, target,
    ));
    insns
}

/// Expand Float16 comparison (promote both, compare — no truncate).
pub(crate) fn expand_float16_cmp(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    target: &Target,
) -> Vec<Instruction> {
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);
    let pos = insn.pos;
    let result = insn.target().expect("cmp must have target");
    let left = insn.src[0];
    let right = insn.src[1];
    let mut insns = Vec::new();

    let left_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(left_ext, left, pos, types, target));

    let right_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(right_ext, right, pos, types, target));

    insns.push(Instruction::compare(
        insn.op,
        result,
        (left_ext, right_ext),
        (float_type, float_size),
        comparison_result_type(insn, types),
    ));
    insns
}

// Shared mapping decision functions

/// Classify and expand an int128 div/mod instruction into a rtlib call.
pub(crate) fn map_int128_divmod(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
) -> Option<MappedInsn> {
    if insn.size != Bits::new(128) {
        return None;
    }
    let typ = insn.typ()?;
    if ctx.types.kind(typ) != TypeKind::Int128 {
        return None;
    }
    let name = match insn.op {
        Opcode::DivS => "__divti3",
        Opcode::DivU => "__udivti3",
        Opcode::ModS => "__modti3",
        Opcode::ModU => "__umodti3",
        _ => return None,
    };
    let call = build_binop_rtlib_call(insn, name, ctx.types, ctx.target);
    Some(MappedInsn::Replace(vec![call]))
}

/// Classify and expand an int128 operation into 64-bit limb sequences.
pub(crate) fn map_int128_expand(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
) -> Option<MappedInsn> {
    let width = if insn.op.is_comparison() {
        insn.operand_width()
    } else {
        insn.size
    };
    if width != Bits::new(128) {
        return None;
    }
    let types = ctx.types;
    let check_typ = if insn.op.is_comparison() {
        insn.operand_type()?
    } else {
        insn.typ()?
    };
    if types.kind(check_typ) != TypeKind::Int128 {
        return None;
    }

    let const_shift = matches!(insn.op, Opcode::Shl | Opcode::Lsr | Opcode::Asr)
        .then(|| ctx.func.const_val(insn.src[1]).map(|v| v as u32))
        .flatten();
    let var_shift_amt_type = matches!(insn.op, Opcode::Shl | Opcode::Lsr | Opcode::Asr)
        .then(|| ctx.pseudo_type(insn.src[1]))
        .flatten();

    let mut out = Vec::new();
    let mut limbs = Limbs::new(ctx.func, types, insn.pos, &mut out);
    match insn.op {
        Opcode::And | Opcode::Or | Opcode::Xor => expand_int128_bitwise(insn, &mut limbs),
        Opcode::Not => expand_int128_not(insn, &mut limbs),
        Opcode::Neg => expand_int128_neg(insn, &mut limbs),
        Opcode::Add => expand_int128_add(insn, &mut limbs),
        Opcode::Sub => expand_int128_sub(insn, &mut limbs),
        Opcode::Mul => expand_int128_mul(insn, &mut limbs),
        Opcode::Shl | Opcode::Lsr | Opcode::Asr => {
            if let Some(n) = const_shift {
                expand_int128_const_shift(insn, n, &mut limbs);
            } else {
                expand_int128_var_shift(insn, var_shift_amt_type, &mut limbs);
            }
        }
        Opcode::Zext => expand_int128_zext(insn, &mut limbs),
        Opcode::Sext => expand_int128_sext(insn, &mut limbs),
        Opcode::SetEq | Opcode::SetNe => expand_int128_cmp_eq(insn, types, &mut limbs),
        Opcode::SetLt
        | Opcode::SetLe
        | Opcode::SetGt
        | Opcode::SetGe
        | Opcode::SetB
        | Opcode::SetBe
        | Opcode::SetA
        | Opcode::SetAe => expand_int128_cmp_ord(insn, types, &mut limbs),
        _ => return None,
    }
    Some(MappedInsn::Replace(out))
}

/// Classify and expand an int128↔float conversion into a rtlib call.
pub(crate) fn map_int128_float_convert(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
) -> Option<MappedInsn> {
    let types = ctx.types;
    let target = ctx.target;
    match insn.op {
        Opcode::SCvtF | Opcode::UCvtF => {
            if insn.src_size() != Bits::new(128) {
                return None;
            }
            let src_typ = insn.src_typ()?;
            if types.kind(src_typ) != TypeKind::Int128 {
                return None;
            }
            let dst_typ = insn.typ()?;
            let fmt = types.fp_format(dst_typ)?;
            let is_unsigned = insn.op == Opcode::UCvtF;
            let func_name: &'static str = match (is_unsigned, fmt) {
                (false, FpFormat::Binary32) => "__floattisf",
                (false, FpFormat::Binary64) => "__floattidf",
                (false, FpFormat::X87Extended) => "__floattixf",
                (false, FpFormat::Binary128) => "__floattitf",
                (true, FpFormat::Binary32) => "__floatuntisf",
                (true, FpFormat::Binary64) => "__floatuntidf",
                (true, FpFormat::X87Extended) => "__floatuntixf",
                (true, FpFormat::Binary128) => "__floatuntitf",
                (_, FpFormat::Binary16) => return None,
            };
            let call = build_convert_rtlib_call(insn, func_name, types, target);
            Some(MappedInsn::Replace(vec![call]))
        }
        Opcode::FCvtS | Opcode::FCvtU => {
            if insn.size != Bits::new(128) {
                return None;
            }
            let dst_typ = insn.typ()?;
            if types.kind(dst_typ) != TypeKind::Int128 {
                return None;
            }
            let src_typ = insn.src_typ()?;
            let fmt = types.fp_format(src_typ)?;
            let is_unsigned = insn.op == Opcode::FCvtU;
            let func_name: &'static str = match (is_unsigned, fmt) {
                (false, FpFormat::Binary32) => "__fixsfti",
                (false, FpFormat::Binary64) => "__fixdfti",
                (false, FpFormat::X87Extended) => "__fixxfti",
                (false, FpFormat::Binary128) => "__fixtfti",
                (true, FpFormat::Binary32) => "__fixunssfti",
                (true, FpFormat::Binary64) => "__fixunsdfti",
                (true, FpFormat::X87Extended) => "__fixunsxfti",
                (true, FpFormat::Binary128) => "__fixunstfti",
                (_, FpFormat::Binary16) => return None,
            };
            let call = build_convert_rtlib_call(insn, func_name, types, target);
            Some(MappedInsn::Replace(vec![call]))
        }
        _ => None,
    }
}

/// Expand an operation on an IEEE binary128 value into libgcc soft-float calls.
fn map_binary128(insn: &Instruction, ctx: &mut MappingCtx<'_>) -> Option<MappedInsn> {
    match insn.op {
        Opcode::FAdd | Opcode::FSub | Opcode::FMul | Opcode::FDiv => {
            let typ = insn.typ()?;
            if !is_binary128(ctx.types, typ) {
                return None;
            }
            let name = match insn.op {
                Opcode::FAdd => "__addtf3",
                Opcode::FSub => "__subtf3",
                Opcode::FMul => "__multf3",
                Opcode::FDiv => "__divtf3",
                _ => unreachable!(),
            };
            let call = build_binop_rtlib_call(insn, name, ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        Opcode::FNeg => {
            let typ = insn.typ()?;
            if !is_binary128(ctx.types, typ) {
                return None;
            }
            let call = build_binop_rtlib_call(insn, "__negtf2", ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        op if op.is_float_comparison() => {
            let operand_typ = insn.operand_type()?;
            if !is_binary128(ctx.types, operand_typ) {
                return None;
            }
            let cmp = insn.op.float_cmp()?;
            assert!(
                cmp.nan() == NanCompare::Signaling || cmp.signaling().is_none(),
                "a quiet binary128 {cmp:?} reached mapping: the linearizer guards it"
            );
            let (name, cmp_op) = match cmp {
                FloatCmp::Lt(_) => ("__lttf2", Opcode::SetLt),
                FloatCmp::Le(_) => ("__letf2", Opcode::SetLe),
                FloatCmp::Gt(_) => ("__gttf2", Opcode::SetGt),
                FloatCmp::Ge(_) => ("__getf2", Opcode::SetGe),
                FloatCmp::Eq => ("__eqtf2", Opcode::SetEq),
                FloatCmp::Ne => ("__netf2", Opcode::SetNe),
            };

            let result_pseudo = insn.target().expect("cmp must have target");
            let int_type = ctx.types.int_id;
            let int_size = ctx.types.value_bits(int_type);
            let ld_type = operand_typ;

            let cmp_result = ctx.func.create_reg_pseudo();
            let zero = ctx.func.create_const_pseudo(0);

            let arg_vals = insn.src.clone();
            let arg_types = vec![ld_type; arg_vals.len()];
            let mut call = Instruction::call_with_abi(
                Some(cmp_result),
                name,
                arg_vals.to_vec(),
                arg_types,
                int_type,
                CallingConv::C,
                ctx.types,
                ctx.target,
            );
            call.pos = insn.pos;

            let cmp = Instruction::compare(
                cmp_op,
                result_pseudo,
                (cmp_result, zero),
                (int_type, int_size),
                comparison_result_type(insn, ctx.types),
            );

            Some(MappedInsn::Replace(vec![call, cmp]))
        }

        Opcode::FCvtF => {
            let dst_typ = insn.typ()?;
            let src_typ = insn.src_typ()?;
            let src_quad = is_binary128(ctx.types, src_typ);
            let dst_quad = is_binary128(ctx.types, dst_typ);
            if src_quad == dst_quad {
                return None;
            }
            let other = if src_quad { dst_typ } else { src_typ };
            let other_fmt = ctx.types.fp_format(other)?;
            let name: &'static str = match (src_quad, other_fmt) {
                (true, FpFormat::Binary16) => "__trunctfhf2",
                (false, FpFormat::Binary16) => "__extendhftf2",
                (true, FpFormat::Binary32) => "__trunctfsf2",
                (true, FpFormat::Binary64) => "__trunctfdf2",
                (true, FpFormat::X87Extended) => "__trunctfxf2",
                (false, FpFormat::Binary32) => "__extendsftf2",
                (false, FpFormat::Binary64) => "__extenddftf2",
                (false, FpFormat::X87Extended) => "__extendxftf2",
                (_, FpFormat::Binary128) => return None,
            };
            let call = build_convert_rtlib_call(insn, name, ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        Opcode::SCvtF | Opcode::UCvtF => {
            let dst_typ = insn.typ()?;
            if !is_binary128(ctx.types, dst_typ) {
                return None;
            }
            let src_typ = insn.src_typ()?;
            if ctx.types.kind(src_typ) == TypeKind::Int128 {
                return None;
            }
            let isuf = int_suffix_for_longdouble(ctx.types, src_typ);
            let name: &'static str = match isuf {
                "si" => "__floatsitf",
                "di" => "__floatditf",
                "usi" => "__floatunsitf",
                "udi" => "__floatunditf",
                _ => return None,
            };
            let call = build_convert_rtlib_call(insn, name, ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        Opcode::FCvtS | Opcode::FCvtU => {
            let src_typ = insn.src_typ()?;
            if !is_binary128(ctx.types, src_typ) {
                return None;
            }
            let dst_typ = insn.typ()?;
            if ctx.types.kind(dst_typ) == TypeKind::Int128 {
                return None;
            }
            let isuf = int_suffix_for_longdouble(ctx.types, dst_typ);
            let name: &'static str = match isuf {
                "si" => "__fixtfsi",
                "di" => "__fixtfdi",
                "usi" => "__fixunstfsi",
                "udi" => "__fixunstfdi",
                _ => return None,
            };
            let call = build_convert_rtlib_call(insn, name, ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        _ => None,
    }
}

// Pass infrastructure & post-mapping target legality verifier

fn create_mapper(target: &Target) -> Box<dyn ArchMapper> {
    match target.arch {
        Arch::X86_64 => Box::new(crate::arch::x86_64::mapping::X86_64Mapper),
        Arch::Aarch64 => Box::new(crate::arch::aarch64::mapping::Aarch64Mapper),
    }
}

fn map_function(func: &mut Function, types: &TypeTable, target: &Target, mapper: &dyn ArchMapper) {
    let mut pseudo_types = collect_pseudo_types(func, types);
    for block_idx in 0..func.blocks.len() {
        let old_insns = std::mem::take(&mut func.blocks[block_idx].insns);
        let mut new_insns = Vec::with_capacity(old_insns.len());
        let mut changed = false;

        for insn in &old_insns {
            let mut ctx = MappingCtx {
                func: &mut *func,
                types,
                target,
                pseudo_types: std::mem::take(&mut pseudo_types),
            };
            match legalize_insn_fixpoint(insn, &mut ctx, mapper) {
                MappedInsn::Legal => new_insns.push(insn.clone()),
                MappedInsn::Replace(replacements) => {
                    new_insns.extend(replacements);
                    changed = true;
                }
            }
            pseudo_types = ctx.pseudo_types;
        }

        if changed {
            func.blocks[block_idx].insns = new_insns;
        } else {
            func.blocks[block_idx].insns = old_insns;
        }
    }
}

/// Run the unified post-optimization target legalization pass on `module`.
pub fn run_mapping(module: &mut Module, types: &TypeTable, target: &Target) {
    let mapper = create_mapper(target);
    for func in &mut module.functions {
        map_function(func, types, target, mapper.as_ref());
    }
}

/// Verify that every instruction in `module` is natively supported by `target`
/// after [`run_mapping`]. Panics (ICE) if an unlowered opcode/width escaped
/// legalization.
pub fn verify_mapped(module: &Module, types: &TypeTable, target: &Target) {
    if let Err(err) = check_mapped(module, types, target) {
        panic!("post-mapping legality check failed: {err}");
    }
}

/// Non-panicking check backing [`verify_mapped`].
pub fn check_mapped(module: &Module, types: &TypeTable, target: &Target) -> Result<(), String> {
    let mapper = create_mapper(target);
    for func in &module.functions {
        let features = TargetFeatures::from_target(target, func.isa);
        for bb in &func.blocks {
            for (idx, insn) in bb.insns.iter().enumerate() {
                check_mapped_insn(insn, types, target, mapper.as_ref(), features).map_err(
                    |reason| {
                        format!(
                            "function '{}' bb{} insn #{idx} ({:?}): {reason}",
                            func.name, bb.id.0, insn.op
                        )
                    },
                )?;
            }
        }
    }
    Ok(())
}

fn check_mapped_insn(
    insn: &Instruction,
    types: &TypeTable,
    target: &Target,
    mapper: &dyn ArchMapper,
    features: TargetFeatures,
) -> Result<(), String> {
    // 1. Hardware atomics are strictly limited to 8/16/32/64 bits.
    if matches!(
        insn.op,
        Opcode::AtomicLoad
            | Opcode::AtomicStore
            | Opcode::AtomicSwap
            | Opcode::AtomicCas
            | Opcode::AtomicFetchAdd
            | Opcode::AtomicFetchSub
            | Opcode::AtomicFetchAnd
            | Opcode::AtomicFetchOr
            | Opcode::AtomicFetchXor
    ) && !matches!(insn.size.get(), 8 | 16 | 32 | 64)
    {
        return Err(format!(
            "illegal hardware atomic width {} bits (only 8/16/32/64 supported)",
            insn.size.get()
        ));
    }

    // 2. Unlowered libm opcodes.
    if insn.op.is_libm() {
        let operand = if insn.op.is_conversion() {
            insn.src_typ()
        } else {
            insn.typ()
        };
        if let Some(fmt) = operand.and_then(|t| types.fp_format(t)) {
            if !mapper.computes_in_place(insn.op, fmt, features) {
                return Err(format!(
                    "unlowered libm {:?} for format {fmt:?} (not computed in place)",
                    insn.op
                ));
            }
        }
    }

    // 3. No unlowered 128-bit integer ops outside the native container allowlist.
    let int_width = if insn.op.is_comparison() {
        insn.operand_width()
    } else {
        insn.size
    };
    if int_width == Bits::new(128) {
        let ty = if insn.op.is_comparison() {
            insn.operand_type()
        } else {
            insn.typ()
        };
        if ty.is_some_and(|t| types.kind(t) == TypeKind::Int128) {
            let native_128 = matches!(
                insn.op,
                Opcode::Load
                    | Opcode::Store
                    | Opcode::Copy
                    | Opcode::SetVal
                    | Opcode::Phi
                    | Opcode::PhiSource
                    | Opcode::Select
                    | Opcode::Call
                    | Opcode::Ret
                    | Opcode::Asm
                    | Opcode::VaArg
                    | Opcode::Pair64
            );
            if !native_128 {
                return Err(format!("unlowered 128-bit integer opcode {:?}", insn.op));
            }
        }
    }
    if matches!(insn.op, Opcode::SCvtF | Opcode::UCvtF)
        && insn
            .src_typ()
            .is_some_and(|t| types.kind(t) == TypeKind::Int128)
    {
        return Err(format!("unlowered int128->float {:?}", insn.op));
    }
    if matches!(insn.op, Opcode::FCvtS | Opcode::FCvtU)
        && insn
            .typ()
            .is_some_and(|t| types.kind(t) == TypeKind::Int128)
    {
        return Err(format!("unlowered float->int128 {:?}", insn.op));
    }

    // 4. No unlowered IEEE binary128 operations.
    let check_b128 = |t: Option<TypeId>| t.is_some_and(|id| is_binary128(types, id));
    match insn.op {
        Opcode::FAdd | Opcode::FSub | Opcode::FMul | Opcode::FDiv | Opcode::FNeg
            if check_b128(insn.typ()) =>
        {
            return Err(format!("unlowered binary128 {:?}", insn.op));
        }
        op if op.is_float_comparison() && check_b128(insn.operand_type()) => {
            return Err(format!("unlowered binary128 comparison {op:?}"));
        }
        Opcode::FCvtF if check_b128(insn.src_typ()) != check_b128(insn.typ()) => {
            return Err("unlowered binary128 FCvtF".into());
        }
        Opcode::SCvtF | Opcode::UCvtF if check_b128(insn.typ()) => {
            return Err(format!("unlowered int->binary128 {:?}", insn.op));
        }
        Opcode::FCvtS | Opcode::FCvtU if check_b128(insn.src_typ()) => {
            return Err(format!("unlowered binary128->int {:?}", insn.op));
        }
        _ => {}
    }

    // 5. No unlowered software `_Float16` operations.
    let soft_f16 = match target.arch {
        Arch::X86_64 => true,
        Arch::Aarch64 => !target.aarch64_isa.fp16,
    };
    if soft_f16 {
        let is_f16 = |t: Option<TypeId>| t.is_some_and(|id| types.kind(id) == TypeKind::Float16);
        match insn.op {
            Opcode::FAdd | Opcode::FSub | Opcode::FMul | Opcode::FDiv | Opcode::FNeg
                if is_f16(insn.typ()) =>
            {
                return Err(format!("unlowered software _Float16 {:?}", insn.op));
            }
            op if op.is_float_comparison() && is_f16(insn.operand_type()) => {
                return Err(format!("unlowered software _Float16 comparison {op:?}"));
            }
            Opcode::FCvtS | Opcode::FCvtU if is_f16(insn.src_typ()) => {
                return Err(format!("unlowered software _Float16->int {:?}", insn.op));
            }
            Opcode::SCvtF | Opcode::UCvtF if is_f16(insn.typ()) => {
                return Err(format!("unlowered int->software _Float16 {:?}", insn.op));
            }
            Opcode::FCvtF
                if target.arch == Arch::X86_64
                    && (is_f16(insn.src_typ()) || is_f16(insn.typ())) =>
            {
                return Err("unlowered x86-64 _Float16 FCvtF".into());
            }
            _ => {}
        }
    }

    Ok(())
}

// Shared test helpers

#[cfg(test)]
pub(crate) mod test_helpers {
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Instruction, Opcode, Pseudo, PseudoId};
    use crate::types::{TypeId, TypeTable};

    pub fn make_minimal_func(types: &TypeTable) -> Function {
        let mut func = Function::new("test", types.int_id);
        func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        func.next_pseudo = 3;
        func
    }

    pub fn make_test_func(types: &TypeTable) -> Function {
        let mut func = Function::new("test_mapping", types.int_id);

        func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));

        for op in [
            Opcode::Add,
            Opcode::Sub,
            Opcode::Mul,
            Opcode::And,
            Opcode::Or,
            Opcode::Xor,
        ] {
            bb.add_insn(Instruction::binop(
                op,
                PseudoId(2),
                PseudoId(0),
                PseudoId(1),
                types.int_id,
                Bits::new(32),
            ));
        }

        for op in [Opcode::SetEq, Opcode::SetLt] {
            bb.add_insn(Instruction::compare(
                op,
                PseudoId(2),
                (PseudoId(0), PseudoId(1)),
                (types.int_id, Bits::new(32)),
                (types.int_id, Bits::new(32)),
            ));
        }

        for op in [Opcode::Neg, Opcode::Not] {
            bb.add_insn(Instruction::unop(
                op,
                PseudoId(2),
                PseudoId(0),
                types.int_id,
                Bits::new(32),
            ));
        }

        bb.add_insn(Instruction::binop(
            Opcode::FAdd,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.double_id,
            Bits::new(64),
        ));
        bb.add_insn(Instruction::unop(
            Opcode::FNeg,
            PseudoId(2),
            PseudoId(0),
            types.double_id,
            Bits::new(64),
        ));

        let mut sext = Instruction::unop(
            Opcode::Sext,
            PseudoId(2),
            PseudoId(0),
            types.long_id,
            Bits::new(64),
        );
        sext.set_src_size(Bits::new(32));
        bb.add_insn(sext);
        let mut zext = Instruction::unop(
            Opcode::Zext,
            PseudoId(2),
            PseudoId(0),
            types.ulong_id,
            Bits::new(64),
        );
        zext.set_src_size(Bits::new(32));
        bb.add_insn(zext);

        bb.add_insn(Instruction::load(
            PseudoId(2),
            PseudoId(0),
            0,
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::store(
            PseudoId(1),
            PseudoId(0),
            0,
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(2))));

        func.add_block(bb);
        func.entry = BasicBlockId(0);
        func
    }

    pub fn make_convert_insn(
        op: Opcode,
        dst_type: TypeId,
        dst_size: Bits,
        src_type: TypeId,
        src_size: Bits,
    ) -> Instruction {
        let mut insn = Instruction::new(op)
            .with_target(PseudoId(2))
            .with_src(PseudoId(0))
            .with_type_and_size(dst_type, dst_size);
        insn.set_src_size(src_size);
        insn.set_src_typ(Some(src_type));
        insn
    }

    pub fn assert_legal(result: &MappedInsn) {
        assert!(matches!(result, MappedInsn::Legal));
    }

    pub fn assert_libcall(result: &MappedInsn, expected_name: &str) {
        match result {
            MappedInsn::Replace(insns) => {
                assert_eq!(insns.len(), 1, "expected single Call replacement");
                assert_eq!(insns[0].op, Opcode::Call);
                assert_eq!(insns[0].extra().func_name.as_deref(), Some(expected_name));
            }
            MappedInsn::Legal => {
                panic!("expected Replace with LibCall to {expected_name}, got Legal")
            }
        }
    }

    pub fn assert_expand(result: &MappedInsn) {
        match result {
            MappedInsn::Replace(insns) => {
                assert!(!insns.is_empty(), "expected non-empty expansion");
            }
            MappedInsn::Legal => panic!("expected Replace with expansion, got Legal"),
        }
    }

    pub fn assert_cmp_libcall(result: &MappedInsn, expected_name: &str, expected_cmp_op: Opcode) {
        match result {
            MappedInsn::Replace(insns) => {
                assert_eq!(insns.len(), 2, "expected Call + compare");
                assert_eq!(insns[0].op, Opcode::Call);
                assert_eq!(insns[0].extra().func_name.as_deref(), Some(expected_name));
                assert_eq!(insns[1].op, expected_cmp_op);
            }
            MappedInsn::Legal => {
                panic!("expected Replace with CmpLibCall to {expected_name}, got Legal")
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::test_helpers::*;
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Instruction, Opcode, Pseudo, PseudoId};
    use crate::target::{Arch, Os, Target};
    use crate::types::TypeTable;

    fn libm_module(types: &TypeTable, op: Opcode, typ: TypeId, callee: &str) -> Module {
        let mut func = make_minimal_func(types);
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(
            Instruction::unop(op, PseudoId(1), PseudoId(0), typ, types.value_bits(typ))
                .with_func(callee),
        );
        bb.add_insn(Instruction::ret(Some(PseudoId(1))));
        func.add_block(bb);
        let mut module = Module::default();
        module.add_function(func);
        module
    }

    #[test]
    fn test_round_to_integer_fallback_is_a_conversion_call() {
        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&x86);
        let op = Opcode::RoundToInteger(crate::float::IntegerRounding::Round);
        let mut module = libm_module(&types, op, types.long_id, "lround");
        let insn = &mut module.functions[0].blocks[0].insns[1];
        insn.set_src_typ(Some(types.double_id));
        insn.set_src_size(Bits::new(64));
        run_mapping(&mut module, &types, &x86);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("lround"));
        assert_eq!(call.typ(), Some(types.long_id));
        assert_eq!(call.extra().arg_types, vec![types.double_id]);

        let rint = Opcode::RoundToInteger(crate::float::IntegerRounding::Rint);
        let mut module = libm_module(&types, rint, types.long_id, "lrint");
        let insn = &mut module.functions[0].blocks[0].insns[1];
        insn.set_src_typ(Some(types.double_id));
        insn.set_src_size(Bits::new(64));
        run_mapping(&mut module, &types, &x86);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, rint);
    }

    #[test]
    fn test_computes_in_place_by_target() {
        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let a64 = Target::new(Arch::Aarch64, Os::Linux);
        let x86_base = TargetFeatures::X86(X86Isa::default());
        let a64_base = TargetFeatures::Aarch64 { fp16: false };
        for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
            assert!(computes_in_place(Opcode::Sqrt, fmt, &x86, x86_base));
            assert!(computes_in_place(Opcode::Sqrt, fmt, &a64, a64_base));
        }
        assert!(computes_in_place(
            Opcode::Sqrt,
            FpFormat::X87Extended,
            &x86,
            x86_base
        ));
        assert!(!computes_in_place(
            Opcode::Sqrt,
            FpFormat::Binary128,
            &x86,
            x86_base
        ));
        assert!(!computes_in_place(
            Opcode::Sqrt,
            FpFormat::Binary128,
            &a64,
            a64_base
        ));

        use crate::float::IntegralRounding::*;
        let sse41 = TargetFeatures::X86(X86Isa::from_flags(&["-msse4.1".to_string()]));
        for how in [Floor, Ceil, Trunc, Round, Rint, NearbyInt, RoundEven] {
            let op = Opcode::RoundToIntegral(how);
            let sse = !matches!(how, Round | NearbyInt | RoundEven);
            for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
                assert!(computes_in_place(op, fmt, &a64, a64_base), "{how:?}");
                assert_eq!(computes_in_place(op, fmt, &x86, x86_base), sse, "{how:?}");
                let in_place = computes_in_place(op, fmt, &x86, sse41);
                assert_eq!(in_place, how != Round, "{how:?} with SSE4.1");
            }
            assert!(!computes_in_place(op, FpFormat::Binary128, &a64, a64_base));
            assert!(!computes_in_place(
                op,
                FpFormat::X87Extended,
                &x86,
                x86_base
            ));
        }

        use crate::float::IntegerRounding;
        for how in [IntegerRounding::Rint, IntegerRounding::Round] {
            let op = Opcode::RoundToInteger(how);
            for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
                assert!(computes_in_place(op, fmt, &a64, a64_base), "{how:?}");
                let x86_has = how == IntegerRounding::Rint;
                assert_eq!(computes_in_place(op, fmt, &x86, sse41), x86_has, "{how:?}");
            }
            assert!(!computes_in_place(op, FpFormat::Binary128, &a64, a64_base));
            assert!(!computes_in_place(
                op,
                FpFormat::X87Extended,
                &x86,
                x86_base
            ));
        }

        let sse42 = TargetFeatures::X86(X86Isa::from_flags(&["-msse4.2".to_string()]));
        for op in [Opcode::FMin, Opcode::FMax, Opcode::Fma] {
            for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
                assert!(computes_in_place(op, fmt, &a64, a64_base), "{op:?}");
                assert!(!computes_in_place(op, fmt, &x86, x86_base), "{op:?}");
                assert!(!computes_in_place(op, fmt, &x86, sse42), "{op:?}");
            }
            assert!(!computes_in_place(op, FpFormat::Binary128, &a64, a64_base));
            assert!(!computes_in_place(op, FpFormat::X87Extended, &x86, sse42));
        }
    }

    #[test]
    fn test_call_library_fallbacks() {
        let a64 = Target::new(Arch::Aarch64, Os::Linux);
        let types = TypeTable::new(&a64);
        let mut module = libm_module(&types, Opcode::Sqrt, types.longdouble_id, "sqrtl");
        run_mapping(&mut module, &types, &a64);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("sqrtl"));
        assert_eq!(call.target(), Some(PseudoId(1)));
        assert_eq!(call.src, vec![PseudoId(0)]);
        assert!(call.extra().abi_info.is_some());

        let mut module = libm_module(&types, Opcode::Sqrt, types.double_id, "sqrt");
        run_mapping(&mut module, &types, &a64);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, Opcode::Sqrt);

        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&x86);
        let mut module = libm_module(&types, Opcode::Sqrt, types.longdouble_id, "sqrtl");
        run_mapping(&mut module, &types, &x86);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, Opcode::Sqrt);

        use crate::float::IntegralRounding::{Floor, Round};
        let round = Opcode::RoundToIntegral(Round);
        let mut module = libm_module(&types, round, types.float_id, "roundf");
        run_mapping(&mut module, &types, &x86);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("roundf"));
        let floor = Opcode::RoundToIntegral(Floor);
        let mut module = libm_module(&types, floor, types.double_id, "floor");
        run_mapping(&mut module, &types, &x86);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, floor);

        let mut module = libm_module(&types, Opcode::Fma, types.double_id, "fma");
        module.functions[0].blocks[0].insns[1].src =
            (vec![PseudoId(0), PseudoId(0), PseudoId(0)]).into();
        run_mapping(&mut module, &types, &x86);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("fma"));
        assert_eq!(call.src.len(), 3);
        assert_eq!(call.extra().arg_types, vec![types.double_id; 3]);
    }

    fn fcmp_module(types: &TypeTable, op: Opcode, typ: TypeId) -> Module {
        let mut func = make_minimal_func(types);
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        let mut cmp = Instruction::test_binary(
            op,
            PseudoId(2),
            (PseudoId(0), PseudoId(1)),
            typ,
            types.value_bits(typ),
        );
        cmp.set_src_typ(Some(typ));
        bb.add_insn(cmp);
        bb.add_insn(Instruction::ret(Some(PseudoId(2))));
        func.add_block(bb);
        let mut module = Module::default();
        module.add_function(func);
        module
    }

    #[test]
    fn test_mapping_binary128() {
        let a64 = Target::new(Arch::Aarch64, Os::Linux);
        let types = TypeTable::new(&a64);
        let neg = |module: &Module| module.functions[0].blocks[0].insns[1].clone();

        let mut module = libm_module(&types, Opcode::FNeg, types.longdouble_id, "");
        run_mapping(&mut module, &types, &a64);
        assert_eq!(neg(&module).extra().func_name.as_deref(), Some("__negtf2"));
        verify_mapped(&module, &types, &a64);

        let mut module = fcmp_module(&types, Opcode::FCmpONe, types.longdouble_id);
        run_mapping(&mut module, &types, &a64);
        let insns = &module.functions[0].blocks[0].insns;
        assert_eq!(insns.len(), 4);
        assert_eq!(insns[1].extra().func_name.as_deref(), Some("__netf2"));
        assert_eq!(insns[2].op, Opcode::SetNe);
        assert_eq!(insns[2].target(), Some(PseudoId(2)));
        verify_mapped(&module, &types, &a64);

        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&x86);
        let mut module = libm_module(&types, Opcode::FNeg, types.float128_id, "");
        run_mapping(&mut module, &types, &x86);
        assert_eq!(neg(&module).extra().func_name.as_deref(), Some("__negtf2"));
        let mut module = libm_module(&types, Opcode::FNeg, types.longdouble_id, "");
        run_mapping(&mut module, &types, &x86);
        assert_eq!(neg(&module).op, Opcode::FNeg);

        let darwin = Target::new(Arch::Aarch64, Os::MacOS);
        let types = TypeTable::new(&darwin);
        let mut module = libm_module(&types, Opcode::FNeg, types.longdouble_id, "");
        run_mapping(&mut module, &types, &darwin);
        assert_eq!(neg(&module).op, Opcode::FNeg);
    }

    #[test]
    fn test_run_mapping_empty() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);
        let mut module = Module::default();
        run_mapping(&mut module, &types, &target);
        assert!(module.functions.is_empty());
    }

    #[test]
    fn test_run_mapping_with_functions() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut module = Module::default();
        module.add_function(make_test_func(&types));
        module.add_function(make_test_func(&types));
        let before = module.display(&types).to_string();

        run_mapping(&mut module, &types, &target);
        assert_eq!(module.functions.len(), 2);
        assert_eq!(
            module.display(&types).to_string(),
            before,
            "legal 32-bit ops should pass through run_mapping unchanged"
        );
        verify_mapped(&module, &types, &target);
    }

    #[test]
    fn test_mapping_idempotent() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut module = Module::default();
        module.add_function(make_test_func(&types));

        run_mapping(&mut module, &types, &target);
        let after_first = module.display(&types).to_string();
        run_mapping(&mut module, &types, &target);
        let after_second = module.display(&types).to_string();
        assert_eq!(after_first, after_second, "run_mapping must be idempotent");
    }

    #[test]
    fn test_mapping_all_targets() {
        let targets = vec![
            Target::new(Arch::X86_64, Os::Linux),
            Target::new(Arch::X86_64, Os::MacOS),
            Target::new(Arch::X86_64, Os::FreeBSD),
            Target::new(Arch::Aarch64, Os::Linux),
            Target::new(Arch::Aarch64, Os::MacOS),
        ];

        for target in &targets {
            let types = TypeTable::new(target);
            let mut module = Module::default();
            module.add_function(make_test_func(&types));
            let before = module.display(&types).to_string();
            run_mapping(&mut module, &types, target);
            verify_mapped(&module, &types, target);
            assert_eq!(module.functions.len(), 1, "{target:?}");
            assert_eq!(
                module.display(&types).to_string(),
                before,
                "legal ops changed unexpectedly on {target:?}"
            );
        }
    }

    #[test]
    fn test_mapping_transforms_int128_divmod() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut func = Function::new("test_divmod", types.int128_id);
        func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        func.next_pseudo = 3;

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::binop(
            Opcode::DivS,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int128_id,
            Bits::new(128),
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(2))));
        func.add_block(bb);
        func.entry = BasicBlockId(0);

        let mut module = Module::default();
        module.add_function(func);
        run_mapping(&mut module, &types, &target);
        verify_mapped(&module, &types, &target);

        let block = &module.functions[0].blocks[0];
        assert_eq!(block.insns.len(), 3);
        assert_eq!(block.insns[1].op, Opcode::Call);
        assert_eq!(
            block.insns[1].extra().func_name.as_deref(),
            Some("__divti3")
        );
        assert_eq!(block.insns[1].target(), Some(PseudoId(2)));
        assert_eq!(block.insns[1].src, vec![PseudoId(0), PseudoId(1)]);
        assert!(block.insns[1].extra().abi_info.is_some());
    }

    #[test]
    fn test_mapping_transforms_int128_conversion() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut func = Function::new("test_convert", types.double_id);
        func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.next_pseudo = 2;

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(make_convert_insn(
            Opcode::SCvtF,
            types.double_id,
            Bits::new(64),
            types.int128_id,
            Bits::new(128),
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(1))));
        func.add_block(bb);
        func.entry = BasicBlockId(0);

        let mut module = Module::default();
        module.add_function(func);
        run_mapping(&mut module, &types, &target);
        verify_mapped(&module, &types, &target);

        let block = &module.functions[0].blocks[0];
        assert_eq!(block.insns.len(), 3);
        assert_eq!(block.insns[1].op, Opcode::Call);
        assert_eq!(
            block.insns[1].extra().func_name.as_deref(),
            Some("__floattidf")
        );
        assert!(block.insns[1].extra().abi_info.is_some());
    }

    #[test]
    fn test_mapping_int128_extension_records_its_operand() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);
        for (op, from) in [(Opcode::Sext, types.int_id), (Opcode::Zext, types.uint_id)] {
            let mut func = Function::new("widen", types.int128_id);
            func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
            func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
            func.next_pseudo = 3;
            let mut bb = BasicBlock::new(BasicBlockId(0));
            bb.add_insn(Instruction::new(Opcode::Entry));
            bb.add_insn(make_convert_insn(
                op,
                types.int128_id,
                Bits::new(128),
                from,
                Bits::new(32),
            ));
            bb.add_insn(Instruction::ret(Some(PseudoId(2))));
            func.add_block(bb);
            func.entry = BasicBlockId(0);

            let mut module = Module::default();
            module.add_function(func);
            run_mapping(&mut module, &types, &target);
            verify_mapped(&module, &types, &target);

            let func = &module.functions[0];
            let step = func.blocks[0].insns.iter().find(|i| i.op == op).unwrap();
            assert_eq!(
                (step.src_typ(), step.src_size()),
                (Some(from), Bits::new(32)),
                "{op:?}"
            );
            assert_eq!(step.size, Bits::new(64), "{op:?}");
            let checked = crate::ir::validate::validate_function(func);
            assert!(checked.is_ok(), "{op:?}: {checked:?}");
        }
    }

    /// post-mapping legality verifier rejects unmapped 128-bit
    /// arithmetic and illegal 128-bit hardware atomics.
    #[test]
    fn test_verify_mapped_rejects_unlowered_int128_and_atomics() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut func = make_minimal_func(&types);
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(Instruction::binop(
            Opcode::Add,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.uint128_id,
            Bits::new(128),
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(2))));
        func.add_block(bb);
        let mut module = Module::default();
        module.add_function(func);

        assert!(
            check_mapped(&module, &types, &target).is_err(),
            "unmapped 128-bit Add must be rejected"
        );
        run_mapping(&mut module, &types, &target);
        assert!(
            check_mapped(&module, &types, &target).is_ok(),
            "mapped 128-bit Add must pass"
        );

        let mut func2 = make_minimal_func(&types);
        let mut bb2 = BasicBlock::new(BasicBlockId(0));
        bb2.add_insn(Instruction::new(Opcode::Entry));
        let mut atom = Instruction::new(Opcode::AtomicStore)
            .with_src(PseudoId(0))
            .with_src(PseudoId(1))
            .with_type_and_size(types.uint128_id, Bits::new(128));
        atom.size = Bits::new(128);
        bb2.add_insn(atom);
        bb2.add_insn(Instruction::ret(None));
        func2.add_block(bb2);
        let mut mod2 = Module::default();
        mod2.add_function(func2);
        assert!(
            check_mapped(&mod2, &types, &target).is_err(),
            "128-bit hardware AtomicStore must be rejected"
        );
    }

    /// keeping `__int128` intact through optimization lets constant
    /// folding, instcombine, and comparisons collapse `__int128` expressions
    /// before mapping expands what remains into limbs.
    #[test]
    fn test_becore2_int128_optimizes_before_mapping() {
        let src = "typedef unsigned __int128 u128;\n\
                   u128 k(void) { u128 x = 5; return (x + 3) * 2; }\n\
                   u128 cancel(u128 a) { return (a + 1) - 1; }\n\
                   int cmp(void) { u128 a = 5, b = 10; return a < b; }\n";
        let asm = crate::test_compile::asm_for(
            "becore2_opt.c",
            src,
            &["--target=x86_64-linux-gnu", "-O2"],
        );
        // Extract function `k` and verify no mul/add/pair64 work remains.
        let k_start = asm.find("\nk:\n").expect("k function");
        let k_end = asm[k_start..].find("\n.size k,").expect("k size");
        let k_asm = &asm[k_start..k_start + k_end];
        assert!(
            !k_asm.contains("imul") && !k_asm.contains("mulq") && !k_asm.contains("addq"),
            "k() should fold (5+3)*2 to constant 16 without arithmetic:\n{k_asm}"
        );
        assert!(
            k_asm.contains("$16"),
            "k() should materialize constant 16:\n{k_asm}"
        );

        let c_start = asm.find("\ncancel:\n").expect("cancel function");
        let c_end = asm[c_start..].find("\n.size cancel,").expect("cancel size");
        let c_asm = &asm[c_start..c_start + c_end];
        assert!(
            !c_asm.contains("addq") && !c_asm.contains("subq $1,"),
            "cancel() should simplify (a+1)-1 to a:\n{c_asm}"
        );

        let cmp_start = asm.find("\ncmp:\n").expect("cmp function");
        let cmp_end = asm[cmp_start..].find("\n.size cmp,").expect("cmp size");
        let cmp_asm = &asm[cmp_start..cmp_start + cmp_end];
        assert!(
            !cmp_asm.contains("cmpq") && cmp_asm.contains("$1"),
            "cmp() should fold 5 < 10 to constant 1:\n{cmp_asm}"
        );
    }

    #[test]
    fn test_complex_routine_per_type_and_target() {
        use crate::types::TypeKind as K;
        type Row = (K, &'static str, &'static str);
        let cases: [(Arch, Os, &[Row]); 4] = [
            (
                Arch::X86_64,
                Os::Linux,
                &[
                    (K::Float16, "__mulsc3", "__divsc3"),
                    (K::Float, "__mulsc3", "__divsc3"),
                    (K::Double, "__muldc3", "__divdc3"),
                    (K::LongDouble, "__mulxc3", "__divxc3"),
                    (K::Float128, "__multc3", "__divtc3"),
                ],
            ),
            (
                Arch::X86_64,
                Os::MacOS,
                &[
                    (K::Float16, "__mulsc3", "__divsc3"),
                    (K::LongDouble, "__mulxc3", "__divxc3"),
                ],
            ),
            (
                Arch::Aarch64,
                Os::Linux,
                &[
                    (K::Float16, "__mulsc3", "__divsc3"),
                    (K::Float, "__mulsc3", "__divsc3"),
                    (K::Double, "__muldc3", "__divdc3"),
                    (K::LongDouble, "__multc3", "__divtc3"),
                ],
            ),
            (
                Arch::Aarch64,
                Os::MacOS,
                &[
                    (K::Float16, "__mulsc3", "__divsc3"),
                    (K::LongDouble, "__muldc3", "__divdc3"),
                ],
            ),
        ];
        for (arch, os, rows) in cases {
            let types = TypeTable::new(&Target::new(arch, os));
            for &(kind, mul, div) in rows {
                let base = match kind {
                    K::Float16 => types.float16_id,
                    K::Float => types.float_id,
                    K::Double => types.double_id,
                    K::LongDouble => types.longdouble_id,
                    _ => types.float128_id,
                };
                let (work, routine) = types
                    .complex_routine_type(base)
                    .unwrap_or_else(|| panic!("{kind:?} is floating"));
                assert_eq!(
                    complex_mul_name(routine),
                    mul,
                    "{kind:?} on {arch:?}/{os:?}"
                );
                assert_eq!(
                    complex_div_name(routine),
                    div,
                    "{kind:?} on {arch:?}/{os:?}"
                );
                let want_work = if kind == K::Float16 {
                    types.float_id
                } else {
                    base
                };
                assert_eq!(work, want_work, "{kind:?} on {arch:?}/{os:?}");
            }
        }
        let types = TypeTable::new(&Target::new(Arch::X86_64, Os::Linux));
        assert!(types.complex_routine_type(types.int_id).is_none());
    }
}
