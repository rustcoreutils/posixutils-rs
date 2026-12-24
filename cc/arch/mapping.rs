//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Architecture-independent instruction mapping interface
//
// This pass runs after SSA construction and before optimization.
// It handles target-specific lowering: expanding unsupported operations
// into sequences of simpler instructions or runtime library calls.
//

use crate::abi::{get_abi_for_conv, ArgClass, CallingConv};
use crate::float::{ComplexRoutineFormat, FpFormat};
use crate::ir::{
    CallAbiInfo, FloatCmp, Function, Instruction, Module, NanCompare, Opcode, PseudoId,
};
use crate::rtlib::{Float16Abi, RtlibNames};
use crate::target::{Arch, Target, X86Isa};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::Bits;

// Trait and types

/// Context passed to arch mapper. Provides mutable access to the
/// function for pseudo allocation, plus type/target info.
pub struct MappingCtx<'a> {
    pub func: &'a mut Function,
    pub types: &'a TypeTable,
    pub target: &'a Target,
}

/// Result of mapping a single instruction.
pub enum MappedInsn {
    /// Instruction is natively supported — keep unchanged.
    Legal,
    /// Replace with these instructions in the same basic block.
    Replace(Vec<Instruction>),
}

/// Per-architecture instruction mapper.
pub trait ArchMapper {
    /// Map one instruction. The arch impl calls shared helpers
    /// to build replacement IR, then returns it in MappedInsn::Replace.
    fn map_insn(&self, insn: &Instruction, ctx: &mut MappingCtx<'_>) -> MappedInsn;

    /// Whether the backend computes the libm opcode `op` ([`Opcode::is_libm`])
    /// on a value in format `fmt` with its own instructions, in a function
    /// compiled for `isa`. Where it does not, [`call_library_fallbacks`]
    /// calls the library function instead.
    fn computes_in_place(&self, op: Opcode, fmt: FpFormat, isa: X86Isa) -> bool;

    /// The calls that compute `insn` where this target has no instruction
    /// for a format it computes in software, apart from binary128 -- which
    /// every target computes that way ([`map_binary128`]). Asked by
    /// [`call_library_fallbacks`], after the optimizer; `None` when `insn`
    /// is not such an operation.
    fn software_float(&self, _insn: &Instruction, _ctx: &mut MappingCtx<'_>) -> Option<MappedInsn> {
        None
    }
}

/// Whether `target` computes the libm opcode `op` in format `fmt` in place.
/// See [`ArchMapper::computes_in_place`].
///
/// Asked by the linearizer too, which leaves out the `errno` guard in front
/// of an opcode that is going to be a call anyway.
pub fn computes_in_place(op: Opcode, fmt: FpFormat, target: &Target, isa: X86Isa) -> bool {
    create_mapper(target).computes_in_place(op, fmt, isa)
}

/// Turn every opcode the target computes by a library call into that call.
///
/// Two kinds of opcode are computed that way: a libm opcode
/// ([`Opcode::is_libm`]) the target has no instruction for, which calls the
/// library function it names, and any arithmetic, comparison or conversion
/// on a format the target has no hardware for, which calls libgcc's
/// soft-float routines: IEEE binary128 on every target ([`map_binary128`]),
/// and `_Float16` on x86-64 ([`ArchMapper::software_float`]).
///
/// Runs after the optimizer rather than with [`run_mapping`], so that the
/// opcode is still there to be folded, merged or deleted as a value: a call
/// is none of those. `1.0L + 2.0L != 3.0L` on aarch64 was a `__addtf3` and a
/// `__netf2` the optimizer could not see into. These functions have no side
/// effect but `errno`, and an opcode never sets it -- the linearizer arranges
/// a real call wherever one must.
pub fn call_library_fallbacks(module: &mut Module, types: &TypeTable, target: &Target) {
    let mapper = create_mapper(target);
    for func in &mut module.functions {
        map_function(func, types, target, |insn, ctx| {
            library_call(insn, ctx, mapper.as_ref())
        });
    }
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

/// The call that computes `insn` on this target, as [`call_library_fallbacks`]
/// describes, or [`MappedInsn::Legal`] if the backend computes it in place.
pub(crate) fn library_call(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
    mapper: &dyn ArchMapper,
) -> MappedInsn {
    // The format computed in: the operand's for one that converts it.
    let operand = if insn.op.is_conversion() {
        insn.src_typ
    } else {
        insn.typ
    };
    let fmt = operand.and_then(|t| ctx.types.fp_format(t));
    if let Some(fmt) = fmt.filter(|_| insn.op.is_libm()) {
        if mapper.computes_in_place(insn.op, fmt, ctx.func.isa) {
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
    // First, so that a conversion between `_Float16` and binary128 is the
    // one routine for the pair rather than a binary128 one.
    if let Some(mapped) = mapper.software_float(insn, ctx) {
        return mapped;
    }
    map_binary128(insn, ctx).unwrap_or(MappedInsn::Legal)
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

/// The rtlib mode suffix for floating type `typ`: its real format on the
/// target `types` describes, so Apple arm64's binary64 `long double` is
/// `df`. `_Float16` has none here (empty string): callers route it apart.
pub(crate) fn float_suffix(types: &TypeTable, typ: TypeId) -> &'static str {
    match types.fp_format(typ) {
        Some(FpFormat::Binary32) => "sf",
        Some(FpFormat::Binary64) => "df",
        Some(FpFormat::X87Extended) => "xf",
        Some(FpFormat::Binary128) => "tf",
        Some(FpFormat::Binary16) | None => "",
    }
}

/// Whether `typ` is an IEEE binary128 value on the target `types` describes.
///
/// Two spellings reach the same format: `__float128`, which is binary128
/// everywhere, and `long double` on the targets whose long double *is*
/// binary128 (aarch64, other than Apple's). x86-64's `long double` is x87
/// extended and is not this.
fn is_binary128(types: &TypeTable, typ: TypeId) -> bool {
    types.fp_format(typ) == Some(FpFormat::Binary128)
}

/// Whether a *quiet* relational comparison of two `typ` values is one
/// operation: an instruction, or a single library call.
///
/// Not for binary128, which is software on every target: libgcc's ordering
/// helpers (`__lttf2`, `__letf2`, `__gttf2`, `__getf2`) all raise invalid for
/// a quiet NaN, and its quiet ones (`__eqtf2`, `__netf2`, `__unordtf2`)
/// answer nothing but equality. A quiet `<` there is an unordered test
/// guarding the signaling call, as gcc builds it (gcc's test is one
/// `__unordtf2`, c17's two quiet self-comparisons) -- control flow, which
/// the linearizer emits (`emit_compare`) and `ifconv` must not undo.
pub(crate) fn has_quiet_relational(types: &TypeTable, typ: TypeId) -> bool {
    !is_binary128(types, typ)
}

/// Get the integer suffix for a long double↔int conversion.
///
/// Asks the *promoted* type, because that is how C converts: a value narrower
/// than `int` is converted through `int` and then truncated, so no sub-`int`
/// type ever selects its own helper. Asking the declared type would send a
/// plain `char` on aarch64 -- and an `unsigned char` everywhere -- to
/// `__fixunstfsi`, which libgcc leaves unspecified for a negative value,
/// where gcc calls `__fixtfsi`.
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

// Instruction helpers

/// Extract lo and hi 64-bit halves from a 128-bit pseudo.
fn extract_halves(
    func: &mut Function,
    insns: &mut Vec<Instruction>,
    src: PseudoId,
    long_type: TypeId,
) -> (PseudoId, PseudoId) {
    let lo = func.create_reg_pseudo();
    insns.push(Instruction::unop(
        Opcode::Lo64,
        lo,
        src,
        long_type,
        Bits::new(64),
    ));
    let hi = func.create_reg_pseudo();
    insns.push(Instruction::unop(
        Opcode::Hi64,
        hi,
        src,
        long_type,
        Bits::new(64),
    ));
    (lo, hi)
}

// Rtlib call builders (convenience wrappers over Instruction::call_with_abi)

/// Build a rtlib call replacing a binop (both args same type as result).
pub(crate) fn build_binop_rtlib_call(
    insn: &Instruction,
    func_name: &str,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let ret_type = insn.typ.expect("binop must have type");
    let arg_types = vec![ret_type; insn.src.len()];
    let mut call = Instruction::call_with_abi(
        insn.target,
        func_name,
        insn.src.clone(),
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
    let ret_type = insn.typ.expect("conversion must have type");
    let src_type = insn.src_typ.expect("conversion must have src_typ");
    let mut call = Instruction::call_with_abi(
        insn.target,
        func_name,
        insn.src.clone(),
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
///
/// Handles the ABI difference between compiler-rt (Integer ABI: Float16
/// passed/returned as u16 in GP registers) and libgcc (SSE ABI: Float16
/// passed/returned in XMM registers).
pub(crate) fn build_f16_convert_call(
    insn: &Instruction,
    func_name: &str,
    src_type: TypeId,
    dst_type: TypeId,
    types: &TypeTable,
    target: &Target,
) -> Instruction {
    let target_pseudo = insn.target.expect("conversion must have target");
    let dst_size = types.value_bits(dst_type);
    let src_kind = types.kind(src_type);
    let dst_kind = types.kind(dst_type);

    let rtlib = RtlibNames::new(target);
    let f16_abi = rtlib.float16_abi();

    // Arg type: ushort for compiler-rt if src is Float16, otherwise use actual type
    let arg_type = if f16_abi == Float16Abi::Integer && src_kind == TypeKind::Float16 {
        types.ushort_id
    } else {
        src_type
    };

    // Arg classification
    let param_class = if f16_abi == Float16Abi::Integer && src_kind == TypeKind::Float16 {
        ArgClass::Extend {
            signed: false,
            size_bits: Bits::new(16),
        }
    } else {
        let abi = get_abi_for_conv(CallingConv::C, target);
        abi.classify_param(arg_type, types)
    };

    // Return classification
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
        insn.src.clone(),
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

    // Arg type: ushort for compiler-rt, Float16 for libgcc
    let arg_type = if f16_abi == Float16Abi::Integer {
        types.ushort_id
    } else {
        types.float16_id
    };

    // Arg classification
    let param_class = if f16_abi == Float16Abi::Integer {
        ArgClass::Extend {
            signed: false,
            size_bits: Bits::new(16),
        }
    } else {
        let abi = get_abi_for_conv(CallingConv::C, target);
        abi.classify_param(types.float16_id, types)
    };

    // Return is always SSE float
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

    // Arg is always SSE float
    let abi = get_abi_for_conv(CallingConv::C, target);
    let param_class = abi.classify_param(float_type, types);

    // Return: ushort for compiler-rt, Float16/SSE for libgcc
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

// Int128 expansion helpers

/// Expand int128 bitwise op (And/Or/Xor) into 64-bit operations.
fn expand_int128_bitwise(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (a_lo, a_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let (b_lo, b_hi) = extract_halves(func, &mut insns, insn.src[1], long_type);

    let r_lo = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        insn.op,
        r_lo,
        a_lo,
        b_lo,
        long_type,
        Bits::new(64),
    ));
    let r_hi = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        insn.op,
        r_hi,
        a_hi,
        b_hi,
        long_type,
        Bits::new(64),
    ));

    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        r_lo,
        r_hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

fn expand_int128_not(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (s_lo, s_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);

    let r_lo = func.create_reg_pseudo();
    insns.push(Instruction::unop(
        Opcode::Not,
        r_lo,
        s_lo,
        long_type,
        Bits::new(64),
    ));
    let r_hi = func.create_reg_pseudo();
    insns.push(Instruction::unop(
        Opcode::Not,
        r_hi,
        s_hi,
        long_type,
        Bits::new(64),
    ));

    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        r_lo,
        r_hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

/// Expand int128 Neg (0 - value with borrow chain).
fn expand_int128_neg(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (s_lo, s_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let zero = func.create_const_pseudo(0);

    let r_lo = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::SubC,
        r_lo,
        zero,
        s_lo,
        long_type,
        Bits::new(64),
    ));
    let r_hi = func.create_reg_pseudo();
    let mut sbc = Instruction::binop(Opcode::SbcC, r_hi, zero, s_hi, long_type, Bits::new(64));
    sbc.src.push(r_lo);
    insns.push(sbc);

    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        r_lo,
        r_hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

fn expand_int128_add(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (a_lo, a_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let (b_lo, b_hi) = extract_halves(func, &mut insns, insn.src[1], long_type);

    let r_lo = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::AddC,
        r_lo,
        a_lo,
        b_lo,
        long_type,
        Bits::new(64),
    ));
    let r_hi = func.create_reg_pseudo();
    let mut adc = Instruction::binop(Opcode::AdcC, r_hi, a_hi, b_hi, long_type, Bits::new(64));
    adc.src.push(r_lo);
    insns.push(adc);

    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        r_lo,
        r_hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

fn expand_int128_sub(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (a_lo, a_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let (b_lo, b_hi) = extract_halves(func, &mut insns, insn.src[1], long_type);

    let r_lo = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::SubC,
        r_lo,
        a_lo,
        b_lo,
        long_type,
        Bits::new(64),
    ));
    let r_hi = func.create_reg_pseudo();
    let mut sbc = Instruction::binop(Opcode::SbcC, r_hi, a_hi, b_hi, long_type, Bits::new(64));
    sbc.src.push(r_lo);
    insns.push(sbc);

    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        r_lo,
        r_hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

/// Expand int128 Mul (cross-product decomposition).
fn expand_int128_mul(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (a_lo, a_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let (b_lo, b_hi) = extract_halves(func, &mut insns, insn.src[1], long_type);

    let low_result = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Mul,
        low_result,
        a_lo,
        b_lo,
        long_type,
        Bits::new(64),
    ));

    let high_part = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::UMulHi,
        high_part,
        a_lo,
        b_lo,
        long_type,
        Bits::new(64),
    ));

    let cross1 = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Mul,
        cross1,
        a_lo,
        b_hi,
        long_type,
        Bits::new(64),
    ));

    let cross2 = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Mul,
        cross2,
        a_hi,
        b_lo,
        long_type,
        Bits::new(64),
    ));

    let sum1 = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Add,
        sum1,
        high_part,
        cross1,
        long_type,
        Bits::new(64),
    ));
    let final_hi = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Add,
        final_hi,
        sum1,
        cross2,
        long_type,
        Bits::new(64),
    ));

    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        low_result,
        final_hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

/// Expand int128 equality comparison (SetEq/SetNe).
fn expand_int128_cmp_eq(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (a_lo, a_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let (b_lo, b_hi) = extract_halves(func, &mut insns, insn.src[1], long_type);

    let xor_lo = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Xor,
        xor_lo,
        a_lo,
        b_lo,
        long_type,
        Bits::new(64),
    ));
    let xor_hi = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Xor,
        xor_hi,
        a_hi,
        b_hi,
        long_type,
        Bits::new(64),
    ));
    let or_result = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Or,
        or_result,
        xor_lo,
        xor_hi,
        long_type,
        Bits::new(64),
    ));

    let zero = func.create_const_pseudo(0);
    insns.push(Instruction::compare(
        insn.op,
        result,
        (or_result, zero),
        (long_type, Bits::new(64)),
        comparison_result_type(insn, types),
    ));
    insns
}

/// The result type and width of the comparison `insn`, which a comparison
/// expanded from it produces too.
fn comparison_result_type(insn: &Instruction, types: &TypeTable) -> (TypeId, Bits) {
    (insn.typ.unwrap_or(types.int_id), insn.size)
}

/// Expand int128 ordered comparison (SetLt/SetLe/SetGt/SetGe/SetB/SetBe/SetA/SetAe).
fn expand_int128_cmp_ord(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let (a_lo, a_hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
    let (b_lo, b_hi) = extract_halves(func, &mut insns, insn.src[1], long_type);

    let result_type = comparison_result_type(insn, types);
    let hi_eq = func.create_reg_pseudo();
    insns.push(Instruction::compare(
        Opcode::SetEq,
        hi_eq,
        (a_hi, b_hi),
        (long_type, Bits::new(64)),
        result_type,
    ));

    let hi_cmp = func.create_reg_pseudo();
    insns.push(Instruction::compare(
        insn.op,
        hi_cmp,
        (a_hi, b_hi),
        (long_type, Bits::new(64)),
        result_type,
    ));

    // Low halves always use unsigned compare
    let lo_op = match insn.op {
        Opcode::SetLt | Opcode::SetB => Opcode::SetB,
        Opcode::SetLe | Opcode::SetBe => Opcode::SetBe,
        Opcode::SetGt | Opcode::SetA => Opcode::SetA,
        Opcode::SetGe | Opcode::SetAe => Opcode::SetAe,
        _ => unreachable!(),
    };
    let lo_cmp = func.create_reg_pseudo();
    insns.push(Instruction::compare(
        lo_op,
        lo_cmp,
        (a_lo, b_lo),
        (long_type, Bits::new(64)),
        result_type,
    ));

    insns.push(Instruction::select(
        result,
        hi_eq,
        lo_cmp,
        hi_cmp,
        result_type.0,
        result_type.1,
    ));
    insns
}

fn expand_int128_zext(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let src = insn.src[0];
    let src_size = insn.src_size;

    // Zero-extend src to 64-bit if needed
    let lo = if src_size < Bits::new(64) {
        let ext = func.create_reg_pseudo();
        let mut zext_insn = Instruction::unop(Opcode::Zext, ext, src, long_type, Bits::new(64));
        zext_insn.src_typ = insn.src_typ;
        zext_insn.src_size = src_size;
        insns.push(zext_insn);
        ext
    } else {
        src
    };

    let zero = func.create_const_pseudo(0);
    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        lo,
        zero,
        int128_type,
        Bits::new(128),
    ));
    insns
}

fn expand_int128_sext(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let mut insns = Vec::new();

    let src = insn.src[0];
    let src_size = insn.src_size;

    // Sign-extend src to 64-bit if needed
    let lo = if src_size < Bits::new(64) {
        let ext = func.create_reg_pseudo();
        let mut sext_insn = Instruction::unop(Opcode::Sext, ext, src, long_type, Bits::new(64));
        sext_insn.src_typ = insn.src_typ;
        sext_insn.src_size = src_size;
        insns.push(sext_insn);
        ext
    } else {
        src
    };

    let shift_amount = func.create_const_pseudo(63);
    let hi = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        Opcode::Asr,
        hi,
        lo,
        shift_amount,
        long_type,
        Bits::new(64),
    ));
    let int128_type = insn.typ.unwrap();
    insns.push(Instruction::binop(
        Opcode::Pair64,
        result,
        lo,
        hi,
        int128_type,
        Bits::new(128),
    ));
    insns
}

// Int128 constant shift expansion helpers

fn expand_int128_const_shl(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    n: u32,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let int128_type = insn.typ.unwrap();
    let mut insns = Vec::new();

    if n == 0 {
        let (lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            lo,
            hi,
            int128_type,
            Bits::new(128),
        ));
    } else if n < 64 {
        let (lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_n = func.create_const_pseudo(n as i128);
        let shift_compl = func.create_const_pseudo((64 - n) as i128);

        // new_hi = (hi << n) | (lo >> (64-n))
        let hi_shifted = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Shl,
            hi_shifted,
            hi,
            shift_n,
            long_type,
            Bits::new(64),
        ));
        let lo_shifted = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Lsr,
            lo_shifted,
            lo,
            shift_compl,
            long_type,
            Bits::new(64),
        ));
        let new_hi = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Or,
            new_hi,
            hi_shifted,
            lo_shifted,
            long_type,
            Bits::new(64),
        ));

        // new_lo = lo << n
        let new_lo = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Shl,
            new_lo,
            lo,
            shift_n,
            long_type,
            Bits::new(64),
        ));

        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            new_lo,
            new_hi,
            int128_type,
            Bits::new(128),
        ));
    } else if n == 64 {
        let (lo, _hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let zero = func.create_const_pseudo(0);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            zero,
            lo,
            int128_type,
            Bits::new(128),
        ));
    } else if n < 128 {
        let (lo, _hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_n = func.create_const_pseudo((n - 64) as i128);
        let new_hi = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Shl,
            new_hi,
            lo,
            shift_n,
            long_type,
            Bits::new(64),
        ));
        let zero = func.create_const_pseudo(0);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            zero,
            new_hi,
            int128_type,
            Bits::new(128),
        ));
    } else {
        let zero = func.create_const_pseudo(0);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            zero,
            zero,
            int128_type,
            Bits::new(128),
        ));
    }
    insns
}

fn expand_int128_const_lsr(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    n: u32,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let int128_type = insn.typ.unwrap();
    let mut insns = Vec::new();

    if n == 0 {
        let (lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            lo,
            hi,
            int128_type,
            Bits::new(128),
        ));
    } else if n < 64 {
        let (lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_n = func.create_const_pseudo(n as i128);
        let shift_compl = func.create_const_pseudo((64 - n) as i128);

        // new_lo = (lo >> n) | (hi << (64-n))
        let lo_shifted = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Lsr,
            lo_shifted,
            lo,
            shift_n,
            long_type,
            Bits::new(64),
        ));
        let hi_shifted = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Shl,
            hi_shifted,
            hi,
            shift_compl,
            long_type,
            Bits::new(64),
        ));
        let new_lo = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Or,
            new_lo,
            lo_shifted,
            hi_shifted,
            long_type,
            Bits::new(64),
        ));

        // new_hi = hi >> n (logical)
        let new_hi = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Lsr,
            new_hi,
            hi,
            shift_n,
            long_type,
            Bits::new(64),
        ));

        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            new_lo,
            new_hi,
            int128_type,
            Bits::new(128),
        ));
    } else if n == 64 {
        let (_lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let zero = func.create_const_pseudo(0);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            hi,
            zero,
            int128_type,
            Bits::new(128),
        ));
    } else if n < 128 {
        let (_lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_n = func.create_const_pseudo((n - 64) as i128);
        let new_lo = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Lsr,
            new_lo,
            hi,
            shift_n,
            long_type,
            Bits::new(64),
        ));
        let zero = func.create_const_pseudo(0);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            new_lo,
            zero,
            int128_type,
            Bits::new(128),
        ));
    } else {
        let zero = func.create_const_pseudo(0);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            zero,
            zero,
            int128_type,
            Bits::new(128),
        ));
    }
    insns
}

fn expand_int128_const_asr(
    insn: &Instruction,
    func: &mut Function,
    types: &TypeTable,
    n: u32,
) -> Vec<Instruction> {
    let result = insn.target.expect("int128 op must have target");
    let long_type = types.ulong_id;
    let int128_type = insn.typ.unwrap();
    let mut insns = Vec::new();

    if n == 0 {
        let (lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            lo,
            hi,
            int128_type,
            Bits::new(128),
        ));
    } else if n < 64 {
        let (lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_n = func.create_const_pseudo(n as i128);
        let shift_compl = func.create_const_pseudo((64 - n) as i128);

        // new_lo = (lo >> n) | (hi << (64-n))
        let lo_shifted = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Lsr,
            lo_shifted,
            lo,
            shift_n,
            long_type,
            Bits::new(64),
        ));
        let hi_shifted = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Shl,
            hi_shifted,
            hi,
            shift_compl,
            long_type,
            Bits::new(64),
        ));
        let new_lo = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Or,
            new_lo,
            lo_shifted,
            hi_shifted,
            long_type,
            Bits::new(64),
        ));

        // new_hi = hi >>> n (arithmetic)
        let new_hi = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Asr,
            new_hi,
            hi,
            shift_n,
            long_type,
            Bits::new(64),
        ));

        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            new_lo,
            new_hi,
            int128_type,
            Bits::new(128),
        ));
    } else if n == 64 {
        let (_lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_63 = func.create_const_pseudo(63);
        let sign = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Asr,
            sign,
            hi,
            shift_63,
            long_type,
            Bits::new(64),
        ));
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            hi,
            sign,
            int128_type,
            Bits::new(128),
        ));
    } else if n < 128 {
        let (_lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_n = func.create_const_pseudo((n - 64) as i128);
        let new_lo = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Asr,
            new_lo,
            hi,
            shift_n,
            long_type,
            Bits::new(64),
        ));
        let shift_63 = func.create_const_pseudo(63);
        let sign = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Asr,
            sign,
            hi,
            shift_63,
            long_type,
            Bits::new(64),
        ));
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            new_lo,
            sign,
            int128_type,
            Bits::new(128),
        ));
    } else {
        let (_lo, hi) = extract_halves(func, &mut insns, insn.src[0], long_type);
        let shift_63 = func.create_const_pseudo(63);
        let sign = func.create_reg_pseudo();
        insns.push(Instruction::binop(
            Opcode::Asr,
            sign,
            hi,
            shift_63,
            long_type,
            Bits::new(64),
        ));
        insns.push(Instruction::binop(
            Opcode::Pair64,
            result,
            sign,
            sign,
            int128_type,
            Bits::new(128),
        ));
    }
    insns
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
    let result = insn.target.expect("binop must have target");
    let left = insn.src[0];
    let right = insn.src[1];
    let mut insns = Vec::new();

    // Extend left to float
    let left_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(left_ext, left, pos, types, target));

    // Extend right to float
    let right_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(right_ext, right, pos, types, target));

    // Native float operation
    let float_result = func.create_reg_pseudo();
    insns.push(Instruction::binop(
        insn.op,
        float_result,
        left_ext,
        right_ext,
        float_type,
        float_size,
    ));

    // Truncate result back to Float16
    insns.push(build_f16_truncate_call(
        result,
        float_result,
        pos,
        types,
        target,
    ));
    insns
}

/// Lower `__int128` <-> `_Float16` through `float`, for a target whose half
/// conversions are native.
///
/// `map_int128_float_convert` declines a `_Float16` side, because
/// `float_suffix` has no arm for it, and no runtime is asked for a half<->TI
/// helper: Apple's has no `__floattihf`, `__floatuntihf`, `__fixhfti` or
/// `__fixunshfti`. Through `float` is exact both ways: a half widens to a
/// float exactly, and an integer too large for a float to hold exactly (2^24
/// and up) is beyond the largest half (65504) and becomes infinite either way.
///
/// The half side is an ordinary `FCvtF` rather than a call: aarch64 has
/// `fcvt h, s` and `fcvt s, h` in hardware. The 128-bit side is the libcall
/// itself, built here: `map_function` pushes a replacement verbatim and does
/// not re-map it, and no instruction reads or writes 128 bits.
pub(crate) fn map_int128_float16_convert(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
) -> Option<MappedInsn> {
    let types = ctx.types;
    let float_type = types.float_id;
    let float_size = types.value_bits(float_type);
    let result = insn.target?;
    match insn.op {
        // __int128 -> float -> half
        Opcode::SCvtF | Opcode::UCvtF => {
            let dst_typ = insn.typ?;
            if types.kind(dst_typ) != TypeKind::Float16 {
                return None;
            }
            let src_typ = insn.src_typ?;
            if types.kind(src_typ) != TypeKind::Int128 {
                return None;
            }

            let src = *insn.src.first()?;
            let as_float = ctx.func.create_reg_pseudo();

            let mut widen = Instruction::unop(insn.op, as_float, src, float_type, float_size);
            widen.src_typ = Some(src_typ);
            widen.src_size = Bits::new(128);
            widen.pos = insn.pos;
            let name = if insn.op == Opcode::UCvtF {
                "__floatuntisf"
            } else {
                "__floattisf"
            };
            let call = build_convert_rtlib_call(&widen, name, types, ctx.target);

            let mut narrow = Instruction::unop(
                Opcode::FCvtF,
                result,
                as_float,
                dst_typ,
                types.value_bits(dst_typ),
            );
            narrow.src_typ = Some(float_type);
            narrow.src_size = float_size;
            narrow.pos = insn.pos;

            Some(MappedInsn::Replace(vec![call, narrow]))
        }
        // half -> float -> __int128
        Opcode::FCvtS | Opcode::FCvtU => {
            let dst_typ = insn.typ?;
            if types.kind(dst_typ) != TypeKind::Int128 {
                return None;
            }
            let src_typ = insn.src_typ?;
            if types.kind(src_typ) != TypeKind::Float16 {
                return None;
            }

            let src = *insn.src.first()?;
            let as_float = ctx.func.create_reg_pseudo();

            let mut widen = Instruction::unop(Opcode::FCvtF, as_float, src, float_type, float_size);
            widen.src_typ = Some(src_typ);
            widen.src_size = types.value_bits(src_typ);
            widen.pos = insn.pos;

            let mut step = Instruction::unop(
                insn.op,
                result,
                as_float,
                dst_typ,
                types.value_bits(dst_typ),
            );
            step.src_typ = Some(float_type);
            step.src_size = float_size;
            step.pos = insn.pos;
            let name = if insn.op == Opcode::FCvtU {
                "__fixunssfti"
            } else {
                "__fixsfti"
            };
            let call = build_convert_rtlib_call(&step, name, types, ctx.target);

            Some(MappedInsn::Replace(vec![widen, call]))
        }
        _ => None,
    }
}

/// Expand a `_Float16` <-> integer conversion by going through `float`.
///
/// libgcc implements no half<->integer helper at all: `__fixhfsi`,
/// `__fixhfdi`, `__fixunshfsi`, `__fixunshfdi`, `__floatsihf`, `__floatdihf`,
/// `__floatunsihf` and `__floatundihf` are every one of them undefined, so
/// emitting a direct call made valid C fail to link. gcc converts via `float`,
/// which needs only `__extendhfsf2` / `__truncsfhf2` -- the two that do exist,
/// and the two the arithmetic expansion beside this one already uses.
///
/// A 128-bit integer on the other side builds its own libcall here rather than
/// emitting a conversion for a later pass to lower: `map_function` pushes a
/// replacement verbatim and does **not** re-map it, so a `float` -> `__int128`
/// left in the stream would reach codegen with nothing to lower it. The four
/// symbols that step needs -- `__fixsfti`, `__fixunssfti`, `__floattisf`,
/// `__floatuntisf` -- are all present in libgcc.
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
    let result = insn.target.expect("conversion must have target");
    let mut insns = Vec::new();

    match insn.op {
        // half -> integer
        Opcode::FCvtS | Opcode::FCvtU => {
            let dst_typ = insn.typ.expect("conversion must have type");
            let dst_size = types.value_bits(dst_typ);

            let as_float = func.create_reg_pseudo();
            insns.push(build_f16_extend_call(as_float, src, pos, types, target));

            let mut step = Instruction::unop(insn.op, result, as_float, dst_typ, dst_size);
            step.src_typ = Some(float_type);
            step.src_size = float_size;
            step.pos = pos;

            if types.kind(dst_typ) == TypeKind::Int128 {
                let name = if insn.op == Opcode::FCvtU {
                    "__fixunssfti"
                } else {
                    "__fixsfti"
                };
                insns.push(build_convert_rtlib_call(&step, name, types, target));
            } else {
                insns.push(step);
            }
        }
        // integer -> half
        Opcode::SCvtF | Opcode::UCvtF => {
            let src_typ = insn.src_typ.expect("conversion must have src_typ");
            let src_size = types.value_bits(src_typ);

            let as_float = func.create_reg_pseudo();
            let mut step = Instruction::unop(insn.op, as_float, src, float_type, float_size);
            step.src_typ = Some(src_typ);
            step.src_size = src_size;
            step.pos = pos;

            if types.kind(src_typ) == TypeKind::Int128 {
                let name = if insn.op == Opcode::UCvtF {
                    "__floatuntisf"
                } else {
                    "__floattisf"
                };
                insns.push(build_convert_rtlib_call(&step, name, types, target));
            } else {
                insns.push(step);
            }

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
    let result = insn.target.expect("unary must have target");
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
    let result = insn.target.expect("cmp must have target");
    let left = insn.src[0];
    let right = insn.src[1];
    let mut insns = Vec::new();

    let left_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(left_ext, left, pos, types, target));

    let right_ext = func.create_reg_pseudo();
    insns.push(build_f16_extend_call(right_ext, right, pos, types, target));

    // The same comparison, of the widened operands; its result is unchanged.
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
    let typ = insn.typ?;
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

/// Classify and expand an int128 operation into 64-bit sequences.
///
/// An operation is 128-bit when its value is -- or, for a comparison, when
/// its operands are: a comparison's result is an `int` whatever it compares.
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

    match insn.op {
        // Arithmetic/bitwise/unary: result type is int128
        Opcode::And | Opcode::Or | Opcode::Xor => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_bitwise(
                insn, ctx.func, types,
            )))
        }
        Opcode::Not => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_not(
                insn, ctx.func, types,
            )))
        }
        Opcode::Neg => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_neg(
                insn, ctx.func, types,
            )))
        }
        Opcode::Add => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_add(
                insn, ctx.func, types,
            )))
        }
        Opcode::Sub => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_sub(
                insn, ctx.func, types,
            )))
        }
        Opcode::Mul => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_mul(
                insn, ctx.func, types,
            )))
        }
        // Constant-amount shifts: expand if shift amount is a known constant
        Opcode::Shl | Opcode::Lsr | Opcode::Asr => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            // Only expand if shift amount is a compile-time constant
            let shift_val = ctx.func.const_val(insn.src[1])?;
            let n = shift_val as u32;
            let expanded = match insn.op {
                Opcode::Shl => expand_int128_const_shl(insn, ctx.func, types, n),
                Opcode::Lsr => expand_int128_const_lsr(insn, ctx.func, types, n),
                Opcode::Asr => expand_int128_const_asr(insn, ctx.func, types, n),
                _ => unreachable!(),
            };
            Some(MappedInsn::Replace(expanded))
        }
        // Extensions to 128: result type is int128
        Opcode::Zext => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_zext(
                insn, ctx.func, types,
            )))
        }
        Opcode::Sext => {
            let typ = insn.typ?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_sext(
                insn, ctx.func, types,
            )))
        }
        // Equality comparisons
        Opcode::SetEq | Opcode::SetNe => {
            let typ = insn.operand_type()?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_cmp_eq(
                insn, ctx.func, types,
            )))
        }
        // Ordered comparisons
        Opcode::SetLt
        | Opcode::SetLe
        | Opcode::SetGt
        | Opcode::SetGe
        | Opcode::SetB
        | Opcode::SetBe
        | Opcode::SetA
        | Opcode::SetAe => {
            let typ = insn.operand_type()?;
            if types.kind(typ) != TypeKind::Int128 {
                return None;
            }
            Some(MappedInsn::Replace(expand_int128_cmp_ord(
                insn, ctx.func, types,
            )))
        }
        _ => None,
    }
}

/// Classify and expand an int128↔float conversion into a rtlib call.
pub(crate) fn map_int128_float_convert(
    insn: &Instruction,
    ctx: &mut MappingCtx<'_>,
) -> Option<MappedInsn> {
    let types = ctx.types;
    let target = ctx.target;
    match insn.op {
        // int128 → float
        Opcode::SCvtF | Opcode::UCvtF => {
            if insn.src_size != Bits::new(128) {
                return None;
            }
            let src_typ = insn.src_typ?;
            if types.kind(src_typ) != TypeKind::Int128 {
                return None;
            }
            let dst_typ = insn.typ?;
            let fsuf = float_suffix(types, dst_typ);
            if fsuf.is_empty() {
                return None;
            }
            let is_unsigned = insn.op == Opcode::UCvtF;
            let func_name: &'static str = match (is_unsigned, fsuf) {
                (false, "sf") => "__floattisf",
                (false, "df") => "__floattidf",
                (false, "xf") => "__floattixf",
                (false, "tf") => "__floattitf",
                (true, "sf") => "__floatuntisf",
                (true, "df") => "__floatuntidf",
                (true, "xf") => "__floatuntixf",
                (true, "tf") => "__floatuntitf",
                _ => return None,
            };
            let call = build_convert_rtlib_call(insn, func_name, types, target);
            Some(MappedInsn::Replace(vec![call]))
        }
        // float → int128
        Opcode::FCvtS | Opcode::FCvtU => {
            if insn.size != Bits::new(128) {
                return None;
            }
            let dst_typ = insn.typ?;
            if types.kind(dst_typ) != TypeKind::Int128 {
                return None;
            }
            let src_typ = insn.src_typ?;
            let fsuf = float_suffix(types, src_typ);
            if fsuf.is_empty() {
                return None;
            }
            let is_unsigned = insn.op == Opcode::FCvtU;
            let func_name: &'static str = match (is_unsigned, fsuf) {
                (false, "sf") => "__fixsfti",
                (false, "df") => "__fixdfti",
                (false, "xf") => "__fixxfti",
                (false, "tf") => "__fixtfti",
                (true, "sf") => "__fixunssfti",
                (true, "df") => "__fixunsdfti",
                (true, "xf") => "__fixunsxfti",
                (true, "tf") => "__fixunstfti",
                _ => return None,
            };
            let call = build_convert_rtlib_call(insn, func_name, types, target);
            Some(MappedInsn::Replace(vec![call]))
        }
        _ => None,
    }
}

// Pass infrastructure

/// Create the appropriate ArchMapper for the given target.
fn create_mapper(target: &Target) -> Box<dyn ArchMapper> {
    match target.arch {
        Arch::X86_64 => Box::new(crate::arch::x86_64::mapping::X86_64Mapper),
        Arch::Aarch64 => Box::new(crate::arch::aarch64::mapping::Aarch64Mapper),
    }
}

/// Rewrite every instruction of `func` as `map` says.
fn map_function(
    func: &mut Function,
    types: &TypeTable,
    target: &Target,
    map: impl Fn(&Instruction, &mut MappingCtx<'_>) -> MappedInsn,
) {
    for block_idx in 0..func.blocks.len() {
        // Take the insns out of the block to avoid borrow conflicts
        let old_insns = std::mem::take(&mut func.blocks[block_idx].insns);
        let mut new_insns = Vec::with_capacity(old_insns.len());
        let mut changed = false;

        for insn in &old_insns {
            let mut ctx = MappingCtx {
                func: &mut *func,
                types,
                target,
            };
            match map(insn, &mut ctx) {
                MappedInsn::Legal => new_insns.push(insn.clone()),
                MappedInsn::Replace(replacements) => {
                    new_insns.extend(replacements);
                    changed = true;
                }
            }
        }

        if changed {
            func.blocks[block_idx].insns = new_insns;
        } else {
            func.blocks[block_idx].insns = old_insns;
        }
    }
}

/// Run the instruction mapping pass on an entire module.
pub fn run_mapping(module: &mut Module, types: &TypeTable, target: &Target) {
    let mapper = create_mapper(target);
    for func in &mut module.functions {
        map_function(func, types, target, |insn, ctx| mapper.map_insn(insn, ctx));
    }
}

// Shared test helpers

/// Expand an operation on an IEEE binary128 value into libgcc soft-float calls.
///
/// Shared by both backends, because the type is the same wherever it appears:
/// `long double` on aarch64 Linux, and `__float128` everywhere. Neither target
/// has hardware binary128, so every arithmetic, comparison and conversion is a
/// `__*tf*` call. Keyed on the *type* rather than on the target — asking "is
/// this value binary128" is what lets one lowering serve both.
///
/// Part of [`call_library_fallbacks`], after the optimizer, which folds the
/// opcodes exactly in [`FpFormat::Binary128`] until then.
fn map_binary128(insn: &Instruction, ctx: &mut MappingCtx<'_>) -> Option<MappedInsn> {
    match insn.op {
        // Binary arithmetic: FAdd/FSub/FMul/FDiv → single rtlib call
        Opcode::FAdd | Opcode::FSub | Opcode::FMul | Opcode::FDiv => {
            let typ = insn.typ?;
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

        // Negation: FNeg → single rtlib call
        Opcode::FNeg => {
            let typ = insn.typ?;
            if !is_binary128(ctx.types, typ) {
                return None;
            }
            let call = build_binop_rtlib_call(insn, "__negtf2", ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        // Comparisons: call rtlib cmp, then compare result against 0
        op if op.is_float_comparison() => {
            // The operand type decides, not the width: x87 extended is also
            // 128 bits wide here, and treating an untyped 128-bit compare as
            // binary128 sent every x86-64 `long double` comparison to
            // `__lttf2` instead of to the x87 unit.
            //
            let operand_typ = insn.operand_type()?;
            if !is_binary128(ctx.types, operand_typ) {
                return None;
            }
            // libgcc's ordering helpers signal and its equality helpers do
            // not, which is exactly C's split. A quiet relational has no
            // helper; see `has_quiet_relational`.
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

            let result_pseudo = insn.target.expect("cmp must have target");
            let int_type = ctx.types.int_id;
            let int_size = ctx.types.value_bits(int_type);
            let ld_type = operand_typ;

            // Allocate pseudo for cmp call result
            let cmp_result = ctx.func.create_reg_pseudo();
            let zero = ctx.func.create_const_pseudo(0);

            // Build the rtlib call: cmp_result = __lttf2(left, right)
            let arg_vals = insn.src.clone();
            let arg_types = vec![ld_type; arg_vals.len()];
            let mut call = Instruction::call_with_abi(
                Some(cmp_result),
                name,
                arg_vals,
                arg_types,
                int_type,
                CallingConv::C,
                ctx.types,
                ctx.target,
            );
            call.pos = insn.pos;

            // Build the int comparison: result = cmp_op(cmp_result, 0)
            let cmp = Instruction::compare(
                cmp_op,
                result_pseudo,
                (cmp_result, zero),
                (int_type, int_size),
                comparison_result_type(insn, ctx.types),
            );

            Some(MappedInsn::Replace(vec![call, cmp]))
        }

        // Float-to-float conversions involving long double
        Opcode::FCvtF => {
            let dst_typ = insn.typ?;
            let src_typ = insn.src_typ?;
            let src_quad = is_binary128(ctx.types, src_typ);
            let dst_quad = is_binary128(ctx.types, dst_typ);
            // Both or neither: nothing for this pass. Both is the identity on
            // a target whose `long double` is itself binary128.
            if src_quad == dst_quad {
                return None;
            }
            // The other side names the mode. `long double` is `xf` on x86-64,
            // where it is x87 extended -- omitting that arm left every
            // `long double` <-> `__float128` conversion unlowered, and it fell
            // through to a hardware path that has no such instruction.
            //
            // `_Float16` has no `float_suffix`, so it is matched by format:
            // A64 has no `fcvt` between `h` and `q` registers, and libgcc's
            // half routines convert it directly, as gcc calls them.
            let other = if src_quad { dst_typ } else { src_typ };
            let half = ctx.types.fp_format(other) == Some(FpFormat::Binary16);
            let name: &'static str = match (src_quad, float_suffix(ctx.types, other)) {
                (true, _) if half => "__trunctfhf2",
                (false, _) if half => "__extendhftf2",
                (true, "sf") => "__trunctfsf2",
                (true, "df") => "__trunctfdf2",
                (true, "xf") => "__trunctfxf2",
                (false, "sf") => "__extendsftf2",
                (false, "df") => "__extenddftf2",
                (false, "xf") => "__extendxftf2",
                _ => return None,
            };
            let call = build_convert_rtlib_call(insn, name, ctx.types, ctx.target);
            Some(MappedInsn::Replace(vec![call]))
        }

        // Int-to-float: int → longdouble
        Opcode::SCvtF | Opcode::UCvtF => {
            let dst_typ = insn.typ?;
            if !is_binary128(ctx.types, dst_typ) {
                return None;
            }
            let src_typ = insn.src_typ?;
            // Skip int128 (handled by map_int128_float_convert)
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

        // Float-to-int: longdouble → int
        Opcode::FCvtS | Opcode::FCvtU => {
            let src_typ = insn.src_typ?;
            if !is_binary128(ctx.types, src_typ) {
                return None;
            }
            let dst_typ = insn.typ?;
            // Skip int128 (handled by map_int128_float_convert)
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

#[cfg(test)]
pub(crate) mod test_helpers {
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Instruction, Opcode, Pseudo, PseudoId};
    use crate::types::{TypeId, TypeTable};

    /// Create a function with 3 pseudos for classification tests.
    pub fn make_minimal_func(types: &TypeTable) -> Function {
        let mut func = Function::new("test", types.int_id);
        func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));
        func.next_pseudo = 3;
        func
    }

    /// Create a function with various legal instructions for pass runner tests.
    pub fn make_test_func(types: &TypeTable) -> Function {
        let mut func = Function::new("test_mapping", types.int_id);

        func.add_pseudo(Pseudo::reg(PseudoId(0), 0));
        func.add_pseudo(Pseudo::reg(PseudoId(1), 1));
        func.add_pseudo(Pseudo::reg(PseudoId(2), 2));

        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));

        // Integer arithmetic
        bb.add_insn(Instruction::binop(
            Opcode::Add,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::binop(
            Opcode::Sub,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::binop(
            Opcode::Mul,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int_id,
            Bits::new(32),
        ));

        // Bitwise
        bb.add_insn(Instruction::binop(
            Opcode::And,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::binop(
            Opcode::Or,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::binop(
            Opcode::Xor,
            PseudoId(2),
            PseudoId(0),
            PseudoId(1),
            types.int_id,
            Bits::new(32),
        ));

        // Comparisons
        bb.add_insn(Instruction::compare(
            Opcode::SetEq,
            PseudoId(2),
            (PseudoId(0), PseudoId(1)),
            (types.int_id, Bits::new(32)),
            (types.int_id, Bits::new(32)),
        ));
        bb.add_insn(Instruction::compare(
            Opcode::SetLt,
            PseudoId(2),
            (PseudoId(0), PseudoId(1)),
            (types.int_id, Bits::new(32)),
            (types.int_id, Bits::new(32)),
        ));

        // Unary
        bb.add_insn(Instruction::unop(
            Opcode::Neg,
            PseudoId(2),
            PseudoId(0),
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::unop(
            Opcode::Not,
            PseudoId(2),
            PseudoId(0),
            types.int_id,
            Bits::new(32),
        ));

        // Float ops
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

        // Conversions
        let mut sext = Instruction::unop(
            Opcode::Sext,
            PseudoId(2),
            PseudoId(0),
            types.long_id,
            Bits::new(64),
        );
        sext.src_size = Bits::new(32);
        bb.add_insn(sext);
        let mut zext = Instruction::unop(
            Opcode::Zext,
            PseudoId(2),
            PseudoId(0),
            types.ulong_id,
            Bits::new(64),
        );
        zext.src_size = Bits::new(32);
        bb.add_insn(zext);

        // Memory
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

        // Terminator
        bb.add_insn(Instruction::ret(Some(PseudoId(2))));

        func.add_block(bb);
        func.entry = BasicBlockId(0);
        func
    }

    /// Create a conversion instruction for testing.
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
        insn.src_size = src_size;
        insn.src_typ = Some(src_type);
        insn
    }

    /// Assert the mapping result is Legal.
    pub fn assert_legal(result: &MappedInsn) {
        assert!(matches!(result, MappedInsn::Legal));
    }

    /// Assert the mapping result is a single LibCall replacement.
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

    /// Assert the mapping result is a multi-instruction expansion.
    pub fn assert_expand(result: &MappedInsn) {
        match result {
            MappedInsn::Replace(insns) => {
                assert!(!insns.is_empty(), "expected non-empty expansion");
            }
            MappedInsn::Legal => panic!("expected Replace with expansion, got Legal"),
        }
    }

    /// Assert the mapping result is a CmpLibCall (call + int compare).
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

    // Library fallbacks

    /// A module of one function computing `op` of a `typ` value, calling it
    /// `callee` where it is still a call.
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

    /// `lround` on x86-64 is a call to it: of its floating operand, for its
    /// integer result -- the conversion's two types, not one.
    #[test]
    fn test_round_to_integer_fallback_is_a_conversion_call() {
        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&x86);
        let op = Opcode::RoundToInteger(crate::float::IntegerRounding::Round);
        let mut module = libm_module(&types, op, types.long_id, "lround");
        let insn = &mut module.functions[0].blocks[0].insns[1];
        insn.src_typ = Some(types.double_id);
        insn.src_size = Bits::new(64);
        call_library_fallbacks(&mut module, &types, &x86);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("lround"));
        assert_eq!(call.typ, Some(types.long_id));
        assert_eq!(call.extra().arg_types, vec![types.double_id]);

        let rint = Opcode::RoundToInteger(crate::float::IntegerRounding::Rint);
        let mut module = libm_module(&types, rint, types.long_id, "lrint");
        let insn = &mut module.functions[0].blocks[0].insns[1];
        insn.src_typ = Some(types.double_id);
        insn.src_size = Bits::new(64);
        call_library_fallbacks(&mut module, &types, &x86);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, rint);
    }

    /// What each target computes in place: SSE2 and x87 on x86-64, the
    /// scalar formats on aarch64, and binary128 nowhere.
    #[test]
    fn test_computes_in_place_by_target() {
        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let a64 = Target::new(Arch::Aarch64, Os::Linux);
        let base = X86Isa::default();
        for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
            assert!(computes_in_place(Opcode::Sqrt, fmt, &x86, base));
            assert!(computes_in_place(Opcode::Sqrt, fmt, &a64, base));
        }
        assert!(computes_in_place(
            Opcode::Sqrt,
            FpFormat::X87Extended,
            &x86,
            base
        ));
        assert!(!computes_in_place(
            Opcode::Sqrt,
            FpFormat::Binary128,
            &x86,
            base
        ));
        assert!(!computes_in_place(
            Opcode::Sqrt,
            FpFormat::Binary128,
            &a64,
            base
        ));

        // Every rounding on aarch64; on x86-64 all but `round`, `nearbyint`
        // and `roundeven`, which SSE2 has no sequence for -- and with
        // SSE4.1's `roundsd`, all but `round`.
        use crate::float::IntegralRounding::*;
        let sse41 = X86Isa::from_flags(&["-msse4.1".to_string()]);
        for how in [Floor, Ceil, Trunc, Round, Rint, NearbyInt, RoundEven] {
            let op = Opcode::RoundToIntegral(how);
            let sse = !matches!(how, Round | NearbyInt | RoundEven);
            for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
                assert!(computes_in_place(op, fmt, &a64, base), "{how:?}");
                assert_eq!(computes_in_place(op, fmt, &x86, base), sse, "{how:?}");
                let in_place = computes_in_place(op, fmt, &x86, sse41);
                assert_eq!(in_place, how != Round, "{how:?} with SSE4.1");
            }
            assert!(!computes_in_place(op, FpFormat::Binary128, &a64, base));
            assert!(!computes_in_place(op, FpFormat::X87Extended, &x86, base));
        }

        // `lrint` on both; `lround` on aarch64 only, as in gcc. Never for
        // binary128 or x87's format.
        use crate::float::IntegerRounding;
        for how in [IntegerRounding::Rint, IntegerRounding::Round] {
            let op = Opcode::RoundToInteger(how);
            for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
                assert!(computes_in_place(op, fmt, &a64, base), "{how:?}");
                let x86_has = how == IntegerRounding::Rint;
                assert_eq!(computes_in_place(op, fmt, &x86, sse41), x86_has, "{how:?}");
            }
            assert!(!computes_in_place(op, FpFormat::Binary128, &a64, base));
            assert!(!computes_in_place(op, FpFormat::X87Extended, &x86, base));
        }

        // fmin, fmax and fma: instructions on aarch64, calls on x86-64 --
        // but for `fma` where the function's ISA has a fused multiply-add.
        let isa = |flag: &str| X86Isa::from_flags(&[flag.to_string()]);
        for op in [Opcode::FMin, Opcode::FMax, Opcode::Fma] {
            for fmt in [FpFormat::Binary32, FpFormat::Binary64] {
                assert!(computes_in_place(op, fmt, &a64, base), "{op:?}");
                assert!(!computes_in_place(op, fmt, &x86, base), "{op:?}");
                for fused in ["-mfma", "-mfma4", "-mavx512f"] {
                    let in_place = computes_in_place(op, fmt, &x86, isa(fused));
                    assert_eq!(in_place, op == Opcode::Fma, "{op:?} {fused}");
                }
                assert!(!computes_in_place(op, fmt, &x86, isa("-mavx2")), "{op:?}");
            }
            assert!(!computes_in_place(op, FpFormat::Binary128, &a64, base));
            let x87 = FpFormat::X87Extended;
            assert!(!computes_in_place(op, x87, &x86, isa("-mfma")), "{op:?}");
        }
    }

    /// The late pass turns only the opcodes a target cannot compute into
    /// calls, to the function each names, with the ABI of its type.
    #[test]
    fn test_call_library_fallbacks() {
        let a64 = Target::new(Arch::Aarch64, Os::Linux);
        let types = TypeTable::new(&a64);
        let mut module = libm_module(&types, Opcode::Sqrt, types.longdouble_id, "sqrtl");
        call_library_fallbacks(&mut module, &types, &a64);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("sqrtl"));
        assert_eq!(call.target, Some(PseudoId(1)));
        assert_eq!(call.src, vec![PseudoId(0)]);
        assert!(call.extra().abi_info.is_some());

        let mut module = libm_module(&types, Opcode::Sqrt, types.double_id, "sqrt");
        call_library_fallbacks(&mut module, &types, &a64);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, Opcode::Sqrt);

        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&x86);
        let mut module = libm_module(&types, Opcode::Sqrt, types.longdouble_id, "sqrtl");
        call_library_fallbacks(&mut module, &types, &x86);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, Opcode::Sqrt);

        // `round` is a call on x86-64, `floor` is not.
        use crate::float::IntegralRounding::{Floor, Round};
        let round = Opcode::RoundToIntegral(Round);
        let mut module = libm_module(&types, round, types.float_id, "roundf");
        call_library_fallbacks(&mut module, &types, &x86);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("roundf"));
        let floor = Opcode::RoundToIntegral(Floor);
        let mut module = libm_module(&types, floor, types.double_id, "floor");
        call_library_fallbacks(&mut module, &types, &x86);
        assert_eq!(module.functions[0].blocks[0].insns[1].op, floor);

        // `fma` on x86-64 is a call of three arguments, all of its type.
        let mut module = libm_module(&types, Opcode::Fma, types.double_id, "fma");
        module.functions[0].blocks[0].insns[1].src = vec![PseudoId(0), PseudoId(0), PseudoId(0)];
        call_library_fallbacks(&mut module, &types, &x86);
        let call = &module.functions[0].blocks[0].insns[1];
        assert_eq!(call.op, Opcode::Call);
        assert_eq!(call.extra().func_name.as_deref(), Some("fma"));
        assert_eq!(call.src.len(), 3);
        assert_eq!(call.extra().arg_types, vec![types.double_id; 3]);
    }

    /// A module of one function comparing two `typ` values with `op`.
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
        cmp.src_typ = Some(typ);
        bb.add_insn(cmp);
        bb.add_insn(Instruction::ret(Some(PseudoId(2))));
        func.add_block(bb);
        let mut module = Module::default();
        module.add_function(func);
        module
    }

    /// binary128 is left to the optimizer by the early mapping and becomes
    /// libgcc's soft-float calls in the late pass, on every target where it
    /// is that format, and only there.
    #[test]
    fn test_call_library_fallbacks_binary128() {
        let a64 = Target::new(Arch::Aarch64, Os::Linux);
        let types = TypeTable::new(&a64);
        let neg = |module: &Module| module.functions[0].blocks[0].insns[1].clone();

        let mut module = libm_module(&types, Opcode::FNeg, types.longdouble_id, "");
        run_mapping(&mut module, &types, &a64);
        assert_eq!(neg(&module).op, Opcode::FNeg);
        call_library_fallbacks(&mut module, &types, &a64);
        assert_eq!(neg(&module).extra().func_name.as_deref(), Some("__negtf2"));

        // A comparison is the call and a test of its answer against zero.
        let mut module = fcmp_module(&types, Opcode::FCmpONe, types.longdouble_id);
        run_mapping(&mut module, &types, &a64);
        assert_eq!(module.functions[0].blocks[0].insns.len(), 3);
        call_library_fallbacks(&mut module, &types, &a64);
        let insns = &module.functions[0].blocks[0].insns;
        assert_eq!(insns.len(), 4);
        assert_eq!(insns[1].extra().func_name.as_deref(), Some("__netf2"));
        assert_eq!(insns[2].op, Opcode::SetNe);
        assert_eq!(insns[2].target, Some(PseudoId(2)));

        // x86-64: `_Float128` is binary128, `long double` is x87.
        let x86 = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&x86);
        let mut module = libm_module(&types, Opcode::FNeg, types.float128_id, "");
        call_library_fallbacks(&mut module, &types, &x86);
        assert_eq!(neg(&module).extra().func_name.as_deref(), Some("__negtf2"));
        let mut module = libm_module(&types, Opcode::FNeg, types.longdouble_id, "");
        call_library_fallbacks(&mut module, &types, &x86);
        assert_eq!(neg(&module).op, Opcode::FNeg);

        // Apple's aarch64 `long double` is `double`.
        let darwin = Target::new(Arch::Aarch64, Os::MacOS);
        let types = TypeTable::new(&darwin);
        let mut module = libm_module(&types, Opcode::FNeg, types.longdouble_id, "");
        call_library_fallbacks(&mut module, &types, &darwin);
        assert_eq!(neg(&module).op, Opcode::FNeg);
    }

    // Pass runner tests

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
            assert_eq!(module.functions.len(), 1, "{target:?}");
            assert_eq!(
                module.display(&types).to_string(),
                before,
                "legal ops changed unexpectedly on {target:?}"
            );
        }
    }

    #[test]
    fn test_mapping_all_legal_x86_64() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut module = Module::default();
        module.add_function(make_test_func(&types));
        let orig_insn_count = module.functions[0].blocks[0].insns.len();

        run_mapping(&mut module, &types, &target);

        // All instructions should be unchanged (all legal)
        assert_eq!(module.functions[0].blocks[0].insns.len(), orig_insn_count);
    }

    #[test]
    fn test_mapping_all_legal_aarch64() {
        let target = Target::new(Arch::Aarch64, Os::Linux);
        let types = TypeTable::new(&target);

        let mut module = Module::default();
        module.add_function(make_test_func(&types));
        let orig_insn_count = module.functions[0].blocks[0].insns.len();

        run_mapping(&mut module, &types, &target);

        assert_eq!(module.functions[0].blocks[0].insns.len(), orig_insn_count);
    }

    // Integration: int128 div/mod transformation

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

        // After mapping, the DivS should be replaced with a Call to __divti3
        let block = &module.functions[0].blocks[0];
        assert_eq!(block.insns.len(), 3); // Entry, Call, Ret
        assert_eq!(block.insns[1].op, Opcode::Call);
        assert_eq!(
            block.insns[1].extra().func_name.as_deref(),
            Some("__divti3")
        );
        assert_eq!(block.insns[1].target, Some(PseudoId(2)));
        assert_eq!(block.insns[1].src, vec![PseudoId(0), PseudoId(1)]);
        assert!(block.insns[1].extra().abi_info.is_some());
    }

    // Integration: int128↔float conversion transformation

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

        let block = &module.functions[0].blocks[0];
        assert_eq!(block.insns.len(), 3);
        assert_eq!(block.insns[1].op, Opcode::Call);
        assert_eq!(
            block.insns[1].extra().func_name.as_deref(),
            Some("__floattidf")
        );
        assert!(block.insns[1].extra().abi_info.is_some());
    }

    /// Extending a narrower integer to 128 bits widens it to 64 first, and
    /// that step is a conversion like any other: it records its operand's
    /// type and width (validator I10). It recorded only the width, and the
    /// first function to widen an `int` to `__int128` failed validation.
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

            let func = &module.functions[0];
            let step = func.blocks[0].insns.iter().find(|i| i.op == op).unwrap();
            assert_eq!(
                (step.src_typ, step.src_size),
                (Some(from), Bits::new(32)),
                "{op:?}"
            );
            assert_eq!(step.size, Bits::new(64), "{op:?}");
            let checked = crate::ir::validate::validate_function(func);
            assert!(checked.is_ok(), "{op:?}: {checked:?}");
        }
    }

    // Complex mul/div rtlib name tests

    /// The routine each floating complex type's `*` and `/` call, on every
    /// target: what gcc 13 calls for the same source. `_Float16 _Complex`
    /// calls the `float` routines, on operands widened to `float`; it used to
    /// fall through to the `double` ones, on half-precision bits.
    #[test]
    fn test_complex_routine_per_type_and_target() {
        use crate::types::TypeKind as K;
        // A base type, and its multiply and divide routines.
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
                    // Apple arm64: long double is double.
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
                // The operands are converted to the routine's own type, which
                // is the base itself wherever the base has a routine.
                let want_work = if kind == K::Float16 {
                    types.float_id
                } else {
                    base
                };
                assert_eq!(work, want_work, "{kind:?} on {arch:?}/{os:?}");
            }
        }
        // Not a floating type: no routine.
        let types = TypeTable::new(&Target::new(Arch::X86_64, Os::Linux));
        assert!(types.complex_routine_type(types.int_id).is_none());
    }
}
