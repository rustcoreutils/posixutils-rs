//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 Feature Code Generation (Variadic Functions, Byte Swapping, Bit Counting)
//

use super::call::HfaElem;
use super::codegen::Aarch64CodeGen;
use super::frame::UNROLL_LIMIT_BYTES;
use super::lir::{Aarch64Inst, GpOperand, Hint, MemAddr};
use super::regalloc::{Loc, Reg, VReg};
use crate::arch::codegen::BswapSize;
use crate::arch::lir::{CallTarget, CondCode, Directive, FpFormat, OperandSize, Symbol};
use crate::ir::Instruction;
use crate::types::TypeTable;
use crate::units::{Align, Bits, ByteSize};

/// Bytes of the variadic register save area holding x0-x7.
pub(super) const VA_GR_SAVE_BYTES: i64 = 8 * 8;
/// Bytes of the variadic register save area holding q0-q7.
///
/// Whole `q` registers, not `d`: an unnamed `long double` is binary128 on
/// AAPCS64 and fills the slot.
pub(super) const VA_VR_SAVE_BYTES: i64 = 8 * 16;

// AAPCS64 `va_list` field offsets (Linux/FreeBSD). The type is
//
//     typedef struct {
//         void *__stack;    // +0   next stack argument
//         void *__gr_top;   // +8   one past the end of the GP save area
//         void *__vr_top;   // +16  one past the end of the SIMD/FP save area
//         int   __gr_offs;  // +24  byte offset from __gr_top; < 0 while GP regs remain
//         int   __vr_offs;  // +28  byte offset from __vr_top; < 0 while FP regs remain
//     } va_list[1];
//
// which is 32 bytes, and `TypeTable::va_list_size_bits` has always said so.
// Codegen, however, treated `ap` as a bare `char*` walking the GP save area,
// which meant `va_arg(ap, double)` read a GP slot -- the incoming d0-d7 were
// never spilled at all -- and an `ap` handed to `vsnprintf` did not match what
// libc expected.
const VA_STACK_OFF: i64 = 0;
const VA_GR_TOP_OFF: i64 = 8;
const VA_VR_TOP_OFF: i64 = 16;
const VA_GR_OFFS_OFF: i64 = 24;
const VA_VR_OFFS_OFF: i64 = 28;

/// How an aggregate argument reaches `va_arg`, per AAPCS64 §6.4.2.
///
/// Three shapes, and only the first was ever handled -- every aggregate took
/// the general-register path as one wide read of the type's whole width.
#[derive(Clone, Copy)]
enum VaAggKind {
    /// Not an aggregate: an ordinary scalar.
    Scalar,
    /// A homogeneous floating-point aggregate: one SIMD slot per element.
    Hfa(HfaElem, u8),
    /// A composite of at most sixteen bytes: consecutive general-register
    /// slots, contiguous in both the save area and the caller's frame.
    Gp { qwords: u8, bytes: ByteSize },
    /// A composite larger than sixteen bytes. Stage B.4 has the caller copy it
    /// to memory and pass a *pointer* to the copy, so one general slot holds
    /// the address and the object is read through it.
    Indirect { bytes: ByteSize },
    /// gcc's floating vector of four bytes or fewer
    /// ([`crate::abi::ArgClass::Stacked`]): always on the stack, and every
    /// later general-register argument with it.
    Stacked { bytes: ByteSize },
}

impl VaAggKind {
    fn of(
        pos: crate::diag::Position,
        typ: crate::types::TypeId,
        types: &TypeTable,
        target: &crate::target::Target,
    ) -> Self {
        // A complex value is the two-member composite the classification
        // says it is -- an HFA of its base, or for `_Complex int` a composite
        // of the general class -- so it is read exactly as the equivalent
        // struct is. Asking the kind alone took it for a scalar of its base,
        // which read one half and stepped over one slot.
        if !types.is_aggregate_or_complex(typ) {
            return VaAggKind::Scalar;
        }
        let bytes = crate::abi::checked_slot_size(
            types.byte_size(typ).max(ByteSize::new(1)),
            pos,
            "a variadic argument",
        );
        let abi = crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, target);
        match abi.classify_param(typ, types) {
            crate::abi::ArgClass::Hfa { base, count } => VaAggKind::Hfa(HfaElem::of(base), count),
            crate::abi::ArgClass::Indirect { .. } => VaAggKind::Indirect { bytes },
            crate::abi::ArgClass::Stacked { .. } => VaAggKind::Stacked { bytes },
            _ => VaAggKind::Gp {
                qwords: bytes.get().div_ceil(8) as u8,
                bytes,
            },
        }
    }
}

impl Aarch64CodeGen {
    // ========================================================================
    // Variadic function support (va_* builtins)
    // ========================================================================
    //
    // Platform-specific va_list handling:
    //
    // Linux/FreeBSD (AAPCS64): the 32-byte struct above, with two register
    // save areas built in the prologue (see `emit_variadic_save_area`).
    //
    // Darwin (macOS/iOS):
    //   - Variadic args are passed on the stack by the caller
    //   - va_list is a char* pointing to the caller's stack
    //   - va_start computes: FP + frame_size (where caller placed variadic args)

    /// Load the address of a `va_list` object into `dst`, returning the
    /// register that actually holds it.
    ///
    /// The operand is the *address* of the `va_list` (produced by `symaddr`),
    /// so a `Loc::Stack` operand needs one more load than a `Loc::Reg` one.
    fn va_list_addr(&mut self, loc: &Loc, dst: Reg) -> Option<Reg> {
        match loc {
            l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B64,
                    addr: self.loc_mem(l).unwrap(),
                    dst,
                });
                Some(dst)
            }
            Loc::Reg(r) => Some(*r),
            _ => None,
        }
    }

    /// Store a 32-bit immediate into a `va_list` field.
    fn store_va_i32(&mut self, ap: Reg, field: i64, value: i64, scratch: Reg) {
        // Build the bit pattern rather than the signed value: the offsets are
        // negative, and only the low 32 bits reach memory.
        self.emit_mov_imm(scratch, (value as u32) as i64, Bits::new(32));
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B32,
            src: scratch,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: field,
            },
        });
    }

    /// Store `x29 + offset` into a `va_list` pointer field.
    fn store_va_frame_ptr(&mut self, ap: Reg, field: i64, frame_offset: i64, scratch: Reg) {
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: Reg::X29,
            src2: GpOperand::Imm(frame_offset),
            dst: scratch,
        });
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: scratch,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: field,
            },
        });
    }

    /// Emit va_start: Initialize va_list to point to first variadic arg
    /// Note: ap_addr is the ADDRESS of the va_list variable (from symaddr), not the va_list itself
    pub(super) fn emit_va_start(&mut self, insn: &Instruction) {
        let ap_addr = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };

        let ap_loc = self.get_location(ap_addr);
        let (scratch0, scratch1, _) = Reg::scratch_regs();

        if self.base.target.os == crate::target::Os::MacOS {
            // Darwin passes every variadic argument on the stack and spells
            // va_list as a plain pointer to it: past any named parameter that
            // overflowed its registers, where the caller began laying them
            // out. Starting at the original SP read the named ones as the
            // first variadic arguments.
            let Some(ap) = self.va_list_addr(&ap_loc, scratch1) else {
                return;
            };
            let first_va = crate::abi::aapcs64::darwin_va_area_start(self.named_stack_param_bytes);
            self.store_va_frame_ptr(ap, 0, self.frame_size + first_va, scratch0);
            return;
        }

        // AAPCS64. `__gr_top` / `__vr_top` sit one past the end of their save
        // areas and the offsets count backwards from there, so the first
        // unnamed argument of each class is at `top + offs` with `offs` at its
        // most negative. Named parameters have already consumed registers, so
        // start past them.
        let gr_top = self.reg_save_area_offset + VA_GR_SAVE_BYTES;
        let vr_top = gr_top + VA_VR_SAVE_BYTES;
        let gr_offs = -((8 - self.num_fixed_gp_params.min(8) as i64) * 8);
        let vr_offs = -((8 - self.num_fixed_fp_params.min(8) as i64) * 16);

        let Some(ap) = self.va_list_addr(&ap_loc, scratch1) else {
            return;
        };

        // Arguments that did not fit in registers are in the caller's outgoing
        // area, which begins at the SP value on entry -- past any named
        // parameter that landed there first.
        let first_stack_arg = self.frame_size + self.named_stack_param_bytes;
        self.store_va_frame_ptr(ap, VA_STACK_OFF, first_stack_arg, scratch0);
        self.store_va_frame_ptr(ap, VA_GR_TOP_OFF, gr_top, scratch0);
        self.store_va_frame_ptr(ap, VA_VR_TOP_OFF, vr_top, scratch0);
        self.store_va_i32(ap, VA_GR_OFFS_OFF, gr_offs, scratch0);
        self.store_va_i32(ap, VA_VR_OFFS_OFF, vr_offs, scratch0);
    }

    /// Emit va_arg: Get the next variadic argument of the specified type
    /// Note: ap_addr is the ADDRESS of the va_list variable (from symaddr), not the va_list itself
    pub(super) fn emit_va_arg(&mut self, insn: &Instruction, types: &TypeTable) {
        let ap_addr = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target {
            Some(t) => t,
            None => return,
        };

        let arg_type = insn.typ.unwrap_or(types.int_id);
        let pos = insn.pos.unwrap_or_default();

        // A zero-sized argument was never passed, so there is nothing to read
        // and no slot to step over. Asking the same predicate the call site
        // asks is what keeps the two in step: without this, `VaAggKind::of`'s
        // `bytes.max(1)` below turned it into `Gp { qwords: 1 }` and it
        // consumed a whole general slot, putting every later `va_arg` in the
        // list eight bytes out.
        if self.arg_is_ignored(Some(arg_type), types) {
            return;
        }

        let is_fp = types.is_float(arg_type);
        // An HFA arrives in the SIMD registers, so it is read out of *their*
        // save area, one element per 16-byte slot, matching the caller's
        // AAPCS64 §5.4.2 layout.
        let agg = VaAggKind::of(pos, arg_type, types, &self.base.target);
        // An argument passed by reference is read through the pointer its
        // slot holds and never as a value -- it can be larger than any value
        // is wide -- so the width is the pointer's.
        let type_bits = match agg {
            VaAggKind::Indirect { .. } => Bits::new(64),
            _ => types.value_bits(arg_type),
        };

        let ap_loc = self.get_location(ap_addr);
        let dst_loc = self.get_location(target);

        if self.base.target.os == crate::target::Os::MacOS {
            let slot = crate::abi::aapcs64::darwin_va_slot(pos, types, arg_type, &self.base.target);
            let align = crate::abi::slot_align(slot.align);
            self.emit_va_arg_darwin(&ap_loc, &dst_loc, type_bits, is_fp, agg, align.into());
        } else {
            self.emit_va_arg_aapcs64(
                &ap_loc,
                &dst_loc,
                type_bits,
                is_fp,
                agg,
                crate::abi::slot_align(crate::abi::aapcs64::argument_alignment(types, arg_type))
                    .into(),
            );
        }
    }

    /// Darwin: every variadic argument is on the stack, so `ap` is just a
    /// cursor that walks it.
    ///
    /// `align` is where this argument's slot starts, from
    /// [`crate::abi::aapcs64::darwin_va_slot`] -- the same rule the caller
    /// lays the area out with. Walking eight bytes at a time regardless is
    /// self-consistent, and invisible to any c17-only program, but it is not
    /// where clang put the argument.
    fn emit_va_arg_darwin(
        &mut self,
        ap_loc: &Loc,
        dst_loc: &Loc,
        type_bits: Bits,
        is_fp: bool,
        agg: VaAggKind,
        align: i64,
    ) {
        let (scratch0, scratch1, scratch2) = Reg::scratch_regs();
        let Some(ap) = self.va_list_addr_pinned(ap_loc, scratch2) else {
            return;
        };

        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: MemAddr::Base(ap),
            dst: scratch0,
        });
        if align > 8 {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: scratch0,
                src2: GpOperand::Imm(align - 1),
                dst: scratch0,
            });
            self.emit_mov_imm(scratch1, -align, Bits::new(64));
            self.push_lir(Aarch64Inst::And {
                size: OperandSize::B64,
                src1: scratch0,
                src2: GpOperand::Reg(scratch1),
                dst: scratch0,
            });
        }

        // Darwin lays every variadic argument out on the stack, so an
        // aggregate is simply itself at that address -- there is no save area
        // to gather it from. Only an aggregate too large to pass directly is a
        // pointer to the caller's copy. Reading either through the scalar
        // loader took one register's worth of it and called that the value.
        let step = match agg {
            VaAggKind::Hfa(elem, count) => {
                let bytes = elem.packed(count);
                self.emit_va_arg_bytes(dst_loc, scratch0, 0, bytes, bytes <= ByteSize::new(8));
                Self::granules(bytes)
            }
            VaAggKind::Gp { bytes, .. } | VaAggKind::Stacked { bytes } => {
                self.emit_va_arg_bytes(dst_loc, scratch0, 0, bytes, bytes <= ByteSize::new(8));
                Self::granules(bytes)
            }
            VaAggKind::Indirect { bytes } => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B64,
                    addr: MemAddr::Base(scratch0),
                    dst: scratch1,
                });
                self.emit_va_arg_bytes(dst_loc, scratch1, 0, bytes, false);
                8
            }
            // A 128-bit integer is two eightbytes. `emit_va_arg_load` sizes
            // its move with `OperandSize::from_bits`, which saturates at 64,
            // so it copied the low half and left the high half whatever the
            // destination slot happened to hold -- the same saturation the
            // AAPCS64 path carries its own arm for. Darwin reaches this
            // emitter instead, and was missed.
            VaAggKind::Scalar if !is_fp && type_bits == Bits::new(128) => {
                self.emit_va_arg_bytes(dst_loc, scratch0, 0, ByteSize::new(16), false);
                16
            }
            VaAggKind::Scalar => {
                self.emit_va_arg_load(dst_loc, scratch0, type_bits, is_fp);
                Self::va_slot_bytes(type_bits).max(8)
            }
        };
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: scratch0,
            src2: GpOperand::Imm(step),
            dst: scratch0,
        });
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: scratch0,
            addr: MemAddr::Base(ap),
        });
    }

    /// Bytes an argument of `type_bits` occupies in a stack slot: its size
    /// rounded up to the 8-byte stack granule.
    fn va_slot_bytes(type_bits: Bits) -> i64 {
        let bytes = i64::from(type_bits.bytes_covering().max(1));
        (bytes + 7) & !7
    }

    /// Bytes an aggregate of `bytes` occupies on the stack: whole 8-byte
    /// granules.
    fn granules(bytes: ByteSize) -> i64 {
        bytes
            .align_up(Align::EIGHT)
            .expect("a frame slot rounded to an eightbyte still fits")
            .to_i64()
    }

    /// Linux/FreeBSD: read the next argument per AAPCS64 Appendix B.
    ///
    /// Each class keeps a negative byte offset from the end of its save area.
    /// The argument comes out of registers while the offset stays negative and
    /// off the caller's stack once it does not, and the two cases are chosen
    /// with `csel` rather than a branch -- `reg_step` is positive, so
    /// `offs + reg_step <= 0` is true exactly when what remains of the save
    /// area still holds the whole argument. Committing the new offset even on
    /// the stack path is deliberate: it leaves the field non-negative, which
    /// is what pins every later argument of that class to the stack, as the
    /// ABI requires.
    fn emit_va_arg_aapcs64(
        &mut self,
        ap_loc: &Loc,
        dst_loc: &Loc,
        type_bits: Bits,
        is_fp: bool,
        agg: VaAggKind,
        align: i64,
    ) {
        let (scratch0, scratch1, scratch2) = Reg::scratch_regs();
        let Some(ap) = self.va_list_addr_pinned(ap_loc, scratch2) else {
            return;
        };

        // An HFA reads from the SIMD save area exactly as a scalar float does;
        // every other aggregate reads from the general one.
        let from_simd = is_fp || matches!(agg, VaAggKind::Hfa(..));
        let (offs_field, top_field) = if from_simd {
            (VA_VR_OFFS_OFF, VA_VR_TOP_OFF)
        } else {
            (VA_GR_OFFS_OFF, VA_GR_TOP_OFF)
        };

        let stack_step = match agg {
            // On the stack an HFA is laid out as the aggregate it is:
            // elements packed at their own stride, the whole rounded to 8.
            VaAggKind::Hfa(elem, count) => Self::granules(elem.packed(count)),
            VaAggKind::Gp { bytes, .. } | VaAggKind::Stacked { bytes } => Self::granules(bytes),
            // Only the pointer is on the stack, not the object.
            VaAggKind::Indirect { .. } => 8,
            VaAggKind::Scalar => Self::va_slot_bytes(type_bits),
        };
        // Every SIMD slot is a full 16 bytes regardless of the type stored in
        // it; GP slots are 8, and a 16-byte integer takes two of them. An HFA
        // spends one whole slot per element.
        let reg_step = match agg {
            VaAggKind::Hfa(_, count) => 16 * count as i64,
            VaAggKind::Gp { qwords, .. } => 8 * qwords as i64,
            VaAggKind::Indirect { .. } => 8,
            // More than the whole save area: `offs + reg_step` is positive
            // whatever `offs` was, so the argument comes off the stack, and
            // the committed offset pins every later general argument there
            // too -- NGRN becoming 8, as the caller had it.
            VaAggKind::Stacked { .. } => VA_GR_SAVE_BYTES + 8,
            VaAggKind::Scalar if is_fp => 16,
            VaAggKind::Scalar => stack_step,
        };
        // From the argument's ABI alignment, not its size: stage C rounds the
        // stacked address up to it, and the two do not follow one another --
        // `struct { long a, b; }` is sixteen bytes and eight-byte aligned, and
        // an HFA of four floats is sixteen bytes and four-byte aligned.
        //
        // A *value*, not a boolean. As a boolean this could only ever round to
        // 16, so an eight-byte-aligned argument was padded to 16 while the
        // caller placed it at 8 -- the two walked the stack differently. The
        // value comes from `argument_alignment`, which is what the caller and
        // the callee's own layout now ask as well. Only the pointer is stacked
        // for an indirect argument, so that one wants no rounding at all.
        let stack_align = match agg {
            VaAggKind::Indirect { .. } => 8,
            _ => align,
        };
        // Stage C.10 is decided by the argument's alignment, not by whether
        // it is a scalar: `struct { __int128 x; }` rounds exactly as a bare
        // `__int128` does, and gcc emits the same `add w1,w1,15; and w1,w1,-16`
        // for both. Restricting it to `VaAggKind::Scalar` left every 16-aligned
        // composite reading the odd slot the prologue never filled that way.
        // An indirect argument is a *pointer*, eight bytes, so it never rounds.
        let needs_even_gr_pair =
            !from_simd && !matches!(agg, VaAggKind::Indirect { .. }) && align == 16;

        // x9 = offs, x10 = offs + reg_step, committed back immediately.
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B32,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: offs_field,
            },
            dst: scratch0,
        });
        self.push_lir(Aarch64Inst::Sxtw {
            src: scratch0,
            dst: scratch0,
        });
        // AAPCS64 stage C.10: a 16-byte integral argument starts at an *even*
        // general register, so `__gr_offs` rounds up to a multiple of 16
        // before it is used -- both to find the save-area slot and as the base
        // of the advance. On a negative offset `(offs + 15) & -16` rounds
        // toward zero, which is what gcc emits here too (`add w1, w1, 15;
        // and w1, w1, -16`). Without it a `__int128` could be read straddling
        // the odd slot the prologue never filled that way.
        if needs_even_gr_pair {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: scratch0,
                src2: GpOperand::Imm(15),
                dst: scratch0,
            });
            self.emit_mov_imm(scratch1, -16, Bits::new(64));
            self.push_lir(Aarch64Inst::And {
                size: OperandSize::B64,
                src1: scratch0,
                src2: GpOperand::Reg(scratch1),
                dst: scratch0,
            });
        }
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: scratch0,
            src2: GpOperand::Imm(reg_step),
            dst: scratch1,
        });
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B32,
            src: scratch1,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: offs_field,
            },
        });

        // One compare drives both selects below; everything between them is
        // loads, moves and non-flag-setting arithmetic.
        self.push_lir(Aarch64Inst::Cmp {
            size: OperandSize::B64,
            src1: scratch1,
            src2: GpOperand::Imm(0),
        });

        // x16 = save-area slot = top + offs (offs is negative here).
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: top_field,
            },
            dst: Reg::X16,
        });
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: Reg::X16,
            src2: GpOperand::Reg(scratch0),
            dst: Reg::X16,
        });

        // x17 keeps __stack unrounded so the register path can write it back
        // untouched; x10 becomes the aligned stack slot.
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: VA_STACK_OFF,
            },
            dst: Reg::X17,
        });
        if stack_align > 8 {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X17,
                src2: GpOperand::Imm(stack_align - 1),
                dst: scratch0,
            });
            self.emit_mov_imm(scratch1, -stack_align, Bits::new(64));
            self.push_lir(Aarch64Inst::And {
                size: OperandSize::B64,
                src1: scratch0,
                src2: GpOperand::Reg(scratch1),
                dst: scratch1,
            });
        } else {
            self.push_lir(Aarch64Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(Reg::X17),
                dst: scratch1,
            });
        }

        // __stack advances only when the argument actually came off the stack.
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: scratch1,
            src2: GpOperand::Imm(stack_step),
            dst: scratch0,
        });
        self.push_lir(Aarch64Inst::Csel {
            size: OperandSize::B64,
            cond: CondCode::Sle,
            src_true: Reg::X17,
            src_false: scratch0,
            dst: scratch0,
        });
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: scratch0,
            addr: MemAddr::BaseOffset {
                base: ap,
                offset: VA_STACK_OFF,
            },
        });

        // x9 = the address to read the argument from.
        self.push_lir(Aarch64Inst::Csel {
            size: OperandSize::B64,
            cond: CondCode::Sle,
            src_true: Reg::X16,
            src_false: scratch1,
            dst: scratch0,
        });

        match agg {
            VaAggKind::Gp { bytes, .. } | VaAggKind::Stacked { bytes } => {
                // Contiguous in both sources: consecutive eightbyte slots in
                // the save area, and the object itself on the stack.
                self.emit_va_arg_bytes(dst_loc, scratch0, 0, bytes, type_bits <= Bits::new(64));
                return;
            }
            VaAggKind::Indirect { bytes } => {
                // The slot holds the address of the caller's copy.
                self.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B64,
                    addr: MemAddr::Base(scratch0),
                    dst: scratch1,
                });
                self.emit_va_arg_bytes(dst_loc, scratch1, 0, bytes, false);
                return;
            }
            // A 128-bit integer is two eightbytes, and `emit_va_arg_load`
            // below sizes its move with `OperandSize::from_bits`, which
            // saturates at 64 -- so it moved the low half and left the high
            // half whatever the slot happened to hold.
            VaAggKind::Scalar if needs_even_gr_pair => {
                self.emit_va_arg_bytes(dst_loc, scratch0, 0, ByteSize::new(16), false);
                return;
            }
            _ => {}
        }
        if let VaAggKind::Hfa(elem, count) = agg {
            // The two sources disagree about spacing: in the save area each
            // element sits in its own 16-byte slot, while on the stack they
            // are packed at the element's own stride. The comparison above is
            // still live -- nothing since has written the flags -- so the
            // stride is selected the same way the address was, and the copy
            // walks it rather than branching on which source won.
            self.emit_mov_imm(Reg::X16, 16, Bits::new(64));
            self.emit_mov_imm(Reg::X17, elem.bytes, Bits::new(64));
            self.push_lir(Aarch64Inst::Csel {
                size: OperandSize::B64,
                cond: CondCode::Sle,
                src_true: Reg::X16,
                src_false: Reg::X17,
                dst: scratch1,
            });
            // At or below a register's worth the result is the value
            // itself, not an object at an address.
            let holds_value = type_bits <= Bits::new(64);
            self.emit_va_arg_hfa_copy(dst_loc, scratch0, scratch1, elem, count, holds_value);
            return;
        }
        self.emit_va_arg_load(dst_loc, scratch0, type_bits, is_fp);
    }

    /// Copy `bytes` of an aggregate from `[addr + off]` into the destination,
    /// in the descending power-of-two chunks `block_chunks` gives, so nothing
    /// past the object is written. X16 is the shuttle -- linker scratch, never
    /// allocated.
    ///
    /// Past [`UNROLL_LIMIT_BYTES`] the copy becomes a counted loop, which
    /// **advances `addr`**: only the two `VaAggKind::Indirect` paths can reach
    /// that size, and both pass a register they are finished with. Every other
    /// kind is at most sixteen bytes (a composite in general registers) or
    /// sixty-four (an HFA of four binary128s), so it never gets there.
    fn emit_va_arg_bytes(
        &mut self,
        dst_loc: &Loc,
        addr: Reg,
        off: i64,
        bytes: ByteSize,
        holds_value: bool,
    ) {
        // A register destination *is* the aggregate: one load of the whole
        // slot. Chunking into it wrote each piece over the last, so a
        // five-byte aggregate kept only its fifth byte. Every slot is at least
        // eight bytes, in the save area and on the stack alike.
        if let Loc::Reg(r) = dst_loc {
            if holds_value {
                self.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B64,
                    addr: MemAddr::BaseOffset {
                        base: addr,
                        offset: off,
                    },
                    dst: *r,
                });
                return;
            }
        }
        if bytes > UNROLL_LIMIT_BYTES {
            // X16 becomes the destination cursor; the source cursor is `addr`
            // itself, advanced past the object.
            match dst_loc {
                Loc::Stack(_) | Loc::IncomingArg(_) => {
                    let (base, disp) = self
                        .loc_addr_parts(dst_loc)
                        .expect("a frame location has a base and a displacement");
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: base,
                        src2: GpOperand::Imm(disp),
                        dst: Reg::X16,
                    });
                }
                // The register holds the aggregate's address, and it is the
                // result, so the cursor is a copy of it.
                Loc::Reg(r) if !holds_value => self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(*r),
                    dst: Reg::X16,
                }),
                _ => return,
            }
            if off != 0 {
                self.push_lir(Aarch64Inst::Add {
                    size: OperandSize::B64,
                    src1: addr,
                    src2: GpOperand::Imm(off),
                    dst: addr,
                });
            }
            self.emit_block_copy_loop(Reg::X16, addr, bytes);
            return;
        }
        for (done, chunk) in crate::ir::memexpand::block_chunks(bytes) {
            let size = OperandSize::from_bits(chunk.bits());
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::BaseOffset {
                    base: addr,
                    offset: off + done,
                },
                dst: Reg::X16,
            });
            match dst_loc {
                Loc::Stack(slot) => self.push_lir(Aarch64Inst::Str {
                    size,
                    src: Reg::X16,
                    addr: self.stack_mem_plus(*slot, done),
                }),
                // At or below a register's worth the result *is* the register.
                Loc::Reg(r) if holds_value => self.push_lir(Aarch64Inst::Mov {
                    size,
                    src: GpOperand::Reg(Reg::X16),
                    dst: *r,
                }),
                Loc::Reg(r) => self.push_lir(Aarch64Inst::Str {
                    size,
                    src: Reg::X16,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: done,
                    },
                }),
                _ => return,
            }
        }
    }

    /// Copy `count` HFA elements from `addr`, stepping by `stride`, into the
    /// destination packed at the element's own size.
    ///
    /// `holds_value` distinguishes the two things the destination can be. An
    /// aggregate wider than a register lives at an address and its elements
    /// are stored there; one that fits in a register *is* the register, and
    /// its elements have to be gathered into it -- they cannot simply be
    /// copied across, because in the save area each sits in its own 16-byte
    /// slot rather than beside its neighbour.
    fn emit_va_arg_hfa_copy(
        &mut self,
        dst_loc: &Loc,
        addr: Reg,
        stride: Reg,
        elem: HfaElem,
        count: u8,
        holds_value: bool,
    ) {
        for i in 0..count as i64 {
            self.push_lir(Aarch64Inst::LdrFp {
                size: elem.size,
                addr: MemAddr::Base(addr),
                dst: VReg::V16,
            });
            let delta = i * elem.bytes;
            match dst_loc {
                Loc::Stack(offset) => self.push_lir(Aarch64Inst::StrFp {
                    size: elem.size,
                    src: VReg::V16,
                    addr: self.stack_mem_plus(*offset, delta),
                }),
                Loc::Reg(r) if holds_value => {
                    self.push_lir(Aarch64Inst::FmovToGp {
                        size: elem.size,
                        src: VReg::V16,
                        dst: Reg::X16,
                    });
                    if i == 0 {
                        self.push_lir(Aarch64Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Reg(Reg::X16),
                            dst: *r,
                        });
                    } else {
                        self.push_lir(Aarch64Inst::Lsl {
                            size: OperandSize::B64,
                            src: Reg::X16,
                            amount: GpOperand::Imm(delta * 8),
                            dst: Reg::X16,
                        });
                        self.push_lir(Aarch64Inst::Orr {
                            size: OperandSize::B64,
                            src1: *r,
                            src2: GpOperand::Reg(Reg::X16),
                            dst: *r,
                        });
                    }
                }
                Loc::Reg(r) => self.push_lir(Aarch64Inst::StrFp {
                    size: elem.size,
                    src: VReg::V16,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: delta,
                    },
                }),
                _ => return,
            }
            if i + 1 < count as i64 {
                self.push_lir(Aarch64Inst::Add {
                    size: OperandSize::B64,
                    src1: addr,
                    src2: GpOperand::Reg(stride),
                    dst: addr,
                });
            }
        }
    }

    /// Load the address of a `va_list` into `pin`, moving it there even when
    /// it already sits in some other register, so the caller can rely on it
    /// staying put across a long instruction sequence.
    fn va_list_addr_pinned(&mut self, ap_loc: &Loc, pin: Reg) -> Option<Reg> {
        let ap = self.va_list_addr(ap_loc, pin)?;
        if ap != pin {
            self.push_lir(Aarch64Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(ap),
                dst: pin,
            });
        }
        Some(pin)
    }

    /// Read the argument at `addr` and place it in `dst_loc`.
    fn emit_va_arg_load(&mut self, dst_loc: &Loc, addr: Reg, type_bits: Bits, is_fp: bool) {
        let (_, scratch1, _) = Reg::scratch_regs();

        if is_fp {
            let fp_size = FpFormat::from_bits(type_bits, &self.base.target);
            self.push_lir(Aarch64Inst::LdrFp {
                size: fp_size,
                addr: MemAddr::Base(addr),
                dst: VReg::V16,
            });
            match dst_loc {
                Loc::VReg(v) => {
                    self.push_lir(Aarch64Inst::FmovReg {
                        size: fp_size,
                        src: VReg::V16,
                        dst: *v,
                    });
                }
                Loc::Stack(offset) => {
                    self.push_lir(Aarch64Inst::StrFp {
                        size: fp_size,
                        src: VReg::V16,
                        addr: self.stack_mem(*offset),
                    });
                }
                _ => {}
            }
            return;
        }

        let op_size = OperandSize::from_bits(type_bits.max(Bits::new(32)));
        self.push_lir(Aarch64Inst::Ldr {
            size: op_size,
            addr: MemAddr::Base(addr),
            dst: scratch1,
        });
        match dst_loc {
            Loc::Reg(r) => {
                if *r != scratch1 {
                    self.push_lir(Aarch64Inst::Mov {
                        size: op_size,
                        src: GpOperand::Reg(scratch1),
                        dst: *r,
                    });
                }
            }
            Loc::Stack(offset) => {
                self.push_lir(Aarch64Inst::Str {
                    size: op_size,
                    src: scratch1,
                    addr: self.stack_mem(*offset),
                });
            }
            _ => {}
        }
    }

    /// Emit va_copy: Copy a va_list
    /// Note: Both addresses are pointers to va_list variables (from symaddr)
    pub(super) fn emit_va_copy(&mut self, insn: &Instruction) {
        let dest_addr = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let src_addr = match insn.src.get(1) {
            Some(&s) => s,
            None => return,
        };

        let dest_loc = self.get_location(dest_addr);
        let src_loc = self.get_location(src_addr);
        let (scratch0, scratch1, scratch2) = Reg::scratch_regs();

        // Darwin's va_list is one pointer; everywhere else it is the 32-byte
        // AAPCS64 record, and copying only the first 8 bytes left the copy
        // with a garbage `__gr_top` and offsets.
        let bytes: i64 = if self.base.target.os == crate::target::Os::MacOS {
            8
        } else {
            32
        };

        let Some(src_ptr) = self.va_list_addr_pinned(&src_loc, scratch2) else {
            return;
        };
        // The destination address has to survive the loads below, so it goes
        // in x16 rather than a scratch that the copy itself uses.
        let Some(dest_ptr) = self.va_list_addr(&dest_loc, Reg::X16) else {
            return;
        };
        if dest_ptr != Reg::X16 {
            self.push_lir(Aarch64Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(dest_ptr),
                dst: Reg::X16,
            });
        }

        // Pairs first, then a single register for any 8-byte remainder. The
        // pair step has to be gated on a *full* 16 bytes remaining: Darwin's
        // va_list is 8 bytes, and one `stp` would write 8 bytes past it.
        let mut offset = 0;
        while bytes - offset >= 16 {
            self.push_lir(Aarch64Inst::Ldp {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: src_ptr,
                    offset,
                },
                dst1: scratch0,
                dst2: scratch1,
            });
            self.push_lir(Aarch64Inst::Stp {
                size: OperandSize::B64,
                src1: scratch0,
                src2: scratch1,
                addr: MemAddr::BaseOffset {
                    base: Reg::X16,
                    offset,
                },
            });
            offset += 16;
        }
        while bytes - offset >= 8 {
            self.push_lir(Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: src_ptr,
                    offset,
                },
                dst: scratch0,
            });
            self.push_lir(Aarch64Inst::Str {
                size: OperandSize::B64,
                src: scratch0,
                addr: MemAddr::BaseOffset {
                    base: Reg::X16,
                    offset,
                },
            });
            offset += 8;
        }
    }

    // Byte-swapping builtins

    /// Emit byte-swap instruction for 16/32/64-bit values
    pub(super) fn emit_bswap(&mut self, insn: &Instruction, swap_size: BswapSize) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let dst = match insn.target {
            Some(t) => t,
            None => return,
        };

        let src_loc = self.get_location(src);
        let dst_loc = self.get_location(dst);
        let scratch = Reg::X9;
        let op_size = match swap_size {
            BswapSize::B16 => OperandSize::B16,
            BswapSize::B32 => OperandSize::B32,
            BswapSize::B64 => OperandSize::B64,
        };
        // For moves, 16-bit uses 32-bit register operations
        let mov_size = if matches!(swap_size, BswapSize::B16) {
            OperandSize::B32
        } else {
            op_size
        };

        // Load source into scratch register
        match &src_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: mov_size,
                    src: GpOperand::Reg(*r),
                    dst: scratch,
                });
            }
            l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: op_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst: scratch,
                });
            }
            Loc::Imm(v) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: mov_size,
                    src: GpOperand::Imm(*v as i64),
                    dst: scratch,
                });
            }
            _ => return,
        }

        // Perform byte-swap: 16-bit uses Rev16+mask, 32/64-bit uses Rev
        match swap_size {
            BswapSize::B16 => {
                self.push_lir(Aarch64Inst::Rev16 {
                    size: OperandSize::B32,
                    src: scratch,
                    dst: scratch,
                });
                self.push_lir(Aarch64Inst::And {
                    size: OperandSize::B32,
                    src1: scratch,
                    src2: GpOperand::Imm(0xFFFF),
                    dst: scratch,
                });
            }
            BswapSize::B32 | BswapSize::B64 => {
                self.push_lir(Aarch64Inst::Rev {
                    size: op_size,
                    src: scratch,
                    dst: scratch,
                });
            }
        }

        // Store result
        match &dst_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: mov_size,
                    src: GpOperand::Reg(scratch),
                    dst: *r,
                });
            }
            Loc::Stack(off) => {
                self.push_lir(Aarch64Inst::Str {
                    size: op_size,
                    src: scratch,
                    addr: self.stack_mem(*off),
                });
            }
            _ => {}
        }
    }

    /// Emit count trailing zeros: on AArch64, CTZ = CLZ(RBIT(x))
    pub(super) fn emit_ctz(&mut self, insn: &Instruction, src_size: OperandSize) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let dst = match insn.target {
            Some(t) => t,
            None => return,
        };

        let src_loc = self.get_location(src);
        let dst_loc = self.get_location(dst);
        let scratch = Reg::X9;

        // Load source into scratch register
        match src_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: src_size,
                    src: GpOperand::Reg(r),
                    dst: scratch,
                });
            }
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: src_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst: scratch,
                });
            }
            Loc::Imm(v) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: src_size,
                    src: GpOperand::Imm(v as i64),
                    dst: scratch,
                });
            }
            _ => return,
        }

        // Reverse bits: RBIT
        self.push_lir(Aarch64Inst::Rbit {
            size: src_size,
            src: scratch,
            dst: scratch,
        });

        // Count leading zeros: CLZ - this gives us the count of trailing zeros
        self.push_lir(Aarch64Inst::Clz {
            size: src_size,
            src: scratch,
            dst: scratch,
        });

        // Store result (return type is int, always 32-bit)
        match dst_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B32,
                    src: GpOperand::Reg(scratch),
                    dst: r,
                });
            }
            Loc::Stack(off) => {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B32,
                    src: scratch,
                    addr: self.stack_mem(off),
                });
            }
            _ => {}
        }
    }

    /// Emit count leading zeros (AArch64 has a direct CLZ instruction)
    pub(super) fn emit_clz(&mut self, insn: &Instruction, src_size: OperandSize) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let dst = match insn.target {
            Some(t) => t,
            None => return,
        };

        let src_loc = self.get_location(src);
        let dst_loc = self.get_location(dst);
        let scratch = Reg::X9;

        // Load source into scratch register
        match src_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: src_size,
                    src: GpOperand::Reg(r),
                    dst: scratch,
                });
            }
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: src_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst: scratch,
                });
            }
            Loc::Imm(v) => {
                // Use emit_mov_imm which handles large immediates with movz/movk
                self.emit_mov_imm(scratch, v as i64, src_size.width());
            }
            _ => return,
        }

        // Count leading zeros using CLZ instruction
        self.push_lir(Aarch64Inst::Clz {
            size: src_size,
            src: scratch,
            dst: scratch,
        });

        // Store result (return type is int, always 32-bit)
        match dst_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B32,
                    src: GpOperand::Reg(scratch),
                    dst: r,
                });
            }
            Loc::Stack(off) => {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B32,
                    src: scratch,
                    addr: self.stack_mem(off),
                });
            }
            _ => {}
        }
    }

    /// Emit population count. On AArch64:
    /// fmov d0, x0; cnt v0.8b, v0.8b; addv b0, v0.8b; fmov w0, s0
    pub(super) fn emit_popcount(&mut self, insn: &Instruction, src_size: OperandSize) {
        let src = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let dst = match insn.target {
            Some(t) => t,
            None => return,
        };

        let src_loc = self.get_location(src);
        let dst_loc = self.get_location(dst);
        let scratch = Reg::X9;
        let fp_scratch = VReg::V16; // Use reserved scratch FP register

        // Load source into scratch register
        match src_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: src_size,
                    src: GpOperand::Reg(r),
                    dst: scratch,
                });
            }
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: src_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst: scratch,
                });
            }
            Loc::Imm(v) => {
                // Use emit_mov_imm which handles large immediates with movz/movk
                self.emit_mov_imm(scratch, v as i64, src_size.width());
            }
            _ => return,
        }

        // Move to SIMD register (always use 64-bit for the fmov)
        self.push_lir(Aarch64Inst::FmovFromGp {
            size: FpFormat::Binary64,
            src: scratch,
            dst: fp_scratch,
        });

        // Count bits per byte
        self.push_lir(Aarch64Inst::Cnt {
            src: fp_scratch,
            dst: fp_scratch,
        });

        // Sum all bytes
        self.push_lir(Aarch64Inst::Addv {
            src: fp_scratch,
            dst: fp_scratch,
        });

        // Move result back to GP register (use Single since result is in b0/s0)
        self.push_lir(Aarch64Inst::FmovToGp {
            size: FpFormat::Binary32,
            src: fp_scratch,
            dst: scratch,
        });

        // Store result (return type is int, always 32-bit)
        match dst_loc {
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::B32,
                    src: GpOperand::Reg(scratch),
                    dst: r,
                });
            }
            Loc::Stack(off) => {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B32,
                    src: scratch,
                    addr: self.stack_mem(off),
                });
            }
            _ => {}
        }
    }

    // gcc's non-local goto

    /// gcc's `__builtin_setjmp(buf)`: inline, with no library call.
    ///
    /// The five-word buffer gets gcc's layout -- x29, the resume address,
    /// sp -- and the result is 0 straight through and 1 at the resume point:
    ///
    /// ```text
    ///     str x29, [buf]; adrp/add t, resume; str t, [buf, 8]
    ///     mov t, sp; str t, [buf, 16]; mov r, 0; b done
    /// resume:                     // x29 and sp are back, nothing else is
    ///     mov r, 1
    /// done:
    /// ```
    ///
    /// Nothing else survives the jump. The allocator keeps no value in a
    /// register across this instruction (`get_constraint_info_aarch64`) and
    /// the prologue saves every callee-saved register, so the only state to
    /// re-establish is an over-aligned frame's base register.
    pub(super) fn emit_builtin_setjmp(&mut self, insn: &Instruction) {
        let (Some(&env), Some(target)) = (insn.src.first(), insn.target) else {
            return;
        };
        let resume = self.next_unique_label("sjlj_resume");
        let done = self.next_unique_label("sjlj_done");
        let word = |offset| MemAddr::BaseOffset {
            base: Reg::X9,
            offset,
        };

        self.emit_move(env, Reg::X9, Bits::new(64));
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: Reg::X29,
            addr: word(0),
        });
        let sym = resume.symbol();
        self.push_lir(Aarch64Inst::Adrp {
            sym: sym.clone(),
            dst: Reg::X10,
        });
        self.push_lir(Aarch64Inst::AddSymOffset {
            sym,
            base: Reg::X10,
            dst: Reg::X10,
        });
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: Reg::X10,
            addr: word(8),
        });
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::SP),
            dst: Reg::X10,
        });
        self.push_lir(Aarch64Inst::Str {
            size: OperandSize::B64,
            src: Reg::X10,
            addr: word(16),
        });
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B32,
            src: GpOperand::Imm(0),
            dst: Reg::X10,
        });
        self.push_lir(Aarch64Inst::B {
            target: done.clone(),
        });

        self.push_lir(Aarch64Inst::Directive(Directive::BlockLabel(resume)));
        self.emit_jump_landing_pad();
        self.emit_frame_base_latch();
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B32,
            src: GpOperand::Imm(1),
            dst: Reg::X10,
        });

        self.push_lir(Aarch64Inst::Directive(Directive::BlockLabel(done)));
        let dst_loc = self.get_location(target);
        self.emit_move_to_loc(Reg::X10, &dst_loc, Bits::new(32));
    }

    /// gcc's `__builtin_longjmp(buf, 1)`: put back the x29 and sp the
    /// matching `__builtin_setjmp` saved, and branch to its resume address.
    /// All three words are loaded before x29 changes, since the buffer's
    /// address may well be reached through the x29 being replaced.
    pub(super) fn emit_builtin_longjmp(&mut self, insn: &Instruction) {
        let Some(&env) = insn.src.first() else {
            return;
        };
        let word = |offset| MemAddr::BaseOffset {
            base: Reg::X9,
            offset,
        };
        self.emit_move(env, Reg::X9, Bits::new(64));
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: word(8),
            dst: Reg::X10,
        });
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: word(16),
            dst: Reg::X11,
        });
        self.push_lir(Aarch64Inst::Ldr {
            size: OperandSize::B64,
            addr: word(0),
            dst: Reg::X29,
        });
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::X11),
            dst: Reg::SP,
        });
        self.push_lir(Aarch64Inst::BrReg { reg: Reg::X10 });
    }

    /// Leave the frame pointer `levels` frames up in X9.
    ///
    /// Every c17 prologue stores the frame record `{x29, x30}` and points x29
    /// at it, so `[x29]` is the caller's x29 and `[x29, #8]` the saved link
    /// register: a chain that each step follows once.
    fn emit_frame_walk(&mut self, levels: u32) {
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::X29),
            dst: Reg::X9,
        });
        for _ in 0..levels {
            self.push_lir(Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: Reg::X9,
                    offset: 0,
                },
                dst: Reg::X9,
            });
        }
    }

    /// Emit __builtin_frame_address(level) - return frame pointer at given level
    pub(super) fn emit_frame_address(&mut self, insn: &Instruction) {
        let target = match insn.target {
            Some(t) => t,
            None => return,
        };
        self.emit_frame_walk(insn.frame_level());
        let dst_loc = self.get_location(target);
        self.emit_move_to_loc(Reg::X9, &dst_loc, Bits::new(64));
    }

    /// Emit __builtin_return_address(level) - return address at given level
    pub(super) fn emit_return_address(&mut self, insn: &Instruction) {
        let target = match insn.target {
            Some(t) => t,
            None => return,
        };
        // From the saved frame record, even at level 0: x30 itself is
        // overwritten by any call the function has made before this point.
        self.emit_frame_walk(insn.frame_level());
        if self.base.branch_protection.pac_ret.is_some() {
            // Signed where it was saved: stripped of its signature, as gcc
            // does, through x30 -- the one register `xpaclri` works on, and
            // free here, since the epilogue reloads it from the frame.
            self.push_lir(Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: Reg::X9,
                    offset: 8,
                },
                dst: Reg::lr(),
            });
            self.push_lir(Aarch64Inst::Hint(Hint::Xpaclri));
            self.push_lir(Aarch64Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(Reg::lr()),
                dst: Reg::X9,
            });
        } else {
            self.push_lir(Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: Reg::X9,
                    offset: 8,
                },
                dst: Reg::X9,
            });
        }
        let dst_loc = self.get_location(target);
        self.emit_move_to_loc(Reg::X9, &dst_loc, Bits::new(64));
    }

    /// Emit __builtin_alloca - dynamic stack allocation
    pub(super) fn emit_alloca(&mut self, insn: &Instruction) {
        let size = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target {
            Some(t) => t,
            None => return,
        };

        let align = insn.alloca_align();
        debug_assert!(align.is_power_of_two() && align >= 16);

        // Load size into X9 (scratch register)
        self.emit_move(size, Reg::X9, Bits::new(64));

        // Round up to 16-byte alignment: (size + 15) & ~15
        self.push_lir(Aarch64Inst::Add {
            size: OperandSize::B64,
            src1: Reg::X9,
            src2: GpOperand::Imm(15),
            dst: Reg::X9,
        });
        self.push_lir(Aarch64Inst::And {
            size: OperandSize::B64,
            src1: Reg::X9,
            src2: GpOperand::Imm(-16),
            dst: Reg::X9,
        });
        // For alignments above 16 bytes, reserve `(align - 16)` extra bytes so
        // `emit_dynamic_allocation` keeps SP 16-byte aligned and stack-clash
        // probed, then round the returned pointer up inside the reserved span.
        if align > 16 {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X9,
                src2: GpOperand::Imm((align - 16) as i64),
                dst: Reg::X9,
            });
        }

        // Subtract from stack pointer
        self.emit_dynamic_allocation();

        // Return aligned pointer within the allocated span
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::SP),
            dst: Reg::X9,
        });
        if align > 16 {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X9,
                src2: GpOperand::Imm((align - 1) as i64),
                dst: Reg::X9,
            });
            self.push_lir(Aarch64Inst::And {
                size: OperandSize::B64,
                src1: Reg::X9,
                src2: GpOperand::Imm(-(align as i64)),
                dst: Reg::X9,
            });
        }

        // Store result
        let dst_loc = self.get_location(target);
        self.emit_move_to_loc(Reg::X9, &dst_loc, Bits::new(64));
    }

    /// Capture SP so a later restore can put it back.
    ///
    /// X9 is the reserved scratch, the same one `emit_alloca` moves SP into.
    pub(super) fn emit_stack_save(&mut self, insn: &Instruction) {
        let Some(target) = insn.target else {
            return;
        };
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::SP),
            dst: Reg::X9,
        });
        let dst_loc = self.get_location(target);
        self.emit_move_to_loc(Reg::X9, &dst_loc, Bits::new(64));
    }

    /// The start of a landing pad, where the unwinder jumps with the
    /// exception object in X0: a `bti j` under `bti`, the jump being an
    /// indirect one, then the object to its home.
    pub(super) fn emit_landing_pad(&mut self, insn: &Instruction) {
        self.emit_jump_landing_pad();
        if let Some(target) = insn.target {
            let dst_loc = self.get_location(target);
            self.emit_move_to_loc(Reg::X0, &dst_loc, Bits::new(64));
        }
    }

    /// Put SP back to a saved value, releasing everything alloca'd since.
    pub(super) fn emit_stack_restore(&mut self, insn: &Instruction) {
        let Some(&src) = insn.src.first() else {
            return;
        };
        self.emit_move(src, Reg::X9, Bits::new(64));
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(Reg::X9),
            dst: Reg::SP,
        });
    }

    /// `__builtin_memcpy`/`memset`/`memmove` on aarch64: a call to the library
    /// function, by the assembler name the program declared it with
    /// (`Instruction::library_callee`).
    ///
    /// x86-64 lowers these in its own `features.rs`; aarch64 did not lower them
    /// at all. The opcode reached codegen, fell into the `_ => {}` arm that
    /// skips no-ops, and produced nothing -- so `__builtin_memcpy(b, a, 32)`
    /// left `b` untouched, silently, on every aarch64 build.
    ///
    /// AAPCS64 puts the three arguments in x0/x1/x2, and all three functions
    /// return the destination pointer in x0. `is_call_like_aarch64` lists these
    /// opcodes so the allocator stops keeping values in caller-saved registers
    /// across one.
    pub(super) fn emit_mem_libcall(&mut self, insn: &Instruction) {
        if insn.src.len() < 3 {
            return;
        }
        // Into the argument registers in reverse, so a source still sitting in
        // x0 or x1 is read before it is overwritten.
        self.emit_move(insn.src[2], Reg::X2, Bits::new(64));
        self.emit_move(insn.src[1], Reg::X1, Bits::new(64));
        self.emit_move(insn.src[0], Reg::X0, Bits::new(64));

        self.push_lir(Aarch64Inst::Bl {
            target: CallTarget::Direct(Symbol::global(insn.library_callee())),
        });

        // All three return the destination pointer.
        if let Some(target) = insn.target {
            let dst_loc = self.get_location(target);
            self.emit_move_to_loc(Reg::X0, &dst_loc, Bits::new(64));
        }
    }
}
