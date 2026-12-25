//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 Call Code Generation
//

use super::codegen::Aarch64CodeGen;
use super::lir::{Aarch64Inst, GpOperand, MemAddr};
use super::regalloc::{Loc, Reg, VReg};
use crate::abi::aapcs64::{StackSlot, StackedArgs};
use crate::abi::{complex_fp_info, eightbyte_bytes};
use crate::abi::{ArgClass, HfaBase, RegClass};
use crate::arch::eh::CallArgsArea;
use crate::arch::lir::{CallTarget, FpFormat, OperandSize};
use crate::ir::{Instruction, PseudoId};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Align, Bits, ByteSize};

/// What a stacked argument is made of, which decides both how many
/// bytes it reserves and how its bytes are produced.
///
/// This was a `complex_pair: bool`. Every multi-element argument that
/// did not fit in the V registers took the `_Complex` path -- a fixed
/// two-element loop at the complex element stride -- so a stacked
/// three- or four-element HFA wrote the wrong number of elements at
/// the wrong stride, and reserved the wrong slot besides.
#[derive(Clone, Copy)]
enum StackKind {
    /// An ordinary value; the pseudo holds it.
    Scalar,
    /// A `_Complex`: the pseudo holds the value's *address*, and both
    /// elements must be dereferenced out of it into one two-element
    /// slot. Pushing the pseudo twice as if it were two scalars wrote
    /// the pointer's bit pattern into both halves.
    Complex,
    /// An HFA: `count` elements of `base`, at that base's stride.
    Hfa { base: HfaBase, count: u8 },
    /// A composite laid on the stack by value. The pseudo carries its
    /// address; `bytes` of it are copied into the outgoing slot.
    /// Pushing it as a scalar wrote the *pointer* there instead.
    Composite { bytes: ByteSize },
}

struct StackArg {
    pseudo: PseudoId,
    is_fp: bool,
    size: Bits,
    typ: Option<TypeId>,
    kind: StackKind,
}

impl StackArg {
    /// The slot this argument occupies, by the rule the callee reads it back
    /// with ([`StackedArgs::slot`]). An argument with no recorded type is
    /// one general register's worth, or two for a 128-bit value.
    fn slot(&self, types: &TypeTable, stacked: StackedArgs) -> StackSlot {
        match self.typ {
            Some(t) => stacked.slot(types, t),
            None => StackSlot {
                bytes: ByteSize::new(if self.size == Bits::new(128) { 16 } else { 8 }),
                align: Align::EIGHT,
            },
        }
    }
}

/// A stacked argument at its offset from SP, in a slot of its own size.
struct PlacedArg {
    arg: StackArg,
    slot: StackSlot,
    offset: i64,
}

/// Stacked arguments laid out, and the byte just past the last of them.
struct StackLayout {
    args: Vec<PlacedArg>,
    end: i64,
}

/// Which argument registers a walk over the arguments may still hand out.
///
/// `Exhausted` is Apple's rule for a variadic argument: it never goes in a
/// register, so the walk stacks each one in the form it would take after the
/// registers ran out -- the one place that decides what a stacked argument is
/// made of.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ArgRegisters {
    Available,
    Exhausted,
}

impl Aarch64CodeGen {
    /// Handle sret (hidden struct return pointer) argument
    pub(super) fn setup_sret_arg(&mut self, insn: &Instruction) -> usize {
        if insn.returns_via_sret() && !insn.src.is_empty() {
            // First argument is sret pointer - move to X8
            self.emit_move(insn.src[0], Reg::X8, Bits::new(64));
            1 // Skip first arg in main loop
        } else {
            0
        }
    }

    /// Set up the arguments of a Darwin variadic call.
    ///
    /// Apple's arm64 convention departs from AAPCS64 in one place only: every
    /// *variadic* argument is on the stack, each at its own size and
    /// alignment ([`crate::abi::aapcs64::darwin_va_slot`]), after any named
    /// argument that overflowed its registers. The named arguments are
    /// assigned exactly as in any other call, and each variadic argument is
    /// stacked in the form the ordinary walk gives it once its registers are
    /// used up -- the same walk, told there are none left -- so a complex
    /// value, an HFA and a composite are each written as their own bytes.
    ///
    /// This had a walk of its own that knew scalars and wide structs only:
    /// every named argument went to the next X or V register as though it
    /// were a scalar, and a variadic `_Complex` -- whose pseudo is an
    /// *address* at every size -- was stored as the pointer.
    pub(super) fn setup_darwin_variadic_args(
        &mut self,
        insn: &Instruction,
        args_start: usize,
        types: &TypeTable,
    ) -> i64 {
        // `variadic_arg_start` counts the call's own arguments, while
        // `insn.src` carries the hidden sret pointer ahead of them, so the two
        // are one apart for a call that returns in memory. Comparing them
        // directly left the named range empty -- `.max(args_start)` raises the
        // index but never shifts it -- and every argument was stacked as
        // though it were variadic, so `struct Big f(int n, ...)` read garbage
        // for `n` where Apple clang puts 7 in w0. `args_start` is zero for a
        // call that returns in registers, which is why only sret was wrong.
        let variadic_start = match insn.extra().variadic_arg_start {
            Some(v) => (args_start + v).min(insn.src.len()),
            None => insn.src.len(),
        };
        let named = self.assign_arg_registers(
            insn,
            args_start..variadic_start,
            ArgRegisters::Available,
            types,
        );
        let variadic = self.assign_arg_registers(
            insn,
            variadic_start..insn.src.len(),
            ArgRegisters::Exhausted,
            types,
        );

        let stacked = StackedArgs::of(&self.base.target);
        let StackLayout {
            args: mut placed,
            end,
        } = Self::place_stack_args(named, types, stacked);
        let mut at = crate::abi::aapcs64::darwin_va_area_start(end);
        let mut max_align = 16;
        for arg in variadic {
            let slot = arg.typ.map_or(StackSlot::POINTER, |t| {
                crate::abi::aapcs64::darwin_va_slot(
                    insn.pos.unwrap_or_default(),
                    types,
                    t,
                    &self.base.target,
                )
            });
            let (start, end) = slot.place(at);
            max_align = max_align.max(crate::abi::slot_align(slot.align));
            placed.push(PlacedArg {
                arg,
                slot,
                offset: start,
            });
            at = end;
        }
        if placed.is_empty() {
            return 0;
        }
        let aligned_bytes = (at + 15) & !15;

        if max_align > 16 {
            // `%sp` is guaranteed to sixteen, so a slot that wants more only
            // lands there if the *area* starts there: the offsets above are
            // static, and rounding one of them means nothing when the base
            // underneath it is not aligned. Round `%sp` down instead, and
            // stash the old value just above the arguments -- how much the
            // rounding consumed is not known until it runs, so the matching
            // `add` that releases every other outgoing area cannot release
            // this one.
            //
            // The reservation covers the arguments, the worst-case rounding
            // and the saved pointer, so the slot at `aligned_bytes` is always
            // inside it.
            let reserve = aligned_bytes + i64::from(max_align) + 16;
            // How far the rounding moves `sp` is known only when it runs, so
            // `-fstack-clash-protection` probes the most it can be first.
            self.emit_probe_ahead(reserve + i64::from(max_align) - 16);
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::sp(),
                src2: GpOperand::Imm(0),
                dst: Reg::X16,
            });
            self.push_lir(Aarch64Inst::Sub {
                size: OperandSize::B64,
                src1: Reg::sp(),
                src2: GpOperand::Imm(reserve),
                dst: Reg::X17,
            });
            // A negative mask is not a logical immediate here, so it is
            // materialized and applied from a register -- which is also why
            // the result cannot be written straight to `%sp`.
            self.emit_mov_imm(Reg::X9, -(max_align as i64), Bits::new(64));
            self.push_lir(Aarch64Inst::And {
                size: OperandSize::B64,
                src1: Reg::X17,
                src2: GpOperand::Reg(Reg::X9),
                dst: Reg::X17,
            });
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X17,
                src2: GpOperand::Imm(0),
                dst: Reg::sp(),
            });
            // The rounding below the reservation takes at most the
            // alignment less the sixteen `sp` already has.
            self.base.sp_lowered(reserve + i64::from(max_align) - 16);
            self.push_lir(Aarch64Inst::Str {
                size: OperandSize::B64,
                src: Reg::X16,
                addr: MemAddr::BaseOffset {
                    base: Reg::SP,
                    offset: aligned_bytes,
                },
            });
            self.darwin_va_sp_slot = Some(aligned_bytes);
        } else {
            self.emit_call_area(aligned_bytes);
            self.base.sp_lowered(aligned_bytes);
        }

        self.store_stack_args(placed, types);
        (aligned_bytes + 15) / 16
    }

    /// Set up register arguments for standard AAPCS64 calls
    ///
    /// AAPCS64 requires stack arguments to be placed in parameter order at
    /// consecutive 8-byte slots starting from SP. Unlike x86-64, we don't use
    /// push instructions - instead we pre-allocate space and store directly.
    pub(super) fn setup_register_args(
        &mut self,
        insn: &Instruction,
        args_start: usize,
        types: &TypeTable,
    ) -> i64 {
        let stack_args_info = self.assign_arg_registers(
            insn,
            args_start..insn.src.len(),
            ArgRegisters::Available,
            types,
        );
        let placed =
            Self::place_stack_args(stack_args_info, types, StackedArgs::of(&self.base.target));

        // If no stack args, we're done
        if placed.args.is_empty() {
            return 0;
        }

        // Pre-allocate stack space for all stack args, 16-byte aligned.
        // Walked, not summed: alignment padding between arguments is part of
        // the area, and summing the sizes alone under-reserved it.
        let aligned_bytes = (placed.end + 15) & !15;

        self.emit_call_area(aligned_bytes);
        self.base.sp_lowered(aligned_bytes);

        self.store_stack_args(placed.args, types);

        // Return number of 16-byte units allocated (for cleanup)
        (aligned_bytes + 15) / 16
    }

    /// Whether an argument is not passed at all.
    ///
    /// AAPCS64 gives a zero-sized type no class, which is what
    /// `ArgClass::Ignore` records. Every site that walks arguments must ask:
    /// both loops in this file, `emit_va_arg` in `features.rs`, and the
    /// callee's own allocator. One of them missing it charges the argument a
    /// register the other side does not pass, and every later argument shifts
    /// by one -- invisible within c17, because both sides shifted together,
    /// and wrong against a gcc-compiled translation unit.
    pub(super) fn arg_is_ignored(&self, arg_type: Option<TypeId>, types: &TypeTable) -> bool {
        arg_type.is_some_and(|t| {
            let abi = crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
            matches!(abi.classify_param(t, types), ArgClass::Ignore)
        })
    }

    /// The size of an argument of type `typ` that is classed
    /// [`ArgClass::Stacked`], or `None` for any other.
    pub(super) fn stacked_arg_bytes(&self, typ: TypeId, types: &TypeTable) -> Option<ByteSize> {
        let abi = crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
        match abi.classify_param(typ, types) {
            ArgClass::Stacked { size_bytes } => Some(size_bytes),
            _ => None,
        }
    }

    /// Assign each argument in `args` to its AAPCS64 register, returning the
    /// ones that did not fit and must travel on the stack, in parameter order.
    fn assign_arg_registers(
        &mut self,
        insn: &Instruction,
        args: std::ops::Range<usize>,
        registers: ArgRegisters,
        types: &TypeTable,
    ) -> Vec<StackArg> {
        let int_arg_regs = Reg::arg_regs();
        let fp_arg_regs = VReg::arg_regs();
        let mut stack_args_info: Vec<StackArg> = Vec::new();
        let (mut int_arg_idx, mut fp_arg_idx) = match registers {
            ArgRegisters::Available => (0, 0),
            ArgRegisters::Exhausted => (int_arg_regs.len(), fp_arg_regs.len()),
        };

        for (i, &arg) in insn.src.iter().enumerate().take(args.end).skip(args.start) {
            let arg_type = insn.extra().arg_types.get(i).copied();
            if self.arg_is_ignored(arg_type, types) {
                continue;
            }
            // gcc's floating vector of four bytes or fewer goes on the stack
            // whatever registers are left, its bytes copied from the address
            // the pseudo carries, and takes the general registers with it:
            // NGRN becomes 8, while the V registers stay available.
            if let Some(bytes) = arg_type.and_then(|t| self.stacked_arg_bytes(t, types)) {
                stack_args_info.push(StackArg {
                    pseudo: arg,
                    is_fp: false,
                    size: Bits::new(64),
                    typ: arg_type,
                    kind: StackKind::Composite { bytes },
                });
                int_arg_idx = int_arg_regs.len();
                continue;
            }
            let is_complex = arg_type.is_some_and(|t| types.is_complex_float(t));
            // Every HFA, one element through four, goes out in V registers.
            // The exception is a single element small enough to sit in one
            // register: that arrives as an ordinary floating-point value and
            // goes out through `emit_fp_move` like any other scalar.
            let hfa_regs: Option<(HfaBase, usize)> = if is_complex {
                None
            } else {
                arg_type.and_then(|t| {
                    let abi =
                        crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
                    match abi.classify_param(t, types) {
                        ArgClass::Hfa { base, count } => {
                            let count = count as usize;
                            if count == 1 && types.byte_size(t) <= ByteSize::new(8) {
                                None
                            } else {
                                Some((base, count))
                            }
                        }
                        _ => None,
                    }
                })
            };
            // A composite of at most sixteen bytes that is not an HFA goes in
            // two consecutive X registers (AAPCS64 §5.4.2 C.10). The pseudo
            // carries its address, so the pair is loaded out of it. This used
            // to hand the address over instead, which the callee then read as
            // if it were the value.
            let gp_pair =
                !is_complex && hfa_regs.is_none() && arg_type.is_some_and(|t| {
                    matches!(
                        types.kind(t),
                        TypeKind::Struct | TypeKind::Union | TypeKind::Array | TypeKind::Vector
                    ) && {
                        let abi = crate::abi::get_abi_for_conv(
                            crate::abi::CallingConv::C,
                            &self.base.target,
                        );
                        matches!(
                            abi.classify_param(t, types),
                            ArgClass::Direct { ref classes, .. }
                                if classes.len() == 2
                                    && classes.iter().all(|c| *c == crate::abi::RegClass::Integer)
                        )
                    }
                });
            // A one-element HFA -- `struct { float v; }`, and every shape that
            // became one when arrays and half precision were admitted -- goes
            // in a single V register, exactly as the bare scalar does.
            let is_hfa_one = arg_type.is_some_and(|t| {
                let abi =
                    crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
                types.byte_size(t) <= ByteSize::new(8)
                    && matches!(abi.classify_param(t, types), ArgClass::Hfa { count: 1, .. })
            });
            let is_fp = if is_hfa_one {
                true
            } else if let Some(typ) = arg_type {
                types.is_float(typ)
            } else {
                let arg_loc = self.get_location(arg);
                matches!(arg_loc, Loc::VReg(_) | Loc::FImm(..))
            };

            // An object too large for a value width is passed by reference
            // (stage B.4), so what the register carries is its address.
            let arg_size = arg_type.map_or(Bits::new(64), |t| {
                types
                    .checked_value_bits(t)
                    .map_or(Bits::new(64), |w| w.max(Bits::new(32)))
            });

            if let Some((hfa_base, count)) = hfa_regs {
                if fp_arg_idx + count <= fp_arg_regs.len() {
                    let regs: Vec<VReg> = fp_arg_regs[fp_arg_idx..fp_arg_idx + count].to_vec();
                    self.setup_hfa_arg(arg, arg_type, &regs, types);
                    fp_arg_idx += count;
                } else {
                    stack_args_info.push(StackArg {
                        pseudo: arg,
                        is_fp: true,
                        size: arg_size,
                        typ: arg_type,
                        kind: StackKind::Hfa {
                            base: hfa_base,
                            count: count as u8,
                        },
                    });
                    // AAPCS64 §6.4.2: once anything is laid out on the stack,
                    // NSRN becomes 8 and every later floating-point argument
                    // follows it there. Unlike System V, the registers this
                    // argument did not fit into are *not* left available.
                    fp_arg_idx = fp_arg_regs.len();
                }
                continue;
            }
            // A GNU complex integer is a composite with no floating
            // members, so AAPCS64 §5.4.2 C.10 gives it one X register per
            // eightbyte rather than V registers. It joins at one register as
            // well as two, and its pseudo holds an *address* whatever its
            // size, which is why it does not share `gp_pair` below.
            if let Some(gp_n) = arg_type
                .filter(|t| types.is_complex_integer(*t))
                .and_then(|t| {
                    let abi =
                        crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
                    match abi.classify_param(t, types) {
                        ArgClass::Direct { classes, .. } => Some(classes.len()),
                        _ => None,
                    }
                })
            {
                if int_arg_idx + gp_n <= int_arg_regs.len() {
                    let base = self.aggregate_arg_address(arg);
                    let bytes = arg_type.map_or(ByteSize::ZERO, |t| types.byte_size(t));
                    for k in 0..gp_n {
                        // Only what this register's eightbyte actually holds:
                        // `_Complex char` is two bytes, not eight.
                        let take = eightbyte_bytes(bytes, ByteSize::from_usize(k * 8));
                        self.load_object_bytes(
                            int_arg_regs[int_arg_idx],
                            base,
                            (k * 8) as i64,
                            take,
                        );
                        int_arg_idx += 1;
                    }
                } else {
                    // C.12: the whole argument goes on the stack, and stage C
                    // marks the remaining general registers unavailable.
                    stack_args_info.push(StackArg {
                        pseudo: arg,
                        is_fp: false,
                        size: arg_size,
                        typ: arg_type,
                        kind: StackKind::Composite {
                            bytes: crate::abi::checked_slot_size(
                                types.byte_size(arg_type.unwrap()),
                                insn.pos.unwrap_or_default(),
                                "a by-value argument",
                            ),
                        },
                    });
                    int_arg_idx = int_arg_regs.len();
                }
                continue;
            }
            if gp_pair {
                // Stage C.10 through the same helper the `__int128` arm and
                // both callee sides use: a 16-aligned composite starts at an
                // even NGRN, so an odd one skips a register. Asking only
                // whether two were left ignored the rounding, and c17 passed
                // `struct { __int128 x; }` in the pair gcc had skipped.
                if let Some(start) = crate::abi::aapcs64::gr_run_start(
                    types,
                    arg_type.unwrap(),
                    int_arg_idx,
                    2,
                    int_arg_regs.len(),
                    StackedArgs::of(&self.base.target),
                ) {
                    int_arg_idx = start;
                    let base = self.aggregate_arg_address(arg);
                    // Two registers, but not always sixteen bytes: a
                    // twelve-byte composite fills the first and four bytes of
                    // the second. `Ldp` has no narrow form, so the pair is two
                    // sized loads rather than one that reads past the object.
                    let bytes = arg_type.map_or(ByteSize::new(16), |t| types.byte_size(t));
                    let first = eightbyte_bytes(bytes, ByteSize::ZERO);
                    self.load_object_bytes(int_arg_regs[int_arg_idx], base, 0, first);
                    let second = eightbyte_bytes(bytes, ByteSize::new(8));
                    self.load_object_bytes(int_arg_regs[int_arg_idx + 1], base, 8, second);
                    int_arg_idx += 2;
                } else {
                    stack_args_info.push(StackArg {
                        pseudo: arg,
                        is_fp: false,
                        size: arg_size,
                        typ: arg_type,
                        kind: StackKind::Composite {
                            bytes: arg_type.map_or(ByteSize::new(16), |t| {
                                crate::abi::checked_slot_size(
                                    types.byte_size(t),
                                    insn.pos.unwrap_or_default(),
                                    "a by-value argument",
                                )
                            }),
                        },
                    });
                    // Stage C.11, as in the `__int128` and complex-integer
                    // arms: NGRN becomes 8, so the argument after this one is
                    // on the stack too. Leaving the index alone handed it a
                    // register the callee was not reading.
                    int_arg_idx = int_arg_regs.len();
                }
                continue;
            }
            if is_complex {
                if fp_arg_idx + 1 < fp_arg_regs.len() {
                    self.setup_complex_arg(
                        arg,
                        arg_type,
                        fp_arg_regs[fp_arg_idx],
                        fp_arg_regs[fp_arg_idx + 1],
                        types,
                    );
                    fp_arg_idx += 2;
                } else {
                    stack_args_info.push(StackArg {
                        pseudo: arg,
                        is_fp: true,
                        size: arg_size,
                        typ: arg_type,
                        kind: StackKind::Complex,
                    });
                    fp_arg_idx = fp_arg_regs.len();
                }
            } else if is_fp {
                if fp_arg_idx < fp_arg_regs.len() {
                    let fp_size = arg_type.map_or(Bits::new(64), |t| types.value_bits(t));
                    self.emit_fp_move(arg, fp_arg_regs[fp_arg_idx], arg_type, fp_size, types);
                    fp_arg_idx += 1;
                } else {
                    stack_args_info.push(StackArg {
                        pseudo: arg,
                        is_fp: true,
                        size: arg_size,
                        typ: arg_type,
                        kind: StackKind::Scalar,
                    });
                }
            } else if arg_type.is_some_and(|t| types.kind(t) == TypeKind::Int128) {
                // __int128 uses two consecutive *even-aligned* GP registers.
                // A *complex* one is not this: thirty-two bytes travel by
                // reference (stage C.12), and fall to the single-register arm
                // below as any other composite that size does.
                if let Some(start) = crate::abi::aapcs64::gr_run_start(
                    types,
                    arg_type.unwrap(),
                    int_arg_idx,
                    2,
                    int_arg_regs.len(),
                    StackedArgs::of(&self.base.target),
                ) {
                    int_arg_idx = start;
                    let loc = self.get_location(arg);
                    match loc {
                        ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                            // Load lo/hi from the int128 slot into two
                            // consecutive regs. Either frame: a `__int128`
                            // parameter being forwarded may have arrived on
                            // the stack itself.
                            let mem = self.loc_mem(l).unwrap();
                            self.push_lir(Aarch64Inst::Ldp {
                                size: OperandSize::B64,
                                addr: mem,
                                dst1: int_arg_regs[int_arg_idx],
                                dst2: int_arg_regs[int_arg_idx + 1],
                            });
                        }
                        Loc::Imm(v) => {
                            let lo = v as u64 as i64;
                            let hi = (v >> 64) as u64 as i64;
                            self.emit_mov_imm(int_arg_regs[int_arg_idx], lo, Bits::new(64));
                            self.emit_mov_imm(int_arg_regs[int_arg_idx + 1], hi, Bits::new(64));
                        }
                        _ => {
                            self.emit_move(arg, int_arg_regs[int_arg_idx], Bits::new(64));
                            self.push_lir(Aarch64Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(Reg::Xzr),
                                dst: int_arg_regs[int_arg_idx + 1],
                            });
                        }
                    }
                    int_arg_idx += 2;
                } else {
                    // Int128 on stack needs 16 bytes
                    stack_args_info.push(StackArg {
                        pseudo: arg,
                        is_fp: false,
                        size: Bits::new(128),
                        typ: arg_type,
                        kind: StackKind::Scalar,
                    });
                    // Stage C.11: an argument that does not fit sets NGRN to 8,
                    // so every later argument is on the stack as well. Leaving
                    // the index where it was handed the *next* argument a
                    // register the callee was not reading.
                    int_arg_idx = int_arg_regs.len();
                }
            } else if int_arg_idx < int_arg_regs.len() {
                let dst = int_arg_regs[int_arg_idx];
                self.emit_move(arg, dst, arg_size);
                self.extend_narrow_int_reg(dst, arg_type, types);
                int_arg_idx += 1;
            } else {
                stack_args_info.push(StackArg {
                    pseudo: arg,
                    is_fp: false,
                    size: arg_size,
                    typ: arg_type,
                    kind: StackKind::Scalar,
                });
            }
        }

        stack_args_info
    }

    /// Lay stacked named arguments out in parameter order from the base of
    /// the outgoing area, each in the slot `stacked` gives it -- the rule the
    /// callee's `param_layout` reads them back by.
    fn place_stack_args(
        args: Vec<StackArg>,
        types: &TypeTable,
        stacked: StackedArgs,
    ) -> StackLayout {
        let mut at = 0i64;
        let args = args
            .into_iter()
            .map(|arg| {
                let slot = arg.slot(types, stacked);
                let (start, end) = slot.place(at);
                at = end;
                PlacedArg {
                    arg,
                    slot,
                    offset: start,
                }
            })
            .collect();
        StackLayout { args, end: at }
    }

    /// Store each stacked argument at its offset from SP, writing no more
    /// than its slot: under Apple's rule the next argument may start at the
    /// very next byte.
    fn store_stack_args(&mut self, placed: Vec<PlacedArg>, types: &TypeTable) {
        for PlacedArg {
            arg: stack_arg,
            slot,
            offset,
        } in placed
        {
            if stack_arg
                .typ
                .is_some_and(|t| types.kind(t) == TypeKind::Int128)
            {
                // Int128: store both 64-bit halves. A complex one is a
                // pointer in a single eight-byte slot, which is what
                // `StackedArgs::slot` reserved for it -- writing sixteen here
                // went over the next argument.
                let loc = self.get_location(stack_arg.pseudo);
                match loc {
                    ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                        let mem = self.loc_mem(l).unwrap();
                        self.push_lir(Aarch64Inst::Ldp {
                            size: OperandSize::B64,
                            addr: mem,
                            dst1: Reg::X9,
                            dst2: Reg::X10,
                        });
                    }
                    Loc::Imm(v) => {
                        let lo = v as u64 as i64;
                        let hi = (v >> 64) as u64 as i64;
                        self.emit_mov_imm(Reg::X9, lo, Bits::new(64));
                        self.emit_mov_imm(Reg::X10, hi, Bits::new(64));
                    }
                    _ => {
                        self.emit_move(stack_arg.pseudo, Reg::X9, Bits::new(64));
                        self.push_lir(Aarch64Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Reg(Reg::Xzr),
                            dst: Reg::X10,
                        });
                    }
                }
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: Reg::X9,
                    src2: Reg::X10,
                    addr: MemAddr::BaseOffset {
                        base: Reg::SP,
                        offset,
                    },
                });
                continue;
            }
            if matches!(stack_arg.kind, StackKind::Complex) {
                // The pseudo holds the *address* of the complex value, so both
                // elements are loaded out of it -- the same dereference
                // setup_complex_arg performs for the register-passed case.
                let typ = stack_arg.typ.expect("complex arg without a type");
                let (fp_size, imag_offset) = complex_fp_info(types, &self.base.target, typ);
                let addr = self.aggregate_arg_address(stack_arg.pseudo);

                for (step, elem_off) in [(0i64, 0i64), (1, imag_offset)].into_iter() {
                    self.push_lir(Aarch64Inst::LdrFp {
                        size: fp_size,
                        dst: VReg::V16,
                        addr: MemAddr::BaseOffset {
                            base: addr,
                            offset: elem_off,
                        },
                    });
                    self.push_lir(Aarch64Inst::StrFp {
                        size: fp_size,
                        src: VReg::V16,
                        addr: MemAddr::BaseOffset {
                            base: Reg::SP,
                            offset: offset + step * imag_offset,
                        },
                    });
                }
                continue;
            }
            if let StackKind::Composite { bytes } = stack_arg.kind {
                // The pseudo locates the aggregate; its bytes go into the
                // slot.
                // AAPCS64 B.4 replaces a composite above sixteen bytes with a
                // pointer to the caller's copy, so the run here is bounded by
                // the ABI at two eightbytes; the widths are `block_chunks`'s,
                // so a composite that is not a multiple of eight reads and
                // writes its tail as wide as the tail is.
                let src = self.aggregate_arg_address(stack_arg.pseudo);
                for (done, chunk) in crate::ir::memexpand::block_chunks(bytes) {
                    let size = OperandSize::from_bits(chunk.bits());
                    self.push_lir(Aarch64Inst::Ldr {
                        size,
                        addr: MemAddr::BaseOffset {
                            base: src,
                            offset: done,
                        },
                        dst: Reg::X16,
                    });
                    self.push_lir(Aarch64Inst::Str {
                        size,
                        src: Reg::X16,
                        addr: MemAddr::BaseOffset {
                            base: Reg::SP,
                            offset: offset + done,
                        },
                    });
                }
                continue;
            }
            if let StackKind::Hfa { base, count } = stack_arg.kind {
                // One element at a time through V16, at the base's own
                // stride. The `_Complex` path above writes exactly two
                // elements at the complex stride, which is right for a
                // `_Complex` and for nothing else.
                let typ = stack_arg.typ.expect("HFA arg without a type");
                let elem = HfaElem::of(base);
                for i in 0..count as usize {
                    self.load_hfa_elem(stack_arg.pseudo, typ, elem, i, VReg::V16, types);
                    self.push_lir(Aarch64Inst::StrFp {
                        size: elem.size,
                        src: VReg::V16,
                        addr: MemAddr::BaseOffset {
                            base: Reg::SP,
                            offset: offset + i as i64 * elem.bytes,
                        },
                    });
                }
                continue;
            }
            if stack_arg.is_fp {
                // Use type info for proper FP size determination
                self.emit_fp_move(
                    stack_arg.pseudo,
                    VReg::V16,
                    stack_arg.typ,
                    stack_arg.size,
                    types,
                );
                // Width comes from the type, so a binary128 stack argument
                // keeps its top half rather than taking the 8-byte stride. A
                // one-element HFA is as wide as its element: a
                // `struct { _Float16 h; }` written as a single overran its
                // two-byte Apple slot into the next argument.
                let one_elem = stack_arg.typ.and_then(|t| {
                    let abi =
                        crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
                    match abi.classify_param(t, types) {
                        ArgClass::Hfa { base, count: 1 } => Some(HfaElem::of(base).size),
                        _ => None,
                    }
                });
                let fp_sz = one_elem.unwrap_or_else(|| {
                    self.fp_size_from_type(stack_arg.typ, stack_arg.size, types)
                });
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_sz,
                    src: VReg::V16,
                    addr: MemAddr::BaseOffset {
                        base: Reg::SP,
                        offset,
                    },
                });
            } else {
                self.emit_move(stack_arg.pseudo, Reg::X9, stack_arg.size);
                // The slot's width, not the register's: eight on AAPCS64,
                // the value's own size on Apple, where a `char` is one byte
                // and the next argument begins right after it.
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::from_bits(Bits::new(
                        slot.bytes
                            .min(ByteSize::new(8))
                            .bits()
                            .expect("eight bytes have a width")
                            .get(),
                    )),
                    src: Reg::X9,
                    addr: MemAddr::BaseOffset {
                        base: Reg::SP,
                        offset,
                    },
                });
            }
        }
    }

    /// Load the `bytes` bytes at `[base + offset]` into `dst`, touching no
    /// byte outside them.
    ///
    /// A composite argument's register holds the object in its low bits and
    /// whatever the load left above; AAPCS64 §5.4.2 leaves those upper bits
    /// unspecified, so the only thing that has to be right is which bytes
    /// are *read*. Reading a fixed eight ran past every object that is not a
    /// multiple of eight -- six bytes past a `_Complex char`, three past a
    /// five-byte struct -- which is a fault when the object ends a page.
    ///
    /// A width the hardware loads directly (1, 2, 4, 8) is one instruction.
    /// A ragged width is assembled from the pieces `block_chunks` gives, each
    /// shifted to its place, which is what clang emits for the same argument.
    fn load_object_bytes(&mut self, dst: Reg, base: Reg, offset: i64, bytes: ByteSize) {
        for (at, chunk) in crate::ir::memexpand::block_chunks(bytes) {
            let size = OperandSize::from_bits(chunk.bits());
            // The first piece lands in `dst`; the rest are shifted into it
            // through the address scratch, which the base is not held in.
            let into = if at == 0 { dst } else { Reg::X16 };
            self.push_lir(Aarch64Inst::Ldr {
                size,
                dst: into,
                addr: MemAddr::BaseOffset {
                    base,
                    offset: offset + at,
                },
            });
            if at != 0 {
                self.push_lir(Aarch64Inst::Lsl {
                    size: OperandSize::B64,
                    src: Reg::X16,
                    amount: GpOperand::Imm(at * 8),
                    dst: Reg::X16,
                });
                self.push_lir(Aarch64Inst::Orr {
                    size: OperandSize::B64,
                    src1: dst,
                    src2: GpOperand::Reg(Reg::X16),
                    dst,
                });
            }
        }
    }

    /// The register holding the address of an argument that travels by
    /// address -- a complex value at any size, a composite above a
    /// register's worth -- loading it into X9 when it is not already in one.
    ///
    /// Whether a stack slot *is* the object or merely points at it is the
    /// pseudo's kind, not its location: a `Sym` names storage, and anything
    /// else in a slot -- a spilled address, an `Alloca` result -- holds a
    /// pointer. Each call path used to answer this for itself, and each got
    /// one half wrong: the register-pair and HFA paths read a spilled
    /// address's own bytes as the aggregate, and the complex paths
    /// dereferenced a `Sym`'s contents as though they were a pointer.
    fn aggregate_arg_address(&mut self, arg: PseudoId) -> Reg {
        match self.get_location(arg) {
            Loc::Reg(r) => r,
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) if self.pseudos.is_sym(arg) => {
                let (base, disp) = self.loc_addr_parts(l).unwrap();
                self.push_lir(Aarch64Inst::Add {
                    size: OperandSize::B64,
                    src1: base,
                    src2: GpOperand::Imm(disp),
                    dst: Reg::X9,
                });
                Reg::X9
            }
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                self.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B64,
                    dst: Reg::X9,
                    addr: self.loc_mem(l).unwrap(),
                });
                Reg::X9
            }
            _ => {
                self.emit_move(arg, Reg::X9, Bits::new(64));
                Reg::X9
            }
        }
    }

    /// Set up a complex number argument (real + imaginary in two V registers)
    fn setup_complex_arg(
        &mut self,
        arg: PseudoId,
        arg_type: Option<crate::types::TypeId>,
        real_reg: VReg,
        imag_reg: VReg,
        types: &TypeTable,
    ) {
        let (fp_size, imag_offset) = complex_fp_info(types, &self.base.target, arg_type.unwrap());
        let base = self.aggregate_arg_address(arg);
        for (dst, offset) in [(real_reg, 0), (imag_reg, imag_offset)] {
            self.push_lir(Aarch64Inst::LdrFp {
                size: fp_size,
                dst,
                addr: MemAddr::BaseOffset { base, offset },
            });
        }
    }

    /// Load element `index` of an HFA argument into `dst`.
    ///
    /// The three shapes an HFA argument arrives in. Above a register's worth
    /// the pseudo holds the aggregate's *address*; at or below it the pseudo
    /// holds the packed value, and a stack slot holding that value is already
    /// the aggregate's own bytes while a general register has to be shifted
    /// down an element at a time.
    fn load_hfa_elem(
        &mut self,
        arg: PseudoId,
        typ: TypeId,
        elem: HfaElem,
        index: usize,
        dst: VReg,
        types: &TypeTable,
    ) {
        let fp_size = elem.size;
        let delta = index as i64 * elem.bytes;
        if types.byte_size(typ) > ByteSize::new(8) {
            let base = self.aggregate_arg_address(arg);
            self.push_lir(Aarch64Inst::LdrFp {
                size: fp_size,
                dst,
                addr: MemAddr::BaseOffset {
                    base,
                    offset: delta,
                },
            });
            return;
        }

        match self.get_location(arg) {
            // The slot holds the packed value, which is the aggregate's own
            // bytes whether the pseudo names storage or not.
            ref l @ (Loc::Stack(_) | Loc::IncomingArg(_)) => self.push_lir(Aarch64Inst::LdrFp {
                size: fp_size,
                dst,
                addr: self.loc_mem_plus(l, delta).unwrap(),
            }),
            Loc::Reg(r) => {
                let src = if index == 0 {
                    r
                } else {
                    self.push_lir(Aarch64Inst::Lsr {
                        size: OperandSize::B64,
                        src: r,
                        amount: GpOperand::Imm(delta * 8),
                        dst: Reg::X9,
                    });
                    Reg::X9
                };
                self.push_lir(Aarch64Inst::FmovFromGp {
                    size: fp_size,
                    src,
                    dst,
                });
            }
            _ => {}
        }
    }

    fn setup_hfa_arg(
        &mut self,
        arg: PseudoId,
        arg_type: Option<crate::types::TypeId>,
        regs: &[VReg],
        types: &TypeTable,
    ) {
        let typ = arg_type.unwrap();
        let abi = crate::abi::get_abi_for_conv(crate::abi::CallingConv::C, &self.base.target);
        let elem = match abi.classify_param(typ, types) {
            ArgClass::Hfa { base, .. } => HfaElem::of(base),
            _ => HfaElem {
                size: FpFormat::Binary64,
                bytes: 8,
            },
        };
        for (i, &dst) in regs.iter().enumerate() {
            self.load_hfa_elem(arg, typ, elem, i, dst, types);
        }
    }

    /// Emit the actual call instruction (direct or indirect)
    /// The call instruction of `insn`, `stack_args` sixteen-byte units of
    /// its arguments on the stack, between the labels of its call-site entry
    /// when it has a landing pad (`arch::eh`).
    pub(super) fn emit_call_instruction(
        &mut self,
        insn: &Instruction,
        func_name: &str,
        stack_args: i64,
    ) {
        let area = match self.darwin_va_sp_slot {
            Some(saved_sp) => CallArgsArea::Realigned { saved_sp },
            None => CallArgsArea::Fixed(stack_args * 16),
        };
        let site = self.base.eh_call_begin(insn, area);
        if insn.extra().indirect_target.is_some() {
            self.push_lir(Aarch64Inst::Bl {
                target: CallTarget::Indirect(Reg::X16),
            });
        } else if self.pic_mode && self.base.calls_through_got(func_name) {
            // `-fno-plt` in position-independent code: the address from the
            // GOT, in the register an indirect call uses. Position-dependent
            // code calls directly, as gcc's does.
            let sym = self.base.extern_sym(func_name);
            self.push_lir(Aarch64Inst::AdrpGotPage {
                sym: sym.clone(),
                dst: Reg::X16,
            });
            self.push_lir(Aarch64Inst::LdrSymGotPageOff {
                sym,
                base: Reg::X16,
                dst: Reg::X16,
            });
            self.push_lir(Aarch64Inst::Bl {
                target: CallTarget::Indirect(Reg::X16),
            });
        } else {
            self.push_lir(Aarch64Inst::Bl {
                target: CallTarget::Direct(self.base.global_sym(func_name)),
            });
            // The second return of a function that returns twice comes by
            // an indirect jump, so under `bti` it lands on `bti j`, which gcc
            // keeps inside the call's call-site entry.
            if insn.returns_twice() {
                self.emit_jump_landing_pad();
            }
        }
        self.base.eh_call_end(site);
    }

    /// Clean up stack after call
    pub(super) fn cleanup_call_stack(&mut self, stack_args: i64) {
        // A realigned Darwin variadic area consumed an amount only known at
        // run time, so the matching `add` below cannot undo it; the pre-call
        // `%sp` was stored just above the arguments instead.
        if let Some(slot) = self.darwin_va_sp_slot.take() {
            self.push_lir(Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset {
                    base: Reg::SP,
                    offset: slot,
                },
                dst: Reg::X16,
            });
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X16,
                src2: GpOperand::Imm(0),
                dst: Reg::sp(),
            });
            self.base.sp_restored();
            return;
        }
        if stack_args > 0 {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::sp(),
                src2: GpOperand::Imm(stack_args * 16),
                dst: Reg::sp(),
            });
            self.base.sp_raised(stack_args * 16);
        }
    }

    /// Extend a narrow (<32-bit) scalar integer in `reg` to 32 bits according
    /// to its C type's signedness. Used at ABI boundaries (call arguments,
    /// return values, and call results) so narrow `++`/`--`, 128-bit
    /// truncations, and foreign callees never leave dirty upper bits.
    pub(super) fn extend_narrow_int_reg(
        &mut self,
        reg: Reg,
        ty: Option<crate::types::TypeId>,
        types: &TypeTable,
    ) {
        let Some(ty) = ty else {
            return;
        };
        if matches!(types.kind(ty), TypeKind::Struct | TypeKind::Union)
            || types.is_complex(ty)
            || types.is_float(ty)
        {
            return;
        }
        let bits = types.value_bits(ty);
        if bits >= Bits::new(32) || bits.get() == 0 {
            return;
        }
        let signed = !types.is_unsigned(ty) && types.kind(ty) != TypeKind::Bool;
        self.push_lir(match (bits.get(), signed) {
            (1..=8, true) => Aarch64Inst::Sxtb {
                dst_size: OperandSize::B32,
                src: reg,
                dst: reg,
            },
            (1..=8, false) => Aarch64Inst::Uxtb { src: reg, dst: reg },
            (_, true) => Aarch64Inst::Sxth {
                dst_size: OperandSize::B32,
                src: reg,
                dst: reg,
            },
            (_, false) => Aarch64Inst::Uxth { src: reg, dst: reg },
        });
    }

    /// Extend a narrow (<32-bit) scalar integer return value in `w0` to 32
    /// bits according to its C type's signedness.
    fn extend_narrow_return_x0(&mut self, insn: &Instruction, types: &TypeTable) {
        self.extend_narrow_int_reg(Reg::X0, insn.typ, types);
    }

    /// Handle call return value using ABI classification.
    pub(super) fn handle_call_return_value(&mut self, insn: &Instruction, types: &TypeTable) {
        let target = match insn.target {
            Some(t) => t,
            None => return,
        };

        let dst_loc = self.get_location(target);
        let ret_size = insn
            .typ
            .map_or(insn.size, |t| types.value_bits(t))
            .max(Bits::new(32));

        let abi_info = insn
            .extra()
            .abi_info
            .as_ref()
            .expect("abi_info must be populated for Call instructions");

        match &abi_info.ret {
            ArgClass::Direct { classes, size_bits } => {
                // Two-register return (9-16 bytes)
                if *size_bits > Bits::new(64) && classes.len() == 2 {
                    if classes.iter().all(|c| *c == RegClass::Integer) {
                        self.handle_two_reg_return(&dst_loc);
                        return;
                    }
                    // Two SSE registers (could be HFA with 2 doubles)
                    if classes.iter().all(|c| *c == RegClass::Sse) {
                        let is_complex_result = insn.typ.is_some_and(|t| types.is_complex_float(t));
                        if is_complex_result {
                            self.handle_complex_return(insn, &dst_loc, types);
                        } else {
                            self.handle_two_fp_return(&dst_loc);
                        }
                        return;
                    }
                }
                // Single SSE return
                if classes.first() == Some(&RegClass::Sse) {
                    self.emit_fp_move_to_loc(VReg::V0, &dst_loc, insn.typ, ret_size, types);
                    return;
                }
                // Integer return: normalize narrow sub-32-bit return in w0 (A64-1).
                self.extend_narrow_return_x0(insn, types);
                self.emit_move_to_loc(Reg::X0, &dst_loc, ret_size);
            }
            ArgClass::Indirect { .. } => {
                // sret: return value already written to memory via X8
            }
            ArgClass::Hfa { count, base } => {
                // HFA: values in V0-V3
                let is_complex_result = insn.typ.is_some_and(|t| types.is_complex_float(t));
                if *count == 2 && is_complex_result {
                    self.handle_complex_return(insn, &dst_loc, types);
                    return;
                }
                // Handle HFA with 1-4 elements
                self.handle_hfa_return(&dst_loc, *count, *base);
            }
            ArgClass::Extend { .. } => {
                self.extend_narrow_return_x0(insn, types);
                self.emit_move_to_loc(Reg::X0, &dst_loc, ret_size);
            }
            ArgClass::X87 { .. } => {
                unreachable!("x87 FPU returns not available on AArch64");
            }
            ArgClass::Stacked { .. } => {
                unreachable!("an argument-only class: no type is returned stacked");
            }
            ArgClass::Ignore => {
                // Void return, nothing to do
            }
        }
    }

    /// Handle two-register struct return (X0 + X1)
    fn handle_two_reg_return(&mut self, dst_loc: &Loc) {
        match dst_loc {
            Loc::Stack(offset) => {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B64,
                    src: Reg::X0,
                    addr: self.stack_mem(*offset),
                });
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B64,
                    src: Reg::X1,
                    addr: self.stack_mem_plus(*offset, 8),
                });
            }
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B64,
                    src: Reg::X0,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: 0,
                    },
                });
                self.push_lir(Aarch64Inst::Str {
                    size: OperandSize::B64,
                    src: Reg::X1,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: 8,
                    },
                });
            }
            _ => {}
        }
    }

    /// Handle complex return value (V0 + V1)
    fn handle_complex_return(&mut self, insn: &Instruction, dst_loc: &Loc, types: &TypeTable) {
        let (fp_size, imag_offset) = complex_fp_info(types, &self.base.target, insn.typ.unwrap());
        match dst_loc {
            Loc::Stack(offset) => {
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: VReg::V0,
                    addr: self.stack_mem(*offset),
                });
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: VReg::V1,
                    addr: self.stack_mem_plus(*offset, imag_offset),
                });
            }
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: VReg::V0,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: 0,
                    },
                });
                self.push_lir(Aarch64Inst::StrFp {
                    size: fp_size,
                    src: VReg::V1,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: imag_offset,
                    },
                });
            }
            _ => {}
        }
    }

    /// Handle two FP register return (V0 + V1) for non-complex structs
    fn handle_two_fp_return(&mut self, dst_loc: &Loc) {
        match dst_loc {
            Loc::Stack(offset) => {
                self.push_lir(Aarch64Inst::StrFp {
                    size: FpFormat::Binary64,
                    src: VReg::V0,
                    addr: self.stack_mem(*offset),
                });
                self.push_lir(Aarch64Inst::StrFp {
                    size: FpFormat::Binary64,
                    src: VReg::V1,
                    addr: self.stack_mem_plus(*offset, 8),
                });
            }
            Loc::Reg(r) => {
                self.push_lir(Aarch64Inst::StrFp {
                    size: FpFormat::Binary64,
                    src: VReg::V0,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: 0,
                    },
                });
                self.push_lir(Aarch64Inst::StrFp {
                    size: FpFormat::Binary64,
                    src: VReg::V1,
                    addr: MemAddr::BaseOffset {
                        base: *r,
                        offset: 8,
                    },
                });
            }
            _ => {}
        }
    }

    /// Handle HFA (Homogeneous Floating-Point Aggregate) return (V0-V3)
    /// Store an HFA return value from V0-V3 into the destination.
    fn handle_hfa_return(&mut self, dst_loc: &Loc, count: u8, base: HfaBase) {
        let (fp_size, elem_size) = match base {
            HfaBase::Float16 => (FpFormat::Binary16, 2),
            HfaBase::Float32 => (FpFormat::Binary32, 4),
            HfaBase::Float64 | HfaBase::ShortVector64 => (FpFormat::Binary64, 8),
            HfaBase::Float128 | HfaBase::ShortVector128 => (FpFormat::Binary128, 16),
        };

        let vregs = [VReg::V0, VReg::V1, VReg::V2, VReg::V3];

        match dst_loc {
            Loc::Stack(offset) => {
                for i in 0..count.min(4) {
                    self.push_lir(Aarch64Inst::StrFp {
                        size: fp_size,
                        src: vregs[i as usize],
                        addr: self.stack_mem_plus(*offset, i as i64 * elem_size),
                    });
                }
            }
            Loc::Reg(r) => {
                for i in 0..count.min(4) {
                    self.push_lir(Aarch64Inst::StrFp {
                        size: fp_size,
                        src: vregs[i as usize],
                        addr: MemAddr::BaseOffset {
                            base: *r,
                            offset: i as i64 * elem_size,
                        },
                    });
                }
            }
            _ => {}
        }
    }
}

/// How one element of an HFA is loaded and how far apart two of them sit.
///
/// The two always travel together -- every HFA site needs both, and spelling
/// them out at each one is how a stacked HFA came to be written at the
/// `_Complex` stride.
#[derive(Clone, Copy)]
pub(super) struct HfaElem {
    pub(super) size: FpFormat,
    pub(super) bytes: i64,
}

impl HfaElem {
    /// The size of `count` elements packed at their own stride.
    pub(super) fn packed(self, count: u8) -> ByteSize {
        ByteSize::new(u64::from(count) * self.bytes.unsigned_abs())
    }

    pub(super) fn of(base: HfaBase) -> HfaElem {
        let size = match base {
            HfaBase::Float16 => FpFormat::Binary16,
            HfaBase::Float32 => FpFormat::Binary32,
            HfaBase::Float64 | HfaBase::ShortVector64 => FpFormat::Binary64,
            HfaBase::Float128 | HfaBase::ShortVector128 => FpFormat::Binary128,
        };
        HfaElem {
            size,
            bytes: i64::try_from(base.bytes().get()).expect("an element is at most sixteen bytes"),
        }
    }
}
