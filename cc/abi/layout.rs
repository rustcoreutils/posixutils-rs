//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Unified per-signature calling-convention layout (CALL-1 / CALL-8 / TEST-6).
//
// Computes the complete placement of every argument and the return value once
// per call signature for all supported conventions:
//   - System V AMD64 (x86-64 ELF / macOS)
//   - Microsoft x64 / Win64 (`__attribute__((ms_abi))`)
//   - AAPCS64 (Linux / FreeBSD)
//   - Apple ARM64 PCS (macOS / Darwin, both named and variadic)
//
// Callers, allocators, prologues, and `va_start` all index the resulting
// `CallLayout` instead of re-deriving register and stack counters independently.
//

use super::aapcs64::{darwin_va_area_start, darwin_va_slot, gr_run_start, StackSlot, StackedArgs};
use super::{
    get_abi_for_conv, slot_align, slot_bytes, Aapcs64Abi, Abi, ArgClass, CallingConv, RegClass,
    SysVAmd64Abi, Win64Abi,
};
use crate::diag::Position;
use crate::target::{Arch, Os, Target};
use crate::types::{TypeId, TypeKind, TypeTable};
use crate::units::{Align, ByteSize};

/// A register index in a convention's integer or floating-point argument file.
///
/// Convention mapping:
/// - System V AMD64: `Gp(0..6)` = RDI, RSI, RDX, RCX, R8, R9; `Fp(0..8)` = XMM0..XMM7
/// - Win64: `Gp(0..4)` = RCX, RDX, R8, R9; `Fp(0..4)` = XMM0..XMM3
/// - AAPCS64 / Darwin: `Gp(0..8)` = X0..X7; `Fp(0..8)` = V0..V7
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgReg {
    Gp(u8),
    Fp(u8),
}

/// One register piece of an argument passed directly in registers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RegPiece {
    /// Argument register carrying this piece.
    pub reg: ArgReg,
    /// Byte offset inside the argument value.
    pub byte_offset: u16,
    /// Number of bytes carried in this register (1..=16).
    pub bytes: u8,
}

/// Where a single parameter or argument travels across a call boundary.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ArgLoc {
    /// Zero-sized type (`struct {}`): occupies neither a register nor stack.
    Ignored,
    /// Passed directly in 1..=4 registers (scalar, `__int128`, `_Complex`, HFA,
    /// or register-classified composite).
    Regs {
        pieces: Vec<RegPiece>,
        /// For narrow integer parameters that require sign/zero extension:
        /// `Some(true)` = signed, `Some(false)` = unsigned.
        extend: Option<bool>,
    },
    /// Passed by value in the stack argument area at `offset` bytes from the
    /// area's base (`%rsp`/`sp` at the call site; `[fp + 16]` in the callee).
    Stack {
        offset: i64,
        bytes: ByteSize,
        align: Align,
        /// True when the stacked value is a floating-point / HFA value.
        is_fp: bool,
    },
    /// Passed as a pointer to a caller-allocated copy (AAPCS64 >16B composites,
    /// Win64 aggregates whose size is not 1/2/4/8 bytes). `ptr` is either
    /// `Regs([Gp(i)])` or `Stack { bytes: 8, align: 8, .. }`.
    ByRef {
        ptr: Box<ArgLoc>,
        size_bytes: ByteSize,
        align: Align,
    },
}

impl ArgLoc {
    /// Whether this argument occupies a stack slot (either by value or a
    /// stack-passed pointer to a copy).
    pub fn is_stack(&self) -> bool {
        match self {
            ArgLoc::Stack { .. } => true,
            ArgLoc::ByRef { ptr, .. } => ptr.is_stack(),
            _ => false,
        }
    }

    /// The byte offset from the argument area's base if this argument occupies
    /// a stack slot.
    pub fn stack_offset(&self) -> Option<i64> {
        match self {
            ArgLoc::Stack { offset, .. } => Some(*offset),
            ArgLoc::ByRef { ptr, .. } => ptr.stack_offset(),
            _ => None,
        }
    }

    /// Register pieces carried directly (for `Regs`, or the pointer's register
    /// for `ByRef`).
    pub fn reg_pieces(&self) -> &[RegPiece] {
        match self {
            ArgLoc::Regs { pieces, .. } => pieces,
            ArgLoc::ByRef { ptr, .. } => ptr.reg_pieces(),
            _ => &[],
        }
    }
}

/// How a function returns its result.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RetLoc {
    Void,
    Regs(Vec<RegPiece>),
    /// Returned via a hidden pointer:
    /// - `consumes_gp0 = true` on System V AMD64 (RDI) and Win64 (RCX)
    /// - `consumes_gp0 = false` on AAPCS64 (dedicated X8)
    Sret {
        consumes_gp0: bool,
        size_bytes: ByteSize,
        align: Align,
    },
    /// x86-64 x87 FPU return (`st(0)`, or `st(0)`+`st(1)` when `complex`).
    X87 {
        complex: bool,
    },
}

/// Complete, target-independent calling-convention layout for a signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallLayout {
    /// Placement of each parameter in signature order.
    pub args: Vec<ArgLoc>,
    /// Placement of the return value.
    pub ret: RetLoc,
    /// Unrounded end of the stacked argument area in bytes from its base.
    pub stack_end: i64,
    /// Alignment required for the outgoing stack argument area base (>= 16).
    pub stack_align: Align,
    /// Total outgoing area bytes rounded up to `stack_align`.
    pub stack_bytes: i64,
    /// GP argument registers consumed by named parameters (including sret in
    /// GP0 when `has_sret_before_params` is true).
    pub gp_used: u8,
    /// FP argument registers consumed by named parameters (System V `%al`,
    /// AAPCS64 NSRN).
    pub fp_used: u8,
    /// Byte offset from area base where variadic stack arguments begin.
    /// On Darwin arm64 this is `darwin_va_area_start(named_stack_end)`; on all
    /// other conventions it equals the unrounded end of named stacked args.
    pub named_stack_end: i64,
}

fn align_up_i64(at: i64, align: i64) -> i64 {
    debug_assert!(align > 0 && (align & (align - 1)) == 0);
    at.saturating_add(align - 1) & !(align - 1)
}

fn piece_bytes(total: ByteSize, at: usize) -> u8 {
    let rem = total.get().saturating_sub(at as u64);
    rem.clamp(1, 8) as u8
}

fn classify_ret_loc(
    conv: CallingConv,
    target: &Target,
    ret_type: TypeId,
    types: &TypeTable,
) -> RetLoc {
    let abi = get_abi_for_conv(conv, target);
    let consumes_gp0 = target.arch == Arch::X86_64;
    match abi.classify_return(ret_type, types) {
        ArgClass::Ignore => RetLoc::Void,
        ArgClass::X87 { size_bits } => RetLoc::X87 {
            complex: size_bits.get() > 128,
        },
        ArgClass::Indirect { align, size_bytes } => RetLoc::Sret {
            consumes_gp0,
            size_bytes,
            align,
        },
        ArgClass::Extend { size_bits, .. } => RetLoc::Regs(vec![RegPiece {
            reg: ArgReg::Gp(0),
            byte_offset: 0,
            bytes: (size_bits.get().div_ceil(8)).clamp(1, 8) as u8,
        }]),
        ArgClass::Hfa { base, count } => {
            let elem = base.bytes().get() as u8;
            let pieces = (0..count)
                .map(|i| RegPiece {
                    reg: ArgReg::Fp(i),
                    byte_offset: u16::from(i) * u16::from(elem),
                    bytes: elem,
                })
                .collect();
            RetLoc::Regs(pieces)
        }
        ArgClass::Direct { classes, .. } => {
            let total = types.byte_size(ret_type);
            let mut gp = 0u8;
            let mut fp = 0u8;
            let mut pieces = Vec::with_capacity(classes.len());
            // SSE+SSEUP: single SSE register carrying up to 16 bytes.
            if classes.len() == 1 && classes[0] == RegClass::Sse && total > ByteSize::new(8) {
                pieces.push(RegPiece {
                    reg: ArgReg::Fp(0),
                    byte_offset: 0,
                    bytes: total.get().min(16) as u8,
                });
            } else {
                for (i, class) in classes.iter().enumerate() {
                    let reg = match class {
                        RegClass::Sse => {
                            let r = ArgReg::Fp(fp);
                            fp += 1;
                            r
                        }
                        _ => {
                            let r = ArgReg::Gp(gp);
                            gp += 1;
                            r
                        }
                    };
                    pieces.push(RegPiece {
                        reg,
                        byte_offset: (i * 8) as u16,
                        bytes: piece_bytes(total, i * 8),
                    });
                }
            }
            RetLoc::Regs(pieces)
        }
        ArgClass::Stacked { .. } => {
            unreachable!("Stacked is a parameter-only class")
        }
    }
}

impl CallLayout {
    /// Compute the complete calling-convention layout for a signature.
    ///
    /// - `param_types`: types of the parameters/arguments in order.
    /// - `variadic_start`: index in `param_types` of the first unnamed
    ///   variadic argument (relevant for Apple ARM64 calls where all variadic
    ///   arguments are stacked). `None` for non-variadic calls or callee
    ///   parameter lists (which contain only named parameters).
    /// - `ret_type`: return type of the function.
    /// - `has_sret_before_params`: `true` on the callee side when a hidden
    ///   sret pointer precedes `param_types` in GP0 (System V / Win64). On
    ///   the caller side the linearizer already prepends the sret pointer to
    ///   `arg_types`, so callers pass `false`.
    #[allow(clippy::too_many_arguments)]
    pub fn compute(
        conv: CallingConv,
        target: &Target,
        param_types: &[TypeId],
        variadic_start: Option<usize>,
        ret_type: TypeId,
        has_sret_before_params: bool,
        types: &TypeTable,
        pos: Position,
    ) -> Self {
        match (conv, target.arch) {
            (CallingConv::Win64, Arch::X86_64) => {
                Self::win64(param_types, ret_type, has_sret_before_params, types, target)
            }
            (_, Arch::X86_64) => Self::sysv_amd64(
                param_types,
                ret_type,
                has_sret_before_params,
                types,
                target,
                pos,
            ),
            (_, Arch::Aarch64) => {
                Self::aapcs64(param_types, variadic_start, ret_type, types, target, pos)
            }
        }
    }

    /// System V AMD64 ABI layout (6 GP regs, 8 XMM regs, parameter-order stack).
    pub fn sysv_amd64(
        param_types: &[TypeId],
        ret_type: TypeId,
        has_sret_before_params: bool,
        types: &TypeTable,
        target: &Target,
        pos: Position,
    ) -> Self {
        const GP_REGS: u8 = 6;
        const FP_REGS: u8 = 8;

        let abi = SysVAmd64Abi::new();
        let ret = classify_ret_loc(CallingConv::C, target, ret_type, types);
        let mut gp_idx = u8::from(has_sret_before_params);
        let mut fp_idx = 0u8;
        let mut at: i64 = 0;
        let mut area_align: i32 = 16;
        let mut args = Vec::with_capacity(param_types.len());

        for &ty in param_types {
            let decays_to_ptr = matches!(types.kind(ty), TypeKind::Array | TypeKind::VaList);
            let ty_align = if decays_to_ptr {
                8
            } else {
                slot_align(types.align(ty))
            };
            area_align = area_align.max(ty_align);
            let class = abi.classify_param(ty, types);
            let loc = match class {
                ArgClass::Ignore => ArgLoc::Ignored,
                ArgClass::Indirect { size_bytes, .. } => {
                    let align_i64 = i64::from(ty_align.max(8));
                    let offset = align_up_i64(at, align_i64);
                    let slot = align_up_i64(slot_bytes(size_bytes, pos, "a stacked parameter"), 8);
                    at = offset.saturating_add(slot);
                    let is_fp =
                        types.kind(ty) == TypeKind::LongDouble && !types.is_complex_float(ty);
                    ArgLoc::Stack {
                        offset,
                        bytes: size_bytes,
                        align: Align::of_bytes(align_i64 as u64),
                        is_fp,
                    }
                }
                ArgClass::Extend { signed, size_bits } => {
                    if gp_idx < GP_REGS {
                        let reg = ArgReg::Gp(gp_idx);
                        gp_idx += 1;
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg,
                                byte_offset: 0,
                                bytes: (size_bits.get().div_ceil(8)).clamp(1, 8) as u8,
                            }],
                            extend: Some(signed),
                        }
                    } else {
                        let offset = align_up_i64(at, 8);
                        at = offset.saturating_add(8);
                        ArgLoc::Stack {
                            offset,
                            bytes: ByteSize::new(8),
                            align: Align::EIGHT,
                            is_fp: false,
                        }
                    }
                }
                ArgClass::Direct { classes, .. } => {
                    let gp_needed =
                        classes.iter().filter(|c| **c == RegClass::Integer).count() as u8;
                    let fp_needed = classes.iter().filter(|c| **c == RegClass::Sse).count() as u8;
                    if gp_idx + gp_needed <= GP_REGS && fp_idx + fp_needed <= FP_REGS {
                        let total = if matches!(types.kind(ty), TypeKind::Array | TypeKind::VaList)
                        {
                            ByteSize::new(8)
                        } else {
                            types.byte_size(ty)
                        };
                        let mut pieces = Vec::with_capacity(classes.len());
                        if classes.len() == 1
                            && classes[0] == RegClass::Sse
                            && total > ByteSize::new(8)
                        {
                            pieces.push(RegPiece {
                                reg: ArgReg::Fp(fp_idx),
                                byte_offset: 0,
                                bytes: total.get().min(16) as u8,
                            });
                            fp_idx += 1;
                        } else {
                            for (i, c) in classes.iter().enumerate() {
                                let reg = match c {
                                    RegClass::Sse => {
                                        let r = ArgReg::Fp(fp_idx);
                                        fp_idx += 1;
                                        r
                                    }
                                    _ => {
                                        let r = ArgReg::Gp(gp_idx);
                                        gp_idx += 1;
                                        r
                                    }
                                };
                                pieces.push(RegPiece {
                                    reg,
                                    byte_offset: (i * 8) as u16,
                                    bytes: piece_bytes(total, i * 8),
                                });
                            }
                        }
                        ArgLoc::Regs {
                            pieces,
                            extend: None,
                        }
                    } else {
                        // System V §3.2.3 step 5: an argument that does not fit
                        // goes to memory *whole* and consumes no registers.
                        let total = if matches!(types.kind(ty), TypeKind::Array | TypeKind::VaList)
                        {
                            ByteSize::new(8)
                        } else {
                            types
                                .byte_size(ty)
                                .max(ByteSize::from_usize(classes.len().max(1) * 8))
                        };
                        let align_i64 = i64::from(ty_align.max(8));
                        let offset = align_up_i64(at, align_i64);
                        let slot = align_up_i64(slot_bytes(total, pos, "a stacked parameter"), 8);
                        at = offset.saturating_add(slot);
                        let is_fp = (types.is_float(ty) && !types.is_complex_float(ty))
                            || (classes.len() == 1
                                && classes[0] == RegClass::Sse
                                && types.byte_size(ty) <= ByteSize::new(8));
                        ArgLoc::Stack {
                            offset,
                            bytes: total,
                            align: Align::of_bytes(align_i64 as u64),
                            is_fp,
                        }
                    }
                }
                ArgClass::Hfa { .. } | ArgClass::Stacked { .. } | ArgClass::X87 { .. } => {
                    unreachable!("non-SysV parameter class {class:?}")
                }
            };
            args.push(loc);
        }

        let stack_align = Align::of_bytes(area_align as u64);
        let stack_bytes = align_up_i64(at, i64::from(area_align));
        CallLayout {
            args,
            ret,
            stack_end: at,
            stack_align,
            stack_bytes,
            gp_used: gp_idx,
            fp_used: fp_idx,
            named_stack_end: at,
        }
    }

    /// Microsoft x64 (Win64 / `__attribute__((ms_abi))`) layout.
    ///
    /// Four unified register positions (`RCX`/`XMM0`, `RDX`/`XMM1`,
    /// `R8`/`XMM2`, `R9`/`XMM3`), 32-byte home space always reserved, and
    /// every parameter beyond position 3 placed at `8 * pos`.
    pub fn win64(
        param_types: &[TypeId],
        ret_type: TypeId,
        has_sret_before_params: bool,
        types: &TypeTable,
        target: &Target,
    ) -> Self {
        const REG_POSITIONS: usize = 4;

        let abi = Win64Abi::new();
        let ret = classify_ret_loc(CallingConv::Win64, target, ret_type, types);
        let mut pos_idx = usize::from(has_sret_before_params);
        let mut gp_used = u8::from(has_sret_before_params);
        let mut fp_used = 0u8;
        let mut args = Vec::with_capacity(param_types.len());

        for &ty in param_types {
            let class = abi.classify_param(ty, types);
            let loc = match class {
                ArgClass::Ignore => ArgLoc::Ignored,
                ArgClass::Indirect { align, size_bytes } => {
                    let ptr = if pos_idx < REG_POSITIONS {
                        let r = ArgReg::Gp(pos_idx as u8);
                        gp_used = gp_used.max((pos_idx + 1) as u8);
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: r,
                                byte_offset: 0,
                                bytes: 8,
                            }],
                            extend: None,
                        }
                    } else {
                        ArgLoc::Stack {
                            offset: (pos_idx * 8) as i64,
                            bytes: ByteSize::new(8),
                            align: Align::EIGHT,
                            is_fp: false,
                        }
                    };
                    pos_idx += 1;
                    ArgLoc::ByRef {
                        ptr: Box::new(ptr),
                        size_bytes,
                        align,
                    }
                }
                ArgClass::Extend { signed, size_bits } => {
                    let loc = if pos_idx < REG_POSITIONS {
                        let r = ArgReg::Gp(pos_idx as u8);
                        gp_used = gp_used.max((pos_idx + 1) as u8);
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: r,
                                byte_offset: 0,
                                bytes: (size_bits.get().div_ceil(8)).clamp(1, 8) as u8,
                            }],
                            extend: Some(signed),
                        }
                    } else {
                        ArgLoc::Stack {
                            offset: (pos_idx * 8) as i64,
                            bytes: ByteSize::new(8),
                            align: Align::EIGHT,
                            is_fp: false,
                        }
                    };
                    pos_idx += 1;
                    loc
                }
                ArgClass::Direct { classes, .. } => {
                    let is_sse = classes.first() == Some(&RegClass::Sse);
                    let bytes = if types.kind(ty) == TypeKind::Array {
                        8
                    } else {
                        types.byte_size(ty).get().clamp(1, 8) as u8
                    };
                    let loc = if pos_idx < REG_POSITIONS {
                        let r = if is_sse {
                            fp_used = fp_used.max((pos_idx + 1) as u8);
                            ArgReg::Fp(pos_idx as u8)
                        } else {
                            gp_used = gp_used.max((pos_idx + 1) as u8);
                            ArgReg::Gp(pos_idx as u8)
                        };
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: r,
                                byte_offset: 0,
                                bytes,
                            }],
                            extend: None,
                        }
                    } else {
                        ArgLoc::Stack {
                            offset: (pos_idx * 8) as i64,
                            bytes: ByteSize::new(8),
                            align: Align::EIGHT,
                            is_fp: is_sse,
                        }
                    };
                    pos_idx += 1;
                    loc
                }
                ArgClass::Hfa { .. } | ArgClass::Stacked { .. } | ArgClass::X87 { .. } => {
                    unreachable!("non-Win64 parameter class {class:?}")
                }
            };
            args.push(loc);
        }

        let positions = pos_idx.max(REG_POSITIONS);
        let stack_end = (positions * 8) as i64;
        let stack_bytes = align_up_i64(stack_end, 16);
        CallLayout {
            args,
            ret,
            stack_end,
            stack_align: Align::of_bytes(16),
            stack_bytes,
            gp_used,
            fp_used,
            named_stack_end: stack_end,
        }
    }

    /// AAPCS64 (Linux/FreeBSD) and Apple ARM64 PCS (Darwin) layout.
    ///
    /// On macOS (`Os::MacOS`), named arguments pack naturally
    /// (`StackedArgs::Natural`), 16-byte-aligned GP pairs skip even-register
    /// rounding, and every argument at `index >= variadic_start` is placed on
    /// the stack using [`darwin_va_slot`] starting at
    /// [`darwin_va_area_start`].
    pub fn aapcs64(
        param_types: &[TypeId],
        variadic_start: Option<usize>,
        ret_type: TypeId,
        types: &TypeTable,
        target: &Target,
        pos: Position,
    ) -> Self {
        const REGS: usize = 8;

        let is_darwin = target.os == Os::MacOS;
        let stacked = StackedArgs::of(target);
        let abi = Aapcs64Abi::for_os(target.os);
        let ret = classify_ret_loc(CallingConv::C, target, ret_type, types);
        let va_start = if is_darwin {
            variadic_start.unwrap_or(param_types.len())
        } else {
            param_types.len()
        };

        let mut ngrn = 0usize;
        let mut nsrn = 0usize;
        let mut at: i64 = 0;
        let mut max_align: i32 = 16;
        let mut args = Vec::with_capacity(param_types.len());

        // Named parameters (or all parameters on non-Darwin targets).
        for &ty in &param_types[..va_start.min(param_types.len())] {
            let class = abi.classify_param(ty, types);
            let place_stack = |at: &mut i64, max_align: &mut i32, fp: bool| -> ArgLoc {
                let slot = stacked.slot(types, ty);
                let (offset, end) = slot.place(*at);
                *at = end;
                *max_align = (*max_align).max(slot_align(slot.align));
                ArgLoc::Stack {
                    offset,
                    bytes: slot.bytes,
                    align: slot.align,
                    is_fp: fp,
                }
            };
            let loc = match class {
                ArgClass::Ignore => ArgLoc::Ignored,
                ArgClass::Direct { classes, .. }
                    if classes.len() == 1 && classes[0] == RegClass::Sse =>
                {
                    let loc = if nsrn < REGS {
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: ArgReg::Fp(nsrn as u8),
                                byte_offset: 0,
                                bytes: types.byte_size(ty).get().clamp(1, 16) as u8,
                            }],
                            extend: None,
                        }
                    } else {
                        place_stack(&mut at, &mut max_align, true)
                    };
                    nsrn = (nsrn + 1).min(REGS);
                    loc
                }
                ArgClass::Hfa { base, count } => {
                    let count_usize = count as usize;
                    if nsrn + count_usize <= REGS {
                        let elem = base.bytes().get() as u8;
                        let pieces = (0..count)
                            .map(|k| RegPiece {
                                reg: ArgReg::Fp((nsrn + k as usize) as u8),
                                byte_offset: u16::from(k) * u16::from(elem),
                                bytes: elem,
                            })
                            .collect();
                        nsrn += count_usize;
                        ArgLoc::Regs {
                            pieces,
                            extend: None,
                        }
                    } else {
                        nsrn = REGS;
                        place_stack(&mut at, &mut max_align, true)
                    }
                }
                ArgClass::Direct { classes, .. }
                    if classes.len() == 2 && classes.iter().all(|c| *c == RegClass::Integer) =>
                {
                    match gr_run_start(types, ty, ngrn, 2, REGS, stacked) {
                        Some(first) => {
                            ngrn = first + 2;
                            let total = types.byte_size(ty);
                            ArgLoc::Regs {
                                pieces: vec![
                                    RegPiece {
                                        reg: ArgReg::Gp(first as u8),
                                        byte_offset: 0,
                                        bytes: piece_bytes(total, 0),
                                    },
                                    RegPiece {
                                        reg: ArgReg::Gp((first + 1) as u8),
                                        byte_offset: 8,
                                        bytes: piece_bytes(total, 8),
                                    },
                                ],
                                extend: None,
                            }
                        }
                        None => {
                            ngrn = REGS;
                            place_stack(&mut at, &mut max_align, false)
                        }
                    }
                }
                ArgClass::Indirect { align, size_bytes } => {
                    let ptr = if ngrn < REGS {
                        let r = ArgReg::Gp(ngrn as u8);
                        ngrn += 1;
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: r,
                                byte_offset: 0,
                                bytes: 8,
                            }],
                            extend: None,
                        }
                    } else {
                        let (offset, end) = StackSlot::POINTER.place(at);
                        at = end;
                        ArgLoc::Stack {
                            offset,
                            bytes: ByteSize::new(8),
                            align: Align::EIGHT,
                            is_fp: false,
                        }
                    };
                    ArgLoc::ByRef {
                        ptr: Box::new(ptr),
                        size_bytes,
                        align,
                    }
                }
                ArgClass::Stacked { .. } => {
                    ngrn = REGS;
                    place_stack(&mut at, &mut max_align, false)
                }
                ArgClass::Extend { signed, size_bits } => {
                    if ngrn < REGS {
                        let r = ArgReg::Gp(ngrn as u8);
                        ngrn += 1;
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: r,
                                byte_offset: 0,
                                bytes: (size_bits.get().div_ceil(8)).clamp(1, 8) as u8,
                            }],
                            extend: Some(signed),
                        }
                    } else {
                        place_stack(&mut at, &mut max_align, false)
                    }
                }
                ArgClass::Direct { .. } => {
                    if ngrn < REGS {
                        let r = ArgReg::Gp(ngrn as u8);
                        ngrn += 1;
                        let bytes = if types.kind(ty) == TypeKind::Array {
                            8
                        } else {
                            types.byte_size(ty).get().clamp(1, 8) as u8
                        };
                        ArgLoc::Regs {
                            pieces: vec![RegPiece {
                                reg: r,
                                byte_offset: 0,
                                bytes,
                            }],
                            extend: None,
                        }
                    } else {
                        place_stack(&mut at, &mut max_align, false)
                    }
                }
                ArgClass::X87 { .. } => unreachable!("X87 is x86-64 only"),
            };
            args.push(loc);
        }

        let named_stack_end = if is_darwin {
            darwin_va_area_start(at)
        } else {
            at
        };

        // Darwin variadic arguments: every argument goes on the stack starting
        // at `named_stack_end`, aligned by `darwin_va_slot`.
        if is_darwin && va_start < param_types.len() {
            at = named_stack_end;
            for &ty in &param_types[va_start..] {
                let class = abi.classify_param(ty, types);
                if matches!(class, ArgClass::Ignore) {
                    args.push(ArgLoc::Ignored);
                    continue;
                }
                let slot = darwin_va_slot(pos, types, ty, target);
                let (offset, end) = slot.place(at);
                at = end;
                max_align = max_align.max(slot_align(slot.align));
                let loc = match class {
                    ArgClass::Indirect { align, size_bytes } => ArgLoc::ByRef {
                        ptr: Box::new(ArgLoc::Stack {
                            offset,
                            bytes: ByteSize::new(8),
                            align: Align::EIGHT,
                            is_fp: false,
                        }),
                        size_bytes,
                        align,
                    },
                    ArgClass::Hfa { base, count } => ArgLoc::Stack {
                        offset,
                        bytes: ByteSize::new(base.bytes().get() * u64::from(count)),
                        align: slot.align,
                        is_fp: true,
                    },
                    _ => ArgLoc::Stack {
                        offset,
                        bytes: types.byte_size(ty).min(slot.bytes),
                        align: slot.align,
                        is_fp: types.is_float(ty) && !types.is_complex_float(ty),
                    },
                };
                args.push(loc);
            }
        }

        let stack_align = Align::of_bytes(max_align as u64);
        let stack_bytes = align_up_i64(at, i64::from(max_align));
        CallLayout {
            args,
            ret,
            stack_end: at,
            stack_align,
            stack_bytes,
            gp_used: ngrn.min(REGS) as u8,
            fp_used: nsrn.min(REGS) as u8,
            named_stack_end,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::strings::StringTable;
    use crate::types::{CompositeType, StructMember, Type};

    fn make_struct(
        types: &mut TypeTable,
        strings: &mut StringTable,
        fields: Vec<(TypeId, u64)>,
        size: u64,
        align: u64,
    ) -> TypeId {
        let members = fields
            .into_iter()
            .enumerate()
            .map(|(i, (typ, offset))| StructMember {
                name: strings.intern(&format!("f{i}")),
                typ,
                offset: ByteSize::new(offset),
                bit_offset: None,
                bit_width: None,
                access_bytes: None,
                align: crate::types::MemberAlign::default(),
            })
            .collect();
        let mut comp = CompositeType::incomplete(None);
        comp.members = members;
        comp.size = ByteSize::new(size);
        comp.align = Align::of_bytes(align);
        comp.member_align = Align::of_bytes(align);
        comp.is_complete = true;
        types.intern(Type::struct_type(comp))
    }

    fn gp(r: u8, off: u16, bytes: u8) -> RegPiece {
        RegPiece {
            reg: ArgReg::Gp(r),
            byte_offset: off,
            bytes,
        }
    }

    fn fp(r: u8, off: u16, bytes: u8) -> RegPiece {
        RegPiece {
            reg: ArgReg::Fp(r),
            byte_offset: off,
            bytes,
        }
    }

    /// TEST-6 golden table: System V AMD64 calling convention.
    /// Verified against gcc 13.3 & clang 18.1 x86-64 Linux.
    #[test]
    fn golden_sysv_amd64_layout() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let mut types = TypeTable::new(&target);
        let mut strings = StringTable::new();
        let pos = Position::default();
        let (long_id, double_id, float128_id) = (types.long_id, types.double_id, types.float128_id);

        let empty = make_struct(&mut types, &mut strings, vec![], 0, 1);
        let mixed = make_struct(
            &mut types,
            &mut strings,
            vec![(long_id, 0), (double_id, 8)],
            16,
            8,
        );
        let big = make_struct(
            &mut types,
            &mut strings,
            vec![(long_id, 0), (long_id, 8), (long_id, 16)],
            24,
            8,
        );
        let q_struct = make_struct(&mut types, &mut strings, vec![(float128_id, 0)], 16, 16);

        // 1. Mixed scalars, empty struct, mixed GP+SSE struct, __int128 overflow
        //    (step 5: __int128 at gp=5 does NOT fit, goes whole to stack and
        //    leaves GP5 available for trailing `int`!).
        let params = vec![
            types.int_id,        // GP0 (rdi)
            empty,               // Ignored
            mixed,               // GP1 (rsi) + FP0 (xmm0)
            q_struct,            // FP1 (xmm1, 16 bytes SSE+SSEUP)
            types.long_id,       // GP2 (rdx)
            types.long_id,       // GP3 (rcx)
            types.long_id,       // GP4 (r8)
            types.int128_id,     // only GP5 left -> Stack @ 0 (align 16, 16B); GP5 still free!
            types.int_id,        // GP5 (r9)!!
            types.longdouble_id, // Stack @ 16 (align 16, 16B)
            big,                 // Stack @ 32 (align 8, 24B)
            types.double_id,     // FP2 (xmm2)
        ];
        let layout = CallLayout::compute(
            CallingConv::C,
            &target,
            &params,
            None,
            types.int_id,
            false,
            &types,
            pos,
        );

        assert_eq!(layout.gp_used, 6);
        assert_eq!(layout.fp_used, 3);
        assert_eq!(
            layout.args[0],
            ArgLoc::Regs {
                pieces: vec![gp(0, 0, 4)],
                extend: None
            }
        );
        assert_eq!(layout.args[1], ArgLoc::Ignored);
        assert_eq!(
            layout.args[2],
            ArgLoc::Regs {
                pieces: vec![gp(1, 0, 8), fp(0, 8, 8)],
                extend: None
            }
        );
        assert_eq!(
            layout.args[3],
            ArgLoc::Regs {
                pieces: vec![fp(1, 0, 16)],
                extend: None
            }
        );
        assert_eq!(
            layout.args[7],
            ArgLoc::Stack {
                offset: 0,
                bytes: ByteSize::new(16),
                align: Align::of_bytes(16),
                is_fp: false,
            }
        );
        assert_eq!(
            layout.args[8],
            ArgLoc::Regs {
                pieces: vec![gp(5, 0, 4)],
                extend: None
            }
        );
        assert_eq!(
            layout.args[9],
            ArgLoc::Stack {
                offset: 16,
                bytes: ByteSize::new(16),
                align: Align::of_bytes(16),
                is_fp: true,
            }
        );
        assert_eq!(
            layout.args[10],
            ArgLoc::Stack {
                offset: 32,
                bytes: ByteSize::new(24),
                align: Align::EIGHT,
                is_fp: false,
            }
        );
        assert_eq!(
            layout.args[11],
            ArgLoc::Regs {
                pieces: vec![fp(2, 0, 8)],
                extend: None
            }
        );
        assert_eq!(layout.stack_end, 56);
        assert_eq!(layout.stack_bytes, 64);

        // 2. Callee with sret reserves GP0 (rdi), shifting param 0 to GP1 (rsi).
        let sret_layout = CallLayout::compute(
            CallingConv::C,
            &target,
            &[types.int_id, types.double_id],
            None,
            big,
            true,
            &types,
            pos,
        );
        assert_eq!(
            sret_layout.ret,
            RetLoc::Sret {
                consumes_gp0: true,
                size_bytes: ByteSize::new(24),
                align: Align::EIGHT,
            }
        );
        assert_eq!(sret_layout.gp_used, 2);
        assert_eq!(sret_layout.fp_used, 1);
        assert_eq!(
            sret_layout.args[0],
            ArgLoc::Regs {
                pieces: vec![gp(1, 0, 4)],
                extend: None
            }
        );
        assert_eq!(
            sret_layout.args[1],
            ArgLoc::Regs {
                pieces: vec![fp(0, 0, 8)],
                extend: None
            }
        );

        // 3. `va_list` decays to a pointer (1 GP register) on System V AMD64.
        let va_layout = CallLayout::compute(
            CallingConv::C,
            &target,
            &[types.int_id, types.va_list_id],
            None,
            types.int_id,
            false,
            &types,
            pos,
        );
        assert_eq!(
            va_layout.args[1],
            ArgLoc::Regs {
                pieces: vec![gp(1, 0, 8)],
                extend: None
            }
        );

        // 4. Non-8B-multiple MEMORY-class named param rounds `named_stack_end`
        //    up to an 8-byte boundary so `va_start` overflow_arg_area agrees
        //    with the caller's first variadic slot.
        let char_arr_20 = types.intern(Type::array(types.char_id, 20));
        let s20 = make_struct(&mut types, &mut strings, vec![(char_arr_20, 0)], 20, 1);
        let s20_layout = CallLayout::compute(
            CallingConv::C,
            &target,
            &[s20],
            None,
            types.int_id,
            false,
            &types,
            pos,
        );
        assert_eq!(s20_layout.args[0].stack_offset(), Some(0));
        assert_eq!(s20_layout.named_stack_end, 24);
    }

    /// TEST-6 golden table: Microsoft x64 / Win64 calling convention.
    #[test]
    fn golden_win64_layout() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let mut types = TypeTable::new(&target);
        let mut strings = StringTable::new();
        let pos = Position::default();
        let int_id = types.int_id;

        let s4 = make_struct(&mut types, &mut strings, vec![(int_id, 0)], 4, 4);
        let s12 = make_struct(
            &mut types,
            &mut strings,
            vec![(int_id, 0), (int_id, 4), (int_id, 8)],
            12,
            4,
        );

        let params = vec![
            types.int_id,    // pos 0: RCX (Gp(0))
            types.double_id, // pos 1: XMM1 (Fp(1))
            s4,              // pos 2: R8 (Gp(2))
            s12,             // pos 3: ByRef in R9 (Gp(3))
            types.float_id,  // pos 4: Stack @ 32
            s12,             // pos 5: ByRef in Stack @ 40
        ];
        let layout = CallLayout::compute(
            CallingConv::Win64,
            &target,
            &params,
            None,
            s12,
            false,
            &types,
            pos,
        );

        assert_eq!(
            layout.ret,
            RetLoc::Sret {
                consumes_gp0: true,
                size_bytes: ByteSize::new(12),
                align: Align::of_bytes(4),
            }
        );
        assert_eq!(
            layout.args[0],
            ArgLoc::Regs {
                pieces: vec![gp(0, 0, 4)],
                extend: None
            }
        );
        assert_eq!(
            layout.args[1],
            ArgLoc::Regs {
                pieces: vec![fp(1, 0, 8)],
                extend: None
            }
        );
        assert_eq!(
            layout.args[2],
            ArgLoc::Regs {
                pieces: vec![gp(2, 0, 4)],
                extend: None
            }
        );
        assert_eq!(
            layout.args[3],
            ArgLoc::ByRef {
                ptr: Box::new(ArgLoc::Regs {
                    pieces: vec![gp(3, 0, 8)],
                    extend: None
                }),
                size_bytes: ByteSize::new(12),
                align: Align::of_bytes(4),
            }
        );
        assert_eq!(
            layout.args[4],
            ArgLoc::Stack {
                offset: 32,
                bytes: ByteSize::new(8),
                align: Align::EIGHT,
                is_fp: true,
            }
        );
        assert_eq!(
            layout.args[5],
            ArgLoc::ByRef {
                ptr: Box::new(ArgLoc::Stack {
                    offset: 40,
                    bytes: ByteSize::new(8),
                    align: Align::EIGHT,
                    is_fp: false,
                }),
                size_bytes: ByteSize::new(12),
                align: Align::of_bytes(4),
            }
        );
        assert_eq!(layout.stack_end, 48);
        assert_eq!(layout.stack_bytes, 48);
    }

    /// TEST-6 golden table: AAPCS64 Linux vs Apple ARM64 PCS (named & variadic).
    /// Verified against aarch64-linux-gnu-gcc 13.3 and clang --target=arm64-apple-darwin.
    #[test]
    fn golden_aapcs64_linux_and_darwin_layout() {
        let pos = Position::default();

        // --- Linux AAPCS64 ---
        let linux = Target::new(Arch::Aarch64, Os::Linux);
        let mut lt = TypeTable::new(&linux);
        let mut strings = StringTable::new();
        let (l_float, l_long) = (lt.float_id, lt.long_id);
        let l_empty = make_struct(&mut lt, &mut strings, vec![], 0, 1);
        let l_hfa3 = make_struct(
            &mut lt,
            &mut strings,
            vec![(l_float, 0), (l_float, 4), (l_float, 8)],
            12,
            4,
        );
        let l_big = make_struct(
            &mut lt,
            &mut strings,
            vec![(l_long, 0), (l_long, 8), (l_long, 16)],
            24,
            8,
        );
        let l_params = vec![
            lt.long_id,   // x0
            lt.int128_id, // Linux rounds NGRN 1->2: (x2, x3)
            l_empty,      // Ignored
            l_hfa3,       // v0, v1, v2
            l_big,        // ByRef in x4
            lt.long_id,   // x5
            lt.long_id,   // x6
            lt.int128_id, // NGRN=7 -> doesn't fit -> Stack @ 0 (align 16), NGRN=8!
            lt.char_id,   // Stack @ 16 (granule 8B on Linux!)
            lt.short_id,  // Stack @ 24
        ];
        let ll = CallLayout::compute(
            CallingConv::C,
            &linux,
            &l_params,
            None,
            l_big,
            false,
            &lt,
            pos,
        );
        assert_eq!(
            ll.ret,
            RetLoc::Sret {
                consumes_gp0: false,
                size_bytes: ByteSize::new(24),
                align: Align::EIGHT,
            }
        );
        assert_eq!(ll.gp_used, 8);
        assert_eq!(ll.fp_used, 3);
        assert_eq!(
            ll.args[1],
            ArgLoc::Regs {
                pieces: vec![gp(2, 0, 8), gp(3, 8, 8)],
                extend: None
            }
        );
        assert_eq!(
            ll.args[3],
            ArgLoc::Regs {
                pieces: vec![fp(0, 0, 4), fp(1, 4, 4), fp(2, 8, 4)],
                extend: None
            }
        );
        assert_eq!(
            ll.args[4],
            ArgLoc::ByRef {
                ptr: Box::new(ArgLoc::Regs {
                    pieces: vec![gp(4, 0, 8)],
                    extend: None
                }),
                size_bytes: ByteSize::new(24),
                align: Align::EIGHT,
            }
        );
        assert_eq!(ll.args[7].stack_offset(), Some(0));
        assert_eq!(ll.args[8].stack_offset(), Some(16));
        assert_eq!(ll.args[9].stack_offset(), Some(24));

        // --- Apple ARM64 PCS (Darwin named) ---
        let darwin = Target::new(Arch::Aarch64, Os::MacOS);
        let mut dt = TypeTable::new(&darwin);
        let d_long = dt.long_id;
        let d_big = make_struct(
            &mut dt,
            &mut strings,
            vec![(d_long, 0), (d_long, 8), (d_long, 16)],
            24,
            8,
        );
        let d_params = vec![
            dt.long_id,   // x0
            dt.int128_id, // Darwin does NOT round to even: (x1, x2)!
            dt.long_id,   // x3
            dt.long_id,   // x4
            dt.long_id,   // x5
            dt.long_id,   // x6
            dt.long_id,   // x7
            dt.char_id,   // Stack @ 0 (1B natural)
            dt.short_id,  // Stack @ 2 (2B natural)
            dt.int_id,    // Stack @ 4 (4B natural)
            dt.int128_id, // Stack @ 16 (16B aligned)
        ];
        let dl = CallLayout::compute(
            CallingConv::C,
            &darwin,
            &d_params,
            None,
            dt.int_id,
            false,
            &dt,
            pos,
        );
        assert_eq!(
            dl.args[1],
            ArgLoc::Regs {
                pieces: vec![gp(1, 0, 8), gp(2, 8, 8)],
                extend: None
            }
        );
        assert_eq!(
            dl.args[2],
            ArgLoc::Regs {
                pieces: vec![gp(3, 0, 8)],
                extend: None
            }
        );
        assert_eq!(dl.args[7].stack_offset(), Some(0));
        assert_eq!(dl.args[8].stack_offset(), Some(2));
        assert_eq!(dl.args[9].stack_offset(), Some(4));
        assert_eq!(dl.args[10].stack_offset(), Some(16));

        // --- Apple ARM64 PCS (Darwin variadic) ---
        let dva_params = vec![
            dt.int_id,            // named: x0
            dt.int_id,            // variadic: Stack @ 0 (8B granule)
            dt.int128_id,         // variadic: Stack @ 16 (16B aligned, 16B)
            d_big,                // variadic: ByRef ptr at Stack @ 32 (8B)
            dt.complex_double_id, // variadic: Stack @ 40 (16B)
        ];
        let dval = CallLayout::compute(
            CallingConv::C,
            &darwin,
            &dva_params,
            Some(1),
            dt.long_id,
            false,
            &dt,
            pos,
        );
        assert_eq!(dval.gp_used, 1);
        assert_eq!(dval.named_stack_end, 0);
        assert_eq!(
            dval.args[0],
            ArgLoc::Regs {
                pieces: vec![gp(0, 0, 4)],
                extend: None
            }
        );
        assert_eq!(dval.args[1].stack_offset(), Some(0));
        assert_eq!(dval.args[2].stack_offset(), Some(16));
        assert_eq!(dval.args[3].stack_offset(), Some(32));
        assert_eq!(dval.args[4].stack_offset(), Some(40));
        assert_eq!(dval.stack_end, 56);
        assert_eq!(dval.stack_bytes, 64);
    }
}
