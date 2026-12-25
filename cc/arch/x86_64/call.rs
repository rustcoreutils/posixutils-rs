//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 Call Code Generation
//

use super::codegen::X86_64CodeGen;
use super::lir::{GpOperand, MemAddr, ShiftCount, X86Inst, XmmOperand};
use super::regalloc::{Loc, Reg, XmmReg};
use crate::abi::{ArgClass, RegClass};
use crate::arch::eh::CallArgsArea;
use crate::arch::lir::{complex_fp_info, FpFormat, OperandSize, Symbol};
use crate::ir::{Instruction, PseudoId};
use crate::types::{TypeKind, TypeTable};
use crate::units::{Bits, ByteSize};
use std::collections::HashMap;

/// Information about call argument classification, backed by [`CallLayout`].
pub(super) struct CallArgInfo {
    /// Unified ABI placement for every argument in `insn.src`.
    pub layout: crate::abi::CallLayout,
    /// Indices of arguments that go on the stack.
    pub stack_arg_indices: Vec<usize>,
    /// Byte offset of each stacked argument from the outgoing area's base.
    pub stack_offsets: Vec<i64>,
    /// Total bytes to reserve, rounded to the call area's alignment (0 if
    /// rejected as overflowing `MAX_FRAME_BYTES`).
    pub stack_bytes: i64,
}

/// The largest block this back end copies with unrolled moves; past it,
/// `rep movsq`. It is the bound the IR puts on an expanded `memcpy`, for the
/// same reason: one load/store pair per eightbyte made a 600 MB argument 75
/// million instructions and tens of gigabytes of compiler memory.
pub(super) const UNROLL_LIMIT_BYTES: ByteSize = crate::ir::memexpand::INLINE_LIMIT_BYTES;

/// Where [`X86_64CodeGen::emit_rep_movsq`] writes.
///
/// The helper pushes three registers, which moves `%rsp`, so a destination in
/// the outgoing argument area has to be named rather than handed over as an
/// address the caller already computed.
pub(super) enum BlockDst {
    /// A byte offset in the outgoing argument area, addressed through `%rsp`;
    /// the helper adds what its own pushes moved `%rsp` by.
    OutgoingArg(i64),
    /// Any address `%rsp` moving does not disturb -- a frame slot, or a
    /// register holding a pointer. It must not be built on `%rsp`, `%rdi`,
    /// `%rsi` or `%rcx`.
    At(MemAddr),
}

impl X86_64CodeGen {
    /// Copy `qwords` eightbytes from `src` to `dst`, with `rep movsq`.
    ///
    /// This is the back end's bulk block move: it cannot synthesize a call to
    /// `memcpy`, and one load/store pair per eightbyte is linear in the object,
    /// which is what made a 600 MB argument 75 million instructions.
    ///
    /// RDI, RSI and RCX -- which `rep movsq` needs -- may hold live values:
    /// the register arguments of a call are set up *after* its stacked ones,
    /// and a `va_arg` sits in the middle of a function. They are saved around
    /// the copy with `push`/`pop`, which touch no flags. `src` is read into RSI
    /// before RDI or RCX is written, so it may be addressed through any of the
    /// three; the destination may not.
    pub(super) fn emit_rep_movsq(&mut self, src: MemAddr, dst: BlockDst, qwords: i64) {
        let saved = [Reg::Rdi, Reg::Rsi, Reg::Rcx];
        for r in saved {
            self.push_saved(r);
        }
        self.push_lir(X86Inst::Lea {
            addr: src,
            dst: Reg::Rsi,
        });
        let dst_addr = match dst {
            BlockDst::OutgoingArg(off) => MemAddr::BaseOffset {
                base: Reg::Rsp,
                offset: off + 8 * saved.len() as i64,
            },
            BlockDst::At(addr) => addr,
        };
        self.push_lir(X86Inst::Lea {
            addr: dst_addr,
            dst: Reg::Rdi,
        });
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Imm(qwords),
            dst: GpOperand::Reg(Reg::Rcx),
        });
        self.push_lir(X86Inst::RepMovsq);
        for r in saved.into_iter().rev() {
            self.pop_saved(r);
        }
    }

    /// Copy the `bytes` bytes of the object at `[src]` into the outgoing
    /// argument area at `dst_off(%rsp)`.
    ///
    /// Both sides move `block_chunks`'s widths. The argument area really is
    /// allocated in whole eightbytes, so an eight-byte *write* at every offset
    /// the object covers would be within it -- but the source is the object,
    /// and reading eight bytes of a twelve-byte struct at offset eight reads
    /// four that belong to whatever follows it, which faults when the object
    /// ends a page. It is the same hazard [`Self::load_object_bytes`] carries,
    /// and the same answer; the bytes of the slot the object does not reach are
    /// left alone, which the psABI allows because nothing in the callee reads
    /// them.
    ///
    /// Past [`UNROLL_LIMIT_BYTES`] the whole eightbytes go through `rep movsq`
    /// and only the ragged tail is unrolled.
    fn emit_stack_arg_copy(&mut self, src: Reg, dst_off: i64, bytes: ByteSize) {
        let mut at = 0;
        let mut rest = bytes;
        if bytes > UNROLL_LIMIT_BYTES {
            let qwords = bytes.to_i64() / 8;
            let from = MemAddr::BaseOffset {
                base: src,
                offset: 0,
            };
            self.emit_rep_movsq(from, BlockDst::OutgoingArg(dst_off), qwords);
            at = qwords * 8;
            rest = ByteSize::new(bytes.get() % 8);
        }
        for (off, chunk) in crate::ir::memexpand::block_chunks(rest) {
            let size = OperandSize::from_bits(chunk.bits());
            let byte = at + off;
            self.push_lir(X86Inst::Mov {
                size,
                src: GpOperand::Mem(MemAddr::BaseOffset {
                    base: src,
                    offset: byte,
                }),
                dst: GpOperand::Reg(Reg::Rax),
            });
            self.push_lir(X86Inst::Mov {
                size,
                src: GpOperand::Reg(Reg::Rax),
                dst: GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rsp,
                    offset: dst_off + byte,
                }),
            });
        }
    }

    /// Classify call arguments into register vs stack arguments using the
    /// shared [`crate::abi::CallLayout::sysv_amd64`] calculation.
    pub(super) fn classify_call_args(&self, insn: &Instruction, types: &TypeTable) -> CallArgInfo {
        let param_types: Vec<crate::types::TypeId> = insn
            .src
            .iter()
            .enumerate()
            .map(|(i, &arg)| {
                insn.extra().arg_types.get(i).copied().unwrap_or_else(|| {
                    if matches!(self.get_location(arg), Loc::Xmm(_) | Loc::FImm(..)) {
                        types.double_id
                    } else {
                        types.long_id
                    }
                })
            })
            .collect();
        let ret_type = insn.typ.unwrap_or(types.void_id);
        let pos = insn.pos.unwrap_or(self.base.func_pos);
        let layout = crate::abi::CallLayout::sysv_amd64(
            &param_types,
            ret_type,
            false,
            types,
            &self.base.target,
            pos,
        );

        let mut stack_arg_indices = Vec::new();
        let mut stack_offsets = Vec::new();
        for (i, loc) in layout.args.iter().enumerate() {
            if let Some(off) = loc.stack_offset() {
                stack_arg_indices.push(i);
                stack_offsets.push(off);
            }
        }

        let limit = crate::types::TypeTable::MAX_FRAME_BYTES;
        let (stack_offsets, stack_bytes) = if layout.stack_bytes <= limit {
            (stack_offsets, layout.stack_bytes)
        } else {
            crate::diag::error_args(
                pos,
                "this call's stacked arguments need {0} bytes, past the {1} bytes \
                 a stack frame can address",
                &[&layout.stack_bytes.to_string(), &limit.to_string()],
            );
            (vec![0; stack_offsets.len()], 0)
        };

        CallArgInfo {
            layout,
            stack_arg_indices,
            stack_offsets,
            stack_bytes,
        }
    }

    /// Push stack arguments in reverse order (returns number of args pushed)
    pub(super) fn push_stack_args(
        &mut self,
        insn: &Instruction,
        info: &CallArgInfo,
        types: &TypeTable,
    ) -> i64 {
        if info.stack_bytes == 0 {
            return 0;
        }
        // Reserve the whole outgoing area at once, then write each argument at
        // the offset the layout gave it. Pushing in reverse could not express a
        // gap between two arguments, which is what an alignment boundary is.
        self.emit_call_area(info.stack_bytes);
        self.base.sp_lowered(info.stack_bytes);
        for (n, &i) in info.stack_arg_indices.iter().enumerate() {
            let base_off = info.stack_offsets[n];
            let arg = insn.src[i];
            let arg_type = insn.extra().arg_types.get(i).copied();

            // MEMORY class first: a large aggregate, a `long double _Complex`,
            // or any complex value that ran out of registers — reaching this
            // loop at all means it is going to memory. The arg pseudo holds the
            // value's address; copy it to the stack a qword at a time. Checked
            // ahead of the FP tests because a complex type carries its base's
            // kind, so `long double _Complex` would otherwise be mistaken for a
            // 16-byte scalar long double and only half of it copied.
            if let Some(bytes) = arg_type.and_then(|t| {
                crate::arch::lir::memory_class_bytes(types, t)
                    .or_else(|| types.is_complex(t).then(|| types.byte_size(t)))
                    // A register-pair struct that ran out of registers goes on
                    // the stack *whole*. Without this it fell through to the
                    // scalar path below and pushed eight bytes of a sixteen-byte
                    // value -- the callee then read half of it plus whatever
                    // followed.
                    .or_else(|| {
                        crate::abi::struct_param_classes(t, types).map(|_| types.byte_size(t))
                    })
            }) {
                let base = self.address_of_pseudo(arg);
                self.emit_stack_arg_copy(base, base_off, bytes);
                continue;
            }

            let is_fp = if let Some(typ) = arg_type {
                types.is_float(typ)
            } else {
                let arg_loc = self.get_location(arg);
                matches!(arg_loc, Loc::Xmm(_) | Loc::FImm(..))
            };

            if is_fp {
                let fp_size = arg_type.map_or(Bits::new(64), |t| types.value_bits(t));
                // The *type* decides the register format: x87 extended and
                // binary128 are both 128 bits wide here, and only the type
                // tells them apart.
                let fp_fmt = self.fp_format(arg_type, fp_size, types);
                let is_longdouble = arg_type.is_some_and(|t| types.kind(t) == TypeKind::LongDouble);

                // Long double uses x87, needs 16 bytes on stack
                if is_longdouble {
                    let src_addr = self.get_x87_mem_addr(arg);
                    self.push_lir(X86Inst::X87Load { addr: src_addr });
                    self.push_lir(X86Inst::X87Store {
                        addr: MemAddr::BaseOffset {
                            base: Reg::Rsp,
                            offset: base_off,
                        },
                    });
                    continue;
                }

                // A binary128 is two eightbytes, and it moves as one 16-byte
                // quantity: reserving eight and storing it as a scalar wrote
                // half the value under an instruction that does not exist.
                self.emit_fp_move(arg, XmmReg::Xmm15, fp_fmt);
                self.push_lir(X86Inst::MovFp {
                    size: fp_fmt,
                    src: XmmOperand::Reg(XmmReg::Xmm15),
                    dst: XmmOperand::Mem(MemAddr::BaseOffset {
                        base: Reg::Rsp,
                        offset: base_off,
                    }),
                });
            } else {
                // Check if this is an __int128 arg (needs 16 bytes = 2 stack slots)
                let is_int128 = arg_type.is_some_and(|t| types.kind(t) == TypeKind::Int128);
                if is_int128 {
                    let arg_loc = self.get_location(arg).clone();
                    for (half, off) in [
                        (self.int128_lo_mem_loc(&arg_loc), base_off),
                        (self.int128_hi_mem_loc(&arg_loc), base_off + 8),
                    ] {
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(half),
                            dst: GpOperand::Reg(Reg::Rax),
                        });
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Reg(Reg::Rax),
                            dst: GpOperand::Mem(MemAddr::BaseOffset {
                                base: Reg::Rsp,
                                offset: off,
                            }),
                        });
                    }
                    continue;
                }
                // (Large aggregates are handled by the MEMORY-class arm above.)
                let arg_size =
                    arg_type.map_or(Bits::new(64), |t| types.value_bits(t).max(Bits::new(32)));
                self.emit_move(arg, Reg::Rax, arg_size);
                self.extend_narrow_int_reg(Reg::Rax, arg_type, types);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Mem(MemAddr::BaseOffset {
                        base: Reg::Rsp,
                        offset: base_off,
                    }),
                });
            }
        }

        // Deliberately *not* undone here: %rsp stays lowered until
        // `cleanup_call_stack` runs after the call, and the register arguments
        // are set up inside that window. Clearing it here made every local read
        // by `save_clobbered_arg_regs` and `setup_register_args` miss by the
        // size of the outgoing area, whenever the frame addresses locals
        // through %rsp.
        info.stack_bytes
    }

    /// Save argument registers that will be clobbered by earlier argument setup.
    pub(super) fn save_clobbered_arg_regs(
        &mut self,
        insn: &Instruction,
        info: &CallArgInfo,
        _types: &TypeTable,
    ) -> HashMap<Reg, Reg> {
        let int_arg_regs = Reg::arg_regs();
        let scratch_regs = [Reg::R10, Reg::R11];
        let mut saved_arg_regs: HashMap<Reg, Reg> = HashMap::new();
        let mut scratch_idx = 0;

        // Collect GP argument registers written in argument order from `CallLayout`.
        let mut regs_to_write: Vec<(usize, Reg)> = Vec::new();
        for (i, loc) in info.layout.args.iter().enumerate() {
            for piece in loc.reg_pieces() {
                if let crate::abi::ArgReg::Gp(r) = piece.reg {
                    regs_to_write.push((i, int_arg_regs[r as usize]));
                }
            }
        }

        // Check which argument sources live in registers that an earlier argument
        // will overwrite before this argument is read.
        for (i, loc) in info.layout.args.iter().enumerate() {
            if loc.reg_pieces().is_empty() {
                continue;
            }
            if let Loc::Reg(src_reg) = self.get_location(insn.src[i]) {
                for &(write_arg_idx, write_reg) in &regs_to_write {
                    if write_arg_idx < i && write_reg == src_reg {
                        saved_arg_regs.entry(src_reg).or_insert_with(|| {
                            assert!(
                                scratch_idx < scratch_regs.len(),
                                "save_clobbered_arg_regs: exceeded available scratch registers"
                            );
                            let scratch = scratch_regs[scratch_idx];
                            scratch_idx += 1;
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(src_reg),
                                dst: GpOperand::Reg(scratch),
                            });
                            scratch
                        });
                        break;
                    }
                }
            }
        }

        saved_arg_regs
    }

    /// Load the `bytes` bytes at `[base + offset]` into `dst`, touching no
    /// byte outside them. `scratch` is used to assemble multi-chunk values and
    /// must differ from `base` and `dst`.
    fn load_object_bytes(
        &mut self,
        dst: Reg,
        base: Reg,
        offset: i64,
        bytes: ByteSize,
        scratch: Reg,
    ) {
        debug_assert_ne!(base, scratch);
        debug_assert_ne!(dst, scratch);
        for (at, chunk) in crate::ir::memexpand::block_chunks(bytes) {
            let size = OperandSize::from_bits(chunk.bits());
            let mem = GpOperand::Mem(MemAddr::BaseOffset {
                base,
                offset: offset + at,
            });
            // The first piece lands in `dst`; the rest are shifted into it
            // through `scratch`, which is neither `base` nor an argument reg.
            let into = if at == 0 { dst } else { scratch };
            match size {
                OperandSize::B64 | OperandSize::B32 => self.push_lir(X86Inst::Mov {
                    size,
                    src: mem,
                    dst: GpOperand::Reg(into),
                }),
                // A byte or a halfword is widened on the way in, so the bits
                // above it are this load's and not the last one's.
                _ => self.push_lir(X86Inst::Movzx {
                    src_size: size,
                    dst_size: OperandSize::B64,
                    src: mem,
                    dst: into,
                }),
            }
            if at != 0 {
                self.push_lir(X86Inst::Shl {
                    size: OperandSize::B64,
                    count: ShiftCount::Imm((at * 8) as u8),
                    dst: scratch,
                });
                self.push_lir(X86Inst::Or {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(scratch),
                    dst,
                });
            }
        }
    }

    /// The register holding a struct argument's *address*.
    ///
    /// Consults `saved_arg_regs` when the pointer arrived in a register that
    /// an earlier argument overwrote, and loads spilled pointers into `Rax`
    /// (never `R10`/`R11`, which hold `saved_arg_regs` and `load_object_bytes`
    /// shift temporaries).
    fn struct_arg_base(&mut self, arg: PseudoId, saved_arg_regs: &HashMap<Reg, Reg>) -> Reg {
        match self.get_location(arg) {
            Loc::Reg(r) => saved_arg_regs.get(&r).copied().unwrap_or(r),
            Loc::Stack(offset) => {
                let addr = self.stack_mem(offset);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(addr),
                    dst: GpOperand::Reg(Reg::Rax),
                });
                Reg::Rax
            }
            _ => {
                self.emit_move(arg, Reg::Rax, Bits::new(64));
                Reg::Rax
            }
        }
    }

    /// Pick a scratch register (`R11` or `R10`) not occupied by `saved_arg_regs`
    /// or `base`. Returns `(scratch, needs_push_pop)` when both `R10` and `R11`
    /// are occupied.
    fn pick_load_scratch(base: Reg, saved_arg_regs: &HashMap<Reg, Reg>) -> (Reg, bool) {
        for cand in [Reg::R11, Reg::R10] {
            if cand != base && !saved_arg_regs.values().any(|&s| s == cand) {
                return (cand, false);
            }
        }
        // Both R10 and R11 hold saved argument registers; pick whichever is not `base`
        // and preserve it across the load with push/pop (safe because `base` != `Rsp`).
        let cand = if base == Reg::R11 { Reg::R10 } else { Reg::R11 };
        (cand, true)
    }

    /// Set up register arguments directly from [`CallLayout`] and return the
    /// number of XMM registers used (for variadic/unprototyped `%al`).
    pub(super) fn setup_register_args(
        &mut self,
        insn: &Instruction,
        info: &CallArgInfo,
        saved_arg_regs: &HashMap<Reg, Reg>,
        types: &TypeTable,
    ) -> usize {
        use crate::abi::{ArgLoc, ArgReg};

        let int_arg_regs = Reg::arg_regs();
        let fp_arg_regs = XmmReg::arg_regs();

        for (i, loc) in info.layout.args.iter().enumerate() {
            let ArgLoc::Regs { pieces, .. } = loc else {
                continue;
            };
            let arg = insn.src[i];
            let arg_type = insn.extra().arg_types.get(i).copied();
            let arg_size = arg_type.map_or(Bits::new(64), |t| types.value_bits(t));
            let is_complex = arg_type.is_some_and(|t| types.is_complex_float(t));
            let is_complex_int = arg_type.is_some_and(|t| types.is_complex_integer(t));
            let is_wide_agg = arg_type.is_some_and(|t| {
                !types.is_complex(t)
                    && matches!(types.kind(t), TypeKind::Struct | TypeKind::Union)
                    && types.byte_size(t) > ByteSize::new(8)
            });

            if is_complex {
                let r0 = match pieces[0].reg {
                    ArgReg::Fp(r) => fp_arg_regs[r as usize],
                    ArgReg::Gp(_) => unreachable!("complex float uses XMM registers"),
                };
                let r1 = pieces
                    .get(1)
                    .map(|p| match p.reg {
                        ArgReg::Fp(r) => fp_arg_regs[r as usize],
                        ArgReg::Gp(_) => unreachable!("complex float uses XMM registers"),
                    })
                    .unwrap_or(r0);
                self.setup_complex_arg(arg, arg_type, r0, r1, saved_arg_regs, types);
            } else if is_complex_int || is_wide_agg {
                let mut base = self.struct_arg_base(arg, saved_arg_regs);
                // If loading an earlier GP piece would overwrite `base` before
                // a subsequent piece reads `[base + off]`, stash `base` in `Rax`.
                if pieces.len() > 1
                    && pieces
                        .iter()
                        .any(|p| matches!(p.reg, ArgReg::Gp(r) if int_arg_regs[r as usize] == base))
                {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(base),
                        dst: GpOperand::Reg(Reg::Rax),
                    });
                    base = Reg::Rax;
                }
                for piece in pieces {
                    let off = i64::from(piece.byte_offset);
                    let bytes = ByteSize::new(u64::from(piece.bytes));
                    match piece.reg {
                        ArgReg::Fp(r) => {
                            if let Some(fmt) = FpFormat::exact_sse_store(bytes) {
                                self.push_lir(X86Inst::MovFp {
                                    size: fmt,
                                    src: XmmOperand::Mem(MemAddr::BaseOffset { base, offset: off }),
                                    dst: XmmOperand::Reg(fp_arg_regs[r as usize]),
                                });
                            } else {
                                // Non-power-of-two SSE piece (e.g. 6 bytes = float + _Float16):
                                // assemble exact bytes in a GP temp and move into XMM.
                                let (tmp, save_tmp) = Self::pick_load_scratch(base, saved_arg_regs);
                                let other = if tmp == Reg::R11 { Reg::R10 } else { Reg::R11 };
                                let save_other =
                                    other == base || saved_arg_regs.values().any(|&s| s == other);
                                if save_tmp {
                                    self.push_saved(tmp);
                                }
                                if save_other {
                                    self.push_saved(other);
                                }
                                // If `base` was `other`, move it to `Rax` so `other` is free.
                                let load_base = if base == other {
                                    self.push_lir(X86Inst::Mov {
                                        size: OperandSize::B64,
                                        src: GpOperand::Reg(base),
                                        dst: GpOperand::Reg(Reg::Rax),
                                    });
                                    Reg::Rax
                                } else {
                                    base
                                };
                                self.load_object_bytes(tmp, load_base, off, bytes, other);
                                self.push_lir(X86Inst::MovGpXmm {
                                    size: OperandSize::B64,
                                    src: tmp,
                                    dst: fp_arg_regs[r as usize],
                                });
                                if save_other {
                                    self.pop_saved(other);
                                }
                                if save_tmp {
                                    self.pop_saved(tmp);
                                }
                            }
                        }
                        ArgReg::Gp(r) => {
                            let dst = int_arg_regs[r as usize];
                            let (scratch, save_scratch) =
                                Self::pick_load_scratch(base, saved_arg_regs);
                            if save_scratch {
                                self.push_saved(scratch);
                            }
                            self.load_object_bytes(dst, base, off, bytes, scratch);
                            if save_scratch {
                                self.pop_saved(scratch);
                            }
                        }
                    }
                }
            } else if arg_type.is_some_and(|t| types.kind(t) == TypeKind::Int128) {
                if let (Some(p0), Some(p1)) = (pieces.first(), pieces.get(1)) {
                    if let (ArgReg::Gp(r0), ArgReg::Gp(r1)) = (p0.reg, p1.reg) {
                        let arg_loc = self.get_location(arg).clone();
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(self.int128_lo_mem_loc(&arg_loc)),
                            dst: GpOperand::Reg(int_arg_regs[r0 as usize]),
                        });
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(self.int128_hi_mem_loc(&arg_loc)),
                            dst: GpOperand::Reg(int_arg_regs[r1 as usize]),
                        });
                    }
                }
            } else if let Some(first_piece) = pieces.first() {
                match first_piece.reg {
                    ArgReg::Fp(r) => {
                        let dst = fp_arg_regs[r as usize];
                        let is_scalar_fp = arg_type.is_none_or(|t| types.is_float(t));
                        let fmt = if is_scalar_fp {
                            self.fp_format(arg_type, arg_size, types)
                        } else {
                            FpFormat::for_sse_aggregate(arg_size)
                        };
                        self.emit_fp_move(arg, dst, fmt);
                    }
                    ArgReg::Gp(r) => {
                        let dest_reg = int_arg_regs[r as usize];
                        self.setup_int_arg(arg, arg_size, dest_reg, saved_arg_regs);
                        self.extend_narrow_int_reg(dest_reg, arg_type, types);
                    }
                }
            }
        }

        info.layout.fp_used as usize
    }

    /// Set up a complex number argument (real + imaginary in two XMM registers)
    fn setup_complex_arg(
        &mut self,
        arg: PseudoId,
        arg_type: Option<crate::types::TypeId>,
        real_reg: XmmReg,
        imag_reg: XmmReg,
        saved_arg_regs: &HashMap<Reg, Reg>,
        types: &TypeTable,
    ) {
        let arg_loc = self.get_location(arg);
        let complex_ty = arg_type.unwrap();
        let (fp_size, imag_offset) = complex_fp_info(types, &self.base.target, complex_ty);

        let packed = types.value_bits(complex_ty) <= Bits::new(64);
        let load_size = if packed { FpFormat::Binary64 } else { fp_size };

        match arg_loc {
            Loc::Stack(offset) => {
                // Use `Rax` (never `R10`/`R11`, which may hold `saved_arg_regs`).
                let is_symbol = self.pseudos.is_sym(arg);
                if is_symbol {
                    self.push_lir(X86Inst::Lea {
                        dst: Reg::Rax,
                        addr: self.stack_mem(offset),
                    });
                } else {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(self.stack_mem(offset)),
                        dst: GpOperand::Reg(Reg::Rax),
                    });
                }
                self.push_lir(X86Inst::MovFp {
                    size: load_size,
                    src: XmmOperand::Mem(MemAddr::BaseOffset {
                        base: Reg::Rax,
                        offset: 0,
                    }),
                    dst: XmmOperand::Reg(real_reg),
                });
                if !packed {
                    self.push_lir(X86Inst::MovFp {
                        size: fp_size,
                        src: XmmOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::Rax,
                            offset: imag_offset,
                        }),
                        dst: XmmOperand::Reg(imag_reg),
                    });
                }
            }
            Loc::Reg(r) => {
                let base = saved_arg_regs.get(&r).copied().unwrap_or(r);
                self.push_lir(X86Inst::MovFp {
                    size: load_size,
                    src: XmmOperand::Mem(MemAddr::BaseOffset { base, offset: 0 }),
                    dst: XmmOperand::Reg(real_reg),
                });
                if !packed {
                    self.push_lir(X86Inst::MovFp {
                        size: fp_size,
                        src: XmmOperand::Mem(MemAddr::BaseOffset {
                            base,
                            offset: imag_offset,
                        }),
                        dst: XmmOperand::Reg(imag_reg),
                    });
                }
            }
            _ => {}
        }
    }

    /// Set up an integer argument, using saved register if source was clobbered
    fn setup_int_arg(
        &mut self,
        arg: PseudoId,
        arg_size: Bits,
        dest_reg: Reg,
        saved_arg_regs: &HashMap<Reg, Reg>,
    ) {
        let arg_loc = self.get_location(arg);
        if let Loc::Reg(src_reg) = arg_loc {
            if let Some(&saved_reg) = saved_arg_regs.get(&src_reg) {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::from_bits(arg_size),
                    src: GpOperand::Reg(saved_reg),
                    dst: GpOperand::Reg(dest_reg),
                });
                return;
            }
        }
        self.emit_move(arg, dest_reg, arg_size);
    }

    /// Extend a narrow (<32-bit) scalar integer in `reg` to 32 bits according
    /// to its C type's signedness. Used at ABI boundaries (call arguments,
    /// return values, and call results) so producers such as narrow `++`/`--`,
    /// 128-bit truncation, or foreign callees never leave dirty upper bits.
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
        let src_size = if bits <= Bits::new(8) {
            OperandSize::B8
        } else {
            OperandSize::B16
        };
        let signed = !types.is_unsigned(ty) && types.kind(ty) != TypeKind::Bool;
        self.push_lir(if signed {
            X86Inst::Movsx {
                src_size,
                dst_size: OperandSize::B32,
                src: GpOperand::Reg(reg),
                dst: reg,
            }
        } else {
            X86Inst::Movzx {
                src_size,
                dst_size: OperandSize::B32,
                src: GpOperand::Reg(reg),
                dst: reg,
            }
        });
    }

    /// Extend a narrow (<32-bit) scalar integer return value in `%eax` to 32
    /// bits according to its C type's signedness.
    fn extend_narrow_return_rax(&mut self, insn: &Instruction, types: &TypeTable) {
        self.extend_narrow_int_reg(Reg::Rax, insn.typ, types);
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
        let ret_fmt = self.fp_format(insn.typ, ret_size, types);

        let abi_info = insn
            .extra()
            .abi_info
            .as_ref()
            .expect("abi_info must be populated for Call instructions");

        match &abi_info.ret {
            ArgClass::Direct { classes, size_bits } => {
                // Check for two-register struct return (9-16 bytes)
                if *size_bits > Bits::new(64) && classes.len() == 2 {
                    // Check if it's two INTEGER (struct) vs two SSE (complex) vs mixed
                    if classes.iter().all(|c| *c == RegClass::Integer) {
                        self.handle_two_reg_return(&dst_loc);
                        return;
                    }
                    // Check for mixed SSE+INTEGER return (e.g., {double, int})
                    if classes.contains(&RegClass::Sse) && classes.contains(&RegClass::Integer) {
                        self.handle_mixed_return(&dst_loc, classes);
                        return;
                    }
                }
                // Check for complex return (two SSE registers)
                if classes.len() == 2 && classes.iter().all(|c| *c == RegClass::Sse) {
                    let is_complex_result = insn.typ.is_some_and(|t| {
                        types.is_complex_float(t)
                            && crate::arch::lir::complex_sse_regs(types, t) > 0
                    });
                    if is_complex_result {
                        self.handle_complex_return(insn, &dst_loc, types);
                        return;
                    }
                    // Two SSE struct return (not complex)
                    self.handle_two_sse_return(&dst_loc);
                    return;
                }
                // A whole `__int128` in XMM0, as an `ms_abi` callee returns
                // one: into the sixteen bytes of its slot.
                if classes.as_slice() == [RegClass::Sse]
                    && insn.typ.is_some_and(|t| types.kind(t) == TypeKind::Int128)
                {
                    self.push_lir(X86Inst::MovFp {
                        size: FpFormat::Binary128,
                        src: XmmOperand::Reg(XmmReg::Xmm0),
                        dst: XmmOperand::Mem(self.int128_lo_mem_loc(&dst_loc)),
                    });
                    return;
                }
                // Check for single SSE return
                if classes.first() == Some(&RegClass::Sse) {
                    // An aggregate's type does not say how wide the move is --
                    // `fp_format` sees a struct and answers `Double` -- so for
                    // one the class's size decides. A scalar keeps its own
                    // type's answer, which is the more precise one.
                    let fmt = if insn.typ.is_some_and(|t| {
                        matches!(types.kind(t), TypeKind::Struct | TypeKind::Union)
                    }) {
                        FpFormat::for_sse_aggregate(*size_bits)
                    } else {
                        ret_fmt
                    };
                    self.emit_fp_move_from_xmm(XmmReg::Xmm0, &dst_loc, fmt);
                    return;
                }
                // Integer return: foreign callees (psABI 3.2.3) leave upper
                // bits of %eax unspecified for sub-32-bit scalar integers, so
                // normalize to 32 bits by the C return type's signedness (X86-1).
                self.extend_narrow_return_rax(insn, types);
                self.emit_move_to_loc(Reg::Rax, &dst_loc, ret_size);
            }
            ArgClass::Indirect { .. } => {
                // sret: return value already written to memory, nothing to do
            }
            ArgClass::Stacked { .. } => {
                unreachable!("AAPCS64's argument-only class, never a return");
            }
            ArgClass::Hfa { count, base } => {
                // HFA returns (primarily AArch64, but handle for completeness)
                // Complex types are similar - return in XMM0, XMM1
                if *count == 2 {
                    let is_complex_result = insn.typ.is_some_and(|t| {
                        types.is_complex_float(t)
                            && crate::arch::lir::complex_sse_regs(types, t) > 0
                    });
                    if is_complex_result {
                        self.handle_complex_return(insn, &dst_loc, types);
                        return;
                    }
                }
                // For other HFA cases, treat as FP return
                let size_bits = match base {
                    crate::abi::HfaBase::Float16 => 16,
                    crate::abi::HfaBase::Float32 => 32,
                    crate::abi::HfaBase::Float64 => 64,
                    // System V has no HFA concept and `long double` is x87
                    // there, so this classification never reaches x86_64.
                    crate::abi::HfaBase::Float128
                    | crate::abi::HfaBase::ShortVector64
                    | crate::abi::HfaBase::ShortVector128 => {
                        unreachable!("binary128 and short-vector HFAs are AAPCS64 classifications")
                    }
                };
                self.emit_fp_move_from_xmm(
                    XmmReg::Xmm0,
                    &dst_loc,
                    FpFormat::from_bits(Bits::new(size_bits), &self.base.target),
                );
            }
            ArgClass::Extend { .. } => {
                // Normalize narrow integer return value in RAX (X86-1).
                self.extend_narrow_return_rax(insn, types);
                self.emit_move_to_loc(Reg::Rax, &dst_loc, ret_size);
            }
            ArgClass::X87 { .. } => {
                let is_complex_x87 = insn.typ.is_some_and(|t| {
                    types.is_complex_float(t) && crate::arch::lir::complex_sse_regs(types, t) == 0
                });
                if is_complex_x87 {
                    // COMPLEX_X87: st(0) holds the real part and st(1) the
                    // imaginary one. `fstpt` pops, so storing st(0) brings the
                    // imaginary part to the top for the second store. Both
                    // must be popped or the x87 stack leaks across the call.
                    let base = types.complex_base(insn.typ.unwrap());
                    let imag_off = types.value_bits(base).bytes_exact() as i64;
                    let base_addr = self.address_of_pseudo(target);
                    self.push_lir(X86Inst::X87Store {
                        addr: MemAddr::BaseOffset {
                            base: base_addr,
                            offset: 0,
                        },
                    });
                    self.push_lir(X86Inst::X87Store {
                        addr: MemAddr::BaseOffset {
                            base: base_addr,
                            offset: imag_off,
                        },
                    });
                } else {
                    // Long double returned in ST(0) - store to destination
                    let dst_addr = self.get_x87_mem_addr(target);
                    self.push_lir(X86Inst::X87Store { addr: dst_addr });
                }
            }
            ArgClass::Ignore => {
                // Void return, nothing to do
            }
        }
    }

    /// Handle two-register struct return (RAX + RDX)
    fn handle_two_reg_return(&mut self, dst_loc: &Loc) {
        match dst_loc {
            Loc::Stack(offset) => {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Mem(self.stack_mem(*offset)),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rdx),
                    dst: GpOperand::Mem(self.stack_field(*offset, 8)),
                });
            }
            Loc::Reg(r) => {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Mem(MemAddr::BaseOffset {
                        base: *r,
                        offset: 0,
                    }),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rdx),
                    dst: GpOperand::Mem(MemAddr::BaseOffset {
                        base: *r,
                        offset: 8,
                    }),
                });
            }
            _ => {}
        }
    }

    /// Handle complex return value.
    ///
    /// For float _Complex (8 bytes): entire value is packed in XMM0
    ///   - Real part in bits 0-31, imag part in bits 32-63
    ///   - Use a single 64-bit (movq) store to write both parts
    ///
    /// For double _Complex (16 bytes): split across XMM0 and XMM1
    ///   - Real part in XMM0, imag part in XMM1
    ///   - Use two separate 64-bit stores
    fn handle_complex_return(&mut self, insn: &Instruction, dst_loc: &Loc, types: &TypeTable) {
        let (fp_size, imag_offset) = complex_fp_info(types, &self.base.target, insn.typ.unwrap());

        // float _Complex: packed in XMM0 (8 bytes total)
        // double _Complex: XMM0 (real) + XMM1 (imag)
        let is_float_complex = fp_size == FpFormat::Binary32;

        match dst_loc {
            Loc::Stack(offset) => {
                if is_float_complex {
                    // Store entire 64-bit value from XMM0 (packed real + imag)
                    self.push_lir(X86Inst::MovFp {
                        size: FpFormat::Binary64, // 64-bit movq
                        src: XmmOperand::Reg(XmmReg::Xmm0),
                        dst: XmmOperand::Mem(self.stack_mem(*offset)),
                    });
                } else {
                    // Store XMM0 (real) and XMM1 (imag) separately
                    self.push_lir(X86Inst::MovFp {
                        size: fp_size,
                        src: XmmOperand::Reg(XmmReg::Xmm0),
                        dst: XmmOperand::Mem(self.stack_mem(*offset)),
                    });
                    self.push_lir(X86Inst::MovFp {
                        size: fp_size,
                        src: XmmOperand::Reg(XmmReg::Xmm1),
                        dst: XmmOperand::Mem(self.stack_field(*offset, imag_offset)),
                    });
                }
            }
            Loc::Reg(r) => {
                if is_float_complex {
                    // Store entire 64-bit value from XMM0 (packed real + imag)
                    self.push_lir(X86Inst::MovFp {
                        size: FpFormat::Binary64, // 64-bit movq
                        src: XmmOperand::Reg(XmmReg::Xmm0),
                        dst: XmmOperand::Mem(MemAddr::BaseOffset {
                            base: *r,
                            offset: 0,
                        }),
                    });
                } else {
                    // Store XMM0 (real) and XMM1 (imag) separately
                    self.push_lir(X86Inst::MovFp {
                        size: fp_size,
                        src: XmmOperand::Reg(XmmReg::Xmm0),
                        dst: XmmOperand::Mem(MemAddr::BaseOffset {
                            base: *r,
                            offset: 0,
                        }),
                    });
                    self.push_lir(X86Inst::MovFp {
                        size: fp_size,
                        src: XmmOperand::Reg(XmmReg::Xmm1),
                        dst: XmmOperand::Mem(MemAddr::BaseOffset {
                            base: *r,
                            offset: imag_offset,
                        }),
                    });
                }
            }
            _ => {}
        }
    }

    /// Handle mixed SSE+INTEGER return (e.g., struct {double, int})
    fn handle_mixed_return(&mut self, dst_loc: &Loc, classes: &[RegClass]) {
        // For mixed returns: SSE eightbytes use XMM0, XMM1; INTEGER use RAX, RDX
        // Order of classes determines memory layout
        match dst_loc {
            Loc::Stack(offset) => {
                let mut xmm_idx = 0;
                let mut gp_idx = 0;
                for (i, &class) in classes.iter().enumerate() {
                    let mem_offset = i as i64 * 8;
                    match class {
                        RegClass::Sse => {
                            let xmm = if xmm_idx == 0 {
                                XmmReg::Xmm0
                            } else {
                                XmmReg::Xmm1
                            };
                            self.push_lir(X86Inst::MovFp {
                                size: FpFormat::Binary64,
                                src: XmmOperand::Reg(xmm),
                                dst: XmmOperand::Mem(self.stack_field(*offset, mem_offset)),
                            });
                            xmm_idx += 1;
                        }
                        RegClass::Integer => {
                            let gp = if gp_idx == 0 { Reg::Rax } else { Reg::Rdx };
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(gp),
                                dst: GpOperand::Mem(self.stack_field(*offset, mem_offset)),
                            });
                            gp_idx += 1;
                        }
                        _ => {}
                    }
                }
            }
            Loc::Reg(r) => {
                let mut xmm_idx = 0;
                let mut gp_idx = 0;
                for (i, &class) in classes.iter().enumerate() {
                    let mem_offset = i as i64 * 8;
                    match class {
                        RegClass::Sse => {
                            let xmm = if xmm_idx == 0 {
                                XmmReg::Xmm0
                            } else {
                                XmmReg::Xmm1
                            };
                            self.push_lir(X86Inst::MovFp {
                                size: FpFormat::Binary64,
                                src: XmmOperand::Reg(xmm),
                                dst: XmmOperand::Mem(MemAddr::BaseOffset {
                                    base: *r,
                                    offset: mem_offset,
                                }),
                            });
                            xmm_idx += 1;
                        }
                        RegClass::Integer => {
                            let gp = if gp_idx == 0 { Reg::Rax } else { Reg::Rdx };
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B64,
                                src: GpOperand::Reg(gp),
                                dst: GpOperand::Mem(MemAddr::BaseOffset {
                                    base: *r,
                                    offset: mem_offset,
                                }),
                            });
                            gp_idx += 1;
                        }
                        _ => {}
                    }
                }
            }
            _ => {}
        }
    }

    /// Handle two SSE register return (XMM0 + XMM1) for struct with all FP fields
    fn handle_two_sse_return(&mut self, dst_loc: &Loc) {
        match dst_loc {
            Loc::Stack(offset) => {
                self.push_lir(X86Inst::MovFp {
                    size: FpFormat::Binary64,
                    src: XmmOperand::Reg(XmmReg::Xmm0),
                    dst: XmmOperand::Mem(self.stack_mem(*offset)),
                });
                self.push_lir(X86Inst::MovFp {
                    size: FpFormat::Binary64,
                    src: XmmOperand::Reg(XmmReg::Xmm1),
                    dst: XmmOperand::Mem(self.stack_field(*offset, 8)),
                });
            }
            Loc::Reg(r) => {
                self.push_lir(X86Inst::MovFp {
                    size: FpFormat::Binary64,
                    src: XmmOperand::Reg(XmmReg::Xmm0),
                    dst: XmmOperand::Mem(MemAddr::BaseOffset {
                        base: *r,
                        offset: 0,
                    }),
                });
                self.push_lir(X86Inst::MovFp {
                    size: FpFormat::Binary64,
                    src: XmmOperand::Reg(XmmReg::Xmm1),
                    dst: XmmOperand::Mem(MemAddr::BaseOffset {
                        base: *r,
                        offset: 8,
                    }),
                });
            }
            _ => {}
        }
    }

    /// The call instruction of `insn`, `args_size` bytes of its arguments
    /// on the stack, between the labels of its call-site entry when it has
    /// a landing pad (`arch::eh`).
    pub(super) fn emit_call_instruction(
        &mut self,
        insn: &Instruction,
        func_name: &str,
        args_size: i64,
    ) {
        let site = self
            .base
            .eh_call_begin(insn, CallArgsArea::Fixed(args_size));
        if insn.extra().indirect_target.is_some() {
            // A callee whose type is `nocf_check` has no `endbr64` to land on.
            let notrack = self.base.branch_targets.active() && insn.extra().nocf_check_call;
            self.push_lir(X86Inst::CallIndirect {
                reg: Reg::R11,
                via: self.current_indirect_branch,
                notrack,
            });
            self.base.eh_call_end(site);
        } else {
            let sym = Symbol::global(func_name.to_string());
            if self.base.calls_through_got(func_name) {
                self.push_lir(X86Inst::CallGot {
                    sym,
                    via: self.current_indirect_branch,
                });
            } else {
                self.push_lir(X86Inst::Call { target: sym });
            }
            // The second return of a function that returns twice comes by
            // an indirect jump, so under branch protection it lands on
            // `endbr64`, which gcc keeps inside the call's call-site entry.
            if self.base.branch_targets.active() && insn.returns_twice() {
                self.push_lir(X86Inst::Endbr64);
            }
            self.base.eh_call_end(site);
        }
    }

    /// Clean up stack after call
    pub(super) fn cleanup_call_stack(&mut self, stack_cleanup: i64) {
        if stack_cleanup > 0 {
            self.push_lir(X86Inst::Add {
                size: OperandSize::B64,
                src: GpOperand::Imm(stack_cleanup),
                dst: Reg::Rsp,
            });
            self.base.sp_raised(stack_cleanup);
        }
    }

    /// Set AL to number of XMM registers used (for variadic calls) -- but
    /// for `-mskip-rax-setup` without SSE, as gcc: there is no XMM register
    /// to count, and a kernel's variadic functions read none.
    pub(super) fn set_variadic_fp_count(&mut self, fp_arg_count: usize) {
        if self.base.target.x86.skip_rax_setup && !self.base.isa.has_sse() {
            return;
        }
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B8,
            src: GpOperand::Imm(fp_arg_count as i64),
            dst: GpOperand::Reg(Reg::Rax),
        });
    }
}
