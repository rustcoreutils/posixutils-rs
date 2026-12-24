//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// x86-64 memory access lowering: loads, stores, moves, struct copies and
// 128-bit integer transfers
//

use crate::arch::codegen::SymSlot;
use crate::arch::lir::{FpSize, OperandSize, Symbol};
use crate::arch::x86_64::codegen::X86_64CodeGen;
use crate::arch::x86_64::lir::{GpOperand, MemAddr, ShiftCount, X86Inst, XmmOperand};
use crate::arch::x86_64::regalloc::{Loc, Reg, XmmReg};
use crate::ir::{Instruction, PseudoId};
use crate::machine::SegReg;
use crate::types::{AddressSpace, TypeId, TypeKind, TypeTable};
use crate::units::{Bits, ByteSize};

impl X86_64CodeGen {
    /// The source width of a zero-extending load, when the hardware has one.
    ///
    /// `movz` extends from a byte or a word and from nothing else, so a width
    /// that is neither -- an aggregate of three bytes travelling in a
    /// register, say -- has no extending form and must be moved at the next
    /// size up instead. Asking `OperandSize::from_bits` and using the answer
    /// regardless produced a `Movzx` from 32 bits to 32 bits, which the
    /// assembly printer then had to guess at.
    fn extending_load_size(actual_size: Bits) -> Option<OperandSize> {
        match actual_size.get() {
            1..=8 => Some(OperandSize::B8),
            9..=16 => Some(OperandSize::B16),
            _ => None,
        }
    }

    pub(super) fn emit_move(&mut self, src: PseudoId, dst: Reg, size: Bits) {
        let actual_size = size; // Keep original size for sub-32-bit handling
        let narrow = Self::extending_load_size(actual_size).filter(|_| actual_size < Bits::new(32));
        let size = size.max(Bits::new(32));
        let op_size = OperandSize::from_bits(size);
        let loc = self.get_location(src);
        match loc {
            Loc::Reg(r) if r == dst => {
                // No-op: same register
            }
            Loc::Reg(r) => {
                // LIR: register-to-register move
                self.push_lir(X86Inst::Mov {
                    size: op_size,
                    src: GpOperand::Reg(r),
                    dst: GpOperand::Reg(dst),
                });
            }
            Loc::Stack(offset) => {
                // For sub-32-bit values, use zero-extending load to avoid garbage in upper bits
                if let Some(src_size) = narrow {
                    // LIR: zero-extending memory-to-register move
                    self.push_lir(X86Inst::Movzx {
                        src_size,
                        dst_size: OperandSize::B32,
                        src: GpOperand::Mem(self.stack_mem(offset)),
                        dst,
                    });
                } else {
                    // LIR: memory-to-register move
                    self.push_lir(X86Inst::Mov {
                        size: op_size,
                        src: GpOperand::Mem(self.stack_mem(offset)),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            Loc::IncomingArg(offset) => {
                // For sub-32-bit values, use zero-extending load
                if let Some(src_size) = narrow {
                    // LIR: zero-extending memory-to-register move from incoming stack arg
                    self.push_lir(X86Inst::Movzx {
                        src_size,
                        dst_size: OperandSize::B32,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::Rbp,
                            offset,
                        }),
                        dst,
                    });
                } else {
                    // LIR: memory-to-register move from incoming stack arg
                    self.push_lir(X86Inst::Mov {
                        size: op_size,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::Rbp,
                            offset,
                        }),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            Loc::Imm(v) => {
                let v = v as i64;
                // x86-64: movl sign-extends to 64-bit, movq only works with 32-bit signed immediates
                // For values outside 32-bit signed range, use movabsq
                if size == Bits::new(64) && (v > i32::MAX as i64 || v < i32::MIN as i64) {
                    // LIR: 64-bit immediate move
                    self.push_lir(X86Inst::MovAbs { imm: v, dst });
                } else {
                    // LIR: immediate-to-register move
                    self.push_lir(X86Inst::Mov {
                        size: op_size,
                        src: GpOperand::Imm(v),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            Loc::Global(name) => {
                // LIR: memory-to-register move
                // Use local symbol for labels starting with '.' (e.g., .LC0 for string constants)
                let symbol = Symbol::named(name.clone());

                if self.needs_got_access(&name) {
                    // External symbols on macOS: load address from GOT, then load value
                    // Use R11 as temp if dst is R11, otherwise use dst
                    let temp_reg = if dst == Reg::R11 { Reg::R10 } else { Reg::R11 };
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(name.clone()))),
                        dst: GpOperand::Reg(temp_reg),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: op_size,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: temp_reg,
                            offset: 0,
                        }),
                        dst: GpOperand::Reg(dst),
                    });
                } else if self.is_tls_symbol(&name) {
                    // Thread-local storage: use FS segment
                    // Use Initial Exec model for external TLS or when building shared libraries.
                    // PIE executables can use Local Exec for their own TLS variables.
                    let use_ie_model = self.use_tls_ie(&name);

                    if use_ie_model {
                        // Initial Exec: load offset from GOT, then load via FS segment
                        let temp_reg = if dst == Reg::R11 { Reg::R10 } else { Reg::R11 };
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(MemAddr::TlsGottpoff(symbol)),
                            dst: GpOperand::Reg(temp_reg),
                        });
                        self.push_lir(X86Inst::Mov {
                            size: op_size,
                            src: GpOperand::Mem(MemAddr::FsBase(temp_reg)),
                            dst: GpOperand::Reg(dst),
                        });
                    } else {
                        // Local Exec: direct access via %fs:symbol@TPOFF
                        self.push_lir(X86Inst::Mov {
                            size: op_size,
                            src: GpOperand::Mem(MemAddr::TlsLocalExec(symbol)),
                            dst: GpOperand::Reg(dst),
                        });
                    }
                } else {
                    // Regular RIP-relative access
                    self.push_lir(X86Inst::Mov {
                        size: op_size,
                        src: GpOperand::Mem(MemAddr::RipRelative(symbol)),
                        dst: GpOperand::Reg(dst),
                    });
                }
            }
            Loc::Xmm(x) => {
                // Move from XMM to general-purpose register.
                // Use movd for ≤32-bit (float/float16) or movq for 64-bit (double).
                self.push_lir(X86Inst::MovXmmGp {
                    size: op_size,
                    src: x,
                    dst,
                });
                // For sub-32-bit values (e.g., Float16), zero-extend to clear garbage
                if actual_size < Bits::new(32) {
                    self.push_lir(X86Inst::Movzx {
                        src_size: OperandSize::from_bits(actual_size),
                        dst_size: OperandSize::B32,
                        src: GpOperand::Reg(dst),
                        dst,
                    });
                }
            }
            Loc::FImm(v, fp_size) => {
                // A floating constant in a general register is its bit
                // pattern -- used for the Float16 rtlib calls, and for an
                // inline-asm operand under a general-register constraint.
                let bits = v.to_bits_at_width(fp_size);
                if fp_size <= Bits::new(32) {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B32,
                        src: GpOperand::Imm(bits),
                        dst: GpOperand::Reg(dst),
                    });
                } else {
                    // A double's pattern does not fit a 32-bit immediate.
                    self.push_lir(X86Inst::MovAbs { imm: bits, dst });
                }
            }
        }
    }

    /// Store a GP register to a regalloc stack slot. All regalloc slots are
    /// 8 bytes on x86-64. For integer values >= 32 bits, we always write the
    /// full 64-bit slot to prevent stale upper bytes from being read by
    /// subsequent wider loads. On x86-64, any 32-bit register operation
    /// zero-extends to 64 bits, so `movq %reg, mem` is correct.
    /// For 8/16-bit values, store the actual size to avoid clobbering adjacent
    /// struct fields when the "slot" is really a struct member.
    fn store_to_stack_slot(&mut self, src: Reg, stack_offset: i64) {
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Reg(src),
            dst: GpOperand::Mem(self.stack_mem(stack_offset)),
        });
    }

    pub(super) fn emit_move_to_loc(&mut self, src: Reg, dst: &Loc, size: Bits) {
        // For stack stores, use actual size to properly handle char/short
        // For register-to-register, use minimum 32-bit
        match dst {
            Loc::Reg(r) if *r == src => {
                // No-op: same register
            }
            Loc::Reg(r) => {
                let op_size = OperandSize::from_bits(size.max(Bits::new(32)));
                // LIR: register-to-register move
                self.push_lir(X86Inst::Mov {
                    size: op_size,
                    src: GpOperand::Reg(src),
                    dst: GpOperand::Reg(*r),
                });
            }
            Loc::Stack(offset) => {
                if size < Bits::new(32) {
                    // Sub-32-bit values: zero-extend to 32 bits, then store
                    // full slot via store_to_stack_slot (which writes 64-bit)
                    let scratch = if src == Reg::R10 { Reg::R11 } else { Reg::R10 };
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B32,
                        src: GpOperand::Reg(src),
                        dst: GpOperand::Reg(scratch),
                    });
                    let mask = (1i64 << size.get()) - 1;
                    self.push_lir(X86Inst::And {
                        size: OperandSize::B32,
                        src: GpOperand::Imm(mask),
                        dst: scratch,
                    });
                    self.store_to_stack_slot(scratch, *offset);
                } else {
                    self.store_to_stack_slot(src, *offset);
                }
            }
            Loc::Xmm(xmm) => {
                // Move from GP register to XMM register (used for Float16 rtlib returns)
                let op_size = if size <= Bits::new(32) {
                    OperandSize::B32
                } else {
                    OperandSize::B64
                };
                self.push_lir(X86Inst::MovGpXmm {
                    size: op_size,
                    src,
                    dst: *xmm,
                });
            }
            _ => {}
        }
    }

    /// The memory operand of a scalar access through the address pseudo
    /// `addr`, `disp` bytes in: the one rule by which every load, store and
    /// atomic operation on this target finds its memory.
    ///
    /// What a location means depends on the pseudo's KIND, not on where it
    /// lives. A `Sym` names storage, so its stack slot IS the object. Any
    /// other pseudo is a pointer value, so its slot -- a spill, an incoming
    /// stack argument -- holds the address, which is loaded into `scratch`.
    /// A global location is a symbol's own storage. Taking a spilled
    /// pointer's slot address instead is how an atomic add through a pointer
    /// live across calls added to the pointer itself.
    ///
    /// A RIP-relative or thread-pointer-relative operand has no addend, so
    /// `disp` reaches a global only through the GOT.
    pub(super) fn scalar_mem_operand(
        &mut self,
        addr: PseudoId,
        disp: i64,
        scratch: Reg,
    ) -> MemAddr {
        match self.get_location(addr) {
            Loc::Reg(base) => MemAddr::BaseOffset { base, offset: disp },
            Loc::Stack(offset) if self.pseudos.is_sym(addr) => self.stack_mem(offset - disp),
            Loc::Global(name) => self.global_mem_operand(&name, disp, scratch),
            _ => {
                self.emit_move(addr, scratch, Bits::new(64));
                MemAddr::BaseOffset {
                    base: scratch,
                    offset: disp,
                }
            }
        }
    }

    /// The memory operand of the object the `Load` or `Store` `insn` reaches
    /// at `addr`: [`Self::scalar_mem_operand`], through the segment of the
    /// address space it is in. A constant address in a segment is an offset
    /// from its base, `%fs:16`, as gcc writes glibc's `THREAD_SELF`.
    pub(super) fn access_mem_operand(
        &mut self,
        insn: &Instruction,
        addr: PseudoId,
        scratch: Reg,
    ) -> MemAddr {
        let disp = insn.displacement();
        if let Some(seg) = Self::access_segment(insn) {
            if let Loc::Imm(v) = self.get_location(addr) {
                if let Ok(offset) = i32::try_from(v + i128::from(disp)) {
                    return MemAddr::SegOffset { seg, offset };
                }
            }
        }
        let mem = self.scalar_mem_operand(addr, disp, scratch);
        Self::through_segment(insn, mem)
    }

    /// The segment register the `Load` or `Store` `insn` goes through, if
    /// the object it reaches is in a named address space.
    pub(super) fn access_segment(insn: &Instruction) -> Option<SegReg> {
        match insn.addr_space {
            AddressSpace::Generic => None,
            AddressSpace::SegFs => Some(SegReg::Fs),
            AddressSpace::SegGs => Some(SegReg::Gs),
        }
    }

    /// `mem`, the operand `insn` accesses, through the segment of its
    /// address space. A thread-local's operand is already `%fs`-relative and
    /// stays as it is.
    pub(super) fn through_segment(insn: &Instruction, mem: MemAddr) -> MemAddr {
        match (Self::access_segment(insn), mem) {
            (
                Some(_),
                mem @ (MemAddr::TlsLocalExec(_)
                | MemAddr::FsBase(_)
                | MemAddr::FsAbsolute(_)
                | MemAddr::SegOffset { .. }
                | MemAddr::SegRip { .. }
                | MemAddr::SegBase { .. }
                | MemAddr::Seg { .. }),
            ) => mem,
            (Some(seg), mem) => MemAddr::Seg {
                seg,
                addr: Box::new(mem),
            },
            (None, mem) => mem,
        }
    }

    /// Refuse an access in a named address space down a path that does not
    /// reach through the segment, rather than emit one that silently misses
    /// it.
    pub(super) fn refuse_segment_access(insn: &Instruction, what: &str) -> bool {
        if Self::access_segment(insn).is_none() {
            return false;
        }
        crate::diag::error_args(
            insn.pos.unwrap_or_default(),
            "sorry, unimplemented: {0} in a named address space",
            &[what],
        );
        true
    }

    /// The memory operand of global symbol `name`: thread-local through the
    /// FS segment (Local Exec, or Initial Exec with the offset loaded into
    /// `scratch`), external through the GOT (the address loaded into
    /// `scratch`), anything else RIP-relative.
    fn global_mem_operand(&mut self, name: &str, disp: i64, scratch: Reg) -> MemAddr {
        let symbol = Symbol::named(name);
        // TLS first: an external thread-local must not take the GOT path.
        if self.is_tls_symbol(name) {
            if !self.use_tls_ie(name) {
                return MemAddr::TlsLocalExec(symbol);
            }
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::TlsGottpoff(symbol)),
                dst: GpOperand::Reg(scratch),
            });
            return MemAddr::FsBase(scratch);
        }
        if self.needs_got_access(name) {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(name))),
                dst: GpOperand::Reg(scratch),
            });
            return MemAddr::BaseOffset {
                base: scratch,
                offset: disp,
            };
        }
        MemAddr::RipRelative(symbol)
    }

    /// Load `mem_size` bits from `mem` into `dst`, sign- or zero-extending
    /// a byte or a word to 32 bits by `is_unsigned`.
    fn emit_extending_load(
        &mut self,
        mem: MemAddr,
        mem_size: Bits,
        reg_size: Bits,
        is_unsigned: bool,
        dst: Reg,
    ) {
        if mem_size > Bits::new(16) {
            self.emit_gp_load(mem, mem_size, reg_size, dst);
            return;
        }
        let src_size = OperandSize::from_bits(mem_size);
        let src = GpOperand::Mem(mem);
        let dst_size = OperandSize::B32;
        self.push_lir(if is_unsigned {
            X86Inst::Movzx {
                src_size,
                dst_size,
                src,
                dst,
            }
        } else {
            X86Inst::Movsx {
                src_size,
                dst_size,
                src,
                dst,
            }
        });
    }

    /// Load `mem_size` bits from `mem` into `dst`, reading no byte outside
    /// the object.
    ///
    /// A size that is not a natural access width -- 3, 5, 6 or 7 bytes, which
    /// is what a small composite gives -- is read as two overlapping halves
    /// rather than rounded up to the next width, which reads up to three
    /// bytes past the end and faults when the object ends a page.
    fn emit_gp_load(&mut self, mem: MemAddr, mem_size: Bits, reg_size: Bits, dst: Reg) {
        match (crate::ir::memexpand::overlapping_halves(mem_size), &mem) {
            (Some((width, high)), MemAddr::BaseOffset { base, offset }) => {
                let (base, offset) = (*base, *offset);
                self.emit_overlapped_load(base, offset, width, high, dst);
            }
            // A RIP-relative address carries no addend to bump, so take the
            // symbol's address first and read the halves through that.
            (Some((width, high)), MemAddr::RipRelative(sym)) => {
                let addr = MemAddr::RipRelative(sym.clone());
                self.push_lir(X86Inst::Lea {
                    addr,
                    dst: Reg::R11,
                });
                self.emit_overlapped_load(Reg::R11, 0, width, high, dst);
            }
            // Thread-local and GOT forms name a location rather than a base
            // this can offset from; a ragged one keeps the wide read.
            _ => {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::from_bits(reg_size),
                    src: GpOperand::Mem(mem),
                    dst: GpOperand::Reg(dst),
                });
            }
        }
    }

    /// Read `width + high` bytes at `offset(base)` into `dst` as two
    /// overlapping halves: `width` bytes at the front and `width` bytes at
    /// `high`, which `overlapping_halves` chose so the second ends exactly on
    /// the object's last byte.
    ///
    /// The halves share their middle bytes, which come back the same from
    /// both reads, so OR-ing them is exact -- and neither read passes the end
    /// of the object.
    fn emit_overlapped_load(&mut self, base: Reg, offset: i64, width: i64, high: i64, dst: Reg) {
        // R10 and R11 are the only scratch registers, and `dst` is either an
        // allocated register or R10 -- never R11. R11 also carries the
        // computed address at several callers, which is why the half that
        // lands in `base` is read last.
        let scratch = Reg::R11;
        let halves = [(offset, dst), (offset + high, scratch)];
        let halves = if dst == base {
            [halves[1], halves[0]]
        } else {
            // `base` may be R11, and then the high half overwrites it -- which
            // is already the last read, so the natural order stands.
            halves
        };
        for (at, into) in halves {
            let addr = MemAddr::BaseOffset { base, offset: at };
            if width == 4 {
                // `movl` zeroes the upper half; `movw` would not.
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B32,
                    src: GpOperand::Mem(addr),
                    dst: GpOperand::Reg(into),
                });
            } else {
                self.push_lir(X86Inst::Movzx {
                    src_size: OperandSize::from_bits(
                        ByteSize::new(width as u64)
                            .bits()
                            .expect("a half is at most four bytes"),
                    ),
                    dst_size: OperandSize::B32,
                    src: GpOperand::Mem(addr),
                    dst: into,
                });
            }
        }
        self.push_lir(X86Inst::Shl {
            size: OperandSize::B64,
            count: ShiftCount::Imm(high as u8 * 8),
            dst: scratch,
        });
        self.push_lir(X86Inst::Or {
            size: OperandSize::B64,
            src: GpOperand::Reg(scratch),
            dst,
        });
    }

    pub(super) fn emit_load(&mut self, insn: &Instruction, types: &TypeTable) {
        let mem_size = insn.size;
        let reg_size = insn.size.max(Bits::new(32));
        let addr = match insn.src.first() {
            Some(&s) => s,
            None => return,
        };
        let target = match insn.target {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);

        // Check if this is a 128-bit integer load (target is an int128 pseudo).
        // For int128 local variables, the IR Load uses a Sym pseudo (addr) which
        // resolves to the variable's stack slot. This is effectively a stack-to-stack
        // copy via the emit_int128_copy path. For pointer dereferences (*ptr where
        // ptr is to an int128), addr is a runtime pointer that must be dereferenced.
        if self.int128_pseudos.contains(&target) {
            if Self::refuse_segment_access(insn, "a 128-bit integer load") {
                return;
            }
            let addr_loc = self.get_location(addr);
            // A stack slot holding the value itself, or one holding a pointer
            // to it? Only the pseudo's *kind* says: a `Sym` names storage,
            // and anything else in a slot -- an `Alloca` result, a spilled
            // address -- holds a pointer. Treating every `Loc::Stack` as the
            // value copied the pointer's own bits as the low half, which is
            // how `_Complex __int128` arithmetic came back as two stack
            // addresses.
            let addr_names_storage = self.pseudos.is_sym(addr);
            match &addr_loc {
                Loc::Stack(_) if !addr_names_storage => {
                    // A pointer in a slot: load it, then read through it.
                    let dst_lo = self.int128_lo_mem_loc(&dst_loc);
                    let dst_hi = self.int128_hi_mem_loc(&dst_loc);
                    self.emit_move(addr, Reg::R10, Bits::new(64));
                    if insn.offset != 0 {
                        self.push_lir(X86Inst::Add {
                            size: OperandSize::B64,
                            src: GpOperand::Imm(insn.displacement()),
                            dst: Reg::R10,
                        });
                    }
                    for (off, dst) in [(0, dst_lo), (8, dst_hi)] {
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(MemAddr::BaseOffset {
                                base: Reg::R10,
                                offset: off,
                            }),
                            dst: GpOperand::Reg(Reg::R11),
                        });
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Reg(Reg::R11),
                            dst: GpOperand::Mem(dst),
                        });
                    }
                }
                Loc::Stack(_) | Loc::IncomingArg(_) | Loc::Imm(_) => {
                    // addr is a local/sym — do stack-to-stack copy
                    self.emit_int128_copy(addr, target);
                }
                Loc::Global(name) => {
                    // Global int128: load address into R10, then load both halves.
                    // emit_move would load the VALUE (double deref), so load
                    // the address directly instead.
                    let dst_lo = self.int128_lo_mem_loc(&dst_loc);
                    let dst_hi = self.int128_hi_mem_loc(&dst_loc);
                    let symbol = Symbol::named(name.clone());
                    if self.needs_got_access(name) {
                        // GOT: movq loads the address
                        self.push_lir(X86Inst::Mov {
                            size: OperandSize::B64,
                            src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(
                                name.clone(),
                            ))),
                            dst: GpOperand::Reg(Reg::R10),
                        });
                    } else {
                        // RIP-relative: LEA to get address
                        self.push_lir(X86Inst::Lea {
                            addr: MemAddr::RipRelative(symbol),
                            dst: Reg::R10,
                        });
                    }
                    if insn.offset != 0 {
                        self.push_lir(X86Inst::Add {
                            size: OperandSize::B64,
                            src: GpOperand::Imm(insn.displacement()),
                            dst: Reg::R10,
                        });
                    }
                    // Load both halves from [R10]
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::R10,
                            offset: 0,
                        }),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::R11),
                        dst: GpOperand::Mem(dst_lo),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::R10,
                            offset: 8,
                        }),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::R11),
                        dst: GpOperand::Mem(dst_hi),
                    });
                }
                _ => {
                    // addr is a runtime pointer — dereference it
                    let dst_lo = self.int128_lo_mem_loc(&dst_loc);
                    let dst_hi = self.int128_hi_mem_loc(&dst_loc);
                    self.emit_move(addr, Reg::R10, Bits::new(64));
                    if insn.offset != 0 {
                        self.push_lir(X86Inst::Add {
                            size: OperandSize::B64,
                            src: GpOperand::Imm(insn.displacement()),
                            dst: Reg::R10,
                        });
                    }
                    // Copy 16 bytes from [R10] to dst
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::R10,
                            offset: 0,
                        }),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::R11),
                        dst: GpOperand::Mem(dst_lo),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::BaseOffset {
                            base: Reg::R10,
                            offset: 8,
                        }),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(Reg::R11),
                        dst: GpOperand::Mem(dst_hi),
                    });
                }
            }
            return;
        }

        // Check if this is an FP load
        let is_fp = insn.typ.is_some_and(|t| types.is_float(t)) || matches!(dst_loc, Loc::Xmm(_));

        if is_fp {
            // Long double uses x87, not SSE
            if self.is_longdouble_op(insn, types) {
                if Self::refuse_segment_access(insn, "a long double load") {
                    return;
                }
                self.emit_x87_load(insn);
            } else {
                self.emit_fp_load(insn, types);
            }
            return;
        }

        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::R10, // Use scratch register R10
        };

        // Sign- or zero-extend by the type's signedness. `is_unsigned`
        // answers for plain `char` per the target, so there is nothing to
        // special-case here.
        let is_unsigned = insn.typ.is_some_and(|t| types.is_unsigned(t));

        let mem = self.access_mem_operand(insn, addr, Reg::R11);
        self.emit_extending_load(mem, mem_size, reg_size, is_unsigned, dst_reg);
        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, reg_size);
        }
    }

    pub(super) fn emit_store(&mut self, insn: &Instruction, types: &TypeTable) {
        // Use actual size for memory stores (8, 16, 32, 64 bits)
        // This is critical for char/short types that need byte/word stores
        let mem_size = insn.size;
        // Register operations use minimum 32-bit
        let reg_size = insn.size.max(Bits::new(32));

        let (addr, value) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&a), Some(&v)) => (a, v),
            _ => return,
        };

        // Check if this is an FP store
        let value_loc = self.get_location(value);
        let is_fp = insn.typ.is_some_and(|t| types.is_float(t))
            || matches!(value_loc, Loc::Xmm(_) | Loc::FImm(..));

        if is_fp {
            // Long double uses x87, not SSE
            if self.is_longdouble_op(insn, types) {
                if Self::refuse_segment_access(insn, "a long double store") {
                    return;
                }
                self.emit_x87_store(insn);
            } else {
                self.emit_fp_store(insn, types);
            }
            return;
        }

        // For struct stores (size > 64), we need to copy multiple words
        // The value is a symbol containing the struct data
        if mem_size > Bits::new(64) {
            if !Self::refuse_segment_access(insn, "a store wider than 64 bits") {
                self.emit_struct_store(insn, addr, value);
            }
            return;
        }

        // Get the value to a register - use its existing register if available,
        // otherwise use R10 as scratch (avoiding Rax which may hold other live values)
        let value_reg = match &value_loc {
            Loc::Reg(r) => *r,
            _ => {
                self.emit_move(value, Reg::R10, reg_size);
                Reg::R10
            }
        };

        let mem = self.access_mem_operand(insn, addr, Reg::R11);
        // A local object's own slot is stored at the width `SymSlot::store_bits`
        // decides; everything else at the access width.
        let store_bits = match self.get_location(addr) {
            Loc::Stack(_) if self.pseudos.is_sym(addr) => {
                SymSlot::store_bits(self.sym_slots.get(&addr), mem_size, insn.offset)
            }
            _ => mem_size,
        };
        self.push_lir(X86Inst::Mov {
            size: OperandSize::from_bits(store_bits),
            src: GpOperand::Reg(value_reg),
            dst: GpOperand::Mem(mem),
        });
    }

    /// Emit a struct copy (store of size > 64 bits)
    /// The value is a symbol or pointer containing the source struct data
    fn emit_struct_store(&mut self, insn: &Instruction, addr: PseudoId, value: PseudoId) {
        let size_bytes = ByteSize::new(u64::from(insn.size.get() / 8));

        // Get source address (where the struct data is)
        let value_loc = self.get_location(value);
        // Get destination address
        let addr_loc = self.get_location(addr);

        // Special case: if value is immediate 0, zero the struct instead of copying
        if let Loc::Imm(0) = value_loc {
            self.emit_struct_zero(insn, addr, size_bytes);
            return;
        }

        // Load source address into R10
        match value_loc {
            Loc::Stack(offset) => {
                if self.pseudos.is_sym(value) {
                    self.push_lir(X86Inst::Lea {
                        addr: self.stack_mem(offset),
                        dst: Reg::R10,
                    });
                } else {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(self.stack_mem(offset)),
                        dst: GpOperand::Reg(Reg::R10),
                    });
                }
            }
            Loc::Reg(r) => {
                if r != Reg::R10 {
                    // LIR: mov for source address
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(r),
                        dst: GpOperand::Reg(Reg::R10),
                    });
                }
            }
            Loc::Global(ref name) => {
                // LIR: lea for global source address
                if self.needs_got_access(name) {
                    // External symbols on macOS: load address from GOT
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(name.clone()))),
                        dst: GpOperand::Reg(Reg::R10),
                    });
                } else {
                    let symbol = Symbol::named(name.clone());
                    self.push_lir(X86Inst::Lea {
                        addr: MemAddr::RipRelative(symbol),
                        dst: Reg::R10,
                    });
                }
            }
            _ => return,
        }

        // Load destination address into R11
        match addr_loc {
            Loc::Stack(offset) => {
                let is_symbol = self.pseudos.is_sym(addr);

                if is_symbol {
                    // Local variable — LEA to get direct stack address
                    self.push_lir(X86Inst::Lea {
                        addr: self.stack_mem(offset - insn.displacement()),
                        dst: Reg::R11,
                    });
                } else {
                    // Spilled pointer — load the pointer value from the slot
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(self.stack_mem(offset)),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    if insn.offset != 0 {
                        self.push_lir(X86Inst::Add {
                            size: OperandSize::B64,
                            src: GpOperand::Imm(insn.displacement()),
                            dst: Reg::R11,
                        });
                    }
                }
            }
            Loc::Reg(r) => {
                if insn.offset != 0 {
                    // LIR: lea with offset
                    self.push_lir(X86Inst::Lea {
                        addr: MemAddr::BaseOffset {
                            base: r,
                            offset: insn.displacement(),
                        },
                        dst: Reg::R11,
                    });
                } else if r != Reg::R11 {
                    // LIR: mov for destination address
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(r),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                }
            }
            Loc::Global(ref name) => {
                // LIR: lea for global destination address
                if self.needs_got_access(name) {
                    // External symbols on macOS: load address from GOT
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(name.clone()))),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                } else {
                    let symbol = Symbol::named(name.clone());
                    self.push_lir(X86Inst::Lea {
                        addr: MemAddr::RipRelative(symbol),
                        dst: Reg::R11,
                    });
                }
                if insn.offset != 0 {
                    self.push_lir(X86Inst::Add {
                        size: OperandSize::B64,
                        src: GpOperand::Imm(insn.displacement()),
                        dst: Reg::R11,
                    });
                }
            }
            _ => return,
        }

        self.copy_bytes((Reg::R10, 0), (Reg::R11, 0), size_bytes);
    }

    /// Copy exact `bytes` from `src` to `dst` in descending power-of-two chunks
    /// so odd-sized aggregates never read or write past their end.
    fn copy_bytes(&mut self, src: (Reg, i64), dst: (Reg, i64), bytes: ByteSize) {
        let qwords = (bytes.get() / 8) as u32;
        if qwords > 0 {
            self.copy_eightbytes(src, dst, qwords);
        }
        let rem = bytes.get() % 8;
        if rem == 0 {
            return;
        }
        let base_off = i64::from(qwords) * 8;
        let has_sse2 = self.base.isa.has_sse2();
        let mut gp_tail = Vec::new();
        for (off, chunk) in crate::ir::memexpand::block_chunks(ByteSize::new(rem)) {
            if has_sse2 && matches!(chunk, crate::ir::memexpand::Chunk::B4) {
                self.push_lir(X86Inst::MovFp {
                    size: FpSize::Single,
                    src: XmmOperand::Mem(MemAddr::BaseOffset {
                        base: src.0,
                        offset: src.1 + base_off + off,
                    }),
                    dst: XmmOperand::Reg(XmmReg::Xmm15),
                });
                self.push_lir(X86Inst::MovFp {
                    size: FpSize::Single,
                    src: XmmOperand::Reg(XmmReg::Xmm15),
                    dst: XmmOperand::Mem(MemAddr::BaseOffset {
                        base: dst.0,
                        offset: dst.1 + base_off + off,
                    }),
                });
            } else {
                gp_tail.push((base_off + off, OperandSize::from_bits(chunk.bits())));
            }
        }
        if !gp_tail.is_empty() {
            debug_assert!(src.0 != Reg::Rax && dst.0 != Reg::Rax);
            self.push_saved(Reg::Rax);
            let adj = |base: Reg| if base == Reg::Rsp { 8 } else { 0 };
            for (off, size) in gp_tail {
                self.push_lir(X86Inst::Mov {
                    size,
                    src: GpOperand::Mem(MemAddr::BaseOffset {
                        base: src.0,
                        offset: src.1 + off + adj(src.0),
                    }),
                    dst: GpOperand::Reg(Reg::Rax),
                });
                self.push_lir(X86Inst::Mov {
                    size,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Mem(MemAddr::BaseOffset {
                        base: dst.0,
                        offset: dst.1 + off + adj(dst.0),
                    }),
                });
            }
            self.pop_saved(Reg::Rax);
        }
    }

    /// Copy `count` eightbytes from `src` to `dst`, each a base register
    /// and displacement, through the reserved %xmm15 -- or without SSE2,
    /// where no XMM register may be touched, through %rax, saved around
    /// the copy since it may hold a live pseudo. A base of %rsp is read
    /// past the push.
    pub(super) fn copy_eightbytes(&mut self, src: (Reg, i64), dst: (Reg, i64), count: u32) {
        let at = |(base, offset): (Reg, i64), i: u32, pushed: i64| MemAddr::BaseOffset {
            base,
            offset: offset + i64::from(i * 8) + if base == Reg::Rsp { pushed } else { 0 },
        };
        if !self.base.isa.has_sse2() {
            debug_assert!(src.0 != Reg::Rax && dst.0 != Reg::Rax);
            self.push_saved(Reg::Rax);
            for i in 0..count {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(at(src, i, 8)),
                    dst: GpOperand::Reg(Reg::Rax),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::Rax),
                    dst: GpOperand::Mem(at(dst, i, 8)),
                });
            }
            self.pop_saved(Reg::Rax);
            return;
        }
        for i in 0..count {
            self.push_lir(X86Inst::MovFp {
                size: FpSize::Double,
                src: XmmOperand::Mem(at(src, i, 0)),
                dst: XmmOperand::Reg(XmmReg::Xmm15),
            });
            self.push_lir(X86Inst::MovFp {
                size: FpSize::Double,
                src: XmmOperand::Reg(XmmReg::Xmm15),
                dst: XmmOperand::Mem(at(dst, i, 0)),
            });
        }
    }

    /// Write a 128-bit constant into the sixteen bytes at `dst_loc`.
    ///
    /// Each half goes as an immediate where it fits in the `mov` displacement
    /// and through `movabs` where it does not. R10 is reserved scratch.
    pub(super) fn store_int128_imm(&mut self, v: i128, dst_loc: &Loc) {
        let lo = v as i64;
        let hi = (v >> 64) as u64 as i64;
        for (half, addr) in [
            (lo, self.int128_lo_mem_loc(dst_loc)),
            (hi, self.int128_hi_mem_loc(dst_loc)),
        ] {
            if half > i32::MAX as i64 || half < i32::MIN as i64 {
                self.push_lir(X86Inst::MovAbs {
                    imm: half,
                    dst: Reg::R10,
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::R10),
                    dst: GpOperand::Mem(addr),
                });
            } else {
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Imm(half),
                    dst: GpOperand::Mem(addr),
                });
            }
        }
    }

    fn emit_int128_copy(&mut self, src: PseudoId, dst: PseudoId) {
        let src_loc = self.get_location(src);
        let dst_loc = self.get_location(dst);

        // A `_Float128` meeting an `__int128` through a copy can be in an XMM
        // register on either side: all sixteen bytes move at once. Through
        // the fallback below, the low eight went over and the high eight
        // were zeroed.
        match (&src_loc, &dst_loc) {
            (Loc::Xmm(s), Loc::Xmm(d)) => {
                if s != d {
                    self.push_lir(X86Inst::MovFp {
                        size: FpSize::Quad,
                        src: XmmOperand::Reg(*s),
                        dst: XmmOperand::Reg(*d),
                    });
                }
                return;
            }
            (Loc::Xmm(s), _) => {
                self.push_lir(X86Inst::MovFp {
                    size: FpSize::Quad,
                    src: XmmOperand::Reg(*s),
                    dst: XmmOperand::Mem(self.int128_lo_mem_loc(&dst_loc)),
                });
                return;
            }
            (Loc::Stack(_) | Loc::IncomingArg(_), Loc::Xmm(d)) => {
                self.push_lir(X86Inst::MovFp {
                    size: FpSize::Quad,
                    src: XmmOperand::Mem(self.int128_lo_mem_loc(&src_loc)),
                    dst: XmmOperand::Reg(*d),
                });
                return;
            }
            _ => {}
        }

        match &src_loc {
            Loc::Imm(v) => self.store_int128_imm(*v, &dst_loc),
            Loc::Stack(_) | Loc::IncomingArg(_) => {
                // Stack-to-stack copy: two qword moves via R10
                let src_lo = self.int128_lo_mem_loc(&src_loc);
                let dst_lo = self.int128_lo_mem_loc(&dst_loc);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(src_lo),
                    dst: GpOperand::Reg(Reg::R10),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::R10),
                    dst: GpOperand::Mem(dst_lo),
                });
                let src_hi = self.int128_hi_mem_loc(&src_loc);
                let dst_hi = self.int128_hi_mem_loc(&dst_loc);
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Mem(src_hi),
                    dst: GpOperand::Reg(Reg::R10),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::R10),
                    dst: GpOperand::Mem(dst_hi),
                });
            }
            _ => {
                // Fallback: load lo half into R10 and store it
                self.emit_move(src, Reg::R10, Bits::new(64));
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Reg(Reg::R10),
                    dst: GpOperand::Mem(self.int128_lo_mem_loc(&dst_loc)),
                });
                self.push_lir(X86Inst::Mov {
                    size: OperandSize::B64,
                    src: GpOperand::Imm(0),
                    dst: GpOperand::Mem(self.int128_hi_mem_loc(&dst_loc)),
                });
            }
        }
    }

    /// Helper: get lo-half MemAddr for a 128-bit Loc.
    pub(super) fn int128_lo_mem_loc(&self, loc: &Loc) -> MemAddr {
        match loc {
            Loc::Stack(offset) => self.stack_mem(*offset),
            Loc::IncomingArg(offset) => MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: *offset,
            },
            _ => panic!("int128_lo_mem_loc: expected stack loc, got {:?}", loc),
        }
    }

    /// Helper: get hi-half MemAddr for a 128-bit Loc.
    pub(super) fn int128_hi_mem_loc(&self, loc: &Loc) -> MemAddr {
        match loc {
            Loc::Stack(offset) => self.stack_mem(*offset - 8),
            Loc::IncomingArg(offset) => MemAddr::BaseOffset {
                base: Reg::Rbp,
                offset: *offset + 8,
            },
            _ => panic!("int128_hi_mem_loc: expected stack loc, got {:?}", loc),
        }
    }

    /// Emit code to zero a struct (for struct = {0} initialization)
    fn emit_struct_zero(&mut self, insn: &Instruction, addr: PseudoId, size_bytes: ByteSize) {
        let addr_loc = self.get_location(addr);

        // Load destination address into R11
        match addr_loc {
            Loc::Stack(offset) => {
                if self.pseudos.is_sym(addr) {
                    self.push_lir(X86Inst::Lea {
                        addr: self.stack_mem(offset - insn.displacement()),
                        dst: Reg::R11,
                    });
                } else {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(self.stack_mem(offset)),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                    if insn.offset != 0 {
                        self.push_lir(X86Inst::Add {
                            size: OperandSize::B64,
                            src: GpOperand::Imm(insn.displacement()),
                            dst: Reg::R11,
                        });
                    }
                }
            }
            Loc::Reg(r) => {
                if insn.offset != 0 {
                    self.push_lir(X86Inst::Lea {
                        addr: MemAddr::BaseOffset {
                            base: r,
                            offset: insn.displacement(),
                        },
                        dst: Reg::R11,
                    });
                } else if r != Reg::R11 {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(r),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                }
            }
            Loc::Global(ref name) => {
                if self.needs_got_access(name) {
                    self.push_lir(X86Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Mem(MemAddr::GotPcrel(Symbol::extern_sym(name.clone()))),
                        dst: GpOperand::Reg(Reg::R11),
                    });
                } else {
                    let symbol = Symbol::named(name.clone());
                    self.push_lir(X86Inst::Lea {
                        addr: MemAddr::RipRelative(symbol),
                        dst: Reg::R11,
                    });
                }
                if insn.offset != 0 {
                    self.push_lir(X86Inst::Add {
                        size: OperandSize::B64,
                        src: GpOperand::Imm(insn.displacement()),
                        dst: Reg::R11,
                    });
                }
            }
            _ => return,
        }

        // Load 0 into R10 once
        self.push_lir(X86Inst::Mov {
            size: OperandSize::B64,
            src: GpOperand::Imm(0),
            dst: GpOperand::Reg(Reg::R10),
        });

        // Store exact zero chunks so odd-sized aggregates never overwrite neighbors
        for (byte_offset, chunk) in crate::ir::memexpand::block_chunks(size_bytes) {
            self.push_lir(X86Inst::Mov {
                size: OperandSize::from_bits(chunk.bits()),
                src: GpOperand::Reg(Reg::R10),
                dst: GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::R11,
                    offset: byte_offset,
                }),
            });
        }
    }

    pub(super) fn emit_copy_with_type(
        &mut self,
        src: PseudoId,
        dst: PseudoId,
        size: Bits,
        typ: Option<TypeId>,
        types: &TypeTable,
    ) {
        // Handle 128-bit integer copies (stack-to-stack).
        // Only intercept when src/dst are known int128 pseudos.
        // Do NOT check size==128 here — 16-byte structs also have size 128 but
        // use the struct copy path instead.
        if self.int128_pseudos.contains(&src) || self.int128_pseudos.contains(&dst) {
            self.emit_int128_copy(src, dst);
            return;
        }

        // Keep actual size for handling narrow types
        let actual_size = size;
        let reg_size = size.max(Bits::new(32));
        let dst_loc = self.get_location(dst);
        let src_loc = self.get_location(src);

        // Check if this is a FP copy (source or dest is in XMM, is FImm, or type is float)
        let is_fp_copy = matches!(&src_loc, Loc::Xmm(_) | Loc::FImm(..))
            || matches!(&dst_loc, Loc::Xmm(_))
            || typ.is_some_and(|t| types.is_float(t));

        // M9a — identity-Copy elision. When the allocator placed the
        // source and destination pseudos at the same location AND the
        // copy doesn't carry narrow-type truncation (8/16 bit needs
        // explicit AND/SHL+SAR) AND it's not a FP copy (FP path has
        // size-specific quirks), the Copy is a true no-op and can be
        if src_loc == dst_loc && actual_size >= Bits::new(32) && !is_fp_copy {
            return;
        }

        // Check if this is long double (uses x87, not XMM)
        let is_longdouble = typ.is_some_and(|t| types.kind(t) == TypeKind::LongDouble);

        // Sign- or zero-extend by the type's signedness. `is_unsigned`
        // answers for plain `char` per the target, so there is nothing to
        // special-case here.
        let is_unsigned = typ.is_some_and(|t| types.is_unsigned(t));

        if is_fp_copy {
            // Long double uses x87, not XMM
            if is_longdouble {
                let src_addr = self.get_x87_mem_addr(src);
                self.push_lir(X86Inst::X87Load { addr: src_addr });
                let dst_addr = self.get_x87_mem_addr(dst);
                self.push_lir(X86Inst::X87Store { addr: dst_addr });
            } else {
                // Handle regular FP copy (float/double).
                // Reserved scratch when target lives on the stack (see
                // emit_fp_binop in float.rs for the full rationale).
                let dst_xmm = match &dst_loc {
                    Loc::Xmm(x) => *x,
                    _ => XmmReg::Xmm15,
                };

                // Use type-aware size for FP operations
                let fp_fmt = self.fp_format(typ, reg_size, types);
                self.emit_fp_move(src, dst_xmm, fp_fmt);

                if !matches!(&dst_loc, Loc::Xmm(x) if *x == dst_xmm) {
                    self.emit_fp_move_from_xmm(dst_xmm, &dst_loc, fp_fmt);
                }
            }
        } else {
            // Integer copy
            match &dst_loc {
                Loc::Reg(r) => {
                    // A narrow value is kept extended to 32 bits by its type's
                    // signedness, which is what every consumer reads.
                    let narrow = match actual_size.get() {
                        8 => Some(OperandSize::B8),
                        16 => Some(OperandSize::B16),
                        _ => None,
                    };
                    match (narrow, &src_loc) {
                        // A constant is extended now rather than at run time:
                        // `char buf[16] = {0}` spent a shift pair on every
                        // zero byte.
                        (Some(_), Loc::Imm(v)) => {
                            let v =
                                crate::ir::constfold::at_width(*v, actual_size.get(), !is_unsigned);
                            self.push_lir(X86Inst::Mov {
                                size: OperandSize::B32,
                                src: GpOperand::Imm(v as i64),
                                dst: GpOperand::Reg(*r),
                            });
                        }
                        (Some(src_size), _) => {
                            self.emit_move(src, *r, reg_size);
                            let src = GpOperand::Reg(*r);
                            let dst_size = OperandSize::B32;
                            self.push_lir(if is_unsigned {
                                X86Inst::Movzx {
                                    src_size,
                                    dst_size,
                                    src,
                                    dst: *r,
                                }
                            } else {
                                X86Inst::Movsx {
                                    src_size,
                                    dst_size,
                                    src,
                                    dst: *r,
                                }
                            });
                        }
                        (None, _) => self.emit_move(src, *r, reg_size),
                    }
                }
                Loc::Stack(_) => {
                    // All regalloc stack slots are 8 bytes on x86-64.
                    // Always store full 64-bit to prevent stale upper bytes
                    // from being read by subsequent 64-bit loads of the same slot.
                    // movl to a 32-bit register zero-extends to 64-bit on x86-64,
                    // so loading with reg_size then storing with 64 is correct.
                    self.emit_move(src, Reg::R10, reg_size);
                    if actual_size <= Bits::new(16) {
                        // 8/16-bit values: store actual size (these are char/short
                        // fields stored to struct offsets, not full stack slots)
                        self.emit_move_to_loc(Reg::R10, &dst_loc, actual_size);
                    } else {
                        // 32-bit values: store as 64-bit to zero-fill upper 4 bytes
                        self.emit_move_to_loc(Reg::R10, &dst_loc, Bits::new(64));
                    }
                }
                _ => {}
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::arch::codegen::PseudoTable;
    use crate::ir::Pseudo;
    use crate::target::{Arch, Os, Target};

    const SYM: PseudoId = PseudoId(1);
    const PTR: PseudoId = PseudoId(2);

    /// A code generator in which `SYM` is a local object and `PTR` a pointer
    /// value, placed at `sym_loc` and `ptr_loc`.
    fn codegen(sym_loc: Loc, ptr_loc: Loc) -> X86_64CodeGen {
        let mut cg = X86_64CodeGen::new(Target::new(Arch::X86_64, Os::Linux));
        cg.pseudos = PseudoTable::new(&[Pseudo::sym(SYM, "x".into()), Pseudo::reg(PTR, 2)]);
        cg.locations.set(SYM, sym_loc);
        cg.locations.set(PTR, ptr_loc);
        cg
    }

    /// The same stack slot is the object for a symbol and holds the address
    /// for a pointer value: only the pseudo's kind tells them apart.
    #[test]
    fn a_stack_slot_is_the_object_only_for_a_symbol() {
        let mut cg = codegen(Loc::Stack(16), Loc::Stack(16));
        let slot = cg.stack_mem(16);

        assert_eq!(cg.scalar_mem_operand(SYM, 4, Reg::R11), cg.stack_mem(12));
        assert!(
            cg.base.lir_buffer.is_empty(),
            "a symbol's slot needs no setup"
        );

        assert_eq!(
            cg.scalar_mem_operand(PTR, 4, Reg::R11),
            MemAddr::BaseOffset {
                base: Reg::R11,
                offset: 4
            }
        );
        assert!(matches!(
            cg.base.lir_buffer.as_slice(),
            [X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(m),
                dst: GpOperand::Reg(Reg::R11),
            }] if *m == slot
        ));
    }

    /// A pointer passed on the stack is loaded from its slot, into the
    /// scratch register the caller names.
    #[test]
    fn an_incoming_stack_pointer_is_loaded() {
        let mut cg = codegen(Loc::Stack(8), Loc::IncomingArg(16));
        assert_eq!(
            cg.scalar_mem_operand(PTR, 0, Reg::R9),
            MemAddr::BaseOffset {
                base: Reg::R9,
                offset: 0
            }
        );
        assert!(matches!(
            cg.base.lir_buffer.as_slice(),
            [X86Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Mem(MemAddr::BaseOffset {
                    base: Reg::Rbp,
                    offset: 16
                }),
                dst: GpOperand::Reg(Reg::R9),
            }]
        ));
    }

    /// A pointer in a register is the base; a global is RIP-relative.
    #[test]
    fn a_register_is_the_base_and_a_global_is_its_symbol() {
        let mut cg = codegen(Loc::Global("g".into()), Loc::Reg(Reg::Rax));
        assert_eq!(
            cg.scalar_mem_operand(PTR, 8, Reg::R11),
            MemAddr::BaseOffset {
                base: Reg::Rax,
                offset: 8
            }
        );
        assert_eq!(
            cg.scalar_mem_operand(SYM, 0, Reg::R11),
            MemAddr::RipRelative(Symbol::global("g"))
        );
        assert!(cg.base.lir_buffer.is_empty());
    }
}
