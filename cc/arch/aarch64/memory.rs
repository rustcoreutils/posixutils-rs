//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// AArch64 memory access lowering: address computation, loads, stores,
// moves, struct copies and 128-bit integer transfers
//

use crate::arch::aarch64::codegen::Aarch64CodeGen;
use crate::arch::aarch64::lir::{Aarch64Inst, GpOperand, MemAddr};
use crate::arch::aarch64::regalloc::{Loc, LocalSlot, Reg, VReg};
use crate::arch::codegen::SymSlot;
use crate::arch::lir::{FpFormat, OperandSize};
use crate::ir::{Instruction, PseudoId};
use crate::target::Os;
use crate::types::{TypeId, TypeTable};
use crate::units::{Bits, ByteSize};

/// Result of computing a memory address for load/store operations
enum ComputedAddr {
    /// Direct memory address - no setup instructions needed
    Direct(MemAddr),
    /// Memory address after emitting setup instructions (e.g., loading spilled address)
    WithSetup(MemAddr),
    /// Global symbol - needs special handling (different for load vs store)
    Global(String),
}

impl Aarch64CodeGen {
    /// Whether `name` is a thread-local reached through the thread pointer,
    /// so that its address has to come from [`Self::emit_tls_addr`] and never
    /// from `adrp`/`:lo12:`, which would name the variable's initialization
    /// image rather than this thread's copy. ELF only -- Linux and FreeBSD
    /// alike; on Darwin `ir::tls` turns every thread-local reference into a
    /// `TlsAddr` before a backend sees it, so none arrives here.
    pub(super) fn is_elf_tls(&self, name: &str) -> bool {
        self.tls_symbols.contains(name) && self.base.target.os != Os::MacOS
    }

    /// Load address of a global symbol into a register
    pub(super) fn emit_load_addr(&mut self, name: &str, dst: Reg) {
        // Thread-local storage: compute TLS address directly (Linux ELF only)
        if self.is_elf_tls(name) {
            self.emit_tls_addr(name, dst);
            return;
        }

        // Local labels (starting with '.') don't get the _ prefix on macOS
        let sym = self.base.named_sym(name);

        if self.needs_got_access(name) {
            // External symbols on macOS: load address from GOT
            // ADRP + LDR from GOT
            let extern_sym = self.base.extern_sym(name);
            self.push_lir(Aarch64Inst::AdrpGotPage {
                sym: extern_sym.clone(),
                dst,
            });
            self.push_lir(Aarch64Inst::LdrSymGotPageOff {
                sym: extern_sym,
                base: dst,
                dst,
            });
        } else {
            // ADRP + ADD sequence for PIC address loading
            self.push_lir(Aarch64Inst::Adrp {
                sym: sym.clone(),
                dst,
            });
            self.push_lir(Aarch64Inst::AddSymOffset {
                sym,
                base: dst,
                dst,
            });
        }
    }

    /// Whether an access of `bytes` to the symbol `name` may fold the
    /// symbol's low bits into the load or store as `[x, :lo12:name]`.
    ///
    /// That operand is scaled by the access size, so the linker can encode it
    /// only when the symbol's address is a multiple of that size -- "relocation
    /// truncated to fit" otherwise. An 8-byte struct of `int`s is 4-aligned and
    /// is copied with one 64-bit load, so `struct S y = s;` failed to link
    /// (`execute/20040709-1`). A symbol whose alignment is unknown here -- a
    /// literal pool label, say -- is not folded either.
    pub(super) fn lo12_folds(&self, name: &str, bytes: u32) -> bool {
        self.sym_align
            .get(name)
            .is_some_and(|a| a.bytes() >= u64::from(bytes))
    }

    /// Load value of a global symbol into a register with specified size
    pub(super) fn emit_load_global(&mut self, name: &str, dst: Reg, size: OperandSize) {
        // Thread-local storage: compute TLS address, then load value (Linux ELF only)
        if self.is_elf_tls(name) {
            self.emit_tls_addr(name, dst);
            // dst now holds the address of the TLS variable; load from it
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::Base(dst),
                dst,
            });
            return;
        }

        // Local labels (starting with '.') don't get the _ prefix on macOS
        let sym = self.base.named_sym(name);

        if self.needs_got_access(name) {
            // External symbols on macOS: load address from GOT, then load value
            // ADRP + LDR from GOT gets address, then LDR value
            let extern_sym = self.base.extern_sym(name);
            self.push_lir(Aarch64Inst::AdrpGotPage {
                sym: extern_sym.clone(),
                dst,
            });
            self.push_lir(Aarch64Inst::LdrSymGotPageOff {
                sym: extern_sym,
                base: dst,
                dst,
            });
            // Now dst contains the address, load the actual value
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::Base(dst),
                dst,
            });
        } else if self.lo12_folds(name, size.bits() / 8) {
            // ADRP + LDR sequence for PIC value loading
            self.push_lir(Aarch64Inst::Adrp {
                sym: sym.clone(),
                dst,
            });
            self.push_lir(Aarch64Inst::LdrSymOffset {
                size,
                sym,
                base: dst,
                dst,
            });
        } else {
            // Not aligned to the access: form the address, then load.
            self.push_lir(Aarch64Inst::Adrp {
                sym: sym.clone(),
                dst,
            });
            self.push_lir(Aarch64Inst::AddSymOffset {
                sym,
                base: dst,
                dst,
            });
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::Base(dst),
                dst,
            });
        }
    }

    /// Put the immediate `val` in `dst`, at `size` bits (at least 32).
    ///
    /// One `Mov`: its printer (`emit_mov_imm` in `lir.rs`) builds whatever
    /// `movz`/`movk` sequence the value needs, which is the one place that
    /// sequence is spelled out. This used to build its own for anything
    /// outside -0x8000..=0xFFFF, a second copy of the same rule.
    pub(super) fn emit_mov_imm(&mut self, dst: Reg, val: i64, size: Bits) {
        self.push_lir(Aarch64Inst::Mov {
            size: OperandSize::from_bits(size.max(Bits::new(32))),
            src: GpOperand::Imm(val),
            dst,
        });
    }

    pub(super) fn emit_move(&mut self, src: PseudoId, dst: Reg, size: Bits) {
        let actual_size = size; // Keep original size for sub-32-bit stack loads
        let size = size.max(Bits::new(32));
        let loc = self.get_location(src);
        let op_size = OperandSize::from_bits(size);

        match loc {
            Loc::Reg(r) if r == dst => {}
            Loc::Reg(r) => {
                // LIR: mov register to register
                self.push_lir(Aarch64Inst::Mov {
                    size: op_size,
                    src: GpOperand::Reg(r),
                    dst,
                });
            }
            ref l @ Loc::Stack(_) => {
                // Spill slots (`!is_sym`) hold the full 32-bit sign/zero-extended
                // value written by `emit_move_to_loc`; load at >= 32 bits so
                // narrow signed spills keep their sign bits.
                let load_bits = if self.pseudos.is_sym(src) {
                    actual_size.max(Bits::new(8))
                } else {
                    actual_size.max(Bits::new(32))
                };
                let load_size = OperandSize::from_bits(load_bits);
                self.push_lir(Aarch64Inst::Ldr {
                    size: load_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst,
                });
            }
            ref l @ Loc::IncomingArg(_) => {
                // Incoming stack arguments may only occupy their declared width.
                let load_size = OperandSize::from_bits(actual_size.max(Bits::new(8)));
                self.push_lir(Aarch64Inst::Ldr {
                    size: load_size,
                    addr: self.loc_mem(l).unwrap(),
                    dst,
                });
            }
            Loc::Imm(v) => {
                self.emit_mov_imm(dst, v as i64, size);
            }
            Loc::Global(name) => {
                let load_size = OperandSize::from_bits(actual_size.max(Bits::new(8)));
                self.emit_load_global(&name, dst, load_size);
            }
            Loc::VReg(v) => {
                // LIR: fmov from FP to GP register
                let fp_size = if size <= Bits::new(32) {
                    FpFormat::Binary32
                } else {
                    FpFormat::Binary64
                };
                self.push_lir(Aarch64Inst::FmovToGp {
                    size: fp_size,
                    src: v,
                    dst,
                });
            }
            Loc::FImm(f, imm_size) => {
                // Use the size from the FImm, not the passed-in size
                // This ensures float constants are loaded correctly for their type
                let bits = f.to_bits_at_width(imm_size);
                self.emit_mov_imm(dst, bits, imm_size);
            }
        }
    }

    /// Move a 128-bit value from a source pseudo to a stack destination.
    /// Both halves (lo/hi) are loaded into scratch registers and stored via STP.
    fn emit_int128_move_to_stack(&mut self, src: PseudoId, dst_offset: LocalSlot) {
        let loc = self.get_location(src);
        match loc {
            ref loc @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                // Stack-to-stack copy: load lo/hi via LDP, store via STP.
                // A 128-bit argument that arrived on the stack is copied the
                // same way; without its arm it fell to the `_` case below and
                // was truncated to 64 bits.
                let src_mem = self.loc_mem(loc).unwrap();
                let dst_mem = self.stack_mem(dst_offset);
                self.push_lir(Aarch64Inst::Ldp {
                    size: OperandSize::B64,
                    addr: src_mem,
                    dst1: Reg::X9,
                    dst2: Reg::X10,
                });
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: Reg::X9,
                    src2: Reg::X10,
                    addr: dst_mem,
                });
            }
            Loc::Imm(v) => {
                let lo = v as u64 as i64;
                let hi = (v >> 64) as u64 as i64;
                self.emit_mov_imm(Reg::X9, lo, Bits::new(64));
                self.emit_mov_imm(Reg::X10, hi, Bits::new(64));
                let dst_mem = self.stack_mem(dst_offset);
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: Reg::X9,
                    src2: Reg::X10,
                    addr: dst_mem,
                });
            }
            _ => {
                // For other locations, load as 64-bit and zero-extend
                self.emit_move(src, Reg::X9, Bits::new(64));
                let dst_mem = self.stack_mem(dst_offset);
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: Reg::X9,
                    src2: Reg::Xzr,
                    addr: dst_mem,
                });
            }
        }
    }

    pub(super) fn emit_move_to_loc(&mut self, src: Reg, dst: &Loc, size: Bits) {
        // For stack stores, use actual size to properly handle char/short
        // For register-to-register, use minimum 32-bit
        match dst {
            Loc::Reg(r) if *r == src => {}
            Loc::Reg(r) => {
                let reg_size = size.max(Bits::new(32));
                // LIR: mov register to register
                self.push_lir(Aarch64Inst::Mov {
                    size: OperandSize::from_bits(reg_size),
                    src: GpOperand::Reg(src),
                    dst: *r,
                });
            }
            Loc::Stack(offset) => {
                // Every stack slot is at least 8 bytes wide and narrow values
                // are held extended to 32 bits in registers; store at least 32
                // bits so reloads (including Darwin argument setup) never read
                // uninitialized upper bytes.
                let op_size = OperandSize::from_bits(size.max(Bits::new(32)));
                self.push_lir(Aarch64Inst::Str {
                    size: op_size,
                    src,
                    addr: self.stack_mem(*offset),
                });
            }
            // A floating-point pseudo takes the value as its bit pattern.
            // Dropping it here left an `_Atomic double` load's result in X9
            // while its consumers read whatever the V register last held, so
            // `ad != n` compared against a stale value.
            Loc::VReg(v) => {
                self.push_lir(Aarch64Inst::FmovFromGp {
                    size: if size <= Bits::new(32) {
                        FpFormat::Binary32
                    } else {
                        FpFormat::Binary64
                    },
                    src,
                    dst: *v,
                });
            }
            _ => {}
        }
    }

    /// Compute memory address from a pseudo, handling all location types.
    /// For Loc::Stack with spilled addresses and other non-register/non-symbol locations,
    /// emits setup instructions to load the address into temp_reg.
    fn compute_mem_addr(
        &mut self,
        addr: PseudoId,
        insn_offset: i64,
        temp_reg: Reg,
    ) -> ComputedAddr {
        let addr_loc = self.get_location(addr);
        match addr_loc {
            Loc::Reg(r) => ComputedAddr::Direct(MemAddr::BaseOffset {
                base: r,
                offset: insn_offset,
            }),
            Loc::Stack(offset) => {
                // Check if the address operand is a symbol (local variable) or a temp (spilled address)
                let is_symbol = self.pseudos.is_sym(addr);

                if is_symbol {
                    // Local variable - access directly from stack slot (FP-relative for alloca safety)
                    ComputedAddr::Direct(self.stack_mem_plus(offset, insn_offset))
                } else {
                    // Spilled address - load address first (FP-relative for alloca safety)
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        addr: self.stack_mem(offset),
                        dst: temp_reg,
                    });
                    ComputedAddr::WithSetup(MemAddr::BaseOffset {
                        base: temp_reg,
                        offset: insn_offset,
                    })
                }
            }
            Loc::Global(name) => ComputedAddr::Global(name.clone()),
            _ => {
                // Other location types - emit move to temp register
                self.emit_move(addr, temp_reg, Bits::new(64));
                ComputedAddr::WithSetup(MemAddr::BaseOffset {
                    base: temp_reg,
                    offset: insn_offset,
                })
            }
        }
    }

    /// Put the address `addr` designates, plus `disp`, into `dst`, for an
    /// access that takes a bare base register: an exclusive, acquire or
    /// release load or store. `disp` is the access's
    /// [`Instruction::displacement`], so an atomic reaches `src[0] + offset`
    /// as every other memory access does.
    ///
    /// The address comes from [`Self::compute_mem_addr`], the rule every load
    /// and store uses: a `Sym`'s slot is the object, so its address is taken;
    /// any other pseudo's slot holds a pointer, which is loaded. Loading every
    /// operand as a value read a local object's contents as its address.
    pub(super) fn emit_addr_into(&mut self, addr: PseudoId, disp: i64, dst: Reg) {
        let (base, offset) = match self.compute_mem_addr(addr, disp, dst) {
            ComputedAddr::Global(name) => {
                self.emit_load_addr(&name, dst);
                (dst, disp)
            }
            ComputedAddr::Direct(MemAddr::BaseOffset { base, offset })
            | ComputedAddr::WithSetup(MemAddr::BaseOffset { base, offset }) => (base, offset),
            ComputedAddr::Direct(mem) | ComputedAddr::WithSetup(mem) => {
                unreachable!("compute_mem_addr gives base+offset, not {mem:?}")
            }
        };
        if offset != 0 {
            self.push_lir(Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: base,
                src2: GpOperand::Imm(offset),
                dst,
            });
        } else if base != dst {
            self.push_lir(Aarch64Inst::Mov {
                size: OperandSize::B64,
                src: GpOperand::Reg(base),
                dst,
            });
        }
    }

    /// Read `width + high` bytes at `[base, #offset]` into `dst` as two
    /// overlapping halves: `width` bytes at the front and `width` bytes at
    /// `high`, which `overlapping_halves` chose so the second ends exactly on
    /// the object's last byte.
    ///
    /// The halves share their middle bytes, which come back the same from
    /// both reads, so OR-ing them is exact -- and neither read passes the end
    /// of the object. Rounding the access up to the next width instead, which
    /// is what a bare `from_bits` does, reads up to three bytes too far and
    /// faults whenever a 3, 5, 6 or 7 byte object ends a page.
    fn emit_overlapped_load(&mut self, base: Reg, offset: i64, width: i64, high: i64, dst: Reg) {
        // `dst` is an allocated register or X9, so it is never X16 or X17;
        // `base` may be either, since that is what carries a computed address.
        let scratch = if base == Reg::X16 { Reg::X17 } else { Reg::X16 };
        let size = OperandSize::from_bits(
            ByteSize::new(width as u64)
                .bits()
                .expect("a half is at most four bytes"),
        );
        // Whichever half lands in `base` has to be read last: after
        // coalescing, `dst` can be the very register holding the address.
        // `scratch` is chosen above so that it never is.
        let halves = [(offset, dst), (offset + high, scratch)];
        let halves = if dst == base {
            [halves[1], halves[0]]
        } else {
            halves
        };
        for (at, into) in halves {
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::BaseOffset { base, offset: at },
                dst: into,
            });
        }
        self.push_lir(Aarch64Inst::Lsl {
            size: OperandSize::B64,
            src: scratch,
            amount: GpOperand::Imm(high * 8),
            dst: scratch,
        });
        self.push_lir(Aarch64Inst::Orr {
            size: OperandSize::B64,
            src1: dst,
            src2: GpOperand::Reg(scratch),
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
        let target = match insn.target() {
            Some(t) => t,
            None => return,
        };
        let dst_loc = self.get_location(target);

        // Check if this is an FP load
        let is_fp =
            insn.typ().is_some_and(|t| types.is_float(t)) || matches!(dst_loc, Loc::VReg(_));

        if is_fp {
            self.emit_fp_load(insn, types);
            return;
        }

        // 128-bit integer load: load both halves to destination stack slot
        if mem_size == Bits::new(128) {
            if let Loc::Stack(dst_offset) = dst_loc {
                match self.compute_mem_addr(addr, insn.displacement(), Reg::X16) {
                    ComputedAddr::Direct(mem_addr) | ComputedAddr::WithSetup(mem_addr) => {
                        self.push_lir(Aarch64Inst::Ldp {
                            size: OperandSize::B64,
                            addr: mem_addr,
                            dst1: Reg::X9,
                            dst2: Reg::X10,
                        });
                        self.push_lir(Aarch64Inst::Stp {
                            size: OperandSize::B64,
                            src1: Reg::X9,
                            src2: Reg::X10,
                            addr: self.stack_mem(dst_offset),
                        });
                    }
                    ComputedAddr::Global(name) => {
                        self.emit_load_addr(&name, Reg::X16);
                        if insn.offset() != 0 {
                            self.push_lir(Aarch64Inst::Add {
                                size: OperandSize::B64,
                                src1: Reg::X16,
                                src2: GpOperand::Imm(insn.displacement()),
                                dst: Reg::X16,
                            });
                        }
                        self.push_lir(Aarch64Inst::Ldp {
                            size: OperandSize::B64,
                            addr: MemAddr::Base(Reg::X16),
                            dst1: Reg::X9,
                            dst2: Reg::X10,
                        });
                        self.push_lir(Aarch64Inst::Stp {
                            size: OperandSize::B64,
                            src1: Reg::X9,
                            src2: Reg::X10,
                            addr: self.stack_mem(dst_offset),
                        });
                    }
                }
            }
            return;
        }

        let dst_reg = match &dst_loc {
            Loc::Reg(r) => *r,
            _ => Reg::X9,
        };

        // Sign- or zero-extend by the type's signedness. `is_unsigned`
        // answers for plain `char` per the target, so there is nothing to
        // special-case here.
        let is_unsigned = insn.typ().is_some_and(|t| types.is_unsigned(t));

        // Helper to emit the appropriate load instruction
        let emit_load_lir = |this: &mut Self, mem_addr: MemAddr| match mem_size.get() {
            8 if is_unsigned => {
                this.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B8,
                    addr: mem_addr,
                    dst: dst_reg,
                });
            }
            8 => {
                this.push_lir(Aarch64Inst::Ldrs {
                    src_size: OperandSize::B8,
                    dst_size: OperandSize::from_bits(reg_size),
                    addr: mem_addr,
                    dst: dst_reg,
                });
            }
            16 if is_unsigned => {
                this.push_lir(Aarch64Inst::Ldr {
                    size: OperandSize::B16,
                    addr: mem_addr,
                    dst: dst_reg,
                });
            }
            16 => {
                this.push_lir(Aarch64Inst::Ldrs {
                    src_size: OperandSize::B16,
                    dst_size: OperandSize::from_bits(reg_size),
                    addr: mem_addr,
                    dst: dst_reg,
                });
            }
            _ => match (
                crate::ir::memexpand::overlapping_halves(mem_size),
                &mem_addr,
            ) {
                (Some((width, high)), MemAddr::BaseOffset { base, offset }) => {
                    let (base, offset) = (*base, *offset);
                    this.emit_overlapped_load(base, offset, width, high, dst_reg);
                }
                _ => {
                    this.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::from_bits(mem_size),
                        addr: mem_addr,
                        dst: dst_reg,
                    });
                }
            },
        };

        match self.compute_mem_addr(addr, insn.displacement(), Reg::X16) {
            ComputedAddr::Direct(mem_addr) | ComputedAddr::WithSetup(mem_addr) => {
                emit_load_lir(self, mem_addr);
            }
            ComputedAddr::Global(name) => {
                match crate::ir::memexpand::overlapping_halves(mem_size) {
                    // A ragged global is read through its own address, so
                    // that the two halves can be addressed separately.
                    Some((width, high)) => {
                        self.emit_load_addr(&name, Reg::X17);
                        self.emit_overlapped_load(Reg::X17, 0, width, high, dst_reg);
                    }
                    None => {
                        let load_size = OperandSize::from_bits(mem_size);
                        self.emit_load_global(&name, dst_reg, load_size);
                    }
                }
            }
        }

        if !matches!(&dst_loc, Loc::Reg(r) if *r == dst_reg) {
            self.emit_move_to_loc(dst_reg, &dst_loc, reg_size);
        }
    }

    pub(super) fn emit_store(&mut self, insn: &Instruction, types: &TypeTable) {
        // Use actual size for memory stores (8, 16, 32, 64 bits)
        let mem_size = insn.size;

        let (addr, value) = match (insn.src.first(), insn.src.get(1)) {
            (Some(&a), Some(&v)) => (a, v),
            _ => return,
        };

        // Floating-point stores need the FP path, as they do on x86_64.
        // `emit_struct_store` below rejects V registers with an ICE, so a
        // 128-bit `long double` must be routed through `emit_fp_store`.
        let value_loc = self.get_location(value);
        let is_fp = insn.typ().is_some_and(|t| types.is_float(t))
            || matches!(value_loc, Loc::VReg(_) | Loc::FImm(..));
        if is_fp {
            self.emit_fp_store(insn, types);
            return;
        }

        // For struct stores (size > 64), we need to copy multiple words
        // The value is a symbol containing the struct data
        if mem_size > Bits::new(64) {
            // Check for Int128 immediate stores
            if mem_size == Bits::new(128) {
                let value_loc = self.get_location(value);
                if let Loc::Imm(v) = value_loc {
                    self.emit_int128_imm_store(insn, addr, v);
                    return;
                }
            }
            self.emit_struct_store(insn, addr, value, types);
            return;
        }

        // At the width `SymSlot::store_bits` decides.
        let store_size = OperandSize::from_bits(SymSlot::store_bits(
            self.sym_slots.get(&addr),
            mem_size,
            insn.offset(),
        ));

        // Use widened size for register load when store is widened
        let reg_size = if store_size == OperandSize::B64 {
            Bits::new(64)
        } else {
            insn.size.max(Bits::new(32))
        };

        let val_reg = match value_loc {
            Loc::Reg(r) => r,
            Loc::Imm(0) => Reg::Xzr,
            _ => {
                self.emit_move(value, Reg::X9, reg_size);
                Reg::X9
            }
        };

        // Helper to emit store instruction
        let emit_store_lir = |this: &mut Self, mem_addr: MemAddr| {
            this.push_lir(Aarch64Inst::Str {
                size: store_size,
                src: val_reg,
                addr: mem_addr,
            });
        };

        match self.compute_mem_addr(addr, insn.displacement(), Reg::X16) {
            ComputedAddr::Direct(mem_addr) | ComputedAddr::WithSetup(mem_addr) => {
                emit_store_lir(self, mem_addr);
            }
            ComputedAddr::Global(name) => {
                self.emit_load_addr(&name, Reg::X16);
                emit_store_lir(self, MemAddr::Base(Reg::X16));
            }
        }
    }

    /// Load the effective destination address of an aggregate or 128-bit store
    /// (`addr + insn.displacement()`) into `dst`.
    ///
    /// A `Sym` pseudo's stack/incoming slot IS the object itself, while any
    /// non-`Sym` pseudo (spilled pointer, stacked pointer argument) holds a
    /// pointer that must be loaded from its slot and optionally offset.
    fn load_struct_addr_into(&mut self, insn: &Instruction, addr: PseudoId, dst: Reg) {
        let addr_loc = self.get_location(addr);
        match addr_loc {
            ref loc @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                if self.pseudos.is_sym(addr) {
                    let (base, base_off) = self.loc_addr_parts(loc).unwrap();
                    let total_offset = base_off + insn.displacement();
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: base,
                        src2: GpOperand::Imm(total_offset),
                        dst,
                    });
                } else {
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        addr: self.loc_mem(loc).unwrap(),
                        dst,
                    });
                    if insn.offset() != 0 {
                        self.push_lir(Aarch64Inst::Add {
                            size: OperandSize::B64,
                            src1: dst,
                            src2: GpOperand::Imm(insn.displacement()),
                            dst,
                        });
                    }
                }
            }
            Loc::Reg(r) => {
                if insn.offset() != 0 {
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: r,
                        src2: GpOperand::Imm(insn.displacement()),
                        dst,
                    });
                } else if r != dst {
                    self.push_lir(Aarch64Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(r),
                        dst,
                    });
                }
            }
            Loc::Global(ref name) => {
                self.emit_load_addr(name, dst);
                if insn.offset() != 0 {
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: dst,
                        src2: GpOperand::Imm(insn.displacement()),
                        dst,
                    });
                }
            }
            Loc::Imm(_) => {
                self.emit_move(addr, dst, Bits::new(64));
                if insn.offset() != 0 {
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: dst,
                        src2: GpOperand::Imm(insn.displacement()),
                        dst,
                    });
                }
            }
            other => {
                panic!("ICE: load_struct_addr_into: unsupported address location {other:?}");
            }
        }
    }

    /// Emit a struct copy (store of size > 64 bits)
    /// The value is a symbol, 128-bit/vector value slot, or pointer containing
    /// the source data.
    fn emit_struct_store(
        &mut self,
        insn: &Instruction,
        addr: PseudoId,
        value: PseudoId,
        types: &TypeTable,
    ) {
        let size_bytes = ByteSize::new(u64::from(insn.size.get() / 8));

        // Get source address (where the struct data is)
        let value_loc = self.get_location(value);

        // Special case: if value is immediate 0, zero the struct instead of copying
        if let Loc::Imm(0) = value_loc {
            self.emit_struct_zero(insn, addr, size_bytes);
            return;
        }

        // Load source address into X16 (FP-relative for alloca safety). A
        // `Loc::Stack` / `Loc::IncomingArg` source holds the object's own
        // bytes directly when it is a `Sym` aggregate or a 16-byte `__int128`
        // / vector value slot; otherwise it is a spilled or stacked pointer to
        // the source aggregate and must be loaded from its slot.
        let value_is_storage = self.pseudos.is_sym(value)
            || insn.typ().is_some_and(|t| {
                matches!(
                    types.kind(t),
                    crate::types::TypeKind::Int128 | crate::types::TypeKind::Vector
                )
            });
        match value_loc {
            ref loc @ (Loc::Stack(_) | Loc::IncomingArg(_)) => {
                if value_is_storage {
                    let (base, total_offset) = self.loc_addr_parts(loc).unwrap();
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: base,
                        src2: GpOperand::Imm(total_offset),
                        dst: Reg::X16,
                    });
                } else {
                    self.push_lir(Aarch64Inst::Ldr {
                        size: OperandSize::B64,
                        addr: self.loc_mem(loc).unwrap(),
                        dst: Reg::X16,
                    });
                }
            }
            Loc::Reg(r) => {
                if r != Reg::X16 {
                    self.push_lir(Aarch64Inst::Mov {
                        size: OperandSize::B64,
                        src: GpOperand::Reg(r),
                        dst: Reg::X16,
                    });
                }
            }
            Loc::Global(ref name) => {
                self.emit_load_addr(name, Reg::X16);
            }
            other => {
                panic!("ICE: emit_struct_store: unsupported value location {other:?}");
            }
        }

        // Load destination address into X17 (FP-relative for alloca safety)
        self.load_struct_addr_into(insn, addr, Reg::X17);

        // Copy exact power-of-two chunks using X9 as temp so odd-sized
        // aggregates never read or write past their end.
        for (byte_offset, chunk) in crate::ir::memexpand::block_chunks(size_bytes) {
            let size = OperandSize::from_bits(chunk.bits());
            self.push_lir(Aarch64Inst::Ldr {
                size,
                addr: MemAddr::BaseOffset {
                    base: Reg::X16,
                    offset: byte_offset,
                },
                dst: Reg::X9,
            });
            self.push_lir(Aarch64Inst::Str {
                size,
                src: Reg::X9,
                addr: MemAddr::BaseOffset {
                    base: Reg::X17,
                    offset: byte_offset,
                },
            });
        }
    }

    /// Emit code to zero a struct (for struct = {0} initialization)
    fn emit_struct_zero(&mut self, insn: &Instruction, addr: PseudoId, size_bytes: ByteSize) {
        // Load destination address into X17
        self.load_struct_addr_into(insn, addr, Reg::X17);

        // Store exact zero chunks using XZR so odd-sized aggregates never overwrite neighbors
        for (byte_offset, chunk) in crate::ir::memexpand::block_chunks(size_bytes) {
            self.push_lir(Aarch64Inst::Str {
                size: OperandSize::from_bits(chunk.bits()),
                src: Reg::Xzr,
                addr: MemAddr::BaseOffset {
                    base: Reg::X17,
                    offset: byte_offset,
                },
            });
        }
    }

    /// Store a 128-bit immediate value to a memory destination
    fn emit_int128_imm_store(&mut self, insn: &Instruction, addr: PseudoId, v: i128) {
        let lo = v as u64 as i64;
        let hi = (v >> 64) as u64 as i64;
        self.emit_mov_imm(Reg::X9, lo, Bits::new(64));
        self.emit_mov_imm(Reg::X10, hi, Bits::new(64));

        match self.compute_mem_addr(addr, insn.displacement(), Reg::X16) {
            ComputedAddr::Direct(mem_addr) | ComputedAddr::WithSetup(mem_addr) => {
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: Reg::X9,
                    src2: Reg::X10,
                    addr: mem_addr,
                });
            }
            ComputedAddr::Global(name) => {
                self.emit_load_addr(&name, Reg::X16);
                if insn.offset() != 0 {
                    self.push_lir(Aarch64Inst::Add {
                        size: OperandSize::B64,
                        src1: Reg::X16,
                        src2: GpOperand::Imm(insn.displacement()),
                        dst: Reg::X16,
                    });
                }
                self.push_lir(Aarch64Inst::Stp {
                    size: OperandSize::B64,
                    src1: Reg::X9,
                    src2: Reg::X10,
                    addr: MemAddr::Base(Reg::X16),
                });
            }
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
        // Keep actual size for handling narrow types
        let actual_size = size;
        let reg_size = size.max(Bits::new(32));
        let dst_loc = self.get_location(dst);
        let src_loc = self.get_location(src);

        // Check if this is a FP copy (source or dest is in VReg or is FImm)
        let is_fp_copy =
            matches!(&src_loc, Loc::VReg(_) | Loc::FImm(..)) || matches!(&dst_loc, Loc::VReg(_));

        // Identity-Copy elision (aarch64 mirror of x86_64
        // path). Same gating: same location, no narrow-type
        // extension, not FP. See x86_64::emit_copy_with_type for
        // the full rationale.
        if src_loc == dst_loc && actual_size >= Bits::new(32) && !is_fp_copy {
            return;
        }

        // Sign- or zero-extend by the type's signedness. `is_unsigned`
        // answers for plain `char` per the target, so there is nothing to
        // special-case here.
        let is_unsigned = typ.is_some_and(|t| types.is_unsigned(t));

        // Handle 128-bit integer copy.
        //
        // Only integers: a 128-bit `long double` is binary128, and this path
        // moves the low 64 bits through a general-purpose register. That
        // truncated an `FImm` to its *f64* encoding (and a `VReg` to its low
        // lane), so `long double a = 3.14159...L;` landed a denormal on the
        // stack. FP goes through `emit_fp_move`, which assembles both halves.
        if actual_size == Bits::new(128) && !is_fp_copy {
            if let Loc::Stack(dst_offset) = dst_loc {
                self.emit_int128_move_to_stack(src, dst_offset);
            }
            return;
        }

        if is_fp_copy {
            // Handle FP copy
            let dst_vreg = match &dst_loc {
                Loc::VReg(v) => *v,
                _ => VReg::V16, // Use scratch register
            };

            self.emit_fp_move(src, dst_vreg, typ, reg_size, types);

            if !matches!(&dst_loc, Loc::VReg(v) if *v == dst_vreg) {
                self.emit_fp_move_to_loc(dst_vreg, &dst_loc, typ, reg_size, types);
            }
        } else {
            // Integer copy
            match &dst_loc {
                // A narrow constant is extended now rather than at run time,
                // as on x86-64.
                Loc::Reg(r) if actual_size < Bits::new(32) && matches!(src_loc, Loc::Imm(_)) => {
                    let Loc::Imm(v) = src_loc else { unreachable!() };
                    let v = crate::ir::constfold::at_width(v, actual_size.get(), !is_unsigned);
                    self.emit_mov_imm(*r, v as i64, Bits::new(32));
                }
                Loc::Reg(r) => {
                    self.emit_move(src, *r, reg_size);
                    // For narrow types (8 or 16 bits), extend to correct width
                    // AARCH64: UXTB/UXTH for unsigned, SXTB/SXTH for signed
                    if actual_size == Bits::new(8) {
                        if is_unsigned {
                            self.push_lir(Aarch64Inst::Uxtb { src: *r, dst: *r });
                        } else {
                            self.push_lir(Aarch64Inst::Sxtb {
                                dst_size: OperandSize::B32,
                                src: *r,
                                dst: *r,
                            });
                        }
                    } else if actual_size == Bits::new(16) {
                        if is_unsigned {
                            self.push_lir(Aarch64Inst::Uxth { src: *r, dst: *r });
                        } else {
                            self.push_lir(Aarch64Inst::Sxth {
                                dst_size: OperandSize::B32,
                                src: *r,
                                dst: *r,
                            });
                        }
                    }
                }
                Loc::Stack(_) => {
                    self.emit_move(src, Reg::X9, reg_size);
                    // For narrow types stored to stack, use the actual size
                    if actual_size <= Bits::new(16) {
                        self.emit_move_to_loc(Reg::X9, &dst_loc, actual_size);
                    } else {
                        self.emit_move_to_loc(Reg::X9, &dst_loc, reg_size);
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
    use crate::target::{Arch, Target};

    /// The same stack slot gives its own address for a local object and the
    /// pointer it holds for anything else.
    #[test]
    fn an_atomic_address_follows_the_pseudo_kind() {
        let (sym, ptr) = (PseudoId(1), PseudoId(2));
        let slot = LocalSlot::from_displacement(-16);
        let mut cg = Aarch64CodeGen::new(
            Target::new(Arch::Aarch64, Os::Linux),
            crate::arch::codegen::CodegenOptions::default(),
        );
        cg.pseudos = PseudoTable::new(&[Pseudo::sym(sym, "x".into()), Pseudo::reg(ptr, 2)]);
        cg.locations.set(sym, Loc::Stack(slot));
        cg.locations.set(ptr, Loc::Stack(slot));
        let MemAddr::BaseOffset { base, offset } = cg.stack_mem(slot) else {
            panic!("a stack slot is base+offset");
        };

        cg.emit_addr_into(sym, 0, Reg::X10);
        assert!(matches!(
            cg.base.lir_buffer.as_slice(),
            [Aarch64Inst::Add {
                size: OperandSize::B64,
                src1,
                src2: GpOperand::Imm(imm),
                dst: Reg::X10,
            }] if *src1 == base && *imm == offset
        ));

        cg.base.lir_buffer.clear();
        cg.emit_addr_into(ptr, 0, Reg::X10);
        assert!(matches!(
            cg.base.lir_buffer.as_slice(),
            [Aarch64Inst::Ldr {
                size: OperandSize::B64,
                addr: MemAddr::BaseOffset { base: b, offset: o },
                dst: Reg::X10,
            }] if *b == base && *o == offset
        ));
    }

    /// An atomic addresses `src[0] + offset`, as a plain load or store does:
    /// the displacement is added to the pointer, not dropped.
    #[test]
    fn an_atomic_address_adds_its_displacement() {
        let ptr = PseudoId(1);
        let mut cg = Aarch64CodeGen::new(
            Target::new(Arch::Aarch64, Os::Linux),
            crate::arch::codegen::CodegenOptions::default(),
        );
        cg.pseudos = PseudoTable::new(&[Pseudo::reg(ptr, 1)]);
        cg.locations.set(ptr, Loc::Reg(Reg::X19));

        cg.emit_addr_into(ptr, 24, Reg::X10);
        assert!(matches!(
            cg.base.lir_buffer.as_slice(),
            [Aarch64Inst::Add {
                size: OperandSize::B64,
                src1: Reg::X19,
                src2: GpOperand::Imm(24),
                dst: Reg::X10,
            }]
        ));
    }

    /// Narrow call returns and narrow compare/float-conversion operands must
    /// explicitly extend upper bits on AArch64, and narrow spill slots
    /// must store at least 32 bits so Darwin reloads never read uninitialized
    /// upper bytes.
    #[test]
    fn aarch64_narrow_returns_compares_converts_and_spills_extend_cleanly() {
        let cmp_asm = crate::test_compile::asm_for(
            "a64_1_narrow.c",
            "unsigned char ret_uc(unsigned x);\n\
             signed char ret_sc(unsigned x);\n\
             int check(unsigned x) { return ret_uc(x) ? 1 : 0; }\n\
             double cvt(unsigned x) { return (double)ret_sc(x); }\n\
             int param_bool(unsigned char c) { return c ? 111 : 222; }\n",
            &["--target=aarch64-linux-gnu", "-O2"],
        );
        assert!(
            cmp_asm.contains("uxtb"),
            "unsigned char return/compare must uxtb:\n{cmp_asm}"
        );
        assert!(
            cmp_asm.contains("sxtb"),
            "signed char return/convert must sxtb:\n{cmp_asm}"
        );

        let darwin_spill_asm = crate::test_compile::asm_for(
            "a64_2_darwin_spill.c",
            "void sink(int, int, int, int, int, int, int, int);\n\
             void f(int a, int b, int c, int d, int e, int g, int h, int i) {\n\
               short s1=a, s2=b, s3=c, s4=d, s5=e, s6=g, s7=h, s8=i;\n\
               sink(s1, s2, s3, s4, s5, s6, s7, s8);\n\
               sink(s8, s7, s6, s5, s4, s3, s2, s1);\n\
             }\n",
            &["--target=aarch64-apple-darwin", "-O2"],
        );
        assert!(
            !darwin_spill_asm.contains("strh "),
            "Darwin short spill must store 32-bit extended w-reg (str), not strh:\n{darwin_spill_asm}"
        );
    }
}
