//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// The exception-handling tables of `-fexceptions`: gcc's LSDA and the
// personality routine that reads it, for the calls that have a landing pad
// (`ir::InsnExtra::landing_pad`).
//

//! How an unwind finds a function's landing pads.
//!
//! The unwinder walks the frames with the CFI. For a procedure whose FDE
//! names a personality routine (`.cfi_personality`), it calls that routine
//! with the procedure's LSDA (`.cfi_lsda`), which says where control goes
//! when the unwind passes each call. C has only cleanups, so gcc's C
//! personality, `__gcc_personality_v0`, reads the simplest LSDA there is: no
//! landing-pad base and no type table, then a table of call sites, each the
//! call's extent and its landing pad as offsets from the function's start,
//! and an action of 0, "cleanup". A call in no entry has no landing pad, and
//! the unwind passes it by, so only the calls with a pad are listed.
//!
//! The pad runs with the stack pointer the unwinder computes from the CFA,
//! which is the one at the call. c17 reserves a call's stacked arguments
//! below the frame and releases them after the call, so the pad would start
//! that much lower than the code around it; `.cfi_GNU_args_size` tells the
//! unwinder to add it back, as gcc does for pushed arguments. An area whose
//! size is only known at run time -- a Darwin variadic call realigning `sp`
//! past sixteen -- has no such constant: its call says 0, and its call-site
//! entry lands on a detour that restores `sp` from where the call saved it
//! and then jumps to the pad ([`SpDetour`]).
//!
//! The personality routine is named PC-relative through a pointer the
//! linker resolves, `DW.ref.__gcc_personality_v0`: a hidden weak object in a
//! COMDAT group, one per output, so that position-independent code needs no
//! dynamic relocation against the routine in `.eh_frame`. Absolute code
//! names the routine directly. Mach-O's assembler makes the indirection
//! itself.

use super::codegen::CodeGenBase;
use super::lir::{internal_label, Directive, EmitAsm, Label, LirInst, Symbol, SymbolType};
use crate::ir::{Function, Instruction};
use crate::target::Os;
use crate::units::ByteSize;

/// gcc's personality routine for C.
const PERSONALITY: &str = "__gcc_personality_v0";

/// The PC-relative pointer to [`PERSONALITY`] that position-independent
/// ELF code names in its FDEs.
const PERSONALITY_REF: &str = "DW.ref.__gcc_personality_v0";

/// `DW_EH_PE_indirect | DW_EH_PE_pcrel | DW_EH_PE_sdata4`.
const INDIRECT_PCREL_SDATA4: u8 = 0x9b;
/// `DW_EH_PE_pcrel | DW_EH_PE_sdata4`.
const PCREL_SDATA4: u8 = 0x1b;
/// `DW_EH_PE_udata4`, for absolute code.
const UDATA4: u8 = 0x03;
/// `DW_EH_PE_pcrel`, the LSDA encoding Apple's assembler takes.
const PCREL: u8 = 0x10;
/// `DW_EH_PE_omit`.
const OMIT: i64 = 0xff;
/// `DW_EH_PE_uleb128`.
const ULEB128: i64 = 0x01;

/// What a call's outgoing argument area did to the stack pointer, for the
/// landing pad to undo.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CallArgsArea {
    /// `sp` was lowered by this many bytes, which `.cfi_GNU_args_size`
    /// gives back.
    Fixed(i64),
    /// `sp` was realigned by an amount only known at run time, and its old
    /// value stored this many bytes above the new one.
    Realigned { saved_sp: i64 },
}

/// The landing of a call whose argument area was realigned: a few
/// instructions, after the function's blocks, that load `sp` from
/// `saved_sp` bytes above it and jump to the pad. Emitted by the backend,
/// which knows the instructions ([`CodeGenBase::take_eh_detours`]).
pub struct SpDetour {
    pub label: Label,
    pub saved_sp: i64,
    pub pad: Label,
}

/// One call that has a landing pad: the labels around the call instruction,
/// and the pad's.
pub struct CallSite {
    begin: Symbol,
    end: Symbol,
    pad: Symbol,
}

/// One function's LSDA.
struct Lsda {
    /// The label `.cfi_lsda` names.
    label: Symbol,
    /// The function's first byte, where its FDE starts.
    start: Symbol,
    sites: Vec<CallSite>,
}

/// The unit's exception-handling tables, gathered as the functions are
/// emitted and written once they all are.
#[derive(Default)]
pub struct EhTables {
    /// The LSDA of the function being emitted, if it has one.
    current: Option<Lsda>,
    /// The `.cfi_GNU_args_size` in force in the function being emitted.
    args_size: i64,
    /// The function's landing detours, for the backend to emit.
    detours: Vec<SpDetour>,
    /// Every function's, to be written at the end of the unit.
    done: Vec<Lsda>,
    /// The next number for a label of these tables.
    next_label: u32,
}

impl EhTables {
    fn label(&mut self, what: &str) -> Symbol {
        let n = self.next_label;
        self.next_label += 1;
        Symbol::local(internal_label(what, n))
    }
}

/// Whether `func` has a call with a landing pad, and so needs an LSDA.
pub fn has_landing_pads(func: &Function) -> bool {
    func.blocks
        .iter()
        .flat_map(|b| &b.insns)
        .any(|i| i.extra().landing_pad.is_some())
}

impl<I: LirInst + EmitAsm> CodeGenBase<I> {
    /// At `.cfi_startproc` of `func`: if it has landing pads, mark its start
    /// and name the personality routine and its LSDA. `pic` is whether the
    /// code is position independent.
    pub fn eh_begin_function(&mut self, func: &Function, pic: bool) {
        self.eh.args_size = 0;
        if !self.cfi.emitted() || !has_landing_pads(func) {
            return;
        }
        let start = self.eh.label("LFB");
        let label = self.eh.label("LLSDA");
        self.push_directive(Directive::GlobalLabel(start.clone()));
        let (personality, lsda) = match (self.target.os, pic) {
            (Os::MacOS, _) => (
                (INDIRECT_PCREL_SDATA4, Symbol::extern_sym(PERSONALITY)),
                PCREL,
            ),
            (_, true) => (
                (INDIRECT_PCREL_SDATA4, Symbol::global(PERSONALITY_REF)),
                PCREL_SDATA4,
            ),
            (_, false) => ((UDATA4, Symbol::extern_sym(PERSONALITY)), UDATA4),
        };
        self.push_directive(Directive::CfiPersonality {
            encoding: personality.0,
            sym: personality.1,
        });
        self.push_directive(Directive::CfiLsda {
            encoding: lsda,
            sym: label.clone(),
        });
        self.eh.current = Some(Lsda {
            label,
            start,
            sites: Vec::new(),
        });
    }

    /// Just before the call instruction of `insn`, with `area` below the
    /// frame: its landing pad, if it has one, with the label its call-site
    /// entry starts at.
    pub fn eh_call_begin(&mut self, insn: &Instruction, area: CallArgsArea) -> Option<CallSite> {
        let pad = insn.extra().landing_pad?;
        self.eh.current.as_ref()?;
        let args_size = match area {
            CallArgsArea::Fixed(bytes) => bytes,
            CallArgsArea::Realigned { .. } => 0,
        };
        if args_size != self.eh.args_size {
            self.push_directive(Directive::CfiGnuArgsSize(args_size));
            self.eh.args_size = args_size;
        }
        let begin = self.eh.label("LEHB");
        let end = self.eh.label("LEHE");
        self.push_directive(Directive::GlobalLabel(begin.clone()));
        let pad = Label::block(&self.current_fn, pad.0);
        let pad = match area {
            CallArgsArea::Fixed(_) => pad,
            CallArgsArea::Realigned { saved_sp } => {
                let n = self.eh.next_label;
                self.eh.next_label += 1;
                let label = Label::internal("LEHD", n);
                self.eh.detours.push(SpDetour {
                    label: label.clone(),
                    saved_sp,
                    pad,
                });
                label
            }
        };
        Some(CallSite {
            begin,
            end,
            pad: pad.symbol(),
        })
    }

    /// The function's landing detours, once its blocks are emitted.
    pub fn take_eh_detours(&mut self) -> Vec<SpDetour> {
        std::mem::take(&mut self.eh.detours)
    }

    /// Just after the call instruction `eh_call_begin` answered `site` for.
    pub fn eh_call_end(&mut self, site: Option<CallSite>) {
        let Some(site) = site else {
            return;
        };
        self.push_directive(Directive::GlobalLabel(site.end.clone()));
        if let Some(lsda) = &mut self.eh.current {
            lsda.sites.push(site);
        }
    }

    /// At `.cfi_endproc`: the function's LSDA, if any, waits for the end of
    /// the unit.
    pub fn eh_end_function(&mut self) {
        if let Some(lsda) = self.eh.current.take() {
            self.eh.done.push(lsda);
        }
    }

    /// At the end of the unit: every function's LSDA in the exception
    /// table section, and the personality pointer they name. `pic` as for
    /// [`Self::eh_begin_function`].
    pub fn emit_eh_tables(&mut self, pic: bool) {
        let tables = std::mem::take(&mut self.eh.done);
        if tables.is_empty() {
            return;
        }
        self.push_directive(Directive::GccExceptTable);
        for lsda in tables {
            self.push_directive(Directive::Align(2));
            self.push_directive(Directive::GlobalLabel(lsda.label));
            // @LPStart: the function's start. @TType: no type table.
            self.push_directive(Directive::Byte(OMIT));
            self.push_directive(Directive::Byte(OMIT));
            self.push_directive(Directive::Byte(ULEB128));
            let table = self.eh.label("LLSDACSB");
            let table_end = self.eh.label("LLSDACSE");
            self.push_directive(Directive::Uleb128Diff {
                end: table_end.clone(),
                start: table.clone(),
            });
            self.push_directive(Directive::GlobalLabel(table));
            for site in lsda.sites {
                for (end, start) in [
                    (&site.begin, &lsda.start),
                    (&site.end, &site.begin),
                    (&site.pad, &lsda.start),
                ] {
                    self.push_directive(Directive::Uleb128Diff {
                        end: end.clone(),
                        start: start.clone(),
                    });
                }
                // Action 0: a cleanup, which catches nothing.
                self.push_directive(Directive::Uleb128(0));
            }
            self.push_directive(Directive::GlobalLabel(table_end));
        }
        if pic && self.target.os != Os::MacOS {
            self.emit_personality_ref();
        }
    }

    /// `DW.ref.__gcc_personality_v0`, the pointer to the personality routine
    /// each object defines and the linker keeps one of.
    fn emit_personality_ref(&mut self) {
        let sym = Symbol::global(PERSONALITY_REF);
        self.push_directive(Directive::Visibility(
            sym.clone(),
            crate::token::preprocess::SymbolVisibility::Hidden,
        ));
        self.push_directive(Directive::Weak(
            sym.clone(),
            super::lir::WeakKind::Definition,
        ));
        self.push_directive(Directive::ComdatData(sym.clone()));
        self.push_directive(Directive::Align(3));
        self.push_directive(Directive::Type {
            sym: sym.clone(),
            kind: SymbolType::Object,
        });
        self.push_directive(Directive::Size {
            sym: sym.clone(),
            size: ByteSize::new(8),
        });
        self.push_directive(Directive::GlobalLabel(sym));
        self.push_directive(Directive::QuadSym(Symbol::extern_sym(PERSONALITY)));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::arch::x86_64::lir::X86Inst;
    use crate::ir::{BasicBlock, BasicBlockId, Opcode};
    use crate::target::{Arch, Cfi, Os, Target};
    use crate::types::TypeTable;

    fn fn_with_pad(with_pad: bool) -> (Function, Instruction) {
        let types = TypeTable::new(&Target::new(Arch::X86_64, Os::Linux));
        let mut f = Function::new("cleanup_fn", types.void_id);
        let mut b0 = BasicBlock::new(BasicBlockId(0));
        b0.add_insn(Instruction::new(Opcode::Entry));
        let mut call = Instruction::new(Opcode::Call);
        if with_pad {
            call.extra_mut().landing_pad = Some(BasicBlockId(1));
        }
        b0.add_insn(call.clone());
        b0.add_insn(Instruction::ret(None));
        f.add_block(b0);
        f.entry = BasicBlockId(0);
        (f, call)
    }

    fn directives_of(base: &CodeGenBase<X86Inst>) -> Vec<&Directive> {
        base.lir_buffer
            .iter()
            .filter_map(|i| match i {
                X86Inst::Directive(d) => Some(d),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn has_landing_pads_detects_pad_presence() {
        let (plain, _) = fn_with_pad(false);
        let (with_pad, _) = fn_with_pad(true);
        assert!(!has_landing_pads(&plain));
        assert!(has_landing_pads(&with_pad));
    }

    #[test]
    fn no_cfi_or_no_pads_emits_no_eh_tables() {
        let (with_pad, call) = fn_with_pad(true);
        let mut base: CodeGenBase<X86Inst> = CodeGenBase::new(Target::new(Arch::X86_64, Os::Linux));
        base.cfi = Cfi::Omitted;
        base.eh_begin_function(&with_pad, true);
        assert!(base.eh_call_begin(&call, CallArgsArea::Fixed(16)).is_none());
        base.eh_end_function();
        base.emit_eh_tables(true);
        assert!(directives_of(&base).is_empty());

        let (plain, plain_call) = fn_with_pad(false);
        let mut base2: CodeGenBase<X86Inst> =
            CodeGenBase::new(Target::new(Arch::X86_64, Os::Linux));
        base2.cfi = Cfi::EhFrame;
        base2.eh_begin_function(&plain, true);
        assert!(base2
            .eh_call_begin(&plain_call, CallArgsArea::Fixed(0))
            .is_none());
        base2.eh_end_function();
        base2.emit_eh_tables(true);
        assert!(directives_of(&base2).is_empty());
    }

    #[test]
    fn personality_and_lsda_encodings_match_target_and_pic_mode() {
        let (func, call) = fn_with_pad(true);
        let cases = [
            (
                Target::new(Arch::X86_64, Os::Linux),
                true,
                INDIRECT_PCREL_SDATA4,
                PERSONALITY_REF,
                PCREL_SDATA4,
                true,
            ),
            (
                Target::new(Arch::X86_64, Os::Linux),
                false,
                UDATA4,
                PERSONALITY,
                UDATA4,
                false,
            ),
            (
                Target::new(Arch::Aarch64, Os::MacOS),
                true,
                INDIRECT_PCREL_SDATA4,
                PERSONALITY,
                PCREL,
                false,
            ),
        ];
        for (target, pic, want_pers_enc, want_pers_sym, want_lsda_enc, want_comdat_ref) in cases {
            let mut base: CodeGenBase<X86Inst> = CodeGenBase::new(target);
            base.cfi = Cfi::EhFrame;
            base.current_fn = func.name.clone();
            base.eh_begin_function(&func, pic);
            let site = base.eh_call_begin(&call, CallArgsArea::Fixed(0));
            assert!(site.is_some());
            base.eh_call_end(site);
            base.eh_end_function();
            base.emit_eh_tables(pic);

            let dirs = directives_of(&base);
            assert!(dirs.iter().any(|d| matches!(
                d,
                Directive::CfiPersonality { encoding, sym }
                    if *encoding == want_pers_enc && sym.name == want_pers_sym
            )));
            assert!(dirs.iter().any(|d| matches!(
                d,
                Directive::CfiLsda { encoding, .. } if *encoding == want_lsda_enc
            )));
            assert!(dirs.iter().any(|d| matches!(d, Directive::GccExceptTable)));
            let has_ref = dirs
                .iter()
                .any(|d| matches!(d, Directive::ComdatData(sym) if sym.name == PERSONALITY_REF));
            assert_eq!(has_ref, want_comdat_ref);
        }
    }

    #[test]
    fn fixed_args_size_deduplicates_identical_cfi_gnu_args_size() {
        let (func, call) = fn_with_pad(true);
        let mut base: CodeGenBase<X86Inst> = CodeGenBase::new(Target::new(Arch::X86_64, Os::Linux));
        base.cfi = Cfi::EhFrame;
        base.current_fn = func.name.clone();
        base.eh_begin_function(&func, true);
        // Starts at 0 -> Fixed(0) emits nothing, Fixed(16) emits 16, second Fixed(16) skipped, Fixed(32) emits 32.
        for bytes in [0, 16, 16, 32] {
            let s = base.eh_call_begin(&call, CallArgsArea::Fixed(bytes));
            base.eh_call_end(s);
        }
        base.eh_end_function();

        let sizes: Vec<i64> = directives_of(&base)
            .into_iter()
            .filter_map(|d| match d {
                Directive::CfiGnuArgsSize(n) => Some(*n),
                _ => None,
            })
            .collect();
        assert_eq!(sizes, vec![16, 32]);
    }

    #[test]
    fn realigned_call_area_records_sp_detour_and_resets_args_size() {
        let (func, call) = fn_with_pad(true);
        let mut base: CodeGenBase<X86Inst> =
            CodeGenBase::new(Target::new(Arch::Aarch64, Os::MacOS));
        base.cfi = Cfi::EhFrame;
        base.current_fn = func.name.clone();
        base.eh_begin_function(&func, true);

        let s1 = base.eh_call_begin(&call, CallArgsArea::Fixed(16));
        base.eh_call_end(s1);
        let s2 = base.eh_call_begin(&call, CallArgsArea::Realigned { saved_sp: 24 });
        assert!(s2.is_some());
        base.eh_call_end(s2);

        let detours = base.take_eh_detours();
        assert_eq!(detours.len(), 1);
        assert_eq!(detours[0].saved_sp, 24);
        assert_eq!(detours[0].pad, Label::block("cleanup_fn", 1));
        assert!(base.take_eh_detours().is_empty());

        let sizes: Vec<i64> = directives_of(&base)
            .into_iter()
            .filter_map(|d| match d {
                Directive::CfiGnuArgsSize(n) => Some(*n),
                _ => None,
            })
            .collect();
        assert_eq!(sizes, vec![16, 0]);
    }
}
