//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Common register allocator utilities shared between architectures
//

use crate::arch::asm_constraints::AsmRegClass;
use crate::ir::bitset::BitSet;
use crate::ir::{BasicBlockId, Function, Instruction, Opcode, PseudoId, PseudoKind};
use crate::types::{TypeId, TypeTable};
use crate::units::Bits;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::hash::Hash;

mod verify;
pub use verify::{
    check_assignment, verify_assignment, Assignment, Cell, Clobber, Conflict, Spared, Violation,
};

/// Grow a frame's locals area by one slot, refusing a total past
/// [`TypeTable::MAX_FRAME_BYTES`] -- counting what the prologue will add to
/// it.
///
/// [`crate::abi::slot_bytes`] bounds one object. It does not bound their
/// *sum*, which is checked here: every slot of either backend's frame is laid
/// out through here, so this is the one place the total can be. A VLA or
/// `alloca` extent never reaches it: the frame holds only an eight-byte
/// pointer for one, and the extent is subtracted from the stack pointer at
/// run time in a 64-bit register.
///
/// Admitting a frame here is a promise to everything downstream, so the check
/// is against what the frame *becomes*, not what it is so far:
///
/// - The slot's own rounding happens inside, in `i128`: the offset up to the
///   slot's alignment, and the size up to a multiple of it. Callers used to
///   round the size first, in `i32`, so `_Alignas(16) char a[2147483640]`
///   wrapped to a zero-byte slot before this check ever saw it.
/// - `frame_align` is the alignment the whole locals area is rounded to at
///   the end -- sixteen, or the over-aligned frame base's -- and that rounding
///   can add almost twice it (`stack_size`). It is reserved here.
/// - Everything else the prologue adds -- saved registers, the variadic save
///   area -- is inside [`TypeTable::FRAME_HEADROOM_BYTES`], which
///   `MAX_FRAME_BYTES` already leaves below `i64::MAX`.
///
/// So every frame quantity computed later, in `i64`, stays in range without a
/// check of its own. When frame quantities were `i32`, an accepted frame near
/// their limit wrapped in `stack_size`, in the prologue total and in aarch64's
/// frame zeroing -- which then looped forever, pushing instructions until the
/// compiler ran out of memory.
pub fn grow_frame(
    offset: &mut i64,
    size: i64,
    alignment: i32,
    frame_align: i32,
    pos: crate::diag::Position,
) -> i64 {
    let align = i128::from(alignment.max(1));
    let mut want = i128::from(*offset);
    if alignment > 8 {
        want = (want + align - 1) & !(align - 1);
    }
    want += (i128::from(size.max(0)) + align - 1) & !(align - 1);
    let limit = TypeTable::MAX_FRAME_BYTES - 2 * i64::from(frame_align.max(16));
    match i64::try_from(want) {
        Ok(want) if want <= limit => *offset = want,
        _ => {
            crate::diag::error_args(
                pos,
                "this function's stack frame needs {0} bytes, \
             past the {1} bytes a frame can address",
                &[&want.to_string(), &limit.max(0).to_string()],
            );
            *offset = offset.saturating_add(8);
        }
    }
    *offset
}

/// Refuse an incoming stacked-argument area past
/// [`TypeTable::MAX_FRAME_BYTES`].
///
/// Each parameter is inside the frame ceiling on its own; their sum is not,
/// and `IncomingOff::take` saturates rather than wrapping so this one check
/// at the end of a function's parameter layout sees it.
pub fn check_incoming_area(end: i64, pos: crate::diag::Position) {
    if end > TypeTable::MAX_FRAME_BYTES {
        crate::diag::error_args(
            pos,
            "this function's stacked parameters need more than the {0} bytes \
             a stack frame can address",
            &[&TypeTable::MAX_FRAME_BYTES.to_string()],
        );
    }
}

/// An upper bound on the bytes any frame displacement of `func` can span:
/// how far from the frame pointer a local, a spill slot, a stacked
/// argument, the variadic save area or a stack-pointer adjustment can lie.
///
/// Measured before allocation, from what the frame is made of, and never
/// less than what allocation then lays out: every local counted whole and
/// unshared, with its alignment's worth of padding; every pseudo as a spill
/// slot of the largest kind; every parameter and the largest call's
/// arguments as stacked; and the largest offset an access adds to its
/// address. [`TypeTable::FRAME_HEADROOM_BYTES`] covers what the prologue
/// adds.
///
/// x86-64 asks it to decide whether a function needs a far scratch register
/// before it allocates the others (`far_scratch_of` in x86_64/regalloc.rs), so
/// that allocation runs once; aarch64 has X15 for every function and does
/// not ask. Saturating: a sum past `u64` is past every limit anyway.
pub fn frame_reach(func: &Function, types: &TypeTable) -> u64 {
    let object = |typ: crate::types::TypeId| {
        types
            .byte_size(typ)
            .get()
            .saturating_add(types.align(typ).bytes())
    };
    let locals = func
        .locals
        .values()
        .map(|l| object(l.typ).saturating_add(u64::from(l.explicit_align.unwrap_or(0))))
        .fold(0u64, u64::saturating_add);
    let params = func
        .params
        .iter()
        .map(|(_, typ)| object(*typ).saturating_add(16))
        .fold(0u64, u64::saturating_add);
    let mut call_args = 0u64;
    let mut access = 0u64;
    for insn in func.blocks.iter().flat_map(|b| b.insns.iter()) {
        if insn.op == crate::ir::Opcode::Call {
            let args = insn
                .extra()
                .arg_types
                .iter()
                .map(|t| object(*t).saturating_add(8))
                .fold(16u64, u64::saturating_add);
            call_args = call_args.max(args);
        }
        if insn.op.addresses_memory() {
            access = access.max(insn.offset().unsigned_abs());
        }
    }
    // The widest slot a pseudo is spilled to, with its alignment.
    const SPILL_SLOT_BYTES: u64 = 64;
    let spills = (func.pseudos.len() as u64).saturating_mul(SPILL_SLOT_BYTES);
    [
        locals,
        params,
        call_args,
        access,
        spills,
        TypeTable::FRAME_HEADROOM_BYTES.unsigned_abs(),
    ]
    .into_iter()
    .fold(0u64, u64::saturating_add)
}

// ============================================================================
// LocationMap — single owner for PseudoId → Loc bindings
// ============================================================================
//
// Every PseudoId has at most one current Loc, set by the regalloc and
// observed by the codegen. Routing all accesses through this newtype
// keeps codegen from deriving an alternate Loc from `PseudoKind`
// instead of asking the allocator:
//   * `get(p)` returns the single current binding.
//   * `set(p, loc)` is the only way to write — call sites stand out in
//     review (the allocator owns most writes; codegen needs the seam
//     for intrinsic results that land in fixed ABI registers).
// The inner HashMap stays private so no caller can stash a stale lookup.
//
// `Loc` differs per architecture, so the map is generic. Each backend
// uses its own `LocationMap<Loc>` instantiation.

#[derive(Debug, Clone, Default)]
pub struct LocationMap<L: Clone> {
    inner: HashMap<PseudoId, L>,
}

impl<L: Clone> LocationMap<L> {
    pub fn new() -> Self {
        Self {
            inner: HashMap::new(),
        }
    }

    /// Look up the current binding, if any.
    pub fn get(&self, pseudo: PseudoId) -> Option<L> {
        self.inner.get(&pseudo).cloned()
    }

    /// Look up the current binding by reference (no clone). Use this
    /// only when a fast existence check is enough — most callers want
    /// `get` so the borrow doesn't outlive the immediate match.
    pub fn get_ref(&self, pseudo: PseudoId) -> Option<&L> {
        self.inner.get(&pseudo)
    }

    /// Insert or overwrite a binding. Codegen uses this for the post-
    /// allocator updates that pin an intrinsic's result pseudo to a
    /// fixed ABI register (the only legitimate write-after-allocate).
    pub fn set(&mut self, pseudo: PseudoId, loc: L) {
        self.inner.insert(pseudo, loc);
    }
}

impl<L: Clone> From<HashMap<PseudoId, L>> for LocationMap<L> {
    fn from(inner: HashMap<PseudoId, L>) -> Self {
        Self { inner }
    }
}

/// The size of each frame slot the allocator hands a pseudo, by pseudo.
///
/// A backend's `Loc::Stack` carries only an offset, and the slot's extent is
/// decided where it is made -- a spill's width, a local's object, a 128-bit
/// value's sixteen bytes -- so each site that binds a pseudo to a slot
/// records it here too. The allocation verifier (`check_assignment`)
/// compares slots by these extents: two pseudos whose bytes overlap may
/// not be live together.
pub type SlotBytes = HashMap<PseudoId, i64>;

const DEFAULT_INTERVAL_CAPACITY: usize = 64;
const DEFAULT_CONSTRAINT_CAPACITY: usize = 16;
const DEFAULT_CALL_POS_CAPACITY: usize = 16;
const DEFAULT_SMALL_VEC_CAPACITY: usize = 8;

// Common Types

/// Live interval for a pseudo-register
#[derive(Debug, Clone)]
pub struct LiveInterval {
    pub pseudo: PseudoId,
    pub start: usize,
    pub end: usize,
    /// True if this interval spans a loop back edge (used within a loop)
    pub in_loop: bool,
}

/// A point in the function where register constraints apply.
/// Used during allocation to avoid assigning pseudos to registers
/// that would be clobbered at this point.
/// Generic over register type R.
#[derive(Debug, Clone)]
pub struct ConstraintPoint<R> {
    /// Instruction position in the function
    pub position: usize,
    /// Registers clobbered at this point
    pub clobbers: Vec<R>,
    /// Pseudos that ARE the operands of the constrained instruction
    /// (these should NOT be evicted - they're the actual operands)
    pub involved_pseudos: Vec<PseudoId>,
}

impl<R> ConstraintPoint<R> {
    /// May `pseudo` sit in a register this point clobbers? `across` says
    /// whether it is live across the point ([`Crossing::across`]).
    ///
    /// Being an operand of the clobbering instruction is not enough on its
    /// own. `mulq` and `idivq` read an operand out of a fixed register and
    /// write their result back over it, so an operand whose value is still
    /// wanted *after* the instruction is destroyed by it. The exemption is
    /// only sound for an operand not live across the instruction:
    ///
    /// - it is defined here, so the pseudo *is* what the instruction
    ///   produces (the `%rdx` half of a `mulq`, the quotient in `%rax`);
    /// - it dies here, so the value has been consumed and nothing reads it
    ///   again.
    ///
    /// An operand live across the point is live on both sides, and the
    /// instruction overwrites it in between. That is what left a 128-bit
    /// product's cross term computed from the low half of its own multiply.
    pub fn operand_survives(&self, pseudo: PseudoId, across: bool) -> bool {
        self.involved_pseudos.contains(&pseudo) && !across
    }
}

/// The registers each candidate may not take because a constraint point it
/// touches clobbers them -- unless `exempt` says the pseudo is one the point
/// may clobber, which is where the backends differ.
///
/// A point touches what is live across it, what it reads and what it
/// defines ([`Crossing`]); `exempt` is told which of these the pseudo is
/// live across. Asked by exact liveness, not by an interval: a value whose
/// positions merely span a point -- dead on the path through it -- is free
/// to take the registers it clobbers.
///
/// Every point must have its [`Crossing`] in `crossings`. The work is the
/// points times what each touches.
pub fn constraint_clobbers<R: Copy + Ord>(
    constraint_points: &[ConstraintPoint<R>],
    crossings: &HashMap<usize, Crossing>,
    candidates: &std::collections::BTreeSet<PseudoId>,
    exempt: impl Fn(&ConstraintPoint<R>, PseudoId, bool) -> bool,
) -> BTreeMap<PseudoId, std::collections::BTreeSet<R>> {
    let mut forbidden: BTreeMap<PseudoId, std::collections::BTreeSet<R>> = BTreeMap::new();
    for cp in constraint_points {
        let crossing = &crossings[&cp.position];
        for (p, across) in crossing.touching() {
            if candidates.contains(&p) && !exempt(cp, p, across) {
                forbidden
                    .entry(p)
                    .or_default()
                    .extend(cp.clobbers.iter().copied());
            }
        }
    }
    forbidden
}

/// The width each constant pseudo is defined at, from its `SetVal` -- the
/// first, if there are several.
///
/// Built once for the chordal pre-pass, which asked it per interval by
/// scanning the whole function; that made the pre-pass intervals x
/// instructions.
pub fn setval_sizes(func: &Function) -> HashMap<PseudoId, Bits> {
    let mut sizes = HashMap::new();
    for insn in func.blocks.iter().flat_map(|b| &b.insns) {
        if insn.op == Opcode::SetVal {
            if let Some(target) = insn.target() {
                sizes.entry(target).or_insert(insn.size);
            }
        }
    }
    sizes
}

// Common Functions

/// Find all positions of call-like instructions in a function.
/// Used by spill_args_across_calls and the chordal allocator's cross-call
/// caller-saved forbidding to identify where caller-saved registers
/// will be clobbered.
///
/// `is_call_like` decides per-opcode. The shared core opcodes are
/// `Call`, `Longjmp`, `Setjmp`; backends extend that list with any
/// IR opcodes whose codegen lowering emits a libc call (e.g. `Memcpy`,
/// `Memmove` on both arches). Without this, chordal coloring will happily put
/// a live pseudo into a caller-saved register that the codegen helper's
/// embedded libc call silently overwrites.
pub fn find_call_positions(func: &Function, is_call_like: impl Fn(Opcode) -> bool) -> Vec<usize> {
    find_insn_positions(func, |insn| is_call_like(insn.op))
}

/// [`find_call_positions`] deciding per instruction: the positions of every
/// instruction `clobbers` answers true for.
pub fn find_insn_positions(func: &Function, clobbers: impl Fn(&Instruction) -> bool) -> Vec<usize> {
    let mut call_positions = Vec::with_capacity(DEFAULT_CALL_POS_CAPACITY);
    let mut pos = 0usize;
    for block in &func.blocks {
        for insn in &block.insns {
            if clobbers(insn) {
                call_positions.push(pos);
            }
            pos += 1;
        }
    }
    call_positions
}

/// The registers an inline asm's clobber list names that `parse` knows --
/// one bank's worth. Nothing for any other instruction.
pub fn asm_clobbered<R>(insn: &Instruction, parse: impl Fn(&str) -> Option<R>) -> Vec<R> {
    match insn.extra().asm_data.as_deref() {
        Some(asm) if insn.op == Opcode::Asm => {
            asm.clobbers.iter().filter_map(|c| parse(c)).collect()
        }
        _ => Vec::new(),
    }
}

/// The constraint point of an instruction that returns twice (see
/// [`Instruction::returns_twice`]), which clobbers every register in `regs`:
/// control comes back to it with only the frame and stack pointers restored
/// -- by a `__builtin_longjmp`, or by whatever a `returns_twice` function
/// does, which gcc assumes keeps nothing -- so no value may be in a register
/// across it. The result alone is exempt -- both paths write it, after they
/// join -- and not the buffer operand, which a value read again later would
/// otherwise keep in a register the resumed path has lost.
pub fn returns_twice_constraint<R: Copy>(
    insn: &Instruction,
    regs: &[R],
) -> (Vec<R>, Vec<PseudoId>) {
    (regs.to_vec(), insn.target().into_iter().collect())
}

/// What one instruction must preserve, reads and defines: the answer to
/// "does this value cross this call, or this constraint point", by exact
/// liveness rather than by the hull of a value's positions, which spans
/// every block laid out between its first and last -- live there or not.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Crossing {
    /// Live just after the instruction and not defined by it: what it must
    /// leave as it found it.
    pub across: Vec<PseudoId>,
    /// What it reads ([`DefsUses`]).
    pub uses: Vec<PseudoId>,
    /// What it defines.
    pub defs: Vec<PseudoId>,
    /// It is an inline asm, which may write the registers it clobbers after
    /// it has written its outputs.
    pub is_asm: bool,
}

impl Crossing {
    /// Every pseudo the instruction touches, once each, with whether it is
    /// live across it.
    pub fn touching(&self) -> impl Iterator<Item = (PseudoId, bool)> + '_ {
        // `uses` and `defs` are small (typically 1-4 elements), so linear
        // dedup against `across` avoids a per-call `BTreeSet` allocation.
        let mut rest: Vec<PseudoId> = Vec::with_capacity(self.uses.len() + self.defs.len());
        for &p in self.uses.iter().chain(&self.defs) {
            if !self.across.contains(&p) && !rest.contains(&p) {
                rest.push(p);
            }
        }
        self.across
            .iter()
            .map(|&p| (p, true))
            .chain(rest.into_iter().map(|p| (p, false)))
    }

    /// What a call destroys in a caller-saved register: every value live
    /// across it, and every argument it reads -- see [`crossings`].
    pub fn call_crossers(&self) -> impl Iterator<Item = PseudoId> + '_ {
        self.across.iter().chain(&self.uses).copied()
    }

    /// What an instruction that destroys a whole register bank -- a call,
    /// or an asm whose clobber list names the bank's registers -- destroys
    /// there: [`Crossing::call_crossers`], and an asm's outputs too, which
    /// the template may have written before it writes a clobbered
    /// register. A call writes its result after everything it clobbers.
    pub fn bank_crossers(&self) -> impl Iterator<Item = PseudoId> + '_ {
        let defs: &[PseudoId] = if self.is_asm { &self.defs } else { &[] };
        self.call_crossers().chain(defs.iter().copied())
    }
}

/// Each instruction at `positions` (as [`compute_live_intervals`] numbers
/// them) with its [`Crossing`], by one backward walk over the pseudos that
/// have liveness: not a constant, nor a symbol, which live in no register.
///
/// A call's own result is not live across it: the call writes it after it
/// returns, into whatever register it was given. An argument is, for the
/// caller-saved registers, by [`Crossing::call_crossers`]: a call's lowering
/// stages its arguments through caller-saved registers before it reads them
/// all, so an argument there may be overwritten before it is read. A
/// backend that knows better for a particular call says so itself.
pub fn crossings(
    func: &Function,
    live_out: &[HashSet<PseudoId>],
    positions: &std::collections::BTreeSet<usize>,
) -> HashMap<usize, Crossing> {
    crossings_and_touched(func, live_out, positions, &[]).0
}

/// Like [`crossings`], plus a bitset-accelerated union of every tracked pseudo
/// touched (live across, read, or defined) by any instruction whose flat
/// position has `touched_pos[pos] == true` — avoiding per-instruction
/// `Crossing` allocations for ubiquitous scratch-clobbering instructions.
pub fn crossings_and_touched(
    func: &Function,
    live_out: &[HashSet<PseudoId>],
    positions: &std::collections::BTreeSet<usize>,
    touched_pos: &[bool],
) -> (HashMap<usize, Crossing>, HashSet<PseudoId>) {
    // Include every pseudo id (including temporaries created by `alloc_pseudo`
    // without a `func.pseudos` entry), excluding only constants and symbols.
    let mut max_id = func.next_pseudo as usize;
    for set in live_out {
        for &p in set {
            max_id = max_id.max(p.0 as usize + 1);
        }
    }
    for block in &func.blocks {
        for insn in &block.insns {
            DefsUses::visit(insn, |p, _| {
                max_id = max_id.max(p.0 as usize + 1);
            });
        }
    }
    let mut is_tracked = vec![true; max_id];
    for ps in &func.pseudos {
        if matches!(
            ps.kind,
            PseudoKind::Val(_) | PseudoKind::FVal(_) | PseudoKind::Sym(_)
        ) && (ps.id.0 as usize) < max_id
        {
            is_tracked[ps.id.0 as usize] = false;
        }
    }

    let words = max_id.div_ceil(64);
    let mut live_bits = vec![0u64; words];
    let mut touched_bits = vec![0u64; words];
    let has_touched = !touched_pos.is_empty();

    let mut out = HashMap::with_capacity(positions.len());
    let mut start = 0usize;
    let mut defs_buf: Vec<PseudoId> = Vec::with_capacity(4);
    let mut uses_buf: Vec<PseudoId> = Vec::with_capacity(8);
    for (bidx, block) in func.blocks.iter().enumerate() {
        live_bits.fill(0);
        for &p in &live_out[bidx] {
            let idx = p.0 as usize;
            if is_tracked[idx] {
                live_bits[idx >> 6] |= 1u64 << (idx & 63);
            }
        }
        for (i, insn) in block.insns.iter().enumerate().rev() {
            let pos = start + i;
            defs_buf.clear();
            uses_buf.clear();
            DefsUses::visit(insn, |p, is_def| {
                if is_tracked[p.0 as usize] {
                    if is_def {
                        defs_buf.push(p);
                    } else {
                        uses_buf.push(p);
                    }
                }
            });

            if has_touched && touched_pos.get(pos).copied().unwrap_or(false) {
                for w in 0..words {
                    touched_bits[w] |= live_bits[w];
                }
                for &p in defs_buf.iter().chain(&uses_buf) {
                    let idx = p.0 as usize;
                    touched_bits[idx >> 6] |= 1u64 << (idx & 63);
                }
            }

            if positions.contains(&pos) {
                let mut across = Vec::new();
                for (w, &word_val) in live_bits.iter().enumerate() {
                    let mut m = word_val;
                    while m != 0 {
                        let bit = m.trailing_zeros() as usize;
                        m &= m - 1;
                        let p = PseudoId(((w << 6) | bit) as u32);
                        if !defs_buf.contains(&p) {
                            across.push(p);
                        }
                    }
                }
                out.insert(
                    pos,
                    Crossing {
                        across,
                        uses: uses_buf.clone(),
                        defs: defs_buf.clone(),
                        is_asm: insn.op == Opcode::Asm,
                    },
                );
            }

            for &d in &defs_buf {
                let idx = d.0 as usize;
                live_bits[idx >> 6] &= !(1u64 << (idx & 63));
            }
            for &u in &uses_buf {
                let idx = u.0 as usize;
                live_bits[idx >> 6] |= 1u64 << (idx & 63);
            }
        }
        start += block.insns.len();
    }

    let mut touched = HashSet::new();
    if has_touched {
        for (w, &word_val) in touched_bits.iter().enumerate() {
            let mut m = word_val;
            while m != 0 {
                let bit = m.trailing_zeros() as usize;
                m &= m - 1;
                touched.insert(PseudoId(((w << 6) | bit) as u32));
            }
        }
    }
    (out, touched)
}

/// Result of liveness analysis: intervals, constraint points, and per-block liveness sets.
pub struct LivenessResult<R> {
    pub intervals: Vec<LiveInterval>,
    pub constraint_points: Vec<ConstraintPoint<R>>,
    /// Per-block live-in sets (indexed by block index)
    pub live_in: Vec<HashSet<PseudoId>>,
    /// Per-block live-out sets (indexed by block index)
    pub live_out: Vec<HashSet<PseudoId>>,
}

/// Compute live intervals and constraint points for a function.
///
/// This is the shared core of live interval computation used by both x86-64 and AArch64.
/// The `get_constraint_info` callback allows architecture-specific constraint handling.
pub fn compute_live_intervals<R, F>(func: &Function, get_constraint_info: F) -> LivenessResult<R>
where
    R: Clone,
    F: Fn(&Instruction) -> Option<(Vec<R>, Vec<PseudoId>)>,
{
    let num_blocks = func.blocks.len();
    let mut constraint_points: Vec<ConstraintPoint<R>> =
        Vec::with_capacity(DEFAULT_CONSTRAINT_CAPACITY);

    // Phase A: Assign linear positions and build block position maps
    let mut block_start_pos: Vec<usize> = Vec::with_capacity(num_blocks);
    let mut block_end_pos: Vec<usize> = Vec::with_capacity(num_blocks);
    let mut bb_id_to_idx: HashMap<BasicBlockId, usize> = HashMap::with_capacity(num_blocks);
    let mut pos = 0usize;
    for (idx, block) in func.blocks.iter().enumerate() {
        bb_id_to_idx.insert(block.id, idx);
        let block_start = pos;
        block_start_pos.push(block_start);
        for insn in &block.insns {
            if let Some((clobbers, involved_pseudos)) = get_constraint_info(insn) {
                constraint_points.push(ConstraintPoint {
                    position: pos,
                    clobbers,
                    involved_pseudos,
                });
            }
            pos += 1;
        }
        block_end_pos.push(if pos > block_start {
            pos - 1
        } else {
            block_start
        });
    }

    // Collect argument pseudo IDs (implicitly defined at function entry)
    let arg_pseudos: Vec<PseudoId> = func
        .pseudos
        .iter()
        .filter(|p| matches!(p.kind, PseudoKind::Arg(_)))
        .map(|p| p.id)
        .collect();

    // Phase B: per-block first/last use positions, def-block map, and the
    // set of pseudos written in each block (used to bound liveness via
    // Phase C's Boissinot Up_and_Mark traversal).
    let mut first_pos_map: Vec<HashMap<PseudoId, usize>> = vec![HashMap::new(); num_blocks];
    let mut last_pos_map: Vec<HashMap<PseudoId, usize>> = vec![HashMap::new(); num_blocks];
    let mut defined_in: Vec<HashSet<PseudoId>> = vec![HashSet::new(); num_blocks];
    // Per-pseudo set of defining blocks. The IR c17 hands to the
    // allocator is *not* strictly SSA: lower::eliminate_phi_nodes
    // converts each Phi into one Copy per predecessor edge, all
    // targeting the same pseudo. A single pseudo therefore has up to
    // `phi.phi_list.len()` defs spread across predecessor blocks.
    // Boissinot's Up_and_Mark must stop at ANY of those defs — tracking
    // only one would cause spurious live-in propagation past the
    // other defs and inflate the interference graph.
    //
    // Arg pseudos are defined implicitly at entry; Sym pseudos at
    // their declaration block; regular instruction targets at the
    // block they sit in. All cases push to the same per-pseudo def
    // set.
    let mut def_blocks: HashMap<PseudoId, HashSet<usize>> = HashMap::new();

    for &arg_pseudo in &arg_pseudos {
        def_blocks.entry(arg_pseudo).or_default().insert(0);
        defined_in[0].insert(arg_pseudo);
        first_pos_map[0].entry(arg_pseudo).or_insert(0);
        last_pos_map[0].entry(arg_pseudo).or_insert(0);
    }

    // Each block's declared locals, which its walk in Phase C starts from.
    let mut declared_in: Vec<Vec<PseudoId>> = vec![Vec::new(); num_blocks];
    for local_var in func.locals.values() {
        if let Some(&block_idx) = local_var.decl_block.and_then(|id| bb_id_to_idx.get(&id)) {
            declared_in[block_idx].push(local_var.sym);
            def_blocks
                .entry(local_var.sym)
                .or_default()
                .insert(block_idx);
            defined_in[block_idx].insert(local_var.sym);
            first_pos_map[block_idx]
                .entry(local_var.sym)
                .or_insert(block_start_pos[block_idx]);
            last_pos_map[block_idx]
                .entry(local_var.sym)
                .or_insert(block_start_pos[block_idx]);
        }
    }

    for (idx, block) in func.blocks.iter().enumerate() {
        for (ipos, insn) in (block_start_pos[idx]..).zip(block.insns.iter()) {
            DefsUses::visit(insn, |p, is_def| {
                if is_def {
                    def_blocks.entry(p).or_default().insert(idx);
                    defined_in[idx].insert(p);
                }
                first_pos_map[idx].entry(p).or_insert(ipos);
                last_pos_map[idx].insert(p, ipos);
            });
        }
    }

    // Phase C: Boissinot 2011 Up_and_Mark. For each use site, BFS
    // upward through predecessor edges marking `live_in[B]` and
    // `live_out[parent]` until reaching the def block (the use was
    // downstream of the def, so the def block itself is not live-in
    // for this pseudo). Each (pseudo, block) pair is visited at most
    // once — no global fixpoint iteration.
    //
    // Pseudos with no recorded def site (constants, globals, or
    // implicit values that flow into the function from a context the
    // IR doesn't model) propagate all the way back to the entry block
    // and stop there because the entry block has no predecessors.
    // This matches the legacy fixpoint's behavior of treating "no kill"
    // as "live from entry".
    let mut live_in: Vec<HashSet<PseudoId>> = vec![HashSet::new(); num_blocks];
    let mut live_out: Vec<HashSet<PseudoId>> = vec![HashSet::new(); num_blocks];
    let mut worklist: Vec<usize> = Vec::with_capacity(num_blocks);

    // A constant, or a global's symbol, is never held in a register across
    // blocks: both backends' pre-passes give it an immediate or a global
    // location whatever its interval. With no def it would otherwise be
    // propagated from every use back to the entry block -- one pseudo live
    // across every block before its use -- and a function of n `if (x > i)`
    // statements, one constant each, held n^2 set entries: gigabytes, and
    // minutes, for n in the tens of thousands. Such a pseudo gets an interval
    // spanning its uses and no liveness. One with a def (a 128-bit constant's
    // `SetVal`, whose stack slot must survive to its last use) is tracked
    // like any value.
    //
    // Nor is a frame local, which has its slot before coloring
    // (`place_locals`) and whose interval is its lifetime
    // (`local_lifetimes`), whatever liveness would say. Tracked, every local
    // whose declaring block an optimization had merged away -- or a copied
    // parameter, declared in no block -- was carried back to the entry from
    // every use: blocks x locals set entries, for nothing.
    let needs_no_liveness = |p: PseudoId| -> bool {
        func.get_pseudo(p).is_some_and(|ps| match &ps.kind {
            PseudoKind::Sym(_) if func.local_of(p).is_some() => true,
            PseudoKind::Val(_) | PseudoKind::FVal(_) | PseudoKind::Sym(_) => {
                !def_blocks.contains_key(&p)
            }
            _ => false,
        })
    };

    let propagate_use = |use_block: usize,
                         pseudo: PseudoId,
                         live_in: &mut [HashSet<PseudoId>],
                         live_out: &mut [HashSet<PseudoId>],
                         worklist: &mut Vec<usize>| {
        if needs_no_liveness(pseudo) {
            return;
        }
        let defs = def_blocks.get(&pseudo);
        worklist.clear();
        // Seed the use block unconditionally — we are AT a use site,
        // and the caller has already determined the pseudo isn't
        // defined earlier in this block (else `defined_so_far` would
        // have suppressed the call). The same-block redef case (e.g.
        // lower.rs's Copy-before-terminator producing a later def of
        // the same pseudo) still needs liveness to flow in from
        // predecessors to satisfy this use.
        if live_in[use_block].insert(pseudo) {
            for &parent_id in &func.blocks[use_block].parents {
                if let Some(&parent_idx) = bb_id_to_idx.get(&parent_id) {
                    live_out[parent_idx].insert(pseudo);
                    worklist.push(parent_idx);
                }
            }
        }
        while let Some(b) = worklist.pop() {
            // When traversing from a successor (i.e. not the original
            // use block), stop at any defining block — the def supplies
            // the value, no need to propagate past.
            if defs.is_some_and(|d| d.contains(&b)) {
                continue;
            }
            if !live_in[b].insert(pseudo) {
                continue;
            }
            for &parent_id in &func.blocks[b].parents {
                if let Some(&parent_idx) = bb_id_to_idx.get(&parent_id) {
                    live_out[parent_idx].insert(pseudo);
                    worklist.push(parent_idx);
                }
            }
        }
    };

    for (idx, block) in func.blocks.iter().enumerate() {
        // For uses appearing in the same block as the def of a pseudo,
        // we only invoke Up_and_Mark if the def hasn't run yet at that
        // point — otherwise the use is satisfied locally and the value
        // need not be live-in. We track defined-so-far separately from
        // `defined_in` (which is the whole-block summary) by walking
        // the block in program order.
        let mut defined_so_far: HashSet<PseudoId> = HashSet::new();
        // Args and Sym decls are considered defined at the start of
        // the block they belong to, before any instruction.
        if idx == 0 {
            for &arg in &arg_pseudos {
                defined_so_far.insert(arg);
            }
        }
        defined_so_far.extend(declared_in[idx].iter().copied());

        for insn in &block.insns {
            // Visit uses first, then record defs (a pseudo read and redefined
            // by the same instruction still reads the incoming value).
            DefsUses::visit(insn, |u, is_def| {
                if !is_def && !defined_so_far.contains(&u) {
                    propagate_use(idx, u, &mut live_in, &mut live_out, &mut worklist);
                }
            });
            DefsUses::visit(insn, |d, is_def| {
                if is_def {
                    defined_so_far.insert(d);
                }
            });
        }
    }

    // Phase C.1: Args occupy their calling-convention register from
    // function entry. The allocator needs to see them as live at the
    // entry-block start so it doesn't reuse the arg register for an
    // unrelated pseudo whose interval starts at 0. Force them into
    // live_in[0] regardless of where Boissinot terminated propagation.
    for &arg_pseudo in &arg_pseudos {
        live_in[0].insert(arg_pseudo);
    }

    // Phase D: Construct intervals from liveness
    let mut interval_start: HashMap<PseudoId, usize> =
        HashMap::with_capacity(DEFAULT_INTERVAL_CAPACITY);
    let mut interval_end: HashMap<PseudoId, usize> =
        HashMap::with_capacity(DEFAULT_INTERVAL_CAPACITY);

    for idx in 0..num_blocks {
        let mut referenced: HashSet<PseudoId> =
            HashSet::with_capacity(defined_in[idx].len() + live_in[idx].len());
        for &p in &defined_in[idx] {
            referenced.insert(p);
        }
        for &p in &live_in[idx] {
            referenced.insert(p);
        }
        for &p in &live_out[idx] {
            referenced.insert(p);
        }

        for &p in &referenced {
            let start = if live_in[idx].contains(&p) {
                block_start_pos[idx]
            } else {
                first_pos_map[idx]
                    .get(&p)
                    .copied()
                    .unwrap_or(block_start_pos[idx])
            };

            let end = if live_out[idx].contains(&p) {
                block_end_pos[idx]
            } else {
                last_pos_map[idx]
                    .get(&p)
                    .copied()
                    .unwrap_or(block_end_pos[idx])
            };

            interval_start
                .entry(p)
                .and_modify(|s| *s = (*s).min(start))
                .or_insert(start);
            interval_end
                .entry(p)
                .and_modify(|e| *e = (*e).max(end))
                .or_insert(end);
        }
    }

    // Phase D.1: the pseudos Phase C left without liveness span their uses.
    for idx in 0..num_blocks {
        for (&p, &first) in &first_pos_map[idx] {
            if !needs_no_liveness(p) {
                continue;
            }
            let last = last_pos_map[idx].get(&p).copied().unwrap_or(first);
            interval_start
                .entry(p)
                .and_modify(|s| *s = (*s).min(first))
                .or_insert(first);
            interval_end
                .entry(p)
                .and_modify(|e| *e = (*e).max(last))
                .or_insert(last);
        }
    }

    // Phase E: Detect loop back-edges and mark loop-carried pseudos
    let mut loop_pseudos: HashSet<PseudoId> = HashSet::new();
    for (idx, block) in func.blocks.iter().enumerate() {
        for &child_id in &block.children {
            if let Some(&child_idx) = bb_id_to_idx.get(&child_id) {
                if block_start_pos[child_idx] < block_start_pos[idx] {
                    for &p in &live_out[idx] {
                        if live_in[child_idx].contains(&p) {
                            loop_pseudos.insert(p);
                        }
                    }
                }
            }
        }
    }

    // Phase F: Build sorted LiveInterval vec. A local's interval is its
    // lifetime's, which liveness alone cannot see; see `local_lifetimes`.
    let lifetimes = local_lifetimes(func, &block_start_pos, &block_end_pos, &bb_id_to_idx);
    let mut result: Vec<LiveInterval> = interval_start
        .into_iter()
        .filter_map(|(pseudo, start)| {
            interval_end.get(&pseudo).map(|&end| {
                let (start, end) = lifetimes.get(&pseudo).copied().unwrap_or((start, end));
                LiveInterval {
                    pseudo,
                    start,
                    end,
                    in_loop: loop_pseudos.contains(&pseudo),
                }
            })
        })
        .collect();

    extend_across_returns_twice(
        func,
        &mut result,
        &block_start_pos,
        &bb_id_to_idx,
        block_end_pos.last().copied().unwrap_or(0),
    );
    result.sort_by_key(|i| (i.start, i.pseudo.0));
    LivenessResult {
        intervals: result,
        constraint_points,
        live_in,
        live_out,
    }
}

/// Stretch every value live across an instruction that returns twice (see
/// [`Instruction::returns_twice`]) over every position the instruction
/// reaches: to the end of the function, and back to the first block it
/// reaches.
///
/// A `longjmp` resumes at the setjmp from whatever call it is made under,
/// and the CFG has no edge for that: a value live across the setjmp is read
/// again on the second return, after code the liveness analysis believed it
/// was dead in -- the path that led to the `longjmp`. A slot or register
/// handed to another value there is overwritten before the value is read
/// back. Every call the setjmp reaches may be the one that jumps, so the
/// value must survive all of them. This is the pseudo-level counterpart of
/// `local_lifetimes`, which spans every local over the whole function.
///
/// What the setjmp reaches is not only what is laid out after it: the
/// inliner sorts blocks breadth first, and a path from the setjmp's first
/// return can run through blocks laid out before it. Stretched only to the
/// end, the value's slot went to a spill in one of those -- and `vfork`, a
/// setjmp whose second return comes after the child has run on the same
/// stack, lost CPython's `vfork_tstate_save` that way.
///
/// The setjmp's own result starts there, and is written again on each
/// return, so it is not stretched.
fn extend_across_returns_twice(
    func: &Function,
    intervals: &mut [LiveInterval],
    block_start_pos: &[usize],
    bb_id_to_idx: &HashMap<BasicBlockId, usize>,
    last: usize,
) {
    // Each returns-twice instruction's position, and the first position of
    // anything it reaches.
    let mut points: Vec<(usize, usize)> = Vec::new();
    for (b, block) in func.blocks.iter().enumerate() {
        for (pos, insn) in (block_start_pos[b]..).zip(&block.insns) {
            if !insn.returns_twice() {
                continue;
            }
            let mut reached = vec![false; func.blocks.len()];
            let mut work: Vec<usize> = block
                .children
                .iter()
                .filter_map(|c| bb_id_to_idx.get(c).copied())
                .collect();
            let mut from = pos;
            while let Some(r) = work.pop() {
                if std::mem::replace(&mut reached[r], true) {
                    continue;
                }
                from = from.min(block_start_pos[r]);
                work.extend(
                    func.blocks[r]
                        .children
                        .iter()
                        .filter_map(|c| bb_id_to_idx.get(c).copied()),
                );
            }
            points.push((pos, from));
        }
    }
    for interval in intervals.iter_mut() {
        let (start, end) = (interval.start, interval.end);
        for &(p, from) in &points {
            if start < p && p < end {
                interval.start = interval.start.min(from);
                interval.end = interval.end.max(last);
            }
        }
    }
}

/// The frame slot a local takes, as `(bytes, alignment)`: its own size and
/// alignment, each at least eight -- or the alignment it was declared with.
/// One rule for both allocators.
///
/// Eight, and not the object's own size, is a contract the back ends rely
/// on: they move a register-passed value or an aggregate's tail a whole
/// eightbyte at a time, as the calling conventions classify them, so every
/// slot is a whole number of eightbytes. Packing a three-byte struct, a
/// `_Float16` or a plain `char` parameter at its own size was measured to
/// break each of those paths.
pub fn local_slot(
    local: &crate::ir::LocalVar,
    types: &TypeTable,
    pos: crate::diag::Position,
) -> (i64, i32) {
    let bytes = crate::abi::slot_bytes(types.byte_size(local.typ), pos, "an automatic object");
    let align = local
        .explicit_align
        .map(|a| a as i32)
        .unwrap_or_else(|| crate::abi::slot_align(types.align(local.typ)).max(8));
    (bytes.max(8), align)
}

/// Each local's frame slot, as `(local, offset, bytes)`, with
/// `new_slot(bytes, alignment)` making a fresh one.
///
/// Locals are laid out in declaration order, as they always were: the order
/// decides which of them land near the frame base, and an inline-asm memory
/// operand can name a local in place only while its displacement fits the
/// addressing mode -- small locals declared beside a large array must stay
/// on the near side of it. A local takes an earlier one's slot when the two
/// agree in size and alignment and its interval -- its lifetime, see
/// `local_lifetimes` -- overlaps none the slot has held.
///
/// Which of a function's locals [`place_locals`] lays out.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LocalSet {
    /// Every local, in declaration order: a function without a canary.
    All,
    /// A protected function's arrays and aggregates holding one.
    Arrays,
    /// A protected function's other locals.
    Rest,
}

impl LocalSet {
    /// The two sets a function with a canary (`guarded`) lays out, in order,
    /// or the one set of one without.
    pub fn of(guarded: bool) -> (Option<Self>, Self) {
        if guarded {
            (Some(Self::Arrays), Self::Rest)
        } else {
            (None, Self::All)
        }
    }
}

/// `set` says which locals: a function with a stack-protector canary lays
/// its arrays out first ([`LocalSet::Arrays`]), right after the canary and
/// before any other slot, `char` arrays before the rest, as gcc does -- so
/// an array that overruns reaches the canary without passing over a spilled
/// argument or a scalar the function may still read before it returns --
/// and the rest ([`LocalSet::Rest`]) where the others go.
///
/// For ordinary functions sharing uses exact [`LocalRegions`] conflicts
/// and allows non-conflicting locals of different sizes or alignments to share
/// a single slot sized to the maximum of its owners (RA-5).
pub fn place_locals(
    func: &Function,
    types: &TypeTable,
    pos: crate::diag::Position,
    intervals: &[LiveInterval],
    set: LocalSet,
    mut new_slot: impl FnMut(i64, i32) -> i64,
) -> Vec<(PseudoId, i64, i64)> {
    struct Shared {
        phase: u8,
        bytes: i64,
        align: i32,
        owners: Vec<(PseudoId, usize, i64)>,
    }
    let live_pseudos = intervals_by_pseudo(intervals);
    let mut locals: Vec<&crate::ir::LocalVar> = func
        .locals
        .values()
        .filter(|l| live_pseudos.contains_key(&l.sym))
        .collect();
    let phase = |l: &&crate::ir::LocalVar| crate::arch::stack_protect::placement(l.typ, types);
    match set {
        LocalSet::All => {}
        LocalSet::Arrays => locals.retain(|l| phase(l) < 2),
        LocalSet::Rest => locals.retain(|l| phase(l) == 2),
    }
    if locals.is_empty() {
        return Vec::new();
    }
    if set == LocalSet::All {
        locals.sort_by_key(|l| l.sym.0);
    } else {
        locals.sort_by_key(|l| (phase(l), l.sym.0));
    }

    // Bound both the square matrix and the search over previous owners.
    // Above 2048 locals (512 KiB of bits), reuse equal slots only when
    // their inclusive lifetime hulls are disjoint. Keep declaration and
    // canary order even when the program visits the locals out of order.
    if func.locals.len() > 2048 {
        use std::cmp::Reverse;
        use std::collections::BinaryHeap;
        let mut pools = HashMap::new();
        let mut placed = Vec::with_capacity(locals.len());
        for local in locals {
            let (bytes, align) = local_slot(local, types, pos);
            let interval = live_pseudos[&local.sym];
            let pool = pools
                .entry((phase(&local), bytes, align))
                .or_insert_with(BinaryHeap::new);
            let offset = match pool.peek() {
                Some(&Reverse((end, off))) if end < interval.start => {
                    pool.pop();
                    off
                }
                _ => new_slot(bytes, align),
            };
            pool.push(Reverse((interval.end, offset)));
            placed.push((local.sym, offset, bytes));
        }
        return placed;
    }

    // Build exact per-point local interference matrix (None when `setjmp`
    // prevents any local slot sharing).
    let mut block_start_pos = Vec::with_capacity(func.blocks.len());
    let mut bb_id_to_idx = HashMap::with_capacity(func.blocks.len());
    let mut cur = 0usize;
    for (idx, block) in func.blocks.iter().enumerate() {
        block_start_pos.push(cur);
        bb_id_to_idx.insert(block.id, idx);
        cur += block.insns.len();
    }
    let regions = LocalRegions::of(func, &block_start_pos, &bb_id_to_idx);
    let local_to_region: HashMap<PseudoId, usize> = regions
        .locals
        .iter()
        .enumerate()
        .map(|(i, &p)| (p, i))
        .collect();
    let conflicts = regions.conflicts(func, &bb_id_to_idx);

    let mut slots: Vec<Shared> = Vec::new();
    for local in locals {
        let (bytes, align) = local_slot(local, types, pos);
        let p = phase(&local);
        let ridx = local_to_region[&local.sym];

        let chosen = conflicts.as_ref().and_then(|matrix| {
            let my_conflicts = &matrix[ridx];
            // Pick the best non-conflicting slot:
            // 1. Zero-growth fit (`s.bytes >= bytes && s.align >= align`),
            //    tightest size first.
            // 2. Otherwise smallest size growth, then smallest align growth.
            let mut best: Option<(usize, (i64, i64, i32))> = None;
            for (si, s) in slots.iter().enumerate() {
                if set == LocalSet::Arrays && s.phase != p {
                    continue;
                }
                if s.owners
                    .iter()
                    .any(|&(_, other_ridx, _)| my_conflicts.contains(other_ridx))
                {
                    continue;
                }
                let size_growth = (bytes - s.bytes).max(0);
                let align_growth = (align - s.align).max(0);
                let waste = (s.bytes - bytes).max(0);
                let key = (size_growth, waste, align_growth);
                if best.is_none_or(|(_, bk)| key < bk) {
                    best = Some((si, key));
                }
            }
            best.map(|(si, _)| si)
        });

        match chosen {
            Some(si) => {
                let s = &mut slots[si];
                s.bytes = s.bytes.max(bytes);
                s.align = s.align.max(align);
                s.owners.push((local.sym, ridx, bytes));
            }
            None => {
                slots.push(Shared {
                    phase: p,
                    bytes,
                    align,
                    owners: vec![(local.sym, ridx, bytes)],
                });
            }
        }
    }

    let mut placed = Vec::new();
    for slot in slots {
        let offset = new_slot(slot.bytes, slot.align);
        for (sym, _, local_bytes) in slot.owners {
            placed.push((sym, offset, local_bytes));
        }
    }
    placed
}

/// The positions each local's object may hold a value at, as `[start, end]`:
/// the hull of every point where it may be inside its lifetime.
///
/// A local is a `Sym`, which no instruction defines, so ordinary liveness
/// finds each of its uses upward-exposed and carries it to function entry:
/// every local overlapped every other from position 0, and no frame slot was
/// ever free to share. What bounds an object is its lifetime instead. It is
/// "may be live" forward from any instruction that mentions it -- the first
/// mention of an object nothing has written is its start, and a jump past
/// its declaration reaches a mention all the same -- until a `LifetimeEnd`
/// for it, which the linearizer puts where control falls out of the block
/// that declared it. A path leaving that block any other way simply carries
/// the object further, the safe direction. A use after the end is undefined
/// behaviour (C17 6.2.4p2), so a pointer into the object, escaped or not,
/// needs no tracking of its own.
///
/// A parameter's local is written by the prologue before any instruction
/// mentions it, so it is live from entry. In a function that calls
/// `setjmp`, control can come back to a point the analysis cannot see, and
/// every local spans the whole function.
fn local_lifetimes(
    func: &Function,
    block_start_pos: &[usize],
    block_end_pos: &[usize],
    bb_id_to_idx: &HashMap<BasicBlockId, usize>,
) -> HashMap<PseudoId, (usize, usize)> {
    let regions = LocalRegions::of(func, block_start_pos, bb_id_to_idx);
    let last = block_end_pos.last().copied().unwrap_or(0);
    if regions.everywhere {
        return regions.locals.into_iter().map(|l| (l, (0, last))).collect();
    }

    // The hull: a block's start where the object is live in, its end where
    // live out, and every event in between. Only the set bits are visited:
    // a block's sets hold the few locals live there, not every local.
    let mut hull: Vec<Option<(usize, usize)>> = vec![None; regions.locals.len()];
    let mut widen = |i: usize, pos: usize| {
        let (s, e) = hull[i].get_or_insert((pos, pos));
        *s = (*s).min(pos);
        *e = (*e).max(pos);
    };
    for b in 0..func.blocks.len() {
        for &i in &regions.live_in[b] {
            widen(i, block_start_pos[b]);
        }
        for &i in &regions.live_out[b] {
            widen(i, block_end_pos[b]);
        }
        for &(pos, i, _) in &regions.events[b] {
            widen(i, pos);
        }
    }
    hull.into_iter()
        .enumerate()
        .filter_map(|(i, span)| Some((regions.locals[i], span?)))
        .collect()
}

/// Where each local may be inside its lifetime, block by block: the
/// forward analysis [`local_lifetimes`] takes the hull of, and the
/// allocation verifier reads point by point.
pub(crate) struct LocalRegions {
    /// The locals, by index.
    pub(crate) locals: Vec<PseudoId>,
    /// Each block's events in order: `(position, local, starts)` -- a
    /// mention starts (or continues) a lifetime, a `LifetimeEnd` ends one.
    pub(crate) events: Vec<Vec<(usize, usize, bool)>>,
    /// The locals that may be inside their lifetime entering each block.
    pub(crate) live_in: Vec<BTreeSet<usize>>,
    /// ... and leaving it.
    pub(crate) live_out: Vec<BTreeSet<usize>>,
    /// Nonlocal control or excessive dataflow storage forces every local
    /// live everywhere. The sets above are then empty.
    pub(crate) everywhere: bool,
}

impl LocalRegions {
    pub(crate) fn of(
        func: &Function,
        block_start_pos: &[usize],
        bb_id_to_idx: &HashMap<BasicBlockId, usize>,
    ) -> Self {
        let locals: Vec<PseudoId> = func.locals.values().map(|l| l.sym).collect();
        let n = func.blocks.len();
        let conservative = |locals| Self {
            live_in: Vec::new(),
            live_out: Vec::new(),
            locals,
            events: Vec::new(),
            everywhere: true,
        };
        if func.has_nonlocal_control() {
            return conservative(locals);
        }
        let index: HashMap<PseudoId, usize> =
            locals.iter().enumerate().map(|(i, &l)| (l, i)).collect();

        let mut events: Vec<Vec<(usize, usize, bool)>> = vec![Vec::new(); n];
        for (b, block) in func.blocks.iter().enumerate() {
            for (pos, insn) in (block_start_pos[b]..).zip(&block.insns) {
                if insn.op == Opcode::LifetimeEnd {
                    if let Some(&i) = insn.extra().lifetime_of.and_then(|l| index.get(&l)) {
                        events[b].push((pos, i, false));
                    }
                    continue;
                }
                for p in insn.mentioned() {
                    if let Some(&i) = index.get(&p) {
                        events[b].push((pos, i, true));
                    }
                }
            }
        }

        // Forward "may be inside its lifetime", to a fixed point.
        let mut live_in = vec![BTreeSet::new(); n];
        let mut live_out = vec![BTreeSet::new(); n];
        let params: HashSet<&str> = func.params.iter().map(|(n, _)| n.as_str()).collect();
        if let Some(&entry) = bb_id_to_idx.get(&func.entry) {
            for (name, local) in &func.locals {
                if params.contains(name.as_str()) {
                    live_in[entry].insert(index[&local.sym]);
                }
            }
        }
        let mut work: VecDeque<usize> = (0..n).collect();
        let mut queued = vec![true; n];
        // Count actual propagation work. A blocks × locals cutoff would
        // deny reuse even to thousands of short, disjoint scopes.
        let mut budget = 4_000_000usize;
        while let Some(b) = work.pop_front() {
            queued[b] = false;
            let mut out = live_in[b].clone();
            for &(_, i, starts) in &events[b] {
                if starts {
                    out.insert(i);
                } else {
                    out.remove(&i);
                }
            }
            if out == live_out[b] {
                continue;
            }
            for child in &func.blocks[b].children {
                let Some(&c) = bb_id_to_idx.get(child) else {
                    continue;
                };
                let Some(left) = budget.checked_sub(out.len()) else {
                    return conservative(locals);
                };
                budget = left;
                let old = live_in[c].len();
                live_in[c].extend(&out);
                if live_in[c].len() != old && !queued[c] {
                    queued[c] = true;
                    work.push_back(c);
                }
            }
            live_out[b] = out;
        }
        Self {
            locals,
            events,
            live_in,
            live_out,
            everywhere: false,
        }
    }

    /// Exact symmetric conflict matrix over `0..self.locals.len()`: bit `j` of
    /// row `i` is set iff locals `i` and `j` are ever simultaneously inside
    /// their lifetimes at any block entry or instruction boundary (matching
    /// `verify.rs`'s `locals_in` / `locals_after` walk).
    ///
    /// Returns `None` when `self.everywhere` is true (`setjmp`), meaning every
    /// pair of locals conflicts.
    pub(crate) fn conflicts(
        &self,
        func: &Function,
        bb_id_to_idx: &HashMap<BasicBlockId, usize>,
    ) -> Option<Vec<BitSet>> {
        if self.everywhere {
            return None;
        }
        let n_locals = self.locals.len();
        let mut matrix = vec![BitSet::new(n_locals); n_locals];
        let entry = bb_id_to_idx.get(&func.entry).copied();
        let mut added_at_pos: Vec<usize> = Vec::new();

        for (b, block) in func.blocks.iter().enumerate() {
            // Only pairs newly introduced at block entry need updating:
            // restrict `ref_parent` to strictly earlier blocks (`p < b`) so
            // strong induction on `0..n` guarantees every pair in
            // `live_out[p0]` was already recorded before block `b` is visited,
            // even on backward-goto cycles and irreducible loops.
            let ref_parent = if Some(b) == entry {
                None
            } else {
                block
                    .parents
                    .iter()
                    .filter_map(|pid| bb_id_to_idx.get(pid).copied())
                    .find(|&p| p < b)
            };
            let mut state = BitSet::new(n_locals);
            for &i in &self.live_in[b] {
                state.insert(i);
            }
            for &d in &self.live_in[b] {
                if ref_parent.is_some_and(|p| self.live_out[p].contains(&d)) {
                    continue;
                }
                matrix[d].union_with(&state);
                for &other in &self.live_in[b] {
                    matrix[other].insert(d);
                }
            }

            // Walk events grouped by instruction position.
            let evs = &self.events[b];
            let mut idx = 0;
            while idx < evs.len() {
                let pos = evs[idx].0;
                added_at_pos.clear();
                while idx < evs.len() && evs[idx].0 == pos {
                    let (_, l, starts) = evs[idx];
                    if starts {
                        if !state.contains(l) {
                            added_at_pos.push(l);
                        }
                        state.insert(l);
                    } else {
                        state.remove(l);
                    }
                    idx += 1;
                }
                for &l in &added_at_pos {
                    if !state.contains(l) {
                        continue;
                    }
                    matrix[l].union_with(&state);
                    for other in state.iter() {
                        matrix[other].insert(l);
                    }
                }
            }
        }
        Some(matrix)
    }
}

/// Each pseudo's live interval, by pseudo -- the first, if several.
///
/// Built once per coloring pass. Finding one by scanning every interval,
/// once per spilled pseudo, made spilling intervals x spills: a function of
/// tens of thousands of locals spent its time there.
pub fn intervals_by_pseudo(intervals: &[LiveInterval]) -> HashMap<PseudoId, &LiveInterval> {
    let mut by_pseudo = HashMap::with_capacity(intervals.len());
    for interval in intervals {
        by_pseudo.entry(interval.pseudo).or_insert(interval);
    }
    by_pseudo
}

/// Every argument pseudo with the declared type of the parameter it carries.
///
/// What an argument *is* comes from the parameter list, not from the
/// instructions that happen to use it. The classifications below used to be
/// inferred from uses alone, which worked only while every parameter was
/// copied into a typed pseudo at entry: once copy propagation let a
/// `__float128` argument flow straight into a call, nothing typed it, and it
/// got an 8-byte slot it was stored into with `movsd` and reloaded from with
/// `movups`.
pub fn arg_pseudo_types(func: &Function) -> Vec<(PseudoId, TypeId)> {
    let args = func.arg_types();
    func.pseudos
        .iter()
        .filter_map(|p| match p.kind {
            PseudoKind::Arg(n) => args.of(n).map(|t| (p.id, t)),
            _ => None,
        })
        .collect()
}

/// The pseudos `insn` reads or writes as whole `__int128` values: those that
/// need a 16-byte home.
///
/// An instruction's type describes its result, and that is all it
/// describes. The other operands have types of their own: an address, a
/// condition, a call's arguments.
/// Taking every operand of a 128-bit instruction for a 128-bit value gave a
/// `_Float128` argument of a call returning `__int128` an integer's slot,
/// filled from its XMM register by a 64-bit move with the high half zeroed,
/// and gave a `long` argument a 128-bit extension that dropped its sign.
pub fn int128_operands(insn: &Instruction, types: &TypeTable) -> Vec<PseudoId> {
    let is_int128 = |t: TypeId| types.kind(t) == crate::types::TypeKind::Int128;
    if insn.op == Opcode::Call {
        // The arguments are typed by the parameters, whatever the call
        // returns.
        let arg_types = &insn.extra().arg_types;
        let args = insn
            .src
            .iter()
            .zip(arg_types)
            .filter(|&(_, &t)| is_int128(t))
            .map(|(&p, _)| p);
        let ret = insn.target().filter(|_| insn.typ().is_some_and(is_int128));
        return ret.into_iter().chain(args).collect();
    }
    if !insn.typ().is_some_and(is_int128) {
        return Vec::new();
    }
    // `Lo64`/`Hi64` never get here: their type is the `long` half they
    // produce. The 128-bit value they split is marked where it was made.
    let target = insn.target().into_iter();
    match insn.op {
        // A 128-bit value assembled from 64-bit halves.
        Opcode::Pair64 => target.collect(),
        // `src[0]` is the address.
        Opcode::Load => target.collect(),
        Opcode::Store => insn.src.get(1).copied().into_iter().collect(),
        // `src[0]` is the condition.
        Opcode::Select => target.chain(insn.src.iter().skip(1).copied()).collect(),
        // A comparison never gets here: its result is an `int`, and
        // `mapping` has split its 128-bit operands.
        _ => target.chain(insn.src.iter().copied()).collect(),
    }
}

/// Identify pseudo-registers that should use floating-point registers.
/// This is a shared implementation used by both x86-64 and AArch64.
///
/// A pseudo is marked as FP if:
/// 1. It's an FVal constant
/// 2. It's the target of an FP arithmetic operation (FAdd, FSub, FMul, FDiv, FNeg)
/// 3. It's the target of an FP conversion (FCvtF, UCvtF, SCvtF)
/// 4. It has a float type (excluding FP comparisons which produce integer results)
///
/// Note: FP comparisons (`Opcode::is_float_comparison`) produce integer results (0 or 1), so their
/// targets should NOT be in FP registers.
pub fn identify_fp_pseudos<F>(func: &Function, is_float_type: F) -> HashSet<PseudoId>
where
    F: Fn(TypeId) -> bool,
{
    use crate::ir::Opcode;

    let mut fp_pseudos = HashSet::with_capacity(DEFAULT_SMALL_VEC_CAPACITY);

    // Mark FVal constants as FP
    for pseudo in &func.pseudos {
        if matches!(pseudo.kind, PseudoKind::FVal(_)) {
            fp_pseudos.insert(pseudo.id);
        }
    }
    for (p, t) in arg_pseudo_types(func) {
        if is_float_type(t) {
            fp_pseudos.insert(p);
        }
    }

    // Scan instructions for FP operations
    for block in &func.blocks {
        for insn in &block.insns {
            // Check if this is an FP operation that produces an FP result
            let is_fp_producing_op = matches!(
                insn.op,
                Opcode::FAdd
                    | Opcode::FSub
                    | Opcode::FMul
                    | Opcode::FDiv
                    | Opcode::FNeg
                    | Opcode::FCvtF
                    | Opcode::UCvtF
                    | Opcode::SCvtF
                    | Opcode::Simd(_)
            );

            if is_fp_producing_op {
                if let Some(target) = insn.target() {
                    fp_pseudos.insert(target);
                }
            }

            // The result type decides the rest. A comparison's is an
            // integer whatever it compared, so its 0 or 1 lands in a general
            // register, where its emitter writes it.
            if let Some(typ) = insn.typ() {
                if is_float_type(typ) {
                    if let Some(target) = insn.target() {
                        fp_pseudos.insert(target);
                    }
                }
            }
        }
    }

    fp_pseudos
}

// ============================================================================
// Backend orchestration helpers
// ============================================================================
//
// Both backends contain a few short, structurally identical loops in their
// `RegAlloc::allocate` orchestrators — mostly differing only in stack-offset
// sign and which `Loc` variant they construct. These helpers centralize the
// shared shape and let each backend supply the architecture-specific bits as
// a closure.

/// Every `Alloca` instruction's result pseudo: each lives in a frame slot.
pub fn alloca_results(func: &Function) -> Vec<PseudoId> {
    func.blocks
        .iter()
        .flat_map(|b| &b.insns)
        .filter(|insn| insn.op == Opcode::Alloca)
        .filter_map(|insn| insn.target())
        .collect()
}

/// The ABI-pinned GP arguments that must leave their register for a frame
/// slot, because something overwrites that register while they are live --
/// each with the register it arrived in.
///
/// An argument arrives pre-colored in its ABI register and never goes through
/// coloring, so the forbidden-color machinery that keeps an ordinary value out
/// of a clobbered register does not apply to it. `overwritten` says whether its
/// register is destroyed while it is live: a call (every argument register is
/// caller-saved), or a constraint point that clobbers it
/// ([`constraint_clobbers`]) -- inline asm, an atomic's fixed scratch, a
/// thread-local sequence that calls a resolver or getter. One rule for both
/// backends: aarch64 once asked only about calls, so a thread-local access
/// under the descriptor or Mach-O TLV model, which returns its result in x0,
/// left every later use of an argument that arrived in x0 reading the
/// thread-local's address.
///
/// `reg_of` answers the argument register a pseudo's location is, if it is
/// one. The backend records each spill for its prologue and asks for the
/// slot ([`color_stack_slots`] places it with the others).
pub fn gp_args_overwritten<R: Copy>(
    intervals: &[LiveInterval],
    reg_of: impl Fn(PseudoId) -> Option<R>,
    overwritten: impl Fn(PseudoId, R) -> bool,
) -> Vec<(PseudoId, R)> {
    intervals
        .iter()
        .filter_map(|interval| {
            let reg = reg_of(interval.pseudo)?;
            overwritten(interval.pseudo, reg).then_some((interval.pseudo, reg))
        })
        .collect()
}

// SSA interference graphs are chordal (Pereira/Palsberg 2005, Hack
// 2005): a perfect elimination ordering exists and greedy coloring on
// that ordering achieves the chromatic number. The two-step recipe:
//   1. Maximum Cardinality Search (MCS) on the interference graph
//      yields a perfect elimination ordering.
//   2. Greedy color in MCS order: pick the lowest-index register not
//      used by any already-colored neighbor.
//
// c17's IR is not strictly SSA at the allocator boundary —
// `lower::eliminate_phi_nodes` introduces multi-def Copy patterns. The
// interference graph is still well-defined: vertex u interferes with
// vertex v iff u and v are simultaneously live somewhere in the
// function. It is built with a per-instruction backward walk (the
// textbook "for each def, add edges to currently-live" pattern) rather
// than a coarser block-level all-pairs, which would over-constrain
// coloring with spurious edges.
//
// Constraint pre-coloring (e.g. x86_64 `idiv` clobbers RAX/RDX) is
// expressed via per-pseudo `forbidden` colors passed to greedy_color.
// ABI-pinned arg pseudos arrive via `pre_colored`. Physical registers
// don't need to be modeled as graph vertices.
//
// BTreeMap / BTreeSet throughout: colouring walks these in iteration
// order and the colour a pseudo gets depends on that order, so a
// hash-ordered container would make register assignment differ between
// runs of the same compiler on the same input.

/// Store each undirected edge once in the upper triangle, allocating
/// only nonempty 64-bit words. The hash table is for membership only.
/// Coloring walks the neighbor lists in deterministic insertion order.
#[derive(Debug, Default)]
pub struct InterferenceGraph {
    vertices: Vec<PseudoId>,
    index: HashMap<PseudoId, u32>,
    words: HashMap<(u32, u32), u64>,
    adj_list: Vec<Vec<u32>>,
}

impl InterferenceGraph {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn from_vertices(candidates: &std::collections::BTreeSet<PseudoId>) -> Self {
        let vertices: Vec<PseudoId> = candidates.iter().copied().collect();
        let n = vertices.len();
        let mut index = HashMap::with_capacity(n);
        for (i, &p) in vertices.iter().enumerate() {
            index.insert(p, i as u32);
        }
        Self {
            vertices,
            index,
            words: HashMap::new(),
            adj_list: vec![Vec::new(); n],
        }
    }

    pub fn len(&self) -> usize {
        self.vertices.len()
    }

    pub fn is_empty(&self) -> bool {
        self.vertices.is_empty()
    }

    pub fn index_of(&self, p: PseudoId) -> Option<usize> {
        self.index.get(&p).map(|&i| i as usize)
    }

    pub fn vertex(&self, idx: usize) -> PseudoId {
        self.vertices[idx]
    }

    pub fn neighbor_indices(&self, idx: usize) -> &[u32] {
        &self.adj_list[idx]
    }

    pub fn add_vertex(&mut self, p: PseudoId) {
        if self.index.contains_key(&p) {
            return;
        }
        let new_idx = self.vertices.len();
        self.vertices.push(p);
        self.index.insert(p, new_idx as u32);
        self.adj_list.push(Vec::new());
    }

    fn edge_word(a: u32, b: u32) -> ((u32, u32), u64) {
        let hi = a.max(b);
        ((a.min(b), hi / 64), 1 << (hi % 64))
    }

    #[inline]
    pub fn add_edge_idx(&mut self, a: usize, b: usize) {
        if a == b {
            return;
        }
        let (key, bit) = Self::edge_word(a as u32, b as u32);
        let word = self.words.entry(key).or_default();
        if *word & bit != 0 {
            return;
        }
        *word |= bit;
        self.adj_list[a].push(b as u32);
        self.adj_list[b].push(a as u32);
    }

    pub fn add_edge(&mut self, a: PseudoId, b: PseudoId) {
        if a == b {
            return;
        }
        self.add_vertex(a);
        self.add_vertex(b);
        let ai = self.index[&a] as usize;
        let bi = self.index[&b] as usize;
        self.add_edge_idx(ai, bi);
    }

    #[inline]
    pub fn has_edge(&self, a: PseudoId, b: PseudoId) -> bool {
        let (Some(&ai), Some(&bi)) = (self.index.get(&a), self.index.get(&b)) else {
            return false;
        };
        let (key, bit) = Self::edge_word(ai, bi);
        self.words.get(&key).is_some_and(|word| word & bit != 0)
    }

    pub fn neighbors(&self, p: PseudoId) -> impl Iterator<Item = PseudoId> + '_ {
        self.index.get(&p).into_iter().flat_map(move |&idx| {
            self.adj_list[idx as usize]
                .iter()
                .map(|&n| self.vertices[n as usize])
        })
    }
}

/// Which instruction sources may share a register with the target when the
/// source dies at the instruction.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DefSrcPolicy {
    /// Target may share with any dying source (e.g. three-operand XMM/VReg FP).
    ShareAll,
    /// Target may share with dying sources permitted by [`gp_def_may_share_src`].
    GpTwoAddr,
    /// Target never shares with any source (e.g. stack-slot coloring).
    InterfereAll,
}

/// Whether a GP-register target of `insn` may reuse the register of source
/// `src` when `src` dies at `insn`.
///
/// Shared by graph construction ([`DefSrcPolicy::GpTwoAddr`]), coalescing hint
/// collection ([`collect_gp_coalesce_hints`]), and the allocation verifier so
/// allocator and verifier cannot disagree.
pub fn gp_def_may_share_src(insn: &Instruction, src: PseudoId) -> bool {
    match insn.op {
        Opcode::Copy
        | Opcode::Neg
        | Opcode::Not
        | Opcode::Sext
        | Opcode::Zext
        | Opcode::Trunc
        | Opcode::Add
        | Opcode::Sub
        | Opcode::Mul
        | Opcode::And
        | Opcode::Or
        | Opcode::Xor
        | Opcode::Shl
        | Opcode::Lsr
        | Opcode::Asr => insn.src.first() == Some(&src),
        // Single-instruction scalar loads read `addr` once before writing `dst`;
        // ragged/overlapped struct loads (3/5/6/7 bytes) emit two loads from `base`.
        Opcode::Load => {
            matches!(insn.size.get(), 8 | 16 | 32 | 64) && insn.src.first() == Some(&src)
        }
        _ => false,
    }
}

/// What one instruction defines and reads, among the pseudos `tracked`
/// admits: the one enumeration the backward liveness walks share --
/// [`build_interference_graph`] and the allocation verifier
/// ([`check_assignment`]) -- so the two cannot disagree about what an
/// instruction kills and what it revives.
///
/// The defs are the target and every register asm output. A *memory* asm
/// output defines nothing: its pseudo is the address the template writes
/// through, so it is a use, like every input, the sources and an indirect
/// call's target.
pub(crate) struct DefsUses {
    pub(crate) defs: Vec<PseudoId>,
    pub(crate) uses: Vec<PseudoId>,
}

/// The set a backward liveness walk keeps: what is live at the current
/// point. [`DefsUses::step`] moves it across one instruction.
pub(crate) trait LiveSet {
    /// `p` is defined here, so it is not live above this point.
    fn kill(&mut self, p: PseudoId);
    /// `p` is read here, so it is live above this point.
    fn revive(&mut self, p: PseudoId);
}

impl LiveSet for std::collections::BTreeSet<PseudoId> {
    fn kill(&mut self, p: PseudoId) {
        self.remove(&p);
    }
    fn revive(&mut self, p: PseudoId) {
        self.insert(p);
    }
}

impl DefsUses {
    /// Zero-allocation visitor — the single source of truth for what an
    /// instruction defines (`is_def = true`) and reads (`is_def = false`).
    #[inline]
    pub(crate) fn visit(insn: &Instruction, mut on_op: impl FnMut(PseudoId, bool)) {
        if let Some(t) = insn.target() {
            on_op(t, true);
        }
        for &s in &insn.src {
            on_op(s, false);
        }
        if let Some(indirect) = insn.extra().indirect_target {
            on_op(indirect, false);
        }
        if insn.op == Opcode::Asm {
            if let Some(asm) = insn.extra().asm_data.as_deref() {
                for output in &asm.outputs {
                    on_op(output.pseudo, !output.is_memory());
                }
                for input in &asm.inputs {
                    on_op(input.pseudo, false);
                }
            }
        }
    }

    pub(crate) fn of(insn: &Instruction, tracked: impl Fn(PseudoId) -> bool) -> Self {
        let mut defs = Vec::new();
        let mut uses = Vec::new();
        Self::visit(insn, |p, is_def| {
            if tracked(p) {
                if is_def {
                    defs.push(p);
                } else {
                    uses.push(p);
                }
            }
        });
        Self { defs, uses }
    }

    /// Move `live` from just after the instruction to just before it: its
    /// defs were born here, and its uses are live coming in.
    pub(crate) fn step(&self, live: &mut impl LiveSet) {
        for &d in &self.defs {
            live.kill(d);
        }
        for &u in &self.uses {
            live.revive(u);
        }
    }
}

/// Build the interference graph for pseudos in `candidates`.
///
/// Walks each basic block backward maintaining an ordered set of live
/// candidate indices. For each instruction, each def interferes with every
/// value live after the instruction, every other def of the same instruction,
/// asm operands that must differ, and any source prohibited from sharing by
/// `policy`.
pub fn build_interference_graph(
    candidates: &std::collections::BTreeSet<PseudoId>,
    func: &Function,
    live_out: &[HashSet<PseudoId>],
    policy: DefSrcPolicy,
) -> InterferenceGraph {
    let mut graph = InterferenceGraph::from_vertices(candidates);
    if graph.is_empty() {
        return graph;
    }
    let mut live = std::collections::BTreeSet::new();
    let mut defs_buf: Vec<usize> = Vec::with_capacity(4);
    let mut uses_buf: Vec<usize> = Vec::with_capacity(8);

    for (idx, block) in func.blocks.iter().enumerate() {
        live.clear();
        for &p in &live_out[idx] {
            if let Some(i) = graph.index_of(p) {
                live.insert(i);
            }
        }
        for insn in block.insns.iter().rev() {
            defs_buf.clear();
            uses_buf.clear();
            DefsUses::visit(insn, |p, is_def| {
                if let Some(pi) = graph.index_of(p) {
                    if is_def {
                        defs_buf.push(pi);
                    } else {
                        uses_buf.push(pi);
                    }
                }
            });

            if insn.op == Opcode::Asm {
                if let Some(asm) = insn.extra().asm_data.as_deref() {
                    for (out, read) in asm_must_differ(asm) {
                        if let (Some(oi), Some(ri)) = (graph.index_of(out), graph.index_of(read)) {
                            graph.add_edge_idx(oi, ri);
                        }
                    }
                }
            }

            for &di in &defs_buf {
                for &li in &live {
                    graph.add_edge_idx(di, li);
                }
                for &d2i in &defs_buf {
                    if di != d2i {
                        graph.add_edge_idx(di, d2i);
                    }
                }
                match policy {
                    DefSrcPolicy::ShareAll => {}
                    DefSrcPolicy::InterfereAll => {
                        for &src in &insn.src {
                            if let Some(si) = graph.index_of(src) {
                                graph.add_edge_idx(di, si);
                            }
                        }
                    }
                    DefSrcPolicy::GpTwoAddr => {
                        for &src in &insn.src {
                            if !gp_def_may_share_src(insn, src) {
                                if let Some(si) = graph.index_of(src) {
                                    graph.add_edge_idx(di, si);
                                }
                            }
                        }
                    }
                }
            }

            for &di in &defs_buf {
                live.remove(&di);
            }
            for &ui in &uses_buf {
                live.insert(ui);
            }
        }
    }
    graph
}

/// Make the arguments among `vertices` interfere with one another. The
/// prologue writes each argument that has left the register it arrived in --
/// to a slot or to another register -- at entry, where none has a def for
/// [`build_interference_graph`] to see, and one that is never read is
/// written all the same.
pub fn args_interfere(
    graph: &mut InterferenceGraph,
    func: &Function,
    vertices: &std::collections::BTreeSet<PseudoId>,
) {
    let args: Vec<PseudoId> = vertices
        .iter()
        .copied()
        .filter(|&p| {
            func.get_pseudo(p)
                .is_some_and(|ps| matches!(ps.kind, PseudoKind::Arg(_)))
        })
        .collect();
    for (n, &a) in args.iter().enumerate() {
        for &b in &args[n + 1..] {
            graph.add_edge(a, b);
        }
    }
}

/// Walk every block backward from its live-out set, handing `visit` each
/// instruction's linear position (blocks in order, as
/// [`compute_live_intervals`] numbers them), the instruction, what it
/// defines and reads among the pseudos `tracked` admits, and the set of
/// those live just after it.
///
/// The one per-instruction liveness walk the allocators' exact questions
/// share: what a stack slot may be shared with, what is live across an
/// instruction that returns twice, and what crosses a call or a constraint
/// point ([`crossings`]).
pub(crate) fn walk_live_after(
    func: &Function,
    live_out: &[HashSet<PseudoId>],
    tracked: impl Fn(PseudoId) -> bool,
    mut visit: impl FnMut(usize, &Instruction, &DefsUses, &std::collections::BTreeSet<PseudoId>),
) {
    let mut start = 0usize;
    for (idx, block) in func.blocks.iter().enumerate() {
        let mut live: std::collections::BTreeSet<PseudoId> = live_out[idx]
            .iter()
            .copied()
            .filter(|&p| tracked(p))
            .collect();
        for (i, insn) in block.insns.iter().enumerate().rev() {
            let du = DefsUses::of(insn, &tracked);
            visit(start + i, insn, &du, &live);
            du.step(&mut live);
        }
        start += block.insns.len();
    }
}

/// The bytes and alignment of a frame slot a pseudo lives in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SlotShape {
    pub bytes: i32,
    pub align: i32,
}

impl SlotShape {
    pub fn new(bytes: i32, align: i32) -> Self {
        Self { bytes, align }
    }
}

/// Where [`color_stack_slots`] puts each stack-homed pseudo.
#[derive(Debug, Default)]
pub struct StackColoring {
    /// Each slot's shape, by slot number.
    pub slots: Vec<SlotShape>,
    /// Each pseudo's slot number.
    pub slot_of: BTreeMap<PseudoId, usize>,
}

/// Give every pseudo in `homed` a frame slot of its shape, sharing a slot
/// between pseudos that are never live together.
///
/// The question is the one register coloring answers, asked of the frame:
/// two values may share a slot unless one is defined where the other is
/// live, by the same exact per-instruction liveness
/// ([`build_interference_graph`]). The hull of a value's positions will not
/// do: block order scatters a `switch` case's blocks among the other cases',
/// so a value's hull spans every case it is dead in, and no two cases would
/// share. A slot holds one shape: a pseudo takes the lowest-numbered slot of
/// its own shape that no neighbour holds, in maximum-cardinality order, or a
/// new one.
///
/// Beyond liveness, three things decide:
///
/// - A def never shares with a source of its own instruction (the def-src
///   edges): the back ends write a frame-resident target before they have
///   read every source.
/// - The arguments never share with one another: the prologue writes every
///   spilled argument at entry, where none has a def for the graph to see,
///   and one that is never read is written all the same.
/// - A pseudo live across an instruction that returns twice gets a slot of
///   its own. A `longjmp` resumes there from code the graph sees no path
///   back from: whatever that code defines, while the value is dead to the
///   graph, would land on the slot it is read from on the second return.
///   `extend_across_returns_twice` is the interval-side counterpart.
///
/// The order is deterministic: the graph's containers are ordered, and the
/// slot numbers follow the order pseudos are colored in.
pub fn color_stack_slots(
    func: &Function,
    live_out: &[HashSet<PseudoId>],
    homed: &BTreeMap<PseudoId, SlotShape>,
) -> StackColoring {
    let candidates: std::collections::BTreeSet<PseudoId> = homed.keys().copied().collect();
    let mut graph =
        build_interference_graph(&candidates, func, live_out, DefSrcPolicy::InterfereAll);
    args_interfere(&mut graph, func, &candidates);
    let mut exclusive: std::collections::BTreeSet<PseudoId> = std::collections::BTreeSet::new();
    if func.has_nonlocal_control() {
        walk_live_after(
            func,
            live_out,
            |p| candidates.contains(&p),
            |_, insn, du, live| {
                if insn.returns_twice() {
                    exclusive.extend(live.iter().filter(|p| !du.defs.contains(p)));
                }
            },
        );
    }

    let mut coloring = StackColoring::default();
    // The shared slots of each shape, in slot-number order.
    let mut shared: BTreeMap<SlotShape, Vec<usize>> = BTreeMap::new();
    for v in mcs_ordering(&graph) {
        let shape = homed[&v];
        let reuse = if exclusive.contains(&v) {
            None
        } else {
            let taken: std::collections::BTreeSet<usize> = graph
                .neighbors(v)
                .filter_map(|n| coloring.slot_of.get(&n).copied())
                .collect();
            shared
                .get(&shape)
                .and_then(|slots| slots.iter().copied().find(|s| !taken.contains(s)))
        };
        let slot = reuse.unwrap_or_else(|| {
            let slot = coloring.slots.len();
            coloring.slots.push(shape);
            if !exclusive.contains(&v) {
                shared.entry(shape).or_default().push(slot);
            }
            slot
        });
        coloring.slot_of.insert(v, slot);
    }
    coloring
}

/// The pairs `(output, read)` of one asm statement's operands that may not
/// share a register even where `read` dies at the statement.
///
/// - An early-clobber register output is written before the template has
///   read its inputs, so it differs from every one of them -- a register
///   input, and the address of a memory operand, which the template also
///   reads -- even an input that dies here, whose register a plain output
///   may take. A tied input names the output's own pseudo and so shares
///   with it by construction.
/// - A register output differs from the address of each memory output. A
///   plain output may share a register with an input the template has
///   finished reading, but the address of a memory output is read for the
///   template's write through it, which may come after the register output
///   is written. gprofng's `__collector_subget_32` is
///   `movl %2, %0; negl %0; lock; xaddl %0, %1` with `"=r"(r), "=m"(*ptr)`:
///   given one register for `r` and `ptr`, the `negl` overwrote the address
///   and the `xaddl` wrote through the negated count.
pub(crate) fn asm_must_differ(asm: &crate::ir::AsmData) -> Vec<(PseudoId, PseudoId)> {
    let addresses: Vec<PseudoId> = asm
        .outputs
        .iter()
        .filter(|o| o.is_memory())
        .map(|o| o.pseudo)
        .collect();
    let mut pairs = Vec::new();
    for (out_idx, out) in asm.outputs.iter().enumerate() {
        if out.is_memory() {
            continue;
        }
        // A tied output (`+r` or matched by `"0"`) has its tied input loaded
        // into the output's register BEFORE the template runs, so it must
        // differ from every OTHER input (just like an early-clobber), while
        // remaining free to share a register with its own tied input.
        let has_tied_input = asm
            .inputs
            .iter()
            .any(|i| i.matching_output == Some(out_idx));
        if out.is_early_clobber() || has_tied_input {
            for i in &asm.inputs {
                if i.matching_output != Some(out_idx) {
                    pairs.push((out.pseudo, i.pseudo));
                }
            }
        }
        pairs.extend(addresses.iter().map(|&a| (out.pseudo, a)));
    }
    pairs.retain(|&(out, read)| out != read);
    pairs.sort_unstable();
    pairs.dedup();
    pairs
}

/// Collect register-sharing hints for GP coloring: `Copy` pairs, tied
/// inline-asm `(output, input)` pairs, and dying `src[0]` operands of
/// instructions permitted by [`gp_def_may_share_src`].
///
/// Storing both directions lets `greedy_color` reuse whichever partner was
/// colored first whenever they do not interfere, eliminating redundant moves
/// without a separate post-coloring pass.
pub fn collect_gp_coalesce_hints(func: &Function) -> HashMap<PseudoId, Vec<PseudoId>> {
    let mut hints: HashMap<PseudoId, Vec<PseudoId>> = HashMap::new();
    let mut add = |a: PseudoId, b: PseudoId| {
        if a == b {
            return;
        }
        let ea = hints.entry(a).or_default();
        if !ea.contains(&b) {
            ea.push(b);
        }
        let eb = hints.entry(b).or_default();
        if !eb.contains(&a) {
            eb.push(a);
        }
    };
    for block in &func.blocks {
        for insn in &block.insns {
            if let (Some(target), Some(&src0)) = (insn.target(), insn.src.first()) {
                if gp_def_may_share_src(insn, src0) {
                    add(target, src0);
                }
            } else if insn.op == Opcode::Asm {
                if let Some(asm) = insn.extra().asm_data.as_deref() {
                    for input in &asm.inputs {
                        if let Some(idx) = input.matching_output {
                            if let Some(output) = asm.outputs.get(idx) {
                                if !output.is_memory() {
                                    add(output.pseudo, input.pseudo);
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    hints
}

/// The pseudos an inline-asm template needs in registers: register-class
/// inputs and outputs, and the address of a memory operand that is a
/// run-time value rather than a named object.
///
/// gcc guarantees each such operand a register at the asm, spilling other
/// values to make room. Colored in ordinary order, an operand could be the
/// value the allocator chose to spill, and then codegen had to find it a
/// register at the last moment -- on x86-64 by borrowing one that held another
/// operand or a live value.
///
/// An operand pinned to one register (x86-64 `"a"`, a register variable) is
/// not among them. The asm wants it in that register, not in one of its own:
/// codegen moves it there from wherever it lives, a stack slot included, and
/// the pinned register is kept from every other operand. Colored first, a
/// pinned operand that could not be precolored -- its register still held
/// another value -- took a free register ahead of the operands that need
/// one, and the Linux kernel's paravirt calls, which pin five operands and
/// clobber the rest of the caller-saved registers, ran out.
pub fn asm_register_operands(func: &Function) -> std::collections::BTreeSet<PseudoId> {
    let mut out = std::collections::BTreeSet::new();
    for insn in func.blocks.iter().flat_map(|b| &b.insns) {
        let Some(asm) = insn
            .extra()
            .asm_data
            .as_ref()
            .filter(|_| insn.op == Opcode::Asm)
        else {
            continue;
        };
        for c in asm.outputs.iter().chain(asm.inputs.iter()) {
            // A tied input is in its output's register.
            let class = match c.matching_output {
                Some(i) if i < asm.outputs.len() => &asm.outputs[i].class,
                _ => &c.class,
            };
            if matches!(class.reg, Some(AsmRegClass::Pinned(_))) {
                continue;
            }
            // A memory operand whose address is a run-time value needs that
            // address in a base register just as much, which is how gcc
            // treats it. One that names its object's `Sym` is addressed in
            // place and needs none.
            let wants = if c.is_memory() {
                !func
                    .get_pseudo(c.pseudo)
                    .is_some_and(|p| matches!(p.kind, crate::ir::PseudoKind::Sym(_)))
            } else {
                c.wants_register()
            };
            if wants {
                out.insert(c.pseudo);
            }
        }
    }
    out
}

/// `order` with the asm register operands moved to the front, each group
/// keeping its relative order, so greedy coloring places them first.
pub fn asm_operands_first(
    order: Vec<PseudoId>,
    asm_ops: &std::collections::BTreeSet<PseudoId>,
) -> Vec<PseudoId> {
    let (mut first, rest): (Vec<PseudoId>, Vec<PseudoId>) =
        order.into_iter().partition(|p| asm_ops.contains(p));
    first.extend(rest);
    first
}

/// Maximum Cardinality Search (MCS) ordering over dense vertex indices.
///
/// Repeatedly picks an unordered vertex of maximum weight (ties broken by
/// smallest `PseudoId` for determinism), using a binary heap with lazy
/// staleness checks instead of per-node tree allocations.
pub fn mcs_ordering(graph: &InterferenceGraph) -> Vec<PseudoId> {
    use std::cmp::Reverse;
    use std::collections::BinaryHeap;
    let n = graph.len();
    let mut weight = vec![0u32; n];
    let mut ordered = vec![false; n];
    let mut heap: BinaryHeap<(u32, Reverse<PseudoId>, u32)> = BinaryHeap::with_capacity(n * 2);
    for i in 0..n {
        heap.push((0, Reverse(graph.vertex(i)), i as u32));
    }
    let mut order = Vec::with_capacity(n);
    while let Some((w, _, idx_u32)) = heap.pop() {
        let idx = idx_u32 as usize;
        if ordered[idx] || weight[idx] != w {
            continue;
        }
        ordered[idx] = true;
        order.push(graph.vertex(idx));
        for &n_u32 in graph.neighbor_indices(idx) {
            let ni = n_u32 as usize;
            if !ordered[ni] {
                weight[ni] += 1;
                heap.push((weight[ni], Reverse(graph.vertex(ni)), n_u32));
            }
        }
    }
    order
}

/// Result of greedy coloring for one register bank.
pub struct ColoringResult<R> {
    pub colors: BTreeMap<PseudoId, R>,
    pub spilled: Vec<PseudoId>,
}

/// Optional soft move-saving preferences for [`greedy_color`].
#[derive(Clone, Copy)]
pub struct ColorHints<'a, R> {
    /// Partner hints (`Copy` / dying `src[0]` / tied asm): reuse a
    /// non-interfering partner's already-chosen register when legal.
    pub partners: Option<&'a HashMap<PseudoId, Vec<PseudoId>>>,
    /// Per-vertex single preferred register tried ahead of `partners` (e.g.
    /// x86 inline-asm fixed single-register pins).
    pub pins: Option<&'a BTreeMap<PseudoId, R>>,
}

impl<'a, R> ColorHints<'a, R> {
    pub const fn none() -> Self {
        Self {
            partners: None,
            pins: None,
        }
    }
}

/// Greedy color pseudos in `order` using registers from `palette`.
///
/// * `pre_colored` — forced color assignments (e.g. ABI-pinned args).
/// * `forbidden` — per-vertex sets of colors that MUST NOT be assigned.
/// * `hints` — optional pin and partner coalescing preferences.
/// * `preferred_palette` — fallback palette order (e.g. callee-saved first for
///   in-loop values).
///
/// Vertices that cannot be colored land in `spilled`.
pub fn greedy_color<R, PrefFn>(
    graph: &InterferenceGraph,
    order: &[PseudoId],
    palette: &[R],
    pre_colored: &BTreeMap<PseudoId, R>,
    forbidden: &BTreeMap<PseudoId, std::collections::BTreeSet<R>>,
    hints: ColorHints<'_, R>,
    preferred_palette: PrefFn,
) -> ColoringResult<R>
where
    R: Copy + Eq + Ord + Hash,
    PrefFn: Fn(PseudoId) -> Option<Vec<R>>,
{
    let coalesce_hints = hints.partners;
    let pin_preference = hints.pins;
    assert!(
        palette.len() <= 64,
        "register bank palette exceeds 64-bit mask capacity"
    );
    // Map every register (palette + any non-palette pre-colored arg regs) to a
    // dense bit index `0..64` so neighbor conflicts and forbidden checks are
    // single u64 bitmask operations.
    let mut reg_to_bit: HashMap<R, u32> = HashMap::with_capacity(palette.len() + 8);
    for (i, &r) in palette.iter().enumerate() {
        reg_to_bit.insert(r, i as u32);
    }
    let mut next_extra = palette.len() as u32;
    for &r in pre_colored.values() {
        reg_to_bit.entry(r).or_insert_with(|| {
            let b = next_extra;
            next_extra += 1;
            b
        });
    }
    assert!(
        next_extra <= 64,
        "register bank bitmask exceeds 64 registers"
    );

    let n = graph.len();
    let mut colors_by_idx: Vec<Option<(R, u32)>> = vec![None; n];
    let mut forbid_mask: Vec<u64> = vec![0u64; n];
    for (p, regs) in forbidden {
        if let Some(vi) = graph.index_of(*p) {
            let mut m = 0u64;
            for r in regs {
                if let Some(&b) = reg_to_bit.get(r) {
                    m |= 1u64 << b;
                }
            }
            forbid_mask[vi] = m;
        }
    }

    for (&v, &r) in pre_colored {
        assert!(
            !forbidden.get(&v).is_some_and(|f| f.contains(&r)),
            "internal compiler error: pre-colored vertex {v:?} cannot hold a forbidden register"
        );
        if let Some(vi) = graph.index_of(v) {
            colors_by_idx[vi] = Some((r, reg_to_bit[&r]));
        }
    }

    let mut spilled: Vec<PseudoId> = Vec::new();
    for &v in order {
        let Some(vi) = graph.index_of(v) else {
            continue;
        };
        if colors_by_idx[vi].is_some() {
            continue;
        }
        let mut blocked = forbid_mask[vi];
        for &ni in graph.neighbor_indices(vi) {
            if let Some((_, b)) = colors_by_idx[ni as usize] {
                blocked |= 1u64 << b;
            }
        }

        // 1. Fixed inline-asm pin preference (highest move-saving priority).
        let mut pick: Option<(R, u32)> = pin_preference
            .and_then(|pins| pins.get(&v).copied())
            .and_then(|r| {
                let &b = reg_to_bit.get(&r)?;
                ((b as usize) < palette.len() && (blocked & (1u64 << b)) == 0).then_some((r, b))
            });

        // 2. Coalescing / dying-source partner preference.
        if pick.is_none() {
            if let Some(partners) = coalesce_hints.and_then(|h| h.get(&v)) {
                for &partner in partners {
                    if let Some(pi) = graph.index_of(partner) {
                        if let Some((r, b)) = colors_by_idx[pi] {
                            if (b as usize) < palette.len() && (blocked & (1u64 << b)) == 0 {
                                pick = Some((r, b));
                                break;
                            }
                        }
                    }
                }
            }
        }

        // 3. Preferred palette subset, then full palette.
        if pick.is_none() {
            if let Some(pref) = preferred_palette(v) {
                for r in pref {
                    if let Some(&b) = reg_to_bit.get(&r) {
                        if (b as usize) < palette.len() && (blocked & (1u64 << b)) == 0 {
                            pick = Some((r, b));
                            break;
                        }
                    }
                }
            }
        }
        if pick.is_none() {
            for (i, &r) in palette.iter().enumerate() {
                if (blocked & (1u64 << i)) == 0 {
                    pick = Some((r, i as u32));
                    break;
                }
            }
        }

        if let Some(chosen) = pick {
            colors_by_idx[vi] = Some(chosen);
        } else {
            spilled.push(v);
        }
    }

    let mut colors: BTreeMap<PseudoId, R> = pre_colored.clone();
    for (vi, slot) in colors_by_idx.into_iter().enumerate() {
        if let Some((r, _)) = slot {
            colors.insert(graph.vertex(vi), r);
        }
    }
    ColoringResult { colors, spilled }
}

/// For each pseudo, the sorted positions at which it is used (read).
pub fn compute_use_positions(func: &Function) -> BTreeMap<PseudoId, Vec<usize>> {
    let mut uses: BTreeMap<PseudoId, Vec<usize>> = BTreeMap::new();
    let mut pos = 0usize;
    for block in &func.blocks {
        for insn in &block.insns {
            DefsUses::visit(insn, |u, is_def| {
                if !is_def {
                    uses.entry(u).or_default().push(pos);
                }
            });
            pos += 1;
        }
    }
    uses
}

/// Distance from position `p` to the next use of `pseudo`, or
/// `usize::MAX` if there is no remaining use.
pub fn next_use_distance(
    uses: &BTreeMap<PseudoId, Vec<usize>>,
    pseudo: PseudoId,
    p: usize,
) -> usize {
    let Some(positions) = uses.get(&pseudo) else {
        return usize::MAX;
    };
    let idx = positions.partition_point(|&q| q <= p);
    if idx < positions.len() {
        positions[idx] - p
    } else {
        usize::MAX
    }
}

/// Natural-loop nesting depth for every block in `func` (0 outside loops,
/// 1 inside one loop, 2 inside a doubly nested loop, etc.).
///
/// Uses Lengauer-Tarjan dominators to find back-edges `b -> h` (`h` dominates
/// `b`), groups back-edges sharing the same header so multiple `continue`
/// latches do not double-count a single loop, and walks backward to `h`.
pub fn compute_block_loop_depths(func: &Function) -> Vec<u32> {
    let n = func.blocks.len();
    let mut depths = vec![0u32; n];
    if n == 0 {
        return depths;
    }
    let owned_dom;
    let dom = match func.cached_domtree() {
        Some(d) => d,
        None => {
            owned_dom = crate::ir::dominate::domtree_build(func);
            &owned_dom
        }
    };

    let mut latches_by_header: BTreeMap<usize, Vec<usize>> = BTreeMap::new();
    for (b_idx, block) in func.blocks.iter().enumerate() {
        for &child_id in &block.children {
            if dom.dominates(child_id, block.id) {
                if let Some(h_idx) = func.block_index(child_id) {
                    latches_by_header.entry(h_idx).or_default().push(b_idx);
                }
            }
        }
    }

    let mut in_loop = vec![false; n];
    let mut work = Vec::new();
    for (h_idx, latches) in latches_by_header {
        in_loop.fill(false);
        work.clear();
        in_loop[h_idx] = true;
        depths[h_idx] += 1;
        for latch in latches {
            if !in_loop[latch] {
                in_loop[latch] = true;
                depths[latch] += 1;
                work.push(latch);
            }
        }
        while let Some(cur) = work.pop() {
            for &parent_id in &func.blocks[cur].parents {
                if let Some(p_idx) = func.block_index(parent_id) {
                    if !in_loop[p_idx] {
                        in_loop[p_idx] = true;
                        depths[p_idx] += 1;
                        work.push(p_idx);
                    }
                }
            }
        }
    }
    depths
}

/// Loop-depth weighted spill cost for every pseudo in `func`: each def or use
/// in a block at loop depth `d` contributes `10^min(d, 5)` (saturating).
///
/// A cold value defined before a loop and read once after it has cost ~2,
/// while a loop induction variable read/written inside a depth-1 loop has
/// cost 20–50+, so loop variables beat cold values during eviction (RA-6).
pub fn compute_spill_costs(func: &Function) -> HashMap<PseudoId, u64> {
    let depths = compute_block_loop_depths(func);
    let mut costs: HashMap<PseudoId, u64> = HashMap::new();
    for (b_idx, block) in func.blocks.iter().enumerate() {
        let weight = 10u64.pow(depths[b_idx].min(5));
        for insn in &block.insns {
            DefsUses::visit(insn, |p, _is_def| {
                costs
                    .entry(p)
                    .and_modify(|c| *c = c.saturating_add(weight))
                    .or_insert(weight);
            });
        }
    }
    costs
}

/// Context for [`evict_for_spilled`].
pub struct EvictionContext<'a, R> {
    pub func: &'a Function,
    pub graph: &'a InterferenceGraph,
    pub intervals: &'a [LiveInterval],
    pub allocatable: &'a [R],
    pub pre_colored: &'a BTreeMap<PseudoId, R>,
    pub forbidden: &'a BTreeMap<PseudoId, std::collections::BTreeSet<R>>,
    pub asm_ops: &'a std::collections::BTreeSet<PseudoId>,
}

/// Spill-cost-guided eviction pass shared by both GP register allocators
/// (RA-6, RA-8).
///
/// Processes spilled pseudos from hottest to coldest by loop-depth weighted
/// spill cost. For each spilled pseudo, evaluates every non-forbidden color in
/// `allocatable`:
/// - If no neighbor holds that color (for example, freed by an earlier
///   eviction), assigns it immediately.
/// - Otherwise, if every neighbor holding that color is evictable (neither
///   ABI-precolored nor an inline-asm register operand) and their combined
///   spill cost is strictly lower than the spilled pseudo's cost — or a single
///   neighbor ties on cost with a strictly farther `next_use_distance` —
///   evicts them and gives the register to the hotter pseudo.
pub fn evict_for_spilled<R: Copy + Eq + Ord>(
    ctx: &EvictionContext<'_, R>,
    result: ColoringResult<R>,
) -> (BTreeMap<PseudoId, R>, std::collections::BTreeSet<PseudoId>) {
    let mut colors = result.colors;
    let mut final_spilled: std::collections::BTreeSet<PseudoId> = std::collections::BTreeSet::new();
    if result.spilled.is_empty() {
        return (colors, final_spilled);
    }

    let by_pseudo = intervals_by_pseudo(ctx.intervals);
    let uses = compute_use_positions(ctx.func);
    let spill_costs = compute_spill_costs(ctx.func);
    let color_to_slot: BTreeMap<R, usize> = ctx
        .allocatable
        .iter()
        .enumerate()
        .map(|(i, &r)| (r, i))
        .collect();
    let empty_forbid = std::collections::BTreeSet::new();

    // Process hottest spilled pseudos first so inner-loop values get first
    // claim on cold victims.
    let mut pending = result.spilled;
    pending.sort_by(|&a, &b| {
        let ca = spill_costs.get(&a).copied().unwrap_or(0);
        let cb = spill_costs.get(&b).copied().unwrap_or(0);
        cb.cmp(&ca).then_with(|| a.0.cmp(&b.0))
    });

    let mut holders: Vec<Vec<PseudoId>> = vec![Vec::new(); ctx.allocatable.len()];
    for spilled in pending {
        if colors.contains_key(&spilled) {
            continue;
        }
        let Some(interval) = by_pseudo.get(&spilled).copied() else {
            final_spilled.insert(spilled);
            continue;
        };
        let forbid = ctx.forbidden.get(&spilled).unwrap_or(&empty_forbid);
        let spilled_cost = spill_costs.get(&spilled).copied().unwrap_or(0);
        let spilled_next = next_use_distance(&uses, spilled, interval.start);

        for h in &mut holders {
            h.clear();
        }
        for n in ctx.graph.neighbors(spilled) {
            if let Some(&c) = colors.get(&n) {
                if let Some(&slot) = color_to_slot.get(&c) {
                    holders[slot].push(n);
                }
            }
        }

        // Best candidate: `(slot_index, victim_cost, min_victim_next_use)`.
        let mut best: Option<(usize, u64, usize)> = None;
        for (slot, &color) in ctx.allocatable.iter().enumerate() {
            if forbid.contains(&color) {
                continue;
            }
            let victims = &holders[slot];
            if victims.is_empty() {
                best = Some((slot, 0, usize::MAX));
                break;
            }
            if victims
                .iter()
                .any(|v| ctx.pre_colored.contains_key(v) || ctx.asm_ops.contains(v))
            {
                continue;
            }
            let victim_cost: u64 = victims
                .iter()
                .map(|v| spill_costs.get(v).copied().unwrap_or(0))
                .fold(0u64, u64::saturating_add);
            let min_next = victims
                .iter()
                .map(|&v| next_use_distance(&uses, v, interval.start))
                .min()
                .unwrap_or(0);
            let worthwhile = victim_cost < spilled_cost
                || (victims.len() == 1 && victim_cost == spilled_cost && min_next > spilled_next);
            if !worthwhile {
                continue;
            }
            let better = match best {
                None => true,
                Some((_, best_cost, best_next)) => {
                    victim_cost < best_cost || (victim_cost == best_cost && min_next > best_next)
                }
            };
            if better {
                best = Some((slot, victim_cost, min_next));
            }
        }

        if let Some((slot, _, _)) = best {
            let color = ctx.allocatable[slot];
            for &victim in &holders[slot] {
                colors.remove(&victim);
                final_spilled.insert(victim);
            }
            colors.insert(spilled, color);
        } else {
            final_spilled.insert(spilled);
        }
    }

    (colors, final_spilled)
}

/// A function's incoming-argument pseudos, indexed for the allocators.
///
/// Built once per function: it indexes the pseudos by `Arg(n)` for O(1)
/// lookup and detects the hidden sret pointer. How each argument is *passed*
/// is the backend's own layout -- on aarch64 `param_layout`, the one rule
/// `va_start` reads as well.
pub struct AbiLowering {
    /// PseudoId for each `Arg(n)`. `n` indexes the vector; absent
    /// positions are `None`. Vector length covers `0..=max_arg_index`.
    pub arg_pseudos: Vec<Option<PseudoId>>,
    /// Hidden sret pointer pseudo (named `__sret` with kind `Arg(0)`).
    /// When present, normal `Arg(k)` parameters shift by 1, so the
    /// `i`-th `func.params` entry maps to `Arg(i + 1)`.
    pub sret_pseudo: Option<PseudoId>,
    /// 1 when an sret pseudo is present, 0 otherwise — added to the
    /// param index to find the matching `Arg(n)`.
    pub arg_idx_offset: u32,
}

impl AbiLowering {
    /// Build an `AbiLowering` for `func`.
    pub fn new(func: &Function) -> Self {
        // Detect the hidden return pointer for large struct returns.
        // The linearizer emits it as `Arg(0)` with the literal name
        // `__sret`, shifting all normal-parameter `Arg(n)` indices by 1.
        let sret_pseudo = func.sret_arg();
        let arg_idx_offset: u32 = if sret_pseudo.is_some() { 1 } else { 0 };

        // Index pseudos by Arg(n): O(P) once, O(1) per argument.
        let max_arg = func
            .pseudos
            .iter()
            .filter_map(|p| {
                if let PseudoKind::Arg(n) = p.kind {
                    Some(n as usize)
                } else {
                    None
                }
            })
            .max()
            .map(|n| n + 1)
            .unwrap_or(0);
        let mut arg_pseudos: Vec<Option<PseudoId>> = vec![None; max_arg];
        for p in &func.pseudos {
            if let PseudoKind::Arg(n) = p.kind {
                arg_pseudos[n as usize] = Some(p.id);
            }
        }

        Self {
            arg_pseudos,
            sret_pseudo,
            arg_idx_offset,
        }
    }

    /// The declared type of the parameter an `Arg(arg)` pseudo carries, or
    /// `None` for the hidden sret pointer, which is no declared parameter.
    pub fn param_type(&self, func: &Function, arg: u32) -> Option<TypeId> {
        crate::ir::ArgTypes::new(self.sret_pseudo, &func.params).of(arg)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::units::Bits;

    /// Each operand of a 128-bit instruction is judged by its own type: a
    /// call's arguments by the parameters, whatever the call returns; a
    /// memory access's address and a select's condition never.
    #[test]
    fn int128_operands_are_judged_by_their_own_type() {
        let types = TypeTable::new(&crate::target::Target::host());
        let p = PseudoId;
        let (u128_t, q_t, long_t) = (types.uint128_id, types.float128_id, types.long_id);
        let b128 = Bits::new(128);
        let call = |ret, args: Vec<TypeId>| {
            let srcs = (1..=args.len() as u32).map(p).collect();
            Instruction::call(Some(p(0)), "f", srcs, args, ret, b128)
        };

        // A call returning `__int128`: its binary128 and `long` arguments
        // are not 128-bit integers, its `__int128` one is.
        let c = call(u128_t, vec![q_t, long_t, u128_t]);
        assert_eq!(int128_operands(&c, &types), vec![p(0), p(3)]);
        // A call returning something else still passes `__int128`s.
        let c = call(q_t, vec![u128_t, q_t]);
        assert_eq!(int128_operands(&c, &types), vec![p(1)]);

        let load = Instruction::load(p(0), p(1), 0, u128_t, b128);
        assert_eq!(int128_operands(&load, &types), vec![p(0)]);
        let store = Instruction::store(p(0), p(1), 0, u128_t, b128);
        assert_eq!(int128_operands(&store, &types), vec![p(0)]);
        let sel = Instruction::select(p(0), p(1), p(2), p(3), u128_t, b128);
        assert_eq!(int128_operands(&sel, &types), vec![p(0), p(2), p(3)]);
        // Not a 128-bit integer at all.
        let fload = Instruction::load(p(0), p(1), 0, q_t, b128);
        assert!(int128_operands(&fload, &types).is_empty());
    }

    /// The asm register operands are the ones the template needs in a
    /// register of their own: `"r"`, and a `"0"` tied to one. An operand
    /// pinned to its register -- `"=a"`, `"D"`, the `"0"` tied to `"=a"` --
    /// is moved there wherever it lives, and is left out.
    #[test]
    fn asm_register_operands_leave_out_the_pinned_ones() {
        use crate::ir::{AsmConstraint, AsmData, BasicBlock, Pseudo};
        use crate::target::Arch;
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.int_id);
        for id in 0..6 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.next_pseudo = 6;
        let op = |p: u32, c: &str, tied: Option<usize>| AsmConstraint {
            matching_output: tied,
            ..AsmConstraint::new(PseudoId(p), c, Arch::X86_64, Bits::new(64))
        };
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(AsmData {
            template: String::new(),
            outputs: vec![op(0, "=a", None), op(1, "=r", None)],
            inputs: vec![
                op(0, "0", Some(0)),
                op(1, "1", Some(1)),
                op(2, "D", None),
                op(3, "r", None),
            ],
            clobbers: Vec::new(),
            goto_labels: Vec::new(),
        }));
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(asm);
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        let got: Vec<u32> = asm_register_operands(&f).iter().map(|p| p.0).collect();
        assert_eq!(got, [1, 3]);
    }

    /// One block: `a` used and ended, then `b` used and ended, a parameter's
    /// local `p` read at the end, and a `setjmp` when `returns_twice`.
    fn two_scopes(returns_twice: bool) -> Function {
        use crate::ir::{BasicBlock, Pseudo};
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.int_id);
        f.add_param("p", types.int_id);
        for (id, name) in [(0, "a.0"), (1, "b.1"), (2, "p")] {
            f.add_pseudo(Pseudo::sym(PseudoId(id), name.into()));
            f.add_local(name, PseudoId(id), types.long_id, None, None);
        }
        for id in 3..7 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.next_pseudo = 8;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        if returns_twice {
            bb.add_insn(Instruction::new(Opcode::Setjmp));
        }
        bb.add_insn(Instruction::load(
            PseudoId(3),
            PseudoId(0),
            0,
            types.long_id,
            Bits::new(64),
        ));
        bb.add_insn(Instruction::lifetime_end(PseudoId(0)));
        bb.add_insn(Instruction::load(
            PseudoId(4),
            PseudoId(1),
            0,
            types.long_id,
            Bits::new(64),
        ));
        bb.add_insn(Instruction::lifetime_end(PseudoId(1)));
        bb.add_insn(Instruction::load(
            PseudoId(5),
            PseudoId(2),
            0,
            types.int_id,
            Bits::new(32),
        ));
        bb.add_insn(Instruction::ret(Some(PseudoId(5))));
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        f
    }

    fn lifetime_of(f: &Function, p: u32) -> (usize, usize) {
        let r = compute_live_intervals(f, |_| None::<(Vec<()>, Vec<PseudoId>)>);
        let i = r
            .intervals
            .iter()
            .find(|i| i.pseudo == PseudoId(p))
            .unwrap();
        (i.start, i.end)
    }

    /// A local's interval is its lifetime: from its first mention to its
    /// `LifetimeEnd`, so two locals whose lifetimes do not overlap can share
    /// a slot -- and a parameter's local, which the prologue writes, is live
    /// from entry.
    #[test]
    fn a_local_is_live_from_its_first_mention_to_its_end() {
        let f = two_scopes(false);
        let (a, b, p) = (lifetime_of(&f, 0), lifetime_of(&f, 1), lifetime_of(&f, 2));
        assert_eq!(a, (1, 2), "a");
        assert_eq!(b, (3, 4), "b");
        assert!(a.1 < b.0, "disjoint: {a:?} {b:?}");
        assert_eq!(p.0, 0, "a parameter's local from entry: {p:?}");
    }

    /// `%3 = load p; %4 = setjmp; cbr %4, .L1, .L2; .L1: ret %3;
    /// .L2: %5 = load p; ret %5` -- `%3` is last read in `.L1`, laid out
    /// before `.L2`, which is where the `longjmp` comes from. Its interval
    /// reaches the end of the function, or `.L2` could take its slot and the
    /// second return read `%5`. `%5`, defined after the setjmp, and the
    /// setjmp's own result are not stretched. `setjmp` is `twice`, a
    /// `__builtin_setjmp` or a call of a function that returns twice.
    fn value_across_setjmp(mut twice: Instruction) -> Function {
        use crate::ir::{BasicBlock, Pseudo};
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.int_id);
        f.add_param("p", types.int_id);
        f.add_pseudo(Pseudo::sym(PseudoId(2), "p".into()));
        f.add_local("p", PseudoId(2), types.int_id, None, None);
        for id in 3..6 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.next_pseudo = 6;
        let (b0, b1, b2) = (BasicBlockId(0), BasicBlockId(1), BasicBlockId(2));
        let mut entry = BasicBlock::new(b0);
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::load(
            PseudoId(3),
            PseudoId(2),
            0,
            types.int_id,
            Bits::new(32),
        ));
        twice.set_target(Some(PseudoId(4)));
        entry.add_insn(twice.with_type_and_size(types.int_id, Bits::new(32)));
        entry.add_insn(Instruction::cbr(PseudoId(4), b1, b2));
        entry.children = (vec![b1, b2]).into();
        let mut resumed = BasicBlock::new(b1);
        resumed.add_insn(Instruction::ret(Some(PseudoId(3))));
        resumed.parents = (vec![b0]).into();
        let mut direct = BasicBlock::new(b2);
        direct.add_insn(Instruction::load(
            PseudoId(5),
            PseudoId(2),
            0,
            types.int_id,
            Bits::new(32),
        ));
        direct.add_insn(Instruction::ret(Some(PseudoId(5))));
        direct.parents = (vec![b0]).into();
        for b in [entry, resumed, direct] {
            f.add_block(b);
        }
        f.entry = b0;
        f
    }

    #[test]
    fn a_value_live_across_setjmp_spans_to_the_end() {
        let types = TypeTable::new(&crate::target::Target::host());
        let mut call = Instruction::call(None, "rt", vec![], vec![], types.int_id, Bits::new(32));
        call.extra_mut().returns_twice_call = true;
        for twice in [Instruction::new(Opcode::Setjmp), call] {
            let kind = twice.op;
            assert!(twice.returns_twice());
            let f = value_across_setjmp(twice);
            let last = 6;
            assert_eq!(
                lifetime_of(&f, 3),
                (1, last),
                "{kind:?}: the value read on return"
            );
            assert_eq!(
                lifetime_of(&f, 4).0,
                2,
                "{kind:?}: the result starts at the setjmp"
            );
            assert!(
                lifetime_of(&f, 4).1 < last,
                "{kind:?}: the result is not stretched"
            );
            assert_eq!(
                lifetime_of(&f, 5),
                (5, 6),
                "{kind:?}: a value after the setjmp"
            );
        }
    }

    /// `.L0: br .L2; .L1: %5 = 1; ret %5; .L2: %3 = load p; %4 = setjmp;
    /// cbr %4, .L3, .L1; .L3: ret %3` -- the path from the setjmp's first
    /// return runs through `.L1`, laid out before the setjmp. `%3`, read on
    /// the second return, spans `.L1` too, or `%5` could take its slot.
    #[test]
    fn a_value_across_setjmp_spans_what_it_reaches_laid_out_before_it() {
        use crate::ir::{BasicBlock, Pseudo};
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.int_id);
        f.add_param("p", types.int_id);
        f.add_pseudo(Pseudo::sym(PseudoId(2), "p".into()));
        f.add_local("p", PseudoId(2), types.int_id, None, None);
        for id in 3..6 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.add_pseudo(Pseudo::val(PseudoId(6), 1));
        f.next_pseudo = 7;
        let [b0, b1, b2, b3] = [0, 1, 2, 3].map(BasicBlockId);
        let mut entry = BasicBlock::new(b0);
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::br(b2));
        entry.children = (vec![b2]).into();
        let mut first = BasicBlock::new(b1);
        first.add_insn(Instruction::unop(
            Opcode::Copy,
            PseudoId(5),
            PseudoId(6),
            types.int_id,
            Bits::new(32),
        ));
        first.add_insn(Instruction::ret(Some(PseudoId(5))));
        first.parents = (vec![b2]).into();
        let mut set = BasicBlock::new(b2);
        set.add_insn(Instruction::load(
            PseudoId(3),
            PseudoId(2),
            0,
            types.int_id,
            Bits::new(32),
        ));
        let mut setjmp = Instruction::new(Opcode::Setjmp);
        setjmp.set_target(Some(PseudoId(4)));
        set.add_insn(setjmp.with_type_and_size(types.int_id, Bits::new(32)));
        set.add_insn(Instruction::cbr(PseudoId(4), b3, b1));
        set.parents = (vec![b0]).into();
        set.children = (vec![b3, b1]).into();
        let mut second = BasicBlock::new(b3);
        second.add_insn(Instruction::ret(Some(PseudoId(3))));
        second.parents = (vec![b2]).into();
        for b in [entry, first, set, second] {
            f.add_block(b);
        }
        f.entry = b0;
        // .L1 is positions 2-3, the load 4, the setjmp 5.
        let (start, end) = lifetime_of(&f, 3);
        assert!(start <= 2, "{start}..{end} misses .L1");
        assert_eq!(end, 7);
        let (start5, end5) = lifetime_of(&f, 5);
        assert!(start <= start5 && end5 <= end, "%5 {start5}..{end5}");
    }

    #[test]
    fn large_local_sets_share_only_disjoint_lifetimes() {
        let types = TypeTable::new(&crate::target::Target::host());
        for nonlocal in [false, true] {
            let mut f = two_scopes(nonlocal);
            for i in 8..2060 {
                let name = format!("unused{i}");
                f.add_pseudo(crate::ir::Pseudo::sym(PseudoId(i), name.clone()));
                f.add_local(&name, PseudoId(i), types.int_id, None, None);
            }
            f.next_pseudo = 2060;
            let r = compute_live_intervals(&f, |_| None::<(Vec<()>, Vec<PseudoId>)>);
            let mut next = 0;
            let slots = place_locals(
                &f,
                &types,
                Default::default(),
                &r.intervals,
                LocalSet::All,
                |n, _| {
                    next += n;
                    next
                },
            );
            assert_eq!(slots[0].1 == slots[1].1, !nonlocal);
            assert_ne!(slots[0].1, slots[2].1);
            assert_ne!(slots[1].1, slots[2].1);
        }
    }

    /// Where `setjmp` can bring control back unseen, every local spans the
    /// whole function and nothing shares a slot.
    #[test]
    fn under_setjmp_every_local_spans_the_function() {
        let f = two_scopes(true);
        let (a, b) = (lifetime_of(&f, 0), lifetime_of(&f, 1));
        assert_eq!(a, b);
        assert_eq!(a.0, 0);
    }

    /// With a hidden sret pointer, `Arg(0)` is that pointer and each declared
    /// parameter is one `Arg` further along; without one, `Arg(n)` is
    /// `params[n]`. Indexing `params` by the `Arg` number took the next
    /// parameter's type -- a `double _Complex` parameter of a function
    /// returning a large struct was not recognised as complex and lost its
    /// imaginary half.
    #[test]
    fn param_type_skips_the_hidden_return_pointer() {
        use crate::ir::Pseudo;
        let types = TypeTable::new(&crate::target::Target::host());
        let params = [types.int_id, types.double_id];
        for sret in [false, true] {
            let mut func = Function::new("f", types.void_id);
            let offset = u32::from(sret);
            if sret {
                func.add_pseudo(Pseudo::arg(PseudoId(0), 0).with_name("__sret"));
                func.sret = Some(PseudoId(0));
            }
            for (i, typ) in params.iter().enumerate() {
                func.add_param(format!("p{i}"), *typ);
                let n = i as u32 + offset;
                func.add_pseudo(Pseudo::arg(PseudoId(n), n));
            }
            let lowering = AbiLowering::new(&func);
            if sret {
                assert_eq!(lowering.param_type(&func, 0), None, "the sret pointer");
            }
            for (i, typ) in params.iter().enumerate() {
                assert_eq!(
                    lowering.param_type(&func, i as u32 + offset),
                    Some(*typ),
                    "parameter {i}, sret {sret}"
                );
            }
            assert_eq!(lowering.param_type(&func, 2 + offset), None);
        }
    }

    /// A slot's size is rounded up to its alignment inside the check, and the
    /// frame's final rounding is reserved: the largest admitted locals area
    /// leaves room for both, and one byte more is refused rather than wrapped.
    #[test]
    fn test_grow_frame_reserves_what_follows() {
        let pos = crate::diag::Position::default();
        let limit = TypeTable::MAX_FRAME_BYTES - 2 * 16;
        let mut offset = 0;
        assert_eq!(grow_frame(&mut offset, limit, 8, 16, pos), limit);

        // A frame past four gigabytes is admitted whole: the bound is C's.
        let mut offset = 16;
        assert_eq!(
            grow_frame(&mut offset, 1 << 40, 16, 16, pos),
            (1 << 40) + 16
        );

        // An `_Alignas(16)` object whose size is not a multiple of 16 takes
        // the rounded size.
        let mut offset = 0;
        assert_eq!(grow_frame(&mut offset, 24, 16, 16, pos), 32);

        // Past the limit: refused, and the offset does not wrap.
        let mut offset = limit;
        let after = grow_frame(&mut offset, 16, 8, 16, pos);
        assert!(after > 0, "offset wrapped to {after}");

        // Two objects each inside the bound, whose sum is past `i64`.
        let mut offset = 1 << 62;
        let after = grow_frame(&mut offset, i64::MAX, 8, 16, pos);
        assert!(after > 0, "offset wrapped to {after}");
    }

    /// The frame bound is the object bound less the prologue's headroom, on
    /// every target: a constant, because the frame arithmetic has no table
    /// to ask.
    #[test]
    fn test_frame_bound_is_the_object_bound() {
        use crate::target::{Arch, Os, Target};
        for arch in [Arch::X86_64, Arch::Aarch64] {
            for os in [Os::Linux, Os::MacOS] {
                let types = TypeTable::new(&Target::new(arch, os));
                let objects = types.max_object_bytes().to_i64();
                assert_eq!(
                    TypeTable::MAX_FRAME_BYTES,
                    (objects - TypeTable::FRAME_HEADROOM_BYTES) & !15,
                    "{arch:?} {os:?}"
                );
            }
        }
    }

    #[test]
    fn sparse_interference_and_coloring_match_reference() {
        // Cross two word boundaries. Check a path, mixed edges and a clique.
        let vertices = (0..130).map(PseudoId).collect();
        for stride in [0, 11, 1] {
            let mut graph = InterferenceGraph::from_vertices(&vertices);
            let adjacent = |a: usize, b: usize| {
                a.abs_diff(b) == 1 || (a != b && (a + b).is_multiple_of(stride))
            };
            for a in 0..graph.len() {
                graph.add_edge_idx(a, a);
                for b in 0..graph.len() {
                    if adjacent(a, b) {
                        graph.add_edge_idx(a, b);
                    }
                }
            }
            if stride == 0 {
                assert_eq!(graph.words.len(), graph.len() - 1);
            }
            let order = mcs_ordering(&graph);
            let palette = [0, 1, 2, 3];
            let actual = greedy_color(
                &graph,
                &order,
                &palette,
                &BTreeMap::new(),
                &BTreeMap::new(),
                ColorHints::none(),
                |_| None,
            );
            let mut expected = BTreeMap::new();
            for p in order {
                let i = p.0 as usize;
                let mut neighbors = Vec::new();
                for j in 0..graph.len() {
                    let q = graph.vertex(j);
                    assert_eq!(graph.has_edge(p, q), adjacent(i, j));
                    if adjacent(i, j) {
                        neighbors.push(q);
                    }
                }
                assert_eq!(graph.neighbor_indices(i).len(), neighbors.len());
                if let Some(&c) = palette
                    .iter()
                    .find(|c| neighbors.iter().all(|q| expected.get(q) != Some(*c)))
                {
                    expected.insert(p, c);
                }
            }
            assert_eq!(actual.colors, expected);
            assert_eq!(actual.spilled.len(), graph.len() - expected.len());
        }
    }

    /// Maximum weight first, and the smallest id among equals: `4` is picked
    /// before `3` because ordering `2` gave it a neighbour, though `3` has the
    /// smaller id. The order is what greedy coloring depends on, so the
    /// ordered-set pick has to reproduce the scan it replaced exactly.
    #[test]
    fn test_mcs_ordering_weight_then_smallest_id() {
        let mut graph = InterferenceGraph::new();
        for v in 1..=4 {
            graph.add_vertex(PseudoId(v));
        }
        graph.add_edge(PseudoId(2), PseudoId(4));
        graph.add_edge(PseudoId(3), PseudoId(4));
        assert_eq!(
            mcs_ordering(&graph),
            [PseudoId(1), PseudoId(2), PseudoId(4), PseudoId(3)]
        );
    }

    /// RA-7: per-opcode `gp_def_may_share_src` + coalescing hints eliminate
    /// redundant register-to-register moves on `a + b + c` and `i++` loops.
    #[test]
    fn test_ra7_dying_src_and_copy_coalescing() {
        let src = "int sum3(int a, int b, int c) { return a + b + c; }\n\
                   int inc_loop(int n) { int s = 0; for (int i = 0; i < n; i++) s += i; return s; }\n";
        let asm = crate::test_compile::asm_for(
            "ra7_coalesce.c",
            src,
            &["--target=x86_64-linux-gnu", "-O2"],
        );
        let start = asm.find("\nsum3:\n").expect("sum3");
        let end = asm[start..].find("\n.size sum3,").expect("sum3 size");
        let sum3 = &asm[start..start + end];
        // `a + b + c` must not ping-pong through extra movl temporaries between adds.
        let movl_count = sum3
            .lines()
            .filter(|l| l.trim_start().starts_with("movl "))
            .count();
        assert!(
            movl_count <= 2,
            "sum3 should coalesce dying-source adds without redundant movl copies (got {movl_count}):\n{sum3}"
        );
    }

    /// `homed` colored over `f`'s own liveness, as each pseudo's slot.
    fn stack_slots(f: &Function, homed: &[(u32, SlotShape)]) -> BTreeMap<u32, usize> {
        let r = compute_live_intervals(f, |_| None::<(Vec<()>, Vec<PseudoId>)>);
        let homed: BTreeMap<PseudoId, SlotShape> =
            homed.iter().map(|&(p, s)| (PseudoId(p), s)).collect();
        let coloring = color_stack_slots(f, &r.live_out, &homed);
        for (p, &n) in &coloring.slot_of {
            assert_eq!(coloring.slots[n], homed[p], "{p} in a slot of its shape");
        }
        coloring
            .slot_of
            .into_iter()
            .map(|(p, n)| (p.0, n))
            .collect()
    }

    const EIGHT: SlotShape = SlotShape { bytes: 8, align: 8 };

    /// One block: `%2 = %0 + %0; %3 = %2 + %2; %4 = %3 + %0; %5 = %3 + %4;
    /// ret %5`, with `%0` and `%1` the arguments.
    fn straight_line() -> Function {
        use crate::ir::{BasicBlock, Pseudo};
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.long_id);
        for n in 0..2 {
            f.add_param(format!("p{n}"), types.long_id);
            f.add_pseudo(Pseudo::arg(PseudoId(n), n));
        }
        for id in 2..6 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.next_pseudo = 6;
        let add = |t: u32, a: u32, b: u32| {
            Instruction::binop(
                Opcode::Add,
                PseudoId(t),
                PseudoId(a),
                PseudoId(b),
                types.long_id,
                Bits::new(64),
            )
        };
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        bb.add_insn(add(2, 0, 0));
        bb.add_insn(add(3, 2, 2));
        bb.add_insn(add(4, 3, 0));
        bb.add_insn(add(5, 3, 4));
        bb.add_insn(Instruction::ret(Some(PseudoId(5))));
        f.add_block(bb);
        f.entry = BasicBlockId(0);
        f
    }

    /// Two values share a slot when neither is defined while the other is
    /// live, and not otherwise: `%2` dies where `%3` is defined -- which also
    /// reads it, so even there they may not share -- while `%3` is live where
    /// `%4` is defined. `%2` and `%4` never meet.
    #[test]
    fn stack_slots_are_shared_by_liveness() {
        let f = straight_line();
        let slot = stack_slots(&f, &[(2, EIGHT), (3, EIGHT), (4, EIGHT)]);
        assert_ne!(slot[&2], slot[&3], "a def and its own source");
        assert_ne!(slot[&3], slot[&4], "live together");
        assert_eq!(slot[&2], slot[&4], "never live together");
    }

    /// A slot holds one shape: an eight-byte value and a sixteen-byte one
    /// never share, live together or not.
    #[test]
    fn stack_slots_hold_one_shape() {
        let f = straight_line();
        let slot = stack_slots(&f, &[(2, EIGHT), (4, SlotShape::new(16, 16))]);
        assert_ne!(slot[&2], slot[&4]);
    }

    /// The arguments are all written at entry: two in the frame never share,
    /// though the second is never read.
    #[test]
    fn stack_slots_of_arguments_are_distinct() {
        let f = straight_line();
        let slot = stack_slots(&f, &[(0, EIGHT), (1, EIGHT)]);
        assert_ne!(slot[&0], slot[&1]);
    }

    /// `.L0: cbr %0, .L1, .L2; .L1: %3 = %0 + %0; br .L3;
    /// .L2: %4 = %0 + %0; ret %4; .L3: ret %3` -- `%3`'s positions span
    /// `.L2`, laid out between its def and its use, but it is dead there: the
    /// two share a slot, as the cases of a `switch` do.
    #[test]
    fn stack_slots_follow_liveness_not_layout() {
        use crate::ir::{BasicBlock, Pseudo};
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.long_id);
        f.add_param("p", types.long_id);
        f.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        for id in 3..5 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.next_pseudo = 5;
        let [b0, b1, b2, b3] = [0, 1, 2, 3].map(BasicBlockId);
        let add = |t: u32| {
            Instruction::binop(
                Opcode::Add,
                PseudoId(t),
                PseudoId(0),
                PseudoId(0),
                types.long_id,
                Bits::new(64),
            )
        };
        let mut entry = BasicBlock::new(b0);
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::cbr(PseudoId(0), b1, b2));
        entry.children = (vec![b1, b2]).into();
        let mut def = BasicBlock::new(b1);
        def.add_insn(add(3));
        def.add_insn(Instruction::br(b3));
        def.parents = (vec![b0]).into();
        def.children = (vec![b3]).into();
        let mut other = BasicBlock::new(b2);
        other.add_insn(add(4));
        other.add_insn(Instruction::ret(Some(PseudoId(4))));
        other.parents = (vec![b0]).into();
        let mut uses = BasicBlock::new(b3);
        uses.add_insn(Instruction::ret(Some(PseudoId(3))));
        uses.parents = (vec![b1]).into();
        for b in [entry, def, other, uses] {
            f.add_block(b);
        }
        f.entry = b0;
        let slot = stack_slots(&f, &[(3, EIGHT), (4, EIGHT)]);
        assert_eq!(slot[&3], slot[&4]);
    }

    /// `%3` is live across a setjmp and read on its second return only; `%5`
    /// is defined on the first return's path, where `%3` is dead. Liveness
    /// would let them share, and the `longjmp` from that path would then
    /// return to `%5` in `%3`'s slot: a value live across an instruction
    /// that returns twice gets a slot of its own.
    #[test]
    fn stack_slot_across_setjmp_is_its_own() {
        let types = TypeTable::new(&crate::target::Target::host());
        let mut call = Instruction::call(None, "rt", vec![], vec![], types.int_id, Bits::new(32));
        call.extra_mut().returns_twice_call = true;
        for twice in [Instruction::new(Opcode::Setjmp), call] {
            let kind = twice.op;
            let f = value_across_setjmp(twice);
            let slot = stack_slots(&f, &[(3, EIGHT), (5, EIGHT)]);
            assert_ne!(slot[&3], slot[&5], "{kind:?}");
            // Without the setjmp the two would share.
            let mut plain = f.clone();
            plain.blocks[0].insns[2] =
                Instruction::load(PseudoId(4), PseudoId(2), 0, types.int_id, Bits::new(32));
            let slot = stack_slots(&plain, &[(3, EIGHT), (5, EIGHT)]);
            assert_eq!(slot[&3], slot[&5], "{kind:?} replaced by a load");
        }
    }

    /// `.L0: cbr %0, .L1, .L2; .L1: %3 = %0 + %0; br .L3;
    /// .L2: %4 = call g(%0); %5 = %4 + %0; ret %5; .L3: ret %3` -- the call
    /// at position 4. `%3`'s positions span the call, laid out between its
    /// def and its use, but it is dead there; `%0` is an argument of the
    /// call and live after it; `%4` is the call's result.
    fn call_between() -> (Function, usize) {
        use crate::ir::{BasicBlock, Pseudo};
        let types = TypeTable::new(&crate::target::Target::host());
        let mut f = Function::new("f", types.long_id);
        f.add_param("p", types.long_id);
        f.add_pseudo(Pseudo::arg(PseudoId(0), 0));
        for id in 3..6 {
            f.add_pseudo(Pseudo::reg(PseudoId(id), id));
        }
        f.next_pseudo = 6;
        let [b0, b1, b2, b3] = [0, 1, 2, 3].map(BasicBlockId);
        let add = |t: u32, a: u32| {
            Instruction::binop(
                Opcode::Add,
                PseudoId(t),
                PseudoId(a),
                PseudoId(0),
                types.long_id,
                Bits::new(64),
            )
        };
        let mut entry = BasicBlock::new(b0);
        entry.add_insn(Instruction::new(Opcode::Entry));
        entry.add_insn(Instruction::cbr(PseudoId(0), b1, b2));
        entry.children = (vec![b1, b2]).into();
        let mut def = BasicBlock::new(b1);
        def.add_insn(add(3, 0));
        def.add_insn(Instruction::br(b3));
        def.parents = (vec![b0]).into();
        def.children = (vec![b3]).into();
        let mut call = BasicBlock::new(b2);
        call.add_insn(Instruction::call(
            Some(PseudoId(4)),
            "g",
            vec![PseudoId(0)],
            vec![types.long_id],
            types.long_id,
            Bits::new(64),
        ));
        call.add_insn(add(5, 4));
        call.add_insn(Instruction::ret(Some(PseudoId(5))));
        call.parents = (vec![b0]).into();
        let mut uses = BasicBlock::new(b3);
        uses.add_insn(Instruction::ret(Some(PseudoId(3))));
        uses.parents = (vec![b1]).into();
        for b in [entry, def, call, uses] {
            f.add_block(b);
        }
        f.entry = b0;
        (f, 4)
    }

    /// What crosses an instruction is what is live just after it and not
    /// defined there: not a value whose positions merely span it, nor its
    /// own result.
    #[test]
    fn a_crossing_is_exact_liveness() {
        let (f, call) = call_between();
        let r = compute_live_intervals(&f, |_| None::<(Vec<()>, Vec<PseudoId>)>);
        let span = r
            .intervals
            .iter()
            .find(|i| i.pseudo == PseudoId(3))
            .unwrap();
        assert!(
            span.start < call && call < span.end,
            "{span:?} spans the call"
        );
        let at = crossings(&f, &r.live_out, &[call].into());
        let c = &at[&call];
        assert_eq!(c.across, [PseudoId(0)]);
        assert_eq!(c.uses, [PseudoId(0)]);
        assert_eq!(c.defs, [PseudoId(4)]);
        let crossers: Vec<PseudoId> = c.call_crossers().collect();
        assert!(!crossers.contains(&PseudoId(3)), "dead across the call");
        assert!(!crossers.contains(&PseudoId(4)), "the call's own result");
    }

    /// A constraint point forbids its clobbers to what it touches -- what is
    /// live across it, what it reads and what it defines -- unless `exempt`
    /// excuses it, and to nothing else: not to a value whose positions merely
    /// span it. x86-64's rule excuses an operand that is not live across
    /// the point.
    #[test]
    fn a_constraint_point_clobbers_what_it_touches() {
        let (f, call) = call_between();
        let r = compute_live_intervals(&f, |_| None::<(Vec<()>, Vec<PseudoId>)>);
        let at = crossings(&f, &r.live_out, &[call].into());
        let candidates: std::collections::BTreeSet<PseudoId> =
            [0, 3, 4, 5].into_iter().map(PseudoId).collect();
        let point = |involved: Vec<PseudoId>| ConstraintPoint {
            position: call,
            clobbers: vec![7u8],
            involved_pseudos: involved,
        };
        let forbidden = |cp: ConstraintPoint<u8>| {
            constraint_clobbers(&[cp], &at, &candidates, |cp, p, across| {
                cp.operand_survives(p, across)
            })
        };
        let seven: std::collections::BTreeSet<u8> = [7].into();
        let none = forbidden(point(Vec::new()));
        assert_eq!(
            none,
            [(PseudoId(0), seven.clone()), (PseudoId(4), seven.clone())].into()
        );
        // The result is excused; the argument, live across, is not.
        let operands = forbidden(point(vec![PseudoId(4), PseudoId(0)]));
        assert_eq!(operands, [(PseudoId(0), seven)].into());
    }
}
