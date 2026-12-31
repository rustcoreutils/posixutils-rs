//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Replacing a load with a value that is already available: from an earlier
// store to the same location (store-to-load forwarding), or from an earlier
// load of it (redundant load elimination).
//
// One algorithm, because the question is one question -- *what is known to
// be in this location here?* -- and only the instruction that answers it
// differs.
//
// This is the first pass in the compiler to remove a memory operation, so
// what it declines matters more than what it does. Three rules carry that
// weight.
//
// **The dominator chain is not every path.** A definition that dominates the
// load is guaranteed to have run, but a side path that rejoins in between
// can have written the location since. `if (c) a[0] = 1; x = a[0];` forwards
// the wrong value unless every block that can be traversed between the two
// is scanned. That region is the *intersection* of what the definition's
// block reaches going forwards and what the load's block reaches going
// backwards, and it has to be both: a backward walk alone takes in blocks
// the definition never reaches, and a forward walk alone runs off down
// every path that never arrives. Neither walk passes through the
// definition's own block: a path that re-enters it runs the definition
// again, so in a loop that stores and then loads, what the latch writes
// after the load is not between the two.
//
// **The load's own block can be in that region.** When a cycle that avoids
// the definition reaches it, a clobber *after* the load runs *before* the
// next execution of it:
//
// ```c
// a[0] = 0;
// loop: x = a[0];      // the store dominates this
//       a[0] = x + 1;  // ...and this runs before the next iteration
//       goto loop;
// ```
//
// Scanning only `[0, load)` of that block misses the store entirely and the
// loop reads 0 forever. When the backward walk reaches the load's own block,
// all of it is scanned.
//
// Volatility is checked both on the instruction (`is_volatile_access`) and on
// the underlying `LocalVar` / `GlobalDef` / access type via `is_ordinary_object`.
//
// The walk is `MemOracle`, and a load is only one of the things that asks
// it: `libcall_fold` asks what a local array holds, a byte at a time, where
// `strlen` reads it.
//

use super::constfold::unambiguous_at;
use super::dominate::{domtree_build, DomTree};
use super::escape::EscapeInfo;
use super::memloc::{
    is_ordinary_object, is_same_access, may_alias, Access, AddrMap, MemLoc, ModuleInfo,
};
use super::{Function, Instruction, Opcode, PseudoId};
use crate::types::{TypeId, TypeTable};
use crate::units::Bits;
use std::cell::{OnceCell, RefCell};

/// How far up the dominator chain one load will look.
const MAX_DOM_LEVELS: usize = 64;

/// How many instructions one load will scan before giving up, so a large
/// function cannot make this quadratic.
const MAX_SCAN_INSNS: usize = 4096;

/// How many blocks one reachability walk will visit.
const MAX_REGION_BLOCKS: usize = 4096;

/// Replace loads whose value is already available. Returns whether anything
/// changed.
pub(crate) fn run(func: &mut Function, types: &TypeTable, mi: &ModuleInfo) -> bool {
    if func.blocks.is_empty() {
        return false;
    }
    let has_ordinary_load = func.blocks.iter().any(|bb| {
        bb.insns
            .iter()
            .any(|i| i.op == Opcode::Load && !i.is_volatile_access())
    });
    if !has_ordinary_load {
        return false;
    }
    func.ensure_domtree();
    let am = AddrMap::build(func);
    let oracle = MemOracle::new(func, types, mi, &am);

    // Collected under `&Function` -- resolving an address needs the pseudo
    // table -- then applied under `&mut`, as `constglobal` does.
    let mut sites: Vec<(usize, usize, Available)> = Vec::new();
    for (b, bb) in func.blocks.iter().enumerate() {
        for (i, insn) in bb.insns.iter().enumerate() {
            if insn.op != Opcode::Load {
                continue;
            }
            // Each read of a volatile object is its own observable event, so
            // the value another access left behind is no answer for this one.
            // `is_ordinary_object` declines a *named* volatile object; the
            // marker is what declines `*p` for a `volatile int *p`, where the
            // qualifier is on the access and there is no variable to ask.
            if insn.is_volatile_access() {
                continue;
            }
            if let Some(a) = oracle.value_at((b, i), &am.location_of(func, insn)) {
                sites.push((b, i, a));
            }
        }
    }

    let mut changed = false;
    for (b, i, avail) in sites {
        let insn = &func.blocks[b].insns[i];
        let (target, typ, size, pos) = (insn.target(), insn.typ(), insn.size, insn.pos);
        let Some(target) = target else { continue };
        let (op, src_size, src_typ) = match avail.narrow {
            Some(n) => (Opcode::Trunc, n.from, n.typ),
            None => (Opcode::Copy, Bits::ZERO, None),
        };
        let mut repl = Instruction::new(op)
            .with_target(target)
            .with_src(avail.value);
        repl.set_typ(typ);
        repl.size = size;
        repl.pos = pos;
        repl.set_src_size(src_size);
        repl.set_src_typ(src_typ);
        func.blocks[b].insns[i] = repl;
        changed = true;
    }
    changed
}

/// What one function's memory holds at a point in it, as far as the stores
/// and loads before that point say.
///
/// A load asks it for the pseudo already holding its bytes (`value_at`); a
/// library call that reads a local array asks it for that array's bytes one
/// at a time (`byte_at`). Both are the same walk, which is written once here:
/// up the dominator chain to the nearest instruction that answers, then over
/// every path from there to the point for anything that writes the location
/// in between. Only what counts as an answer differs.
///
/// The analyses the walk needs are built by the first question, so a pass
/// that asks none -- a function with no call worth folding -- pays nothing.
pub(crate) struct MemOracle<'a> {
    func: &'a Function,
    types: &'a TypeTable,
    mi: &'a ModuleInfo,
    am: &'a AddrMap,
    /// `None` inside when escape analysis gave up on the function: nothing
    /// in it may be forwarded.
    paths: OnceCell<Option<Paths<'a>>>,
}

/// What the walk needs to know about the function's control flow and about
/// which locals a callee can reach.
struct Paths<'a> {
    esc: EscapeInfo,
    /// What each instruction touches, by `(block, index)`, computed once:
    /// the walk asks it of every instruction between a definition and a use,
    /// for every use.
    access: Vec<Vec<Access>>,
    /// Cached [`MemLoc`] for `Load`/`Store` instructions, computed once so
    /// backward scans never re-run `AddrMap::location_of`.
    locs: Vec<Vec<Option<MemLoc>>>,
    dom: std::borrow::Cow<'a, DomTree>,
    /// Block-index adjacency lists (dense `0..blocks.len()`), avoiding
    /// `HashMap`/`HashSet` lookups and successor clones per query (OPTM-3).
    preds: Vec<Vec<usize>>,
    succs: Vec<Vec<usize>>,
    scratch: RefCell<ReachScratch>,
}

/// Reusable dense stamp buffers for [`MemOracle::no_clobber_between`].
struct ReachScratch {
    back_mark: Vec<u32>,
    fwd_mark: Vec<u32>,
    epoch: u32,
    work: Vec<usize>,
    region: Vec<usize>,
}

impl ReachScratch {
    fn new(n: usize) -> Self {
        Self {
            back_mark: vec![0; n],
            fwd_mark: vec![0; n],
            epoch: 0,
            work: Vec::new(),
            region: Vec::new(),
        }
    }

    fn next_epoch(&mut self) -> u32 {
        self.epoch = self.epoch.wrapping_add(1);
        if self.epoch == 0 {
            self.back_mark.fill(0);
            self.fwd_mark.fill(0);
            self.epoch = 1;
        }
        self.epoch
    }
}

impl<'a> MemOracle<'a> {
    pub(crate) fn new(
        func: &'a Function,
        types: &'a TypeTable,
        mi: &'a ModuleInfo,
        am: &'a AddrMap,
    ) -> Self {
        MemOracle {
            func,
            types,
            mi,
            am,
            paths: OnceCell::new(),
        }
    }

    fn paths(&self) -> Option<&Paths<'a>> {
        self.paths
            .get_or_init(|| {
                let esc = EscapeInfo::analyze(self.func, self.types);
                if esc.gave_up() {
                    return None;
                }
                let access = self
                    .func
                    .blocks
                    .iter()
                    .map(|bb| {
                        bb.insns
                            .iter()
                            .map(|insn| self.mi.access(self.am, self.func, insn))
                            .collect()
                    })
                    .collect();
                let locs = self
                    .func
                    .blocks
                    .iter()
                    .map(|bb| {
                        bb.insns
                            .iter()
                            .map(|insn| {
                                matches!(insn.op, Opcode::Load | Opcode::Store)
                                    .then(|| self.am.location_of(self.func, insn))
                            })
                            .collect()
                    })
                    .collect();
                let n = self.func.blocks.len();
                let pred_map = self.func.predecessor_map();
                let succ_map = self.func.successor_map();
                let to_indices = |map: &std::collections::HashMap<
                    super::BasicBlockId,
                    Vec<super::BasicBlockId>,
                >| {
                    let mut out = vec![Vec::new(); n];
                    for (bi, bb) in self.func.blocks.iter().enumerate() {
                        if let Some(list) = map.get(&bb.id) {
                            out[bi] = list
                                .iter()
                                .filter_map(|id| self.func.block_index(*id))
                                .collect();
                        }
                    }
                    out
                };
                let preds = to_indices(&pred_map);
                let succs = to_indices(&succ_map);
                let dom = match self.func.cached_domtree() {
                    Some(d) => std::borrow::Cow::Borrowed(d),
                    None => std::borrow::Cow::Owned(domtree_build(self.func)),
                };
                Some(Paths {
                    esc,
                    access,
                    locs,
                    dom,
                    preds,
                    succs,
                    scratch: RefCell::new(ReachScratch::new(n)),
                })
            })
            .as_ref()
    }

    // The load uses an argument directly. A store through that same
    // argument plus a constant can only touch the corresponding byte range.
    fn disjoint_field(&self, load: &Instruction, store: &Instruction) -> Option<bool> {
        let base = load.src[0];
        let addr = store.src[0];
        let mut offset = store.offset();
        if addr != base {
            // Two distinct pointer arguments cannot both access a modified
            // object through independent bases if either is restricted.
            if let (Some(a), Some(b)) = (
                self.func.arg_value_type(base, self.types),
                self.func.arg_value_type(addr, self.types),
            ) {
                use crate::types::{TypeKind, TypeModifiers};
                if self.types.kind(a) == TypeKind::Pointer
                    && self.types.kind(b) == TypeKind::Pointer
                    && (self.types.modifiers(a) | self.types.modifiers(b))
                        .contains(TypeModifiers::RESTRICT)
                {
                    return Some(true);
                }
            }
            let add = self.am.def(self.func, addr)?;
            if add.op != Opcode::Add || add.size.get() != 64 || add.src[0] != base {
                return None;
            }
            offset = offset.checked_add(i64::try_from(self.func.const_val(add.src[1])?).ok()?)?;
        }
        let width = store.size.whole_bytes()?;
        if width == 0 {
            return None;
        }
        let within = |off: i64| i32::try_from(off).is_ok();
        Some(
            within(offset)
                && within(load.offset())
                && (offset + i64::from(width) <= load.offset()
                    || load.offset() + i64::from(load.size.bytes_exact()) <= offset),
        )
    }

    /// The pseudo already holding what a load of `loc` just before `site`
    /// would read.
    fn value_at(&self, site: (usize, usize), loc: &MemLoc) -> Option<Available> {
        let paths = self.paths()?;
        // An SSA pointer parameter can identify the same bytes twice
        // without identifying the underlying object. Keep the proof local
        // and assume any intervening write can alias those bytes.
        let (b, i) = site;
        let block = &self.func.blocks[b].insns;
        let load = &block[i];
        if matches!(
            load.src
                .first()
                .and_then(|p| self.func.get_pseudo(*p))
                .map(|p| &p.kind),
            Some(super::PseudoKind::Arg(_))
        ) && load.typ().is_some_and(|t| self.types.is_integer(t))
            && matches!(load.size.get(), 8 | 16 | 32 | 64)
        {
            for j in (i.saturating_sub(64)..i).rev() {
                let d = &block[j];
                if d.is_volatile_access()
                    || d.is_memory_barrier()
                    || matches!(d.op, Opcode::Asm | Opcode::LifetimeEnd)
                {
                    break;
                }
                if matches!(d.op, Opcode::Load | Opcode::Store)
                    && d.src.first() == load.src.first()
                    && d.offset() == load.offset()
                    && d.size == load.size
                    && d.typ() == load.typ()
                {
                    if d.op == Opcode::Load {
                        return Some(Available {
                            value: d.target()?,
                            narrow: None,
                        });
                    }
                    return narrowing(self.func, self.types, self.am, *d.src.get(1)?, load.size);
                }
                if d.op == Opcode::Store && self.disjoint_field(load, d) == Some(true) {
                    continue;
                }
                if self.writes(paths, (b, j), loc) {
                    break;
                }
            }
            return None;
        }
        self.nearest(paths, site, loc, |at| self.candidate(paths, at, loc))
    }

    /// The byte `loc` -- one byte wide -- holds just before `site`, when a
    /// store of a constant left it there: a one-byte store of it, or any
    /// wider integer store that covers it, whose bytes lie in memory in the
    /// order `little_endian` says.
    ///
    /// The order is the *target's*: the host that runs this compiler may
    /// store its own integers the other way round.
    pub(crate) fn byte_at(
        &self,
        site: (usize, usize),
        loc: &MemLoc,
        little_endian: bool,
    ) -> Option<u8> {
        if loc.size != Bits::new(8) {
            return None;
        }
        let paths = self.paths()?;
        self.nearest(paths, site, loc, |at| {
            self.byte_candidate(paths, at, loc, little_endian)
        })
    }

    /// The answer the nearest instruction before `site` that answers for
    /// `loc` gives, by `classify`, when nothing on any path from it to
    /// `site` may write `loc`.
    fn nearest<T>(
        &self,
        paths: &Paths,
        (bl, il): (usize, usize),
        loc: &MemLoc,
        classify: impl Fn((usize, usize)) -> Option<Candidate<T>>,
    ) -> Option<T> {
        let func = self.func;
        if !is_ordinary_object(func, self.types, self.mi, loc) {
            return None;
        }

        // Walk up the dominator chain for the nearest definition of this
        // location, stopping at the first thing that may write it.
        let mut block = func.blocks[bl].id;
        let mut start = il;
        let mut scanned = 0usize;
        for _ in 0..MAX_DOM_LEVELS {
            let bi = func.block_index(block)?;
            for i in (0..start).rev() {
                scanned += 1;
                if scanned > MAX_SCAN_INSNS {
                    return None;
                }
                let insn = &func.blocks[bi].insns[i];
                if insn.op == Opcode::Nop {
                    continue;
                }
                match classify((bi, i)) {
                    Some(Candidate::Value(v)) => {
                        return self
                            .no_clobber_between(paths, (bi, i), (bl, il), loc)
                            .then_some(v);
                    }
                    Some(Candidate::Clobber) => return None,
                    None => {}
                }
            }
            let idom = paths.dom.idom(block)?;
            block = idom;
            start = func.blocks[func.block_index(block)?].insns.len();
        }
        None
    }

    fn candidate(
        &self,
        paths: &Paths,
        (b, i): (usize, usize),
        loc: &MemLoc,
    ) -> Option<Candidate<Available>> {
        let (func, types, am) = (self.func, self.types, self.am);
        let insn = &func.blocks[b].insns[i];
        match insn.op {
            Opcode::Store => {
                let s = paths.locs[b][i]
                    .as_ref()
                    .expect("Store location cached in Paths::locs");
                if is_same_access(s, loc, types) {
                    if let Some(v) = insn.src.get(1).copied() {
                        // A store this pass cannot forward is still a store:
                        // it has to stop the search, or the walk would run
                        // past it to an older value.
                        return Some(match narrowing(func, types, am, v, loc.size) {
                            Some(a) => Candidate::Value(a),
                            None => Candidate::Clobber,
                        });
                    }
                }
                may_alias(s, loc, self.mi).then_some(Candidate::Clobber)
            }
            Opcode::Load => {
                let s = paths.locs[b][i]
                    .as_ref()
                    .expect("Load location cached in Paths::locs");
                if is_same_access(s, loc, types) {
                    // A load's target holds exactly the bytes that were
                    // read, so this one needs no narrowing.
                    return insn.target().map(|t| {
                        Candidate::Value(Available {
                            value: t,
                            narrow: None,
                        })
                    });
                }
                None
            }
            _ if self.writes(paths, (b, i), loc) => Some(Candidate::Clobber),
            _ => None,
        }
    }

    /// `candidate` for one byte, answered as its value: a store that covers
    /// the byte answers when it stores an integer constant, and stops the
    /// search when it stores anything else.
    fn byte_candidate(
        &self,
        paths: &Paths,
        (b, i): (usize, usize),
        loc: &MemLoc,
        little_endian: bool,
    ) -> Option<Candidate<u8>> {
        let insn = &self.func.blocks[b].insns[i];
        match insn.op {
            Opcode::Store => {
                let s = paths.locs[b][i]
                    .as_ref()
                    .expect("Store location cached in Paths::locs");
                let Some(at) = byte_index(s, loc) else {
                    return may_alias(s, loc, self.mi).then_some(Candidate::Clobber);
                };
                // A floating-point constant is its bits only in its own
                // format, which is not what `const_operand` holds. And the
                // object a `volatile` store writes -- a `volatile char`
                // element, a member -- may change after it, so its bytes are
                // no fact whatever the object as a whole is.
                let typ = s.typ.unwrap_or(self.types.int_id);
                let plain = self.types.fp_format(typ).is_none()
                    && !self.types.contains_volatile(typ)
                    && !self.types.is_atomic(typ);
                let byte = insn
                    .src
                    .get(1)
                    .and_then(|&v| self.am.const_operand(v, s.size.get()))
                    .filter(|_| plain)
                    .and_then(|c| byte_of(c, s.size.whole_bytes()?, at, little_endian));
                Some(byte.map_or(Candidate::Clobber, Candidate::Value))
            }
            // A load writes nothing, and what it read is a pseudo, not a
            // byte.
            Opcode::Load => None,
            _ if self.writes(paths, (b, i), loc) => Some(Candidate::Clobber),
            _ => None,
        }
    }

    /// Could the instruction at `(b, i)` write `loc`? What `AddrMap::access`
    /// says it writes, against `loc`.
    fn writes(&self, paths: &Paths, (b, i): (usize, usize), loc: &MemLoc) -> bool {
        paths.access[b][i].may_write(loc, self.mi, &paths.esc)
    }

    /// Is every path from the definition to the load free of a write to
    /// `loc`?
    fn no_clobber_between(
        &self,
        paths: &Paths,
        (bc, ic): (usize, usize),
        (bl, il): (usize, usize),
        loc: &MemLoc,
    ) -> bool {
        let func = self.func;

        let scan = |bi: usize, from: usize, to: usize| -> bool {
            (from..to).all(|i| {
                func.blocks[bi].insns[i].op == Opcode::Nop || !self.writes(paths, (bi, i), loc)
            })
        };

        // Every way back to the definition's block runs the definition
        // again -- a block is entered only at its top -- so a path that
        // passes it is a path from a *later* definition, and the definition's
        // block bounds every walk below. In one block that leaves nothing but
        // the instructions between the two: the definition dominates the
        // load, so it comes first.
        if bc == bl {
            debug_assert!(ic < il, "a definition in the load's block precedes it");
            return scan(bl, ic + 1, il);
        }

        // Every block that can be entered on the way from the definition to
        // the load: backward-reachable from the load's block (avoiding `bc`),
        // then forward-reachable from `bc` restricted to blocks marked by the
        // backward walk. Every intermediate vertex on a `bc -> ... -> bl` path
        // avoiding `bc` is backward-reachable from `bl` avoiding `bc`, so
        // restricting the forward walk to `back_mark` computes the exact
        // intersection without ever wandering past `bl` into the rest of a
        // large function (OPTM-3).
        let load_on_cycle = {
            let mut scratch = paths.scratch.borrow_mut();
            let epoch = scratch.next_epoch();
            let ReachScratch {
                back_mark,
                fwd_mark,
                work,
                region,
                ..
            } = &mut *scratch;
            if !mark_reachable(&paths.preds, bl, bc, None, back_mark, epoch, work, None) {
                return false;
            }
            region.clear();
            if !mark_reachable(
                &paths.succs,
                bc,
                bc,
                Some((back_mark, epoch)),
                fwd_mark,
                epoch,
                work,
                Some(region),
            ) {
                return false;
            }
            fwd_mark[bl] == epoch
        };

        // A cycle through the load's block that avoids the definition puts
        // that block in the region, and then the instructions *after* the
        // load run before its next execution.
        let load_end = if load_on_cycle {
            func.blocks[bl].insns.len()
        } else {
            il
        };
        if !scan(bc, ic + 1, func.blocks[bc].insns.len()) || !scan(bl, 0, load_end) {
            return false;
        }
        let scratch = paths.scratch.borrow();
        scratch
            .region
            .iter()
            .copied()
            .filter(|&bi| bi != bl)
            .all(|bi| scan(bi, 0, func.blocks[bi].insns.len()))
    }
}

/// A value the load can be rewritten to read, and how it has to be read.
#[derive(Clone, Copy)]
struct Available {
    value: PseudoId,
    /// `None` when the pseudo already holds exactly the accessed bytes.
    narrow: Option<Narrowing>,
}

/// The width and type a forwarded value has to be truncated *from*.
#[derive(Clone, Copy)]
struct Narrowing {
    from: Bits,
    typ: Option<TypeId>,
}

enum Candidate<T> {
    /// This instruction says what the location holds.
    Value(T),
    /// This instruction may write the location, so nothing before it counts.
    Clobber,
}

/// How the value a store wrote reaches a load of the same bytes.
///
/// **A store narrows; the pseudo it stored does not.** `store.8` writes eight
/// bits of whatever the register holds, and a load of those bytes gets
/// exactly those eight -- but the value pseudo still holds the full width it
/// was computed at. Handing it over unchanged is the same mistake as "the
/// store will handle it", and it is what made `s.k = -1; mask = s.k;` come
/// back `0xFFFF` from an eight-bit bitfield.
///
/// `None` refuses the forward; otherwise the answer says how to read the
/// pseudo.
fn narrowing(
    func: &Function,
    types: &TypeTable,
    am: &AddrMap,
    v: PseudoId,
    size: Bits,
) -> Option<Available> {
    // A `Sym` pseudo names storage (e.g. a 1-register struct return
    // `__sret1_*` local whose stack slot is bounded by `LifetimeEnd`), not an
    // SSA virtual register. Forwarding it to a later load would extend a read
    // of that stack slot past `LifetimeEnd` after `LocalRegions` has released
    // the slot for reuse.
    if matches!(
        func.get_pseudo(v).map(|p| &p.kind),
        Some(super::PseudoKind::Sym(_))
    ) {
        return None;
    }
    // A constant is width-polymorphic: it materializes at whatever width its
    // reader asks for, so it needs no narrowing -- but only where it means
    // one thing at that width, which is exactly what `unambiguous_at` asks.
    if let Some(c) = func.const_val(v) {
        return unambiguous_at(c, size.get().max(1)).then_some(Available {
            value: v,
            narrow: None,
        });
    }
    let (from, typ) = am.value_width(func, types, v)?;
    Some(Available {
        value: v,
        narrow: (from > size).then_some(Narrowing { from, typ }),
    })
}

/// Which byte of the store `s` the one-byte access `b` is, counting from
/// the store's lowest address; `None` unless `s` writes all of `b`.
fn byte_index(s: &MemLoc, b: &MemLoc) -> Option<u32> {
    if s.base != b.base || s.size.whole_bytes().is_none() {
        return None;
    }
    let (start, end) = s.byte_extent()?;
    let at = b.offset?;
    (start..end).contains(&at).then(|| (at - start) as u32)
}

/// Byte `at`, counting from the lowest address, of the `width`-byte integer
/// `c` as it lies in memory; `None` for a width no integer has.
fn byte_of(c: i128, width: u32, at: u32, little_endian: bool) -> Option<u8> {
    if width == 0 || width > 16 || at >= width {
        return None;
    }
    let shift = if little_endian { at } else { width - 1 - at };
    Some((c >> (8 * shift)) as u8)
}

/// Mark every block index reachable by an edge path of length at least one
/// from `seed` without passing through `barrier`, optionally restricted to
/// blocks stamped by `restrict`. Returns `false` if the walk exceeds
/// [`MAX_REGION_BLOCKS`].
#[allow(clippy::too_many_arguments)]
fn mark_reachable(
    edges: &[Vec<usize>],
    seed: usize,
    barrier: usize,
    restrict: Option<(&[u32], u32)>,
    mark: &mut [u32],
    epoch: u32,
    work: &mut Vec<usize>,
    mut out: Option<&mut Vec<usize>>,
) -> bool {
    work.clear();
    work.extend_from_slice(&edges[seed]);
    let mut budget = MAX_REGION_BLOCKS;
    while let Some(b) = work.pop() {
        if budget == 0 {
            return false;
        }
        budget -= 1;
        if b == barrier || mark[b] == epoch {
            continue;
        }
        if let Some((rmark, repoch)) = restrict {
            if rmark[b] != repoch {
                continue;
            }
        }
        mark[b] = epoch;
        if let Some(ref mut list) = out {
            list.push(b);
        }
        work.extend_from_slice(&edges[b]);
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::memloc::{MemBase, ModuleInfo};
    use crate::ir::{
        BasicBlock, BasicBlockId, FenceScope, MemoryOrder, Module, Pseudo, PseudoKind,
    };
    use crate::target::Target;

    fn host_types() -> TypeTable {
        TypeTable::new(&Target::host())
    }

    fn module_info(types: &TypeTable) -> ModuleInfo {
        ModuleInfo::build(&Module::default(), types)
    }

    /// A function with one 32-bit local `@a.0`, addressed through
    /// `%10 = symaddr %0`, and blocks supplied by the caller.
    struct Build {
        f: Function,
        types: TypeTable,
    }

    impl Build {
        fn new() -> Build {
            let types = host_types();
            let i32t = types.int_id;
            let mut f = Function::new("f", types.void_id);
            f.add_pseudo(Pseudo::sym(PseudoId(0), "a.0".into()));
            f.add_pseudo(Pseudo::val(PseudoId(5), 7));
            f.add_pseudo(Pseudo::val(PseudoId(6), 9));
            f.add_local("a.0", PseudoId(0), i32t, None, None);
            f.next_pseudo = 60;
            Build { f, types }
        }

        fn block(&mut self, id: u32, insns: Vec<Instruction>, children: Vec<u32>) -> &mut Build {
            let mut bb = BasicBlock::new(BasicBlockId(id));
            for i in insns {
                bb.add_insn(i);
            }
            bb.children = children.into_iter().map(BasicBlockId).collect();
            self.f.blocks.push(bb);
            self
        }

        fn run(&mut self) -> bool {
            self.f.entry = self.f.blocks[0].id;
            self.f.rebuild_parents();
            let mi = module_info(&self.types);
            super::run(&mut self.f, &self.types, &mi)
        }

        /// The opcode at `(block, index)` after the pass.
        fn op(&self, b: usize, i: usize) -> Opcode {
            self.f.blocks[b].insns[i].op
        }

        /// What `byte_at` answers for byte `at` of `@a.0` just before the
        /// last instruction of block 0, in the byte order `little_endian`
        /// says.
        fn byte(&mut self, at: i64, little_endian: bool) -> Option<u8> {
            self.f.entry = self.f.blocks[0].id;
            self.f.rebuild_parents();
            let mi = module_info(&self.types);
            let am = AddrMap::build(&self.f);
            let oracle = MemOracle::new(&self.f, &self.types, &mi, &am);
            let loc = MemLoc {
                base: MemBase::Local(PseudoId(0)),
                offset: Some(at),
                size: Bits::new(8),
                typ: Some(self.types.uchar_id),
            };
            let site = (0, self.f.blocks[0].insns.len() - 1);
            oracle.byte_at(site, &loc, little_endian)
        }

        /// A constant pseudo holding `v`.
        fn konst(&mut self, v: i128) -> PseudoId {
            self.f.create_const_pseudo(v)
        }
    }

    fn ret() -> Instruction {
        Instruction::new(Opcode::Ret)
    }

    fn store8(v: PseudoId, at: i64, types: &TypeTable) -> Instruction {
        Instruction::store(v, PseudoId(10), at, types.char_id, Bits::new(8))
    }

    fn entry() -> Instruction {
        Instruction::new(Opcode::Entry)
    }

    fn br(to: u32) -> Instruction {
        let mut i = Instruction::new(Opcode::Br);
        i.set_bb_true(Some(BasicBlockId(to)));
        i
    }

    fn cbr(cond: PseudoId, t: u32, e: u32) -> Instruction {
        let mut i = Instruction::new(Opcode::Cbr).with_src(cond);
        i.set_bb_true(Some(BasicBlockId(t)));
        i.set_bb_false(Some(BasicBlockId(e)));
        i
    }

    fn call(name: &str, types: &TypeTable) -> Instruction {
        Instruction::call(None, name, vec![], vec![], types.void_id, Bits::new(0))
    }

    /// A store and a load of the same bytes in one block, with a call to an
    /// entirely unknown function in between: **the rule that closes
    /// `pure-1`**. The callee cannot write a local whose address never left
    /// the function, whatever it does.
    #[test]
    fn loadfwd_forwards_across_a_call_to_a_non_escaping_local() {
        let mut b = Build::new();
        let (i32t, c) = (b.types.int_id, call("unknown", &b.types));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                c,
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(b.run());
        assert_eq!(b.op(0, 4), Opcode::Copy);
        assert_eq!(b.f.blocks[0].insns[4].src, vec![PseudoId(5)]);
    }

    /// A signal fence emits nothing, but a handler on this thread may read
    /// or write across it, so a store is not forwarded over it.
    #[test]
    fn loadfwd_refuses_across_a_signal_fence() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let mut fence = Instruction::new(Opcode::Fence).with_memory_order(MemoryOrder::SeqCst);
        fence.extra_mut().fence_scope = FenceScope::Signal;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                fence,
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 4), Opcode::Load);
    }

    /// A block op from `src` to `dest`, `%5` bytes long.
    fn block_op(op: Opcode, dest: PseudoId, src: PseudoId, types: &TypeTable) -> Instruction {
        Instruction::new(op)
            .with_src3(dest, src, PseudoId(5))
            .with_type_and_size(types.void_ptr_id, Bits::new(64))
    }

    /// A local whose address went only to a `memcpy` -- as its source -- has
    /// not escaped, so a call cannot write it and what was stored before
    /// both is still there after them.
    #[test]
    fn loadfwd_forwards_across_a_call_a_local_a_block_op_read() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_pseudo(Pseudo::sym(PseudoId(1), "b.0".into()));
        b.f.add_local("b.0", PseudoId(1), i32t, None, None);
        let copy = block_op(Opcode::Memcpy, PseudoId(1), PseudoId(10), &b.types);
        let c = call("unknown", &b.types);
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                copy,
                c,
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(b.run());
        assert_eq!(b.op(0, 5), Opcode::Copy);
    }

    /// A block op that writes the local -- directly, or through a pointer
    /// nothing is known about -- is a clobber, whatever escape says.
    #[test]
    fn loadfwd_refuses_across_a_block_op_that_may_write_the_local() {
        for (op, dest) in [
            (Opcode::Memset, PseudoId(10)),
            (Opcode::Memcpy, PseudoId(10)),
            (Opcode::Memmove, PseudoId(10)),
            (Opcode::Memset, PseudoId(30)),
        ] {
            let mut b = Build::new();
            let i32t = b.types.int_id;
            b.f.add_pseudo(Pseudo::arg(PseudoId(30), 0));
            let write = block_op(op, dest, PseudoId(6), &b.types);
            b.block(
                0,
                vec![
                    entry(),
                    Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                    Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                    write,
                    Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                ],
                vec![],
            );
            b.run();
            assert_eq!(b.op(0, 4), Opcode::Load, "{op:?} into {dest:?}");
        }
    }

    /// The same shape on a *global*, which any externally-linked callee can
    /// name. Nothing may be forwarded across the call.
    #[test]
    fn loadfwd_refuses_across_a_call_to_a_global() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_pseudo(Pseudo::sym(PseudoId(1), "g".into()));
        let c = call("unknown", &b.types);
        b.block(
            0,
            vec![
                entry(),
                Instruction::store(PseudoId(5), PseudoId(1), 0, i32t, Bits::new(32)),
                c,
                Instruction::load(PseudoId(20), PseudoId(1), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 3), Opcode::Load);
    }

    /// **Risk 2, the back-edge clobber.** The store dominates the load, and
    /// the clobber sits *after* the load on the latch, so it runs before the
    /// load's next execution. `for(;;){ s = a[0]; a[0] = 1; }` reads 1 on
    /// every iteration but the first.
    #[test]
    fn loadfwd_refuses_a_clobber_on_the_back_edge() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                br(1),
            ],
            vec![1],
        );
        b.block(
            1,
            vec![
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                // The clobber, after the load, on the latch.
                Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                br(1),
            ],
            vec![1],
        );
        assert!(!b.run());
        assert_eq!(b.op(1, 0), Opcode::Load);
    }

    /// A store, then the load, in one loop block: every iteration stores
    /// before it loads, so the load always reads the store. A write *after*
    /// the load runs before the next load only by going round again, through
    /// the store. `for(;;){ a[0] = 7; s = a[0]; a[0] = 9; }` reads 7.
    #[test]
    fn loadfwd_forwards_within_one_loop_block() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                br(1),
            ],
            vec![1],
        );
        b.block(
            1,
            vec![
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                br(1),
            ],
            vec![1],
        );
        assert!(b.run());
        assert_eq!(b.op(1, 1), Opcode::Copy);
        assert_eq!(b.f.blocks[1].insns[1].src, vec![PseudoId(5)]);
    }

    /// The store in the loop header, the load in the body: a path round the
    /// loop re-enters the header and stores again, so neither the header
    /// above the store nor the body below the load lies between the two.
    #[test]
    fn loadfwd_forwards_from_a_loop_header_to_its_body() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                br(1),
            ],
            vec![1],
        );
        b.block(
            1,
            vec![
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                br(2),
            ],
            vec![2],
        );
        b.block(
            2,
            vec![
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                br(1),
            ],
            vec![1],
        );
        assert!(b.run());
        assert_eq!(b.op(2, 0), Opcode::Copy);
    }

    /// An *inner* loop around the load that does not pass the store: its
    /// latch's write reaches the load's next execution, so this still
    /// refuses. What the two forwards above depend on is that every way
    /// round goes back through the store.
    #[test]
    fn loadfwd_refuses_a_clobber_on_an_inner_loop_without_the_store() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_pseudo(Pseudo::val(PseudoId(7), 1));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                br(1),
            ],
            vec![1],
        );
        b.block(
            1,
            vec![
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                br(2),
            ],
            vec![2],
        );
        b.block(
            2,
            vec![
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                br(3),
            ],
            vec![3],
        );
        b.block(
            3,
            vec![
                Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                cbr(PseudoId(7), 2, 4),
            ],
            vec![2, 4],
        );
        b.block(4, vec![ret()], vec![]);
        assert!(!b.run());
        assert_eq!(b.op(2, 0), Opcode::Load);
    }

    /// **Risk 3, the dominator chain is not every path.** The store
    /// dominates the load, but one arm of the diamond writes the same bytes.
    #[test]
    fn loadfwd_refuses_a_clobber_on_one_arm_of_a_diamond() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_pseudo(Pseudo::val(PseudoId(7), 1));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                cbr(PseudoId(7), 1, 2),
            ],
            vec![1, 2],
        );
        b.block(
            1,
            vec![
                Instruction::store(PseudoId(6), PseudoId(10), 0, i32t, Bits::new(32)),
                br(3),
            ],
            vec![3],
        );
        b.block(2, vec![br(3)], vec![3]);
        b.block(
            3,
            vec![Instruction::load(
                PseudoId(20),
                PseudoId(10),
                0,
                i32t,
                Bits::new(32),
            )],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(3, 0), Opcode::Load);
    }

    /// The same diamond with *no* clobber on either arm forwards, which is
    /// what keeps the refusal above from being vacuous.
    #[test]
    fn loadfwd_forwards_through_a_clean_diamond() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_pseudo(Pseudo::val(PseudoId(7), 1));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                cbr(PseudoId(7), 1, 2),
            ],
            vec![1, 2],
        );
        b.block(1, vec![br(3)], vec![3]);
        b.block(2, vec![br(3)], vec![3]);
        b.block(
            3,
            vec![Instruction::load(
                PseudoId(20),
                PseudoId(10),
                0,
                i32t,
                Bits::new(32),
            )],
            vec![],
        );
        assert!(b.run());
        assert_eq!(b.op(3, 0), Opcode::Copy);
    }

    /// An `asm` can name a frame slot without naming an operand, so it
    /// clobbers everything.
    #[test]
    fn loadfwd_refuses_across_inline_asm() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let mut asm = Instruction::new(Opcode::Asm);
        asm.extra_mut().asm_data = Some(Box::new(crate::ir::AsmData {
            template: String::new(),
            outputs: vec![],
            inputs: vec![],
            clobbers: vec!["memory".into()],
            goto_labels: vec![],
        }));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                asm,
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 4), Opcode::Load);
    }

    /// A `volatile` local is read as many times as it is written, and the
    /// instruction does not say so -- the property is on the object.
    #[test]
    fn loadfwd_refuses_a_volatile_local() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let vol_i32 = b.types.intern(crate::types::Type::with_modifiers(
            crate::types::TypeKind::Int,
            crate::types::TypeModifiers::VOLATILE,
        ));
        b.f.add_local("a.0", PseudoId(0), vol_i32, None, None);
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 3), Opcode::Load);
    }

    /// A load of bytes an earlier *load* already read is the redundant-load
    /// case, and it is the same algorithm.
    #[test]
    fn loadfwd_eliminates_a_redundant_load() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::load(PseudoId(21), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(b.run());
        assert_eq!(b.op(0, 3), Opcode::Copy);
        assert_eq!(b.f.blocks[0].insns[3].src, vec![PseudoId(20)]);
    }

    /// **A store narrows; the pseudo it stored does not.** An eight-bit
    /// store of a value computed at thirty-two must reach the load through a
    /// truncation, or `s.k = -1; mask = s.k;` comes back `0xFFFF` from an
    /// eight-bit field.
    #[test]
    fn loadfwd_narrows_a_wider_value_to_the_access() {
        let mut b = Build::new();
        let (i32t, i8t) = (b.types.int_id, b.types.char_id);
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                // %30 is computed at 32 bits ...
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(30),
                    PseudoId(5),
                    PseudoId(6),
                    i32t,
                    Bits::new(32),
                ),
                // ... and only its low 8 bits are stored.
                Instruction::store(PseudoId(30), PseudoId(10), 0, i8t, Bits::new(8)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i8t, Bits::new(8)),
            ],
            vec![],
        );
        assert!(b.run());
        let fwd = &b.f.blocks[0].insns[4];
        assert_eq!(
            fwd.op,
            Opcode::Trunc,
            "the store narrowed; the value did not"
        );
        assert_eq!(fwd.src, vec![PseudoId(30)]);
        assert_eq!(fwd.src_size(), Bits::new(32));
        assert_eq!(fwd.size, Bits::new(8));
    }

    /// A parameter's slot is filled from an `Arg`, which no instruction
    /// defines. Its width is the type its parameter is passed as, so the
    /// store supplies the load exactly as a block-scope local's does.
    #[test]
    fn loadfwd_forwards_an_incoming_argument() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_param("x", i32t);
        b.f.add_pseudo(Pseudo::arg(PseudoId(30), 0));
        b.block(
            0,
            vec![
                entry(),
                Instruction::store(PseudoId(30), PseudoId(0), 0, i32t, Bits::new(32)),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(b.run());
        assert_eq!(b.op(0, 3), Opcode::Copy);
        assert_eq!(b.f.blocks[0].insns[3].src, vec![PseudoId(30)]);
    }

    /// An argument passed wider than the bytes stored -- an identifier-list
    /// `char` arrives as an `int` -- reaches a narrower load through a
    /// truncation from the width it was passed at.
    #[test]
    fn loadfwd_narrows_an_incoming_argument_passed_wider() {
        let mut b = Build::new();
        let (i32t, i8t) = (b.types.int_id, b.types.char_id);
        b.f.add_param("c", i32t);
        b.f.add_pseudo(Pseudo::arg(PseudoId(30), 0));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(30), PseudoId(10), 0, i8t, Bits::new(8)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i8t, Bits::new(8)),
            ],
            vec![],
        );
        assert!(b.run());
        let fwd = &b.f.blocks[0].insns[3];
        assert_eq!(fwd.op, Opcode::Trunc);
        assert_eq!(fwd.src_size(), Bits::new(32));
    }

    /// A complex or aggregate argument may be an address or the caller's
    /// storage rather than a value of its type, so its width is no fact and
    /// the store it feeds stops the search instead of supplying the load.
    #[test]
    fn loadfwd_refuses_a_complex_argument() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let z = b.types.complex_double_id;
        b.f.add_param("z", z);
        b.f.add_pseudo(Pseudo::arg(PseudoId(30), 0));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::store(PseudoId(30), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run(), "neither the argument nor the older store");
    }

    /// A value already at the access width needs no truncation.
    #[test]
    fn loadfwd_does_not_narrow_a_value_already_at_the_access_width() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::binop(
                    Opcode::Add,
                    PseudoId(30),
                    PseudoId(5),
                    PseudoId(6),
                    i32t,
                    Bits::new(32),
                ),
                Instruction::store(PseudoId(30), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(b.run());
        assert_eq!(b.op(0, 4), Opcode::Copy);
    }

    /// A store of a constant that means two things at the access width is
    /// refused outright: `-1` stored as eight bits is `255` read back, and
    /// nothing in the IR says which the reader wants.
    #[test]
    fn loadfwd_refuses_an_ambiguous_narrow_constant() {
        let mut b = Build::new();
        let (i32t, i8t) = (b.types.int_id, b.types.char_id);
        b.f.add_pseudo(Pseudo::val(PseudoId(8), -1));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(8), PseudoId(10), 0, i8t, Bits::new(8)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i8t, Bits::new(8)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 3), Opcode::Load);
    }

    /// Disjoint bytes of one object are not the same access, and the
    /// intervening store must not be mistaken for the wanted one.
    #[test]
    fn loadfwd_distinguishes_disjoint_offsets() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::store(PseudoId(6), PseudoId(10), 4, i32t, Bits::new(32)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(b.run());
        assert_eq!(
            b.f.blocks[0].insns[4].src,
            vec![PseudoId(5)],
            "the store at offset 4 does not supply offset 0"
        );
    }

    /// An overlapping store of a *different* extent stops the search: it
    /// wrote some of the bytes, and this pass cannot say which.
    #[test]
    fn loadfwd_refuses_a_partial_overwrite() {
        let mut b = Build::new();
        let (i32t, i8t) = (b.types.int_id, b.types.char_id);
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                // one byte inside the four just written
                Instruction::store(PseudoId(6), PseudoId(10), 1, i8t, Bits::new(8)),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 4), Opcode::Load);
    }

    /// `setjmp` makes every ordering claim void, so the pass declines the
    /// whole function.
    #[test]
    fn loadfwd_declines_a_function_with_setjmp() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::new(Opcode::Setjmp),
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 4), Opcode::Load);
    }

    /// A block is reachable from itself only along a cycle.
    #[test]
    fn loadfwd_reachability_is_at_least_one_edge() {
        let mut succs = vec![vec![1], vec![2], vec![]];
        let run = |edges: &[Vec<usize>], seed: usize, barrier: usize| {
            let mut mark = vec![0u32; edges.len()];
            let mut work = Vec::new();
            let mut out = Vec::new();
            assert!(mark_reachable(
                edges,
                seed,
                barrier,
                None,
                &mut mark,
                1,
                &mut work,
                Some(&mut out)
            ));
            out
        };
        // A block not on a cycle is not reachable from itself.
        let none = 99;
        let mut r = run(&succs, 0, none);
        r.sort_unstable();
        assert_eq!(r, vec![1, 2]);
        // With a back edge it is.
        succs[2] = vec![1];
        let r = run(&succs, 1, none);
        assert!(r.contains(&1), "a cycle reaches its own head");
        // But not through the barrier, which is never reached either.
        let r = run(&succs, 1, 2);
        assert!(r.is_empty(), "{r:?}");
        let r = run(&succs, 0, 1);
        assert!(r.is_empty(), "{r:?}");
    }

    /// A `Sym` target *is* storage: a struct-returning call writes its
    /// receiving local with no `Store` anywhere, and missing that forwards a
    /// value the call replaced.
    #[test]
    fn loadfwd_a_sym_target_writes_its_object() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        assert!(matches!(
            b.f.get_pseudo(PseudoId(0)).map(|p| &p.kind),
            Some(PseudoKind::Sym(_))
        ));
        let mut c = Instruction::call(
            Some(PseudoId(0)),
            "makes_a_struct",
            vec![],
            vec![],
            i32t,
            Bits::new(64),
        );
        c.set_target(Some(PseudoId(0)));
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(PseudoId(5), PseudoId(10), 0, i32t, Bits::new(32)),
                c,
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
            ],
            vec![],
        );
        assert!(!b.run());
        assert_eq!(b.op(0, 4), Opcode::Load);
    }

    /// Each byte of a local is what the last store to it left, read one
    /// byte at a time; a byte nothing stored is not known.
    #[test]
    fn oracle_reads_bytes_stored_one_at_a_time() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let (x, y) = (b.konst(0x61), b.konst(0x62));
        let insns = vec![
            entry(),
            Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
            store8(x, 0, &b.types),
            store8(PseudoId(6), 1, &b.types),
            store8(y, 1, &b.types),
            ret(),
        ];
        b.block(0, insns, vec![]);
        assert_eq!(b.byte(0, true), Some(0x61));
        assert_eq!(b.byte(1, true), Some(0x62), "the later store wins");
        assert_eq!(b.byte(2, true), None, "nothing stored byte 2");
    }

    /// A byte whose value is not a constant stops the reader at that byte,
    /// and says nothing about its neighbours.
    #[test]
    fn oracle_refuses_a_byte_it_does_not_know() {
        let mut b = Build::new();
        let (i32t, i8t) = (b.types.int_id, b.types.char_id);
        let x = b.konst(0x61);
        b.f.add_param("c", i32t);
        b.f.add_pseudo(Pseudo::arg(PseudoId(30), 0));
        let insns = vec![
            entry(),
            Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
            store8(x, 0, &b.types),
            Instruction::store(PseudoId(30), PseudoId(10), 1, i8t, Bits::new(8)),
            ret(),
        ];
        b.block(0, insns, vec![]);
        assert_eq!(b.byte(0, true), Some(0x61));
        assert_eq!(b.byte(1, true), None);
    }

    /// A wider constant store supplies each byte it covers, in the order the
    /// *target* lays an integer out -- asked both ways, whatever the host.
    #[test]
    fn oracle_extracts_a_byte_of_a_wider_store_by_target_byte_order() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let w = b.konst(0x0403_0201);
        let z = b.konst(9);
        let insns = vec![
            entry(),
            Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
            Instruction::store(w, PseudoId(10), 0, i32t, Bits::new(32)),
            store8(z, 1, &b.types),
            ret(),
        ];
        b.block(0, insns, vec![]);
        assert_eq!(b.byte(0, true), Some(1));
        assert_eq!(b.byte(3, true), Some(4));
        assert_eq!(b.byte(0, false), Some(4));
        assert_eq!(b.byte(2, false), Some(2));
        assert_eq!(b.byte(1, true), Some(9), "a later byte store overrides");
        assert_eq!(b.byte(4, true), None, "past the wide store");
    }

    /// The byte a wider store holds, counting from its lowest address.
    #[test]
    fn oracle_byte_of_follows_the_order_asked() {
        assert_eq!(byte_of(0x0102, 2, 0, true), Some(2));
        assert_eq!(byte_of(0x0102, 2, 0, false), Some(1));
        assert_eq!(byte_of(-1, 1, 0, true), Some(0xff));
        assert_eq!(byte_of(-2, 8, 7, true), Some(0xff));
        assert_eq!(byte_of(1, 2, 2, true), None, "outside the value");
        assert_eq!(byte_of(1, 0, 0, true), None);
    }

    /// A store of anything but an integer constant -- a floating-point
    /// value, or through a `volatile` type -- stops the search rather than
    /// being read as bytes.
    #[test]
    fn oracle_refuses_a_volatile_or_floating_store() {
        for which in ["volatile", "float"] {
            let mut b = Build::new();
            let i32t = b.types.int_id;
            let typ = if which == "volatile" {
                b.types.intern(crate::types::Type::with_modifiers(
                    crate::types::TypeKind::Char,
                    crate::types::TypeModifiers::VOLATILE,
                ))
            } else {
                b.types.float_id
            };
            let (x, y) = (b.konst(0x61), b.konst(0x62));
            let size = b.types.value_bits(typ);
            let insns = vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                store8(x, 0, &b.types),
                Instruction::store(y, PseudoId(10), 0, typ, size),
                ret(),
            ];
            b.block(0, insns, vec![]);
            assert_eq!(b.byte(0, true), None, "{which}");
        }
    }

    /// Once the local's address has been handed to a callee, a call that
    /// may write stops the walk -- unless it is one of the library's
    /// functions that only read.
    #[test]
    fn oracle_crosses_only_a_reading_library_call_of_a_captured_local() {
        for known in [None, Some(crate::parse::ast::LibFn::Strlen)] {
            let mut b = Build::new();
            let i32t = b.types.int_id;
            let x = b.konst(0x61);
            let ptr = b.types.char_ptr_id;
            let mut c = Instruction::call(
                None,
                "strlen",
                vec![PseudoId(10)],
                vec![ptr],
                i32t,
                Bits::new(32),
            );
            c.extra_mut().known = known;
            let insns = vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                store8(x, 0, &b.types),
                c,
                ret(),
            ];
            b.block(0, insns, vec![]);
            let want = known.map(|_| 0x61);
            assert_eq!(b.byte(0, true), want, "{known:?}");
        }
    }

    /// A sixteen-byte vector moves as a binary128 carrier, and its lanes are
    /// read back as integers or floats of their own width. A lane load must
    /// never be fed from the carrier's register: the value is in an XMM or Q
    /// register, which a truncation cannot take apart. The whole-width load
    /// of the same carrier is forwarded.
    #[test]
    fn loadfwd_keeps_vector_lane_loads_off_the_carrier() {
        for (lane, bits, forwarded) in [
            (None, 128, true),
            (Some("int"), 32, false),
            (Some("double"), 64, false),
        ] {
            let mut b = Build::new();
            let q = b.types.float128_id;
            let typ = match lane {
                None => q,
                Some("int") => b.types.int_id,
                _ => b.types.double_id,
            };
            b.f.add_param("v", q);
            b.f.add_pseudo(Pseudo::arg(PseudoId(30), 0));
            b.block(
                0,
                vec![
                    entry(),
                    Instruction::sym_addr(PseudoId(10), PseudoId(0), q),
                    Instruction::store(PseudoId(30), PseudoId(10), 0, q, Bits::new(128)),
                    Instruction::load(PseudoId(20), PseudoId(10), 0, typ, Bits::new(bits)),
                ],
                vec![],
            );
            b.run();
            let op = b.op(0, 3);
            assert_eq!(op == Opcode::Load, !forwarded, "{lane:?}: {op:?}");
        }
    }

    /// A store-to-load pair two blocks apart at the top of a function with
    /// more than 4096 trailing blocks must still forward, because the forward
    /// walk is restricted to blocks backward-reachable from the load (OPTM-3).
    #[test]
    fn loadfwd_does_not_hit_budget_from_trailing_blocks() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        let v = b.konst(42);
        b.f.add_pseudo(Pseudo::arg(PseudoId(50), 0));
        // Block 0: store a = 42; cbr arg, 1, 2
        b.block(
            0,
            vec![
                entry(),
                Instruction::sym_addr(PseudoId(10), PseudoId(0), i32t),
                Instruction::store(v, PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::cbr(PseudoId(50), BasicBlockId(1), BasicBlockId(2)),
            ],
            vec![1, 2],
        );
        // Block 1: pure branch -> 2
        b.block(1, vec![Instruction::br(BasicBlockId(2))], vec![2]);
        // Block 2: load a; br 3
        b.block(
            2,
            vec![
                Instruction::load(PseudoId(20), PseudoId(10), 0, i32t, Bits::new(32)),
                Instruction::br(BasicBlockId(3)),
            ],
            vec![3],
        );
        // 5000 trailing blocks after the load (exceeding MAX_REGION_BLOCKS=4096).
        for id in 3..5003u32 {
            let next = id + 1;
            b.block(id, vec![Instruction::br(BasicBlockId(next))], vec![next]);
        }
        b.block(5003, vec![ret()], vec![]);

        assert!(
            b.run(),
            "load in block 2 should forward despite 5000 trailing blocks"
        );
        assert_eq!(b.op(2, 0), Opcode::Copy);
    }

    /// A `Sym` pseudo (e.g. a 1-register struct return `__sret1_*` local)
    /// names a stack slot whose lifetime may end at `LifetimeEnd`; forwarding
    /// it as the value of a later load would extend a read of that stack slot
    /// past `LifetimeEnd` after `LocalRegions` has released the slot for reuse.
    #[test]
    fn loadfwd_does_not_forward_sym_pseudo_as_value() {
        let mut b = Build::new();
        let i32t = b.types.int_id;
        b.f.add_pseudo(Pseudo::sym(PseudoId(30), "__sret1_30".into()));
        b.f.add_local("__sret1_30", PseudoId(30), i32t, None, None);
        b.f.add_pseudo(Pseudo::reg(PseudoId(31), 31));
        b.block(
            0,
            vec![
                entry(),
                Instruction::call(
                    Some(PseudoId(30)),
                    "mk",
                    vec![],
                    vec![],
                    i32t,
                    Bits::new(32),
                ),
                Instruction::store(PseudoId(30), PseudoId(0), 0, i32t, Bits::new(32)),
                Instruction::lifetime_end(PseudoId(30)),
                Instruction::load(PseudoId(31), PseudoId(0), 0, i32t, Bits::new(32)),
                Instruction::new(Opcode::Ret).with_src(PseudoId(31)),
            ],
            vec![],
        );
        assert!(
            !b.run(),
            "loadfwd must not forward a local Sym pseudo past LifetimeEnd"
        );
        assert_eq!(b.op(0, 4), Opcode::Load);
    }
}
