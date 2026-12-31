//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// memcpy, memset and memmove of a small constant length, as loads and stores
//
// C17 7.1.4p1 lets an implementation compute a library function in place, and
// for these three gcc does at every level it optimizes: `memcpy(d, s, 16)` is
// one 16-byte load and store, `memset(p, 0, 32)` two stores. Here the
// expansion is ordinary IR -- integer loads and stores of 8, 4, 2 and 1
// bytes -- rather than something only a backend sees, so every pass after it
// treats the bytes as what they are: `loadfwd` forwards a stored value into
// the load that reads it back, `dse` removes a store nothing reads, and a
// local whose address went only to `memcpy` no longer escapes.
//
// It runs after inlining and again inside the optimizer's loop, so a length
// that only becomes a constant there -- `cp(d, s, 24)` of a `static` wrapper
// around `memcpy(d, s, n)` -- is expanded too. A length above the limit, or
// one not known at compile time, stays a call.
//
// No alignment is assumed of either pointer: an unaligned integer load or
// store is allowed on both targets. Nor is volatility honoured, because
// `memcpy` never promised it -- the library accesses the bytes however it
// likes, and a `volatile` object reaches it only through a conversion to
// `void *` that has already dropped the qualifier.
//

use super::build::Builder;
use super::facts::ConstMap;
use super::{Function, Instruction, Opcode, PseudoId};
use crate::types::{TypeId, TypeTable};
use crate::units::{Bits, ByteSize};

/// A large by-value argument can cost a second whole stack object just
/// to read one element. Bypass a complete copy into an ordinary local
/// when all its mentions form one private path to a single scalar load.
/// Only cross address arithmetic, so the source is still the snapshot.
pub(crate) fn bypass_copies(f: &mut Function, t: &TypeTable) -> bool {
    use std::collections::HashMap;
    let insns = || f.blocks.iter().flat_map(|b| &b.insns);
    if !insns().any(|i| i.op == Opcode::Memcpy) {
        return false;
    }
    let mut refs = HashMap::new();
    for id in insns().flat_map(Instruction::mentioned) {
        *refs.entry(id).or_insert(0usize) += 1;
    }
    let sizes: HashMap<_, _> = f
        .locals
        .values()
        .filter(|l| l.is_ordinary(t))
        .map(|l| (l.sym, t.byte_size(l.typ).get()))
        .collect();
    let constants = ConstMap::new(f);
    let mut changed = false;
    for block in &mut f.blocks {
        let code = &mut block.insns;
        for i in 1..code.len() {
            let copy = &code[i];
            if copy.op != Opcode::Memcpy || copy.target().is_some_and(|v| refs[&v] != 1) {
                continue;
            }
            let &[dst, src, n] = copy.src.as_slice() else {
                continue;
            };
            let def = &code[i - 1];
            let def = if i >= 2 && def.op == Opcode::SetVal {
                &code[i - 2]
            } else {
                def
            };
            if def.op != Opcode::SymAddr || def.target() != Some(dst) {
                continue;
            }
            let sym = def.src[0];
            let Some(&bytes) = sizes.get(&sym) else {
                continue;
            };
            if bytes == 0 || constants.get_at(n, 64, false) != Some(bytes.into()) {
                continue;
            }
            // Count the definition as well as every use. The read can
            // materialize a fresh address or reuse the destination.
            let mut address = dst;
            let mut first = None;
            for j in i + 1..code.len().min(i + 9) {
                let insn = &code[j];
                match insn.op {
                    Opcode::SymAddr if j == i + 1 && insn.src[0] == sym => {
                        address = insn.target().unwrap();
                    }
                    Opcode::Sext | Opcode::Zext | Opcode::Shl | Opcode::SetVal => {}
                    Opcode::Add if first.is_none() && insn.src[0] == address => {
                        first = Some(j);
                        address = insn.target().unwrap();
                    }
                    Opcode::Load
                        if insn.src[0] == address
                            && insn.size.get() <= 64
                            && !insn.is_volatile_access() =>
                    {
                        let at = first.unwrap_or(j);
                        let base = code[at].src[0];
                        let private = if base == dst {
                            refs[&sym] == 1 && refs[&dst] == 3
                        } else {
                            refs[&sym] == 2 && refs[&dst] == 2 && refs[&base] == 2
                        };
                        if private && (first.is_none() || refs[&address] == 2) {
                            code[at].src[0] = src;
                            code[i].kill();
                            changed = true;
                        }
                        break;
                    }
                    _ => break,
                }
            }
        }
    }
    changed
}

/// Merge contiguous, ordinary byte writes using the same unaligned
/// integer accesses as expanded memcpy. Cross only address arithmetic.
pub(crate) fn pack(f: &mut Function, t: &TypeTable) {
    if !t.target().little_endian() {
        return;
    }
    let mut changed = false;
    for b in 0..f.blocks.len() {
        let mut i = 0;
        while i < f.blocks[b].insns.len() {
            let seq = &f.blocks[b].insns[i..];
            i += 1;
            let byte = |s: &Instruction| -> Option<u8> {
                if s.op != Opcode::Store
                    || s.offset() != 0
                    || s.size.get() != 8
                    || s.is_volatile_access()
                {
                    return None;
                }
                Some(f.const_val(s.src[1])? as u8)
            };
            let Some(first) = byte(&seq[0]) else { continue };
            let base = seq[0].src[0];
            let mut bytes = [0; 8];
            bytes[0] = first;
            let mut n = 1;
            for [a, s] in seq[1..].as_chunks::<2>().0.iter().take(7) {
                let Some(v) = byte(s) else { break };
                if a.op != Opcode::Add
                    || a.size.get() != 64
                    || a.target() != Some(s.src[0])
                    || a.src[0] != base
                    || f.const_val(a.src[1]) != Some(n as i128)
                {
                    break;
                }
                bytes[n] = v;
                n += 1;
            }
            if n < 2 {
                continue;
            }
            let (typ, count) = if n >= 8 {
                (t.ulong_id, 8)
            } else if n >= 4 {
                (t.uint_id, 4)
            } else {
                (t.ushort_id, 2)
            };
            bytes[count..].fill(0);
            let value = f.create_const_pseudo(u64::from_le_bytes(bytes).into());
            let code = &mut f.blocks[b].insns;
            let pos = code[i - 1].pos;
            code[i - 1] = Instruction::store(value, base, 0, typ, t.value_bits(typ));
            code[i - 1].pos = pos;
            for _ in 1..count {
                code[i + 1].kill();
                i += 2
            }
            changed = true;
        }
    }
    if changed {
        super::dce::run(f);
    }
}

/// The most bytes a `memcpy` or `memset` of a constant length is expanded
/// into, and the most an aggregate copy the linearizer emits is.
///
/// gcc -O2 goes further (256 bytes of `memcpy` is sixteen 16-byte SSE or
/// `q`-register pairs on either target), but c17 moves at most 8 bytes at a
/// time, so 128 bytes is already sixteen load/store pairs -- the same count
/// of instructions as gcc's 256, and about what one call and its argument
/// set-up cost once the clobbered caller-saved registers are counted.
///
/// There has to be a limit. Each chunk is a load, a store and a pseudo: a
/// 256 KB struct passed by value -- `struct big { int i[0x10000]; }`, which
/// gcc.c-torture's pr28982b does -- once produced 65,536 IR instructions and
/// a 65-second compile against gcc's one `call memcpy`.
pub(crate) const INLINE_LIMIT_BYTES: ByteSize = ByteSize::new(128);

/// The most bytes a `memmove` of a constant length is expanded into.
///
/// Every byte is loaded before any is stored, which is what makes an
/// overlapping move right in both directions, and it means every chunk is
/// live at once: 64 bytes is eight 8-byte values, which fits the general
/// registers either target has free without spilling. gcc stops at a single
/// move (16 bytes); c17 has no 16-byte move, and its eight are still cheaper
/// than the call.
const MOVE_LIMIT_BYTES: ByteSize = ByteSize::new(64);

/// One of the widths a block is moved in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Chunk {
    B8,
    B4,
    B2,
    B1,
}

impl Chunk {
    pub(crate) fn bytes(self) -> i64 {
        match self {
            Chunk::B8 => 8,
            Chunk::B4 => 4,
            Chunk::B2 => 2,
            Chunk::B1 => 1,
        }
    }

    pub(crate) fn bits(self) -> Bits {
        Bits::new(self.bytes() as u32 * 8)
    }

    /// The unsigned integer type the chunk is moved as.
    pub(crate) fn typ(self, types: &TypeTable) -> TypeId {
        types
            .unsigned_of_size(self.bytes() as usize)
            .unwrap_or(types.ulong_id)
    }
}

/// The pieces a block of `bytes` is moved in, as (offset, width), in rising
/// offset: as many 8-byte chunks as fit, then at most one each of 4, 2 and 1.
/// An offset is a displacement from the block's start, so it is signed, as
/// every displacement is.
pub(crate) fn block_chunks(bytes: ByteSize) -> impl Iterator<Item = (i64, Chunk)> {
    let bytes = bytes.to_i64();
    let mut offset = 0;
    std::iter::from_fn(move || {
        let chunk = [Chunk::B8, Chunk::B4, Chunk::B2, Chunk::B1]
            .into_iter()
            .find(|c| bytes - offset >= c.bytes())?;
        let at = offset;
        offset += chunk.bytes();
        Some((at, chunk))
    })
}

/// A copy of `bytes` bytes from `src` to `dst + dst_offset`, as a load and a
/// store per [`block_chunks`] piece, in rising offset.
///
/// `typ` names the access type of each piece and `alloc` the temporary that
/// carries it, so the copy needs no `TypeTable` and no function to build
/// into: the inliner has neither, and the linearizer marks the accesses
/// volatile and emits them itself. Each temporary is allocated in the order
/// its piece is copied, the order a hand-written loop allocated them.
///
/// No bound: a caller copying something the program sized checks it against
/// [`INLINE_LIMIT_BYTES`] first.
pub(crate) fn chunk_copy(
    src: PseudoId,
    dst: PseudoId,
    dst_offset: i64,
    bytes: ByteSize,
    typ: impl Fn(Chunk) -> TypeId,
    mut alloc: impl FnMut() -> PseudoId,
) -> Vec<Instruction> {
    let mut out = Vec::new();
    for (at, chunk) in block_chunks(bytes) {
        let (t, bits) = (typ(chunk), chunk.bits());
        let v = alloc();
        out.push(Instruction::load(v, src, at, t, bits));
        out.push(Instruction::store(v, dst, dst_offset + at, t, bits));
    }
    out
}

/// How to read a whole object of `bytes` bytes into one register when
/// `bytes` is not a natural access width -- 3, 5, 6 or 7, which is what a
/// small composite gives.
///
/// The answer is a pair of *overlapping* power-of-two accesses, returned as
/// `(width, high_offset)`: one of `width` bytes at offset 0, and one of
/// `width` bytes at `high_offset`, chosen so the second ends exactly on the
/// object's last byte. The two overlap in the middle, and the overlapping
/// bytes are read twice with the same value, so OR-ing the halves together
/// (after shifting the high one up by `high_offset * 8`) reproduces the
/// object exactly -- and neither access reaches past its end.
///
/// `None` for a size that is already one access: 1, 2, 4 and 8, and anything
/// larger than a register, which is copied rather than loaded.
///
/// Rounding a ragged size up to the next width instead is what the back ends
/// used to do, and it reads up to three bytes past the object -- which faults
/// when the object ends a page.
pub(crate) fn overlapping_halves(width: Bits) -> Option<(i64, i64)> {
    let bytes = i64::from(width.whole_bytes()?);
    if bytes == 0 || bytes > 8 || bytes.count_ones() == 1 {
        return None;
    }
    let width = 1i64 << (63 - bytes.leading_zeros() as i64);
    Some((width, bytes - width))
}

/// The three block memory operations, and how far each is expanded.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BlockOp {
    Copy,
    Set,
    Move,
}

impl BlockOp {
    fn of(op: Opcode) -> Option<BlockOp> {
        match op {
            Opcode::Memcpy => Some(BlockOp::Copy),
            Opcode::Memset => Some(BlockOp::Set),
            Opcode::Memmove => Some(BlockOp::Move),
            _ => None,
        }
    }

    /// The IR operation that performs it.
    pub(crate) fn opcode(self) -> Opcode {
        match self {
            BlockOp::Copy => Opcode::Memcpy,
            BlockOp::Set => Opcode::Memset,
            BlockOp::Move => Opcode::Memmove,
        }
    }

    /// The library function it calls where it is not expanded.
    pub(crate) fn c_name(self) -> &'static str {
        match self {
            BlockOp::Copy => "memcpy",
            BlockOp::Set => "memset",
            BlockOp::Move => "memmove",
        }
    }

    fn limit(self) -> ByteSize {
        match self {
            BlockOp::Copy | BlockOp::Set => INLINE_LIMIT_BYTES,
            BlockOp::Move => MOVE_LIMIT_BYTES,
        }
    }
}

/// Expand every block memory operation in `func` whose length is a small
/// constant. Answers whether anything changed.
pub fn run(func: &mut Function, types: &TypeTable) -> bool {
    let consts = ConstMap::new(func);
    let size_t_bits = types.value_bits(types.size_t_id());
    let mut changed = false;
    for b in 0..func.blocks.len() {
        let insns = std::mem::take(&mut func.blocks[b].insns);
        let mut out = Vec::with_capacity(insns.len());
        for insn in insns {
            match expandable(&insn, &consts, size_t_bits.get()) {
                Some((op, n)) => {
                    Expander {
                        b: Builder::new(&mut *func, types, insn.pos, &mut out),
                        consts: &consts,
                        model: &insn,
                    }
                    .expand(op, n);
                    changed = true;
                }
                None => out.push(insn),
            }
        }
        func.blocks[b].insns = out;
    }
    changed
}

/// The operation `insn` is and its length, when it is one to expand.
fn expandable(
    insn: &Instruction,
    consts: &ConstMap,
    size_t_bits: u32,
) -> Option<(BlockOp, ByteSize)> {
    let op = BlockOp::of(insn.op)?;
    let &[_, _, n] = insn.src.as_slice() else {
        return None;
    };
    let n = ByteSize::new(u64::try_from(consts.get_at(n, size_t_bits, false)?).ok()?);
    (n <= op.limit()).then_some((op, n))
}

/// The instructions that replace one block memory operation.
struct Expander<'a> {
    b: Builder<'a>,
    consts: &'a ConstMap,
    /// The instruction being replaced: its operands and its result.
    model: &'a Instruction,
}

impl Expander<'_> {
    fn expand(mut self, op: BlockOp, n: ByteSize) {
        let (dest, second) = (self.model.src[0], self.model.src[1]);
        match op {
            BlockOp::Copy => {
                let types = self.b.types;
                let func = &mut *self.b.func;
                for insn in chunk_copy(second, dest, 0, n, |c| c.typ(types), || func.alloc_pseudo())
                {
                    self.b.push(insn);
                }
            }
            BlockOp::Move => {
                let loaded: Vec<_> = block_chunks(n)
                    .map(|(at, chunk)| (self.load(second, at, chunk), at, chunk))
                    .collect();
                for (v, at, chunk) in loaded {
                    self.store(v, dest, at, chunk);
                }
            }
            BlockOp::Set => {
                let mut fill = Fill::new(second, self.consts);
                for (at, chunk) in block_chunks(n) {
                    let v = fill.at(&mut self.b, chunk);
                    self.store(v, dest, at, chunk);
                }
            }
        }
        // Each returns its destination.
        if let Some(target) = self.model.target() {
            let typ = self.model.typ().unwrap_or(self.b.types.void_ptr_id);
            self.b.copy_into(target, dest, typ);
        }
    }

    fn load(&mut self, addr: PseudoId, at: i64, chunk: Chunk) -> PseudoId {
        let typ = chunk.typ(self.b.types);
        self.b.load(addr, at, typ)
    }

    fn store(&mut self, v: PseudoId, addr: PseudoId, at: i64, chunk: Chunk) {
        let typ = chunk.typ(self.b.types);
        self.b.store(v, addr, at, typ);
    }
}

/// The value `memset` stores: its `int` operand converted to `unsigned char`
/// (C17 7.24.6.1p2), repeated across each chunk's width.
struct Fill {
    /// The `int` operand.
    c: PseudoId,
    /// The byte, when the operand is a constant.
    byte: Option<u8>,
    /// The byte repeated across 64 bits, once computed.
    word: Option<PseudoId>,
    /// The value for each chunk width, once computed, indexed widest first.
    at_width: [Option<PseudoId>; 4],
}

/// Every byte of a 64-bit word 1: a byte times this is the byte repeated.
const BYTE_REPEAT: i128 = 0x0101_0101_0101_0101;

impl Fill {
    fn new(c: PseudoId, consts: &ConstMap) -> Fill {
        Fill {
            c,
            byte: consts.get_at(c, 8, false).map(|v| v as u8),
            word: None,
            at_width: [None; 4],
        }
    }

    fn at(&mut self, ex: &mut Builder<'_>, chunk: Chunk) -> PseudoId {
        let slot = chunk as usize;
        if let Some(v) = self.at_width[slot] {
            return v;
        }
        let typ = chunk.typ(ex.types);
        let v = match self.byte {
            Some(byte) => ex.constant(i128::from(byte) * BYTE_REPEAT, typ),
            None => {
                let word = self.word(ex);
                let word_typ = Chunk::B8.typ(ex.types);
                match chunk {
                    Chunk::B8 => word,
                    _ => ex.convert(Opcode::Trunc, word, word_typ, typ),
                }
            }
        };
        self.at_width[slot] = Some(v);
        v
    }

    /// `(uint64_t)(c & 0xff) * 0x0101010101010101`.
    fn word(&mut self, ex: &mut Builder<'_>) -> PseudoId {
        if let Some(w) = self.word {
            return w;
        }
        let uint = ex.types.uint_id;
        let u64_typ = Chunk::B8.typ(ex.types);
        let mask = ex.constant(0xff, uint);
        let byte = ex.binop(Opcode::And, self.c, mask, uint);
        let wide = ex.convert(Opcode::Zext, byte, uint, u64_typ);
        let repeat = ex.constant(BYTE_REPEAT, u64_typ);
        let w = ex.binop(Opcode::Mul, wide, repeat, u64_typ);
        self.word = Some(w);
        w
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::constfold::at_width;
    use crate::ir::{BasicBlock, BasicBlockId, Pseudo, PseudoKind};
    use crate::target::Target;

    #[test]
    fn bypass_only_private_snapshots() {
        let target = Target::host();
        for (body, expected) in [
            ("return a.x[i];", true),
            ("g(); return a.x[i];", false),
            ("return a.x[i]+a.x[i+1];", false),
            ("p[0]=3;return a.x[i];", false),
        ] {
            let src = format!(
                "struct A {{ int x[4096]; }}; extern void g(void);
                int f(struct A a, int i, int *p){{ {body} }}"
            );
            let (mut m, t) =
                crate::ir::linearize::test_linearize::linearize_source_with_types(&src, &target);
            let opt = crate::opt::Optimization::from_flag("2").unwrap();
            crate::opt::optimize_module(&mut m, &t, opt, &target);
            assert_eq!(
                count(&m.functions[0], Opcode::Memcpy) == 0,
                expected,
                "{body}"
            );
        }
    }

    /// A chunked copy is a load and a store per piece, each through a
    /// temporary of its own allocated in order, the store displaced by the
    /// destination offset and both of the piece's width and type.
    #[test]
    fn chunk_copy_loads_and_stores_each_piece_in_order() {
        let (src, dst) = (PseudoId(1), PseudoId(2));
        let width_type = |c: Chunk| TypeId(c.bytes() as u32 + 100);
        for n in 0..=24 {
            let mut next = 50;
            let insns = chunk_copy(src, dst, 1000, ByteSize::new(n as u64), width_type, || {
                next += 1;
                PseudoId(next)
            });
            let pieces: Vec<(i64, Chunk)> = block_chunks(ByteSize::new(n as u64)).collect();
            assert_eq!(insns.len(), 2 * pieces.len(), "{n} bytes");
            for (k, ((at, chunk), pair)) in pieces.iter().zip(insns.chunks(2)).enumerate() {
                let v = PseudoId(51 + k as u32);
                let (typ, bits) = (Some(width_type(*chunk)), chunk.bits());
                let (load, store) = (&pair[0], &pair[1]);
                assert_eq!(
                    (
                        load.op,
                        load.target(),
                        &load.src[..],
                        load.offset(),
                        load.typ(),
                        load.size
                    ),
                    (Opcode::Load, Some(v), &[src][..], *at, typ, bits),
                    "{n} bytes, piece {k}"
                );
                assert_eq!(
                    (
                        store.op,
                        &store.src[..],
                        store.offset(),
                        store.typ(),
                        store.size
                    ),
                    (Opcode::Store, &[dst, v][..], 1000 + at, typ, bits),
                    "{n} bytes, piece {k}"
                );
            }
            assert_eq!(next, 50 + pieces.len() as u32, "one temporary per piece");
        }
        let widths = |n| {
            chunk_copy(src, dst, 0, ByteSize::new(n), width_type, || PseudoId(0))
                .iter()
                .step_by(2)
                .map(|i| (i.offset(), i.size.bytes_exact()))
                .collect::<Vec<_>>()
        };
        assert!(widths(0).is_empty());
        assert_eq!(widths(7), [(0, 4), (4, 2), (6, 1)]);
        assert_eq!(widths(13), [(0, 8), (8, 4), (12, 1)]);
        assert_eq!(widths(23), [(0, 8), (8, 8), (16, 4), (20, 2), (22, 1)]);
        assert_eq!(widths(24), [(0, 8), (8, 8), (16, 8)]);
    }

    #[test]
    fn chunks_cover_the_block_widest_first() {
        let pieces = |n| {
            block_chunks(ByteSize::new(n))
                .map(|(at, c)| (at, c.bytes()))
                .collect::<Vec<_>>()
        };
        assert_eq!(pieces(0), vec![]);
        assert_eq!(pieces(1), vec![(0, 1)]);
        assert_eq!(pieces(7), vec![(0, 4), (4, 2), (6, 1)]);
        assert_eq!(pieces(16), vec![(0, 8), (8, 8)]);
        assert_eq!(pieces(23), vec![(0, 8), (8, 8), (16, 4), (20, 2), (22, 1)]);
        for n in 0..=200 {
            let mut next = 0;
            for (at, c) in block_chunks(ByteSize::new(n)) {
                assert_eq!(at, next, "{n}: a gap or an overlap");
                next += c.bytes();
            }
            assert_eq!(next as u64, n, "{n}: not covered");
        }
    }

    /// `f(dest, second, c)` with one block operation `op` of length `n`,
    /// its result returned. `n` is a constant reached through a `Copy`, the
    /// shape SCCP leaves; `n = None` makes it the third argument instead.
    fn block_op(op: Opcode, n: Option<i128>, c: Option<i128>) -> (Function, TypeTable) {
        let types = TypeTable::new(&Target::host());
        let vp = types.void_ptr_id;
        let mut f = Function::new("f", vp);
        for (i, name) in ["d", "s", "n"].iter().enumerate() {
            f.add_param(*name, vp);
            f.add_pseudo(Pseudo::arg(PseudoId(i as u32), i as u32));
        }
        f.next_pseudo = 10;
        let mut bb = BasicBlock::new(BasicBlockId(0));
        bb.add_insn(Instruction::new(Opcode::Entry));
        let len = match n {
            Some(n) => {
                let k = f.create_const_pseudo(n);
                let copy = f.alloc_pseudo();
                bb.add_insn(Instruction::unop(
                    Opcode::Copy,
                    copy,
                    k,
                    types.ulong_id,
                    Bits::new(64),
                ));
                copy
            }
            None => PseudoId(2),
        };
        let second = match c {
            Some(c) => f.create_const_pseudo(c),
            None => PseudoId(1),
        };
        let result = f.alloc_pseudo();
        bb.add_insn(
            Instruction::new(op)
                .with_func(op.name())
                .with_target(result)
                .with_src3(PseudoId(0), second, len)
                .with_type_and_size(vp, Bits::new(64)),
        );
        bb.add_insn(Instruction::ret_typed(Some(result), vp, Bits::new(64)));
        f.blocks.push(bb);
        f.entry = BasicBlockId(0);
        (f, types)
    }

    fn ops(f: &Function) -> Vec<Opcode> {
        f.blocks[0].insns.iter().map(|i| i.op).collect()
    }

    fn count(f: &Function, op: Opcode) -> usize {
        ops(f).iter().filter(|&&o| o == op).count()
    }

    /// The value of the constant `id`, if it is one.
    fn val(f: &Function, id: PseudoId) -> Option<i128> {
        f.get_pseudo(id).and_then(|p| match p.kind {
            PseudoKind::Val(v) => Some(v),
            _ => None,
        })
    }

    #[test]
    fn memcpy_becomes_loads_and_stores_and_returns_its_destination() {
        let (mut f, types) = block_op(Opcode::Memcpy, Some(23), None);
        assert!(run(&mut f, &types));
        assert_eq!(count(&f, Opcode::Memcpy), 0);
        let widths: Vec<(i64, u32)> = f.blocks[0]
            .insns
            .iter()
            .filter(|i| i.op == Opcode::Store)
            .map(|i| (i.offset(), i.size.get()))
            .collect();
        assert_eq!(widths, vec![(0, 64), (8, 64), (16, 32), (20, 16), (22, 8)]);
        // Each store is of the load just before it, from the source.
        let insns = &f.blocks[0].insns;
        for (i, s) in insns
            .iter()
            .enumerate()
            .filter(|(_, i)| i.op == Opcode::Store)
        {
            let l = &insns[i - 1];
            assert_eq!(l.op, Opcode::Load);
            assert_eq!(
                (l.src[0], l.offset(), l.size),
                (PseudoId(1), s.offset(), s.size)
            );
            assert_eq!((s.src[0], s.src[1]), (PseudoId(0), l.target().unwrap()));
        }
        // The result is the destination.
        let ret = insns.iter().find(|i| i.op == Opcode::Ret).unwrap();
        let def = insns
            .iter()
            .find(|i| i.target() == Some(ret.src[0]))
            .unwrap();
        assert_eq!((def.op, def.src[0]), (Opcode::Copy, PseudoId(0)));
    }

    #[test]
    fn memmove_loads_everything_before_storing_anything() {
        let (mut f, types) = block_op(Opcode::Memmove, Some(20), None);
        assert!(run(&mut f, &types));
        let o = ops(&f);
        let last_load = o.iter().rposition(|&x| x == Opcode::Load).unwrap();
        let first_store = o.iter().position(|&x| x == Opcode::Store).unwrap();
        assert!(last_load < first_store, "{o:?}");
        assert_eq!(count(&f, Opcode::Load), 3);
        assert_eq!(count(&f, Opcode::Store), 3);
        assert_eq!(count(&f, Opcode::Memmove), 0);
    }

    #[test]
    fn memset_of_a_constant_byte_stores_it_repeated() {
        let (mut f, types) = block_op(Opcode::Memset, Some(15), Some(0x1ab));
        assert!(run(&mut f, &types));
        let stored: Vec<(u32, Option<i128>)> = f.blocks[0]
            .insns
            .iter()
            .filter(|i| i.op == Opcode::Store)
            .map(|i| (i.size.get(), val(&f, i.src[1])))
            .collect();
        assert_eq!(
            stored,
            vec![
                (64, Some(at_width(0xabab_abab_abab_abab, 64, true))),
                (32, Some(at_width(0xabab_abab, 32, true))),
                (16, Some(at_width(0xabab, 16, true))),
                (8, Some(at_width(0xab, 8, true))),
            ]
        );
    }

    #[test]
    fn memset_of_a_variable_byte_multiplies_it_out_once() {
        let (mut f, types) = block_op(Opcode::Memset, Some(31), None);
        assert!(run(&mut f, &types));
        assert_eq!(count(&f, Opcode::And), 1);
        assert_eq!(count(&f, Opcode::Zext), 1);
        assert_eq!(count(&f, Opcode::Mul), 1);
        // 8, 8, 8, then one each of 4, 2 and 1, each narrowed once.
        assert_eq!(count(&f, Opcode::Store), 6);
        assert_eq!(count(&f, Opcode::Trunc), 3);
        let insns = &f.blocks[0].insns;
        let mul = insns.iter().find(|i| i.op == Opcode::Mul).unwrap();
        assert_eq!(val(&f, mul.src[1]), Some(0x0101_0101_0101_0101));
        let and = insns.iter().find(|i| i.op == Opcode::And).unwrap();
        assert_eq!((and.src[0], val(&f, and.src[1])), (PseudoId(1), Some(0xff)));
    }

    #[test]
    fn a_long_or_unknown_length_stays_a_call() {
        for (op, n) in [
            (Opcode::Memcpy, Some(129)),
            (Opcode::Memset, Some(129)),
            (Opcode::Memmove, Some(65)),
            (Opcode::Memcpy, None),
            (Opcode::Memset, None),
            (Opcode::Memmove, None),
        ] {
            let (mut f, types) = block_op(op, n, Some(0));
            assert!(!run(&mut f, &types), "{op:?} {n:?}");
            assert_eq!(count(&f, op), 1);
        }
        for (op, n) in [
            (Opcode::Memcpy, 128),
            (Opcode::Memset, 128),
            (Opcode::Memmove, 64),
        ] {
            let (mut f, types) = block_op(op, Some(n), Some(0));
            assert!(run(&mut f, &types), "{op:?} {n}");
            assert_eq!(count(&f, op), 0);
        }
    }

    #[test]
    fn a_zero_length_leaves_only_the_result() {
        let (mut f, types) = block_op(Opcode::Memcpy, Some(0), None);
        assert!(run(&mut f, &types));
        assert_eq!(count(&f, Opcode::Load) + count(&f, Opcode::Store), 0);
        assert_eq!(count(&f, Opcode::Memcpy), 0);
        assert!(ops(&f).contains(&Opcode::Copy));
    }

    /// The ragged widths are the ones a small composite gives; each pair must
    /// cover the object exactly and end on its last byte, never past it.
    #[test]
    fn overlapping_halves_covers_a_ragged_size_without_passing_its_end() {
        for (bytes, want) in [(3i64, (2, 1)), (5, (4, 1)), (6, (4, 2)), (7, (4, 3))] {
            let got = overlapping_halves(Bits::new(bytes as u32 * 8));
            assert_eq!(
                got,
                Some(want),
                "{bytes} bytes: split as {got:?}, expected {want:?}"
            );
            let (width, high) = got.unwrap();
            assert_eq!(
                width + high,
                bytes,
                "{bytes} bytes: the high half at {high} spans {width} and so ends \
                 at {}, not on the last byte",
                width + high
            );
            assert!(
                high < width,
                "{bytes} bytes: the halves at 0 and {high} leave a {} byte gap \
                 rather than overlapping",
                high - width
            );
        }
    }

    /// A size that is already one access must stay one access, and anything
    /// wider than a register is copied, not loaded.
    #[test]
    fn overlapping_halves_declines_a_size_that_is_already_one_access() {
        for bits in [0, 8, 16, 32, 64, 72, 96, 128, 40 + 4] {
            assert_eq!(
                overlapping_halves(Bits::new(bits)),
                None,
                "{bits} bits was split, but it is not a ragged sub-register size"
            );
        }
    }
}
