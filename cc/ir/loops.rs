//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Counted loops after SSA simplification.
use super::{Function, Instruction, Opcode, PseudoId, PseudoKind};
use crate::types::TypeTable;
use crate::units::Bits;

struct Counted {
    header: usize,
    body: usize,
    pre: usize,
    start: usize,
    iv: PseudoId,
    limit: PseudoId,
    exit: super::BasicBlockId,
}

fn counted(f: &Function, h: usize) -> Option<Counted> {
    let head = &f.blocks[h];
    let [phi, test, branch] = head.insns.as_slice() else {
        return None;
    };
    if (phi.op, test.op, branch.op) != (Opcode::Phi, Opcode::SetB, Opcode::Cbr)
        || phi.size.get() != 32
        || test.operand_width() != phi.size
        || branch.src.first() != test.target.as_ref()
    {
        return None;
    }
    let iv = phi.target?;
    let limit = test.src[1];
    if test.src[0] != iv || !matches!(f.get_pseudo(limit)?.kind, PseudoKind::Arg(_)) {
        return None;
    }
    let body = f.block_index(branch.bb_true?)?;
    let b = &f.blocks[body];
    let exit = branch.bb_false?;
    if b.addr_taken
        || head.addr_taken
        || b.parents != [head.id]
        || b.children != [head.id]
        || b.insns.last()?.op != Opcode::Br
        || head.parents.len() != 2
        || f.get_block(exit)?.parents != [head.id]
        || f.get_block(exit)?.insns.iter().any(|i| i.op == Opcode::Phi)
    {
        return None;
    }
    let mut start = None;
    if phi.phi_list.len() != 2 {
        return None;
    }
    for &(pred, src) in &phi.phi_list {
        let k = f.block_index(pred)?;
        let (j, i) = f.blocks[k]
            .insns
            .iter()
            .enumerate()
            .find(|(_, d)| d.target == Some(src))?;
        if i.op != Opcode::PhiSource {
            return None;
        }
        if pred == b.id {
            let add = b.insns.iter().find(|d| d.target == Some(i.src[0]))?;
            if add.op != Opcode::Add
                || add.size != phi.size
                || add.src[0] != iv
                || f.const_val(add.src[1]) != Some(1)
            {
                return None;
            }
        } else if f.const_val(i.src[0]) == Some(0) {
            start = Some((k, j))
        } else {
            return None;
        }
    }
    let (pre, start) = start?;
    Some(Counted {
        header: h,
        body,
        pre,
        start,
        iv,
        limit,
        exit,
    })
}

// A pointer argument indexed by the unsigned induction variable.
fn array(f: &Function, l: &Counted, addr: PseudoId, shift: u32) -> Option<PseudoId> {
    let def = |id| f.blocks[l.body].insns.iter().find(|d| d.target == Some(id));
    let add = def(addr)?;
    if add.op != Opcode::Add
        || add.size.get() != 64
        || !matches!(f.get_pseudo(add.src[0])?.kind, PseudoKind::Arg(_))
    {
        return None;
    }
    let mut index = add.src[1];
    if shift != 0 {
        let sh = def(index)?;
        if sh.op != Opcode::Shl
            || sh.size.get() != 64
            || f.const_val(sh.src[1])? != i128::from(shift)
        {
            return None;
        }
        index = sh.src[0];
    }
    let z = def(index)?;
    (z.op == Opcode::Zext && z.src_size.get() == 32 && z.size.get() == 64 && z.src == [l.iv])
        .then_some(add.src[0])
}

fn bulk(f: &mut Function, t: &TypeTable, l: &Counted) -> Option<()> {
    let b = &f.blocks[l.body];
    let mut store = None;
    let mut load = None;
    for i in &b.insns {
        match i.op {
            Opcode::Load
                if load.is_none()
                    && store.is_none()
                    && !i.is_volatile_access()
                    && i.offset == 0 =>
            {
                load = Some(i)
            }
            Opcode::Store if store.is_none() && !i.is_volatile_access() && i.offset == 0 => {
                store = Some(i)
            }
            Opcode::Add
            | Opcode::Shl
            | Opcode::Zext
            | Opcode::PhiSource
            | Opcode::SetVal
            | Opcode::Nop
            | Opcode::Br => (),
            _ => return None,
        }
    }
    // No value defined by the replaced loop may escape it.
    let internal: std::collections::HashSet<_> = b
        .insns
        .iter()
        .chain(&f.blocks[l.header].insns)
        .filter_map(|i| i.target)
        .collect();
    if f.blocks.iter().enumerate().any(|(k, b)| {
        k != l.header
            && k != l.body
            && b.insns
                .iter()
                .any(|i| i.uses().any(|p| internal.contains(&p)))
    }) {
        return None;
    }

    // A zero-based unit step reaches every unsigned bound without
    // wrapping. With no observable access or live-out, bypass it.
    if store.is_none() && load.is_none() {
        let head = f.blocks[l.header].id;
        let body = b.id;
        f.blocks[l.pre].insns[l.start].kill();
        f.blocks[l.header].insns = vec![Instruction::br(l.exit)];
        f.remove_edge(head, body);
        f.remove_unreachable_blocks();
        f.simplify_cfg();
        super::dce::run(f);
        return Some(());
    }
    let s = store?;
    if !matches!(s.size.get(), 8 | 16 | 32 | 64) || !t.is_integer(s.typ?) {
        return None;
    }
    let shift = (s.size.get() / 8).ilog2();
    let dest = array(f, l, s.src[0], shift)?;
    let zero = f.blocks[l.pre].insns[l.start].src[0];
    let (op, second) = if let Some(read) = load {
        if read.target != Some(s.src[1]) || read.size != s.size || !t.is_integer(read.typ?) {
            return None;
        }
        let source = array(f, l, read.src[0], shift)?;
        // Restrict on the destination forbids a competing read through
        // another parameter during a defined execution of this loop.
        if source == dest
            || !t
                .modifiers(f.arg_value_type(dest, t)?)
                .contains(crate::types::TypeModifiers::RESTRICT)
        {
            return None;
        }
        (Opcode::Memcpy, source)
    } else if f.const_val(s.src[1])? == 0 {
        (Opcode::Memset, zero)
    } else {
        return None;
    };
    if crate::builtins::bare_builtin_disabled(op.name()) {
        return None;
    }
    f.blocks[l.pre].insns[l.start].kill();
    let head = &mut f.blocks[l.header].insns;
    head[0].kill();
    head[1].src[0] = zero; // keep the zero-trip guard, even for null pointers
    let wide = Bits::new(64);
    let n = f.create_reg_pseudo();
    let mut extend = Instruction::new(Opcode::Zext)
        .with_src(l.limit)
        .with_target(n)
        .with_type_and_size(t.ulong_id, wide);
    extend.src_size = Bits::new(32);
    extend.src_typ = Some(t.uint_id);
    let bytes = f.create_reg_pseudo();
    let scale = f.create_const_pseudo(1 << shift);
    let length = Instruction::binop(Opcode::Mul, bytes, n, scale, t.ulong_id, wide);
    let call = Instruction::new(op)
        .with_func(op.name())
        .with_src3(dest, second, bytes)
        .with_type_and_size(t.void_ptr_id, wide);
    let body = &mut f.blocks[l.body];
    body.insns = vec![extend, length, call, Instruction::br(l.exit)];
    let from = body.id;
    f.remove_edge(from, f.blocks[l.header].id);
    f.add_edge(from, l.exit);
    Some(())
}

// Two-block natural loop with a dedicated preheader. The value may
// be computed on a zero-trip path, so exclude even potentially trapping
// division unless a nonzero bit of its divisor is proved.
fn hoist(f: &mut Function, h: usize) -> Option<()> {
    let head = &f.blocks[h];
    let [p, q] = head.parents[..] else {
        return None;
    };
    if head.addr_taken || head.id == f.entry || head.insns.last()?.op != Opcode::Cbr {
        return None;
    }
    let (body, pre) = if head.children.contains(&p) {
        (p, q)
    } else if head.children.contains(&q) {
        (q, p)
    } else {
        return None;
    };
    let b = f.block_index(body)?;
    let k = f.block_index(pre)?;
    if f.blocks[b].parents != [head.id]
        || f.blocks[b].addr_taken
        || f.blocks[b].insns.last()?.op != Opcode::Br
        || f.blocks[k].children != [head.id]
        || f.blocks[k].insns.last()?.op != Opcode::Br
        || b == k
        || k == h
    {
        return None;
    }
    let mut ready = std::collections::HashSet::new();
    let mut nonzero = std::collections::HashSet::new();
    let mut sites = Vec::new();
    for (j, i) in f.blocks[b].insns.iter().enumerate() {
        let Some(id) = i.target else { continue };
        if !matches!(i.size.get(), 32 | 64)
            || !i.src.iter().all(|p| {
                ready.contains(p)
                    || matches!(f.get_pseudo(*p).map(|p| &p.kind), Some(PseudoKind::Arg(_)))
                    || f.const_val(*p).is_some()
            })
        {
            continue;
        }
        match i.op {
            Opcode::SetVal if f.const_val(id).is_some() => (),
            Opcode::Or => {
                if i.src
                    .iter()
                    .any(|p| f.const_val(*p).is_some_and(|v| v as u32 != 0))
                {
                    nonzero.insert((id, i.size));
                }
            }
            Opcode::DivU | Opcode::ModU if nonzero.contains(&(i.src[1], i.size)) => (),
            Opcode::Add | Opcode::Sub | Opcode::Mul | Opcode::And | Opcode::Xor => (),
            _ => continue,
        }
        ready.insert(id);
        sites.push(j);
    }
    if sites
        .iter()
        .all(|&j| f.blocks[b].insns[j].op == Opcode::SetVal)
    {
        return None;
    }
    let moved: Vec<_> = sites
        .into_iter()
        .map(|j| std::mem::replace(&mut f.blocks[b].insns[j], Instruction::new(Opcode::Nop)))
        .collect();
    let pre = &mut f.blocks[k].insns;
    let at = pre
        .iter()
        .position(|i| i.op == Opcode::PhiSource)
        .unwrap_or(pre.len() - 1);
    pre.splice(at..at, moved);
    Some(())
}

pub(crate) fn run(f: &mut Function, t: &TypeTable) {
    if matches!(f.name.as_str(), "memset" | "memcpy" | "memmove") {
        return;
    }
    for h in 0..f.blocks.len() {
        if let Some(l) = counted(f, h) {
            if bulk(f, t, &l).is_some() {
                break;
            }
        }
        hoist(f, h);
    }
}
