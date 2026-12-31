//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// The bytes of the objects whose contents are known for the whole run, and
// the strings a pointer into one of them reads
//
// Two kinds of object qualify. A string literal: modifying one is undefined
// (C17 6.4.5p7). And a `char` array defined `const` in this translation unit
// with an initializer, by the rule `constglobal` applies to a scalar -- a
// store to it is undefined too (C17 6.7.3p6), unless it is weak, `volatile`,
// thread-local or tentative.
//
// A local array is neither: its bytes are ordinary stores, so what it holds
// is a fact about one point in the function, not about the run. Its string
// is read only for a length, and only at the call that asks: `MemOracle`
// answers for each byte in turn what the stores before that call left there,
// and the length is known when every byte up to a terminator is a constant.
//
// A pointer reads a known string when `AddrMap` resolves it to one of these
// objects at a constant offset inside it. `string_len` goes further, for
// `strlen` alone: through a `Select` or a phi whose every arm has one length,
// and through `p + i` for an `i` it does not know, when the object is one
// string that fills it -- then the length is the whole string's less `i`.
//
// Whatever their type, the objects of both kinds are also the read-only
// ones: a block move out of one cannot overlap its destination, since
// nothing may be written there (`libcall_fold::memory`).
//

use super::constglobal;
use super::loadfwd::MemOracle;
use super::memloc::{AddrMap, MemBase, MemLoc};
use super::{Function, GlobalDef, Initializer, Module, Opcode, PseudoId};
use crate::token::lexer::payload_bytes;
use crate::types::{TypeKind, TypeTable};
use crate::units::Bits;
use crate::units::ByteSize;
use std::collections::{HashMap, HashSet};

/// How many definitions `string_len` follows before it gives up.
const MAX_WALK: usize = 64;

/// How many bytes of a local array `string_len` reads before it gives up:
/// each is a walk of its own over the function.
const MAX_LOCAL_STRING: usize = 256;

/// The bytes of every object whose contents are known for the whole run,
/// by symbol.
pub(crate) struct ConstBytes {
    objects: HashMap<String, Vec<u8>>,
    /// Every object of either kind, whatever its type: the ones whose bytes
    /// are recorded above, and the `const` structures and non-`char` arrays
    /// that no store may change either.
    read_only: HashSet<String>,
}

impl ConstBytes {
    pub(crate) fn build(module: &Module, types: &TypeTable) -> ConstBytes {
        let mut objects = HashMap::new();
        let mut read_only = HashSet::new();
        for (label, payload) in module.strings.iter().chain(&module.func_name_strings) {
            let mut bytes: Vec<u8> = payload_bytes(payload).collect();
            bytes.push(0);
            objects.insert(label.clone(), bytes);
            read_only.insert(label.clone());
        }
        for g in module
            .globals
            .iter()
            .filter(|g| constglobal::qualifies(g, types))
        {
            if let Some(bytes) = const_char_array(g, types) {
                objects.insert(g.name.clone(), bytes);
            }
            read_only.insert(g.name.clone());
        }
        ConstBytes { objects, read_only }
    }

    /// Whether no object's bytes are known.
    pub(crate) fn is_empty(&self) -> bool {
        self.objects.is_empty()
    }

    /// The bytes of the object named `name`, when every one is known.
    pub(crate) fn object(&self, name: &str) -> Option<&[u8]> {
        self.objects.get(name).map(Vec::as_slice)
    }

    /// Whether the object named `name` is one whose contents never change,
    /// so that nothing the program may do writes to it.
    pub(crate) fn is_read_only(&self, name: &str) -> bool {
        self.read_only.contains(name)
    }
}

/// The bytes of `g`, when it is a `char` array whose initializer holds for
/// the whole run: the initializer, zero-filled to the array's size.
fn const_char_array(g: &GlobalDef, types: &TypeTable) -> Option<Vec<u8>> {
    if !constglobal::qualifies(g, types) || types.kind(g.typ) != TypeKind::Array {
        return None;
    }
    let elem = types.base_type(g.typ)?;
    // `qualifies` asks the array; a `volatile` element is as volatile.
    if types.byte_size(elem) != ByteSize::new(1) || types.contains_volatile(elem) {
        return None;
    }
    let mut bytes = vec![0u8; types.byte_size(g.typ).to_usize()];
    match &g.init {
        // `char s[3] = "abc"` keeps no terminator: the string is cut to the
        // array, never the array stretched to the string.
        Initializer::String(s) => {
            for (b, v) in bytes.iter_mut().zip(payload_bytes(s)) {
                *b = v;
            }
        }
        Initializer::Array {
            elem_size,
            elements,
            ..
        } if *elem_size == ByteSize::new(1) => {
            for (at, init) in elements {
                let Initializer::Int(v) = init else {
                    return None;
                };
                // The byte of the value, whichever `char` it initializes.
                *bytes.get_mut(at.to_usize())? = *v as u8;
            }
        }
        _ => return None,
    }
    (!bytes.is_empty()).then_some(bytes)
}

/// The bytes a pointer into a known object reads: from it to the object's
/// end.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct StrRef<'a> {
    rest: &'a [u8],
}

impl<'a> StrRef<'a> {
    /// The C string here, without its terminator; `None` if the object ends
    /// first.
    pub(crate) fn c_str(self) -> Option<&'a [u8]> {
        let len = self.rest.iter().position(|&b| b == 0)?;
        Some(&self.rest[..len])
    }

    /// Every byte from here to the end of the object.
    pub(crate) fn bytes(self) -> &'a [u8] {
        self.rest
    }
}

/// The length of the string a pointer reads, as far as it is known.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Len {
    /// This many bytes.
    Const(u64),
    /// `len - var`: the pointer is `var` bytes into a string of `len`.
    MinusOffset { len: u64, var: PseudoId },
}

/// How a walk joins the lengths its arms find.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Joint {
    /// Every arm must find the same length: the length is known.
    Same,
    /// The longest constant length: no arm's string is longer.
    Longest,
}

/// Where a walk is: the phis being asked about, the definitions it may still
/// follow, and how it joins arms.
struct WalkState {
    open: HashSet<PseudoId>,
    budget: usize,
    joint: Joint,
}

/// What one arm of a walk found.
enum Walk {
    Len(Len),
    /// Nothing: the arm comes back around to a phi already being asked
    /// about, so it can only carry a value one of the other arms brings.
    Cycle,
}

/// Reads the known strings `func`'s pointers point at.
pub(crate) struct StrReader<'a> {
    data: &'a ConstBytes,
    func: &'a Function,
    am: &'a AddrMap,
    /// The width of an address: what pointer arithmetic is done at.
    ptr_bits: Bits,
    /// Where a local array's bytes are read, when they are.
    locals: Option<LocalBytes<'a>>,
}

/// What a local array holds at one point in its function.
pub(crate) struct LocalBytes<'a> {
    pub(crate) oracle: &'a MemOracle<'a>,
    pub(crate) types: &'a TypeTable,
    /// The instruction the bytes are read just before: the call reading
    /// them.
    pub(crate) site: (usize, usize),
    /// The target's byte order, for a byte of a wider store.
    pub(crate) little_endian: bool,
}

impl<'a> StrReader<'a> {
    pub(crate) fn new(
        data: &'a ConstBytes,
        func: &'a Function,
        am: &'a AddrMap,
        types: &TypeTable,
    ) -> Self {
        StrReader {
            data,
            func,
            am,
            ptr_bits: types.value_bits(types.void_ptr_id),
            locals: None,
        }
    }

    /// This reader, also reading a local array for a length, as `locals`
    /// says it holds.
    pub(crate) fn with_locals(self, locals: LocalBytes<'a>) -> Self {
        StrReader {
            locals: Some(locals),
            ..self
        }
    }

    /// The object `p` points into, and how far into it, when it is known and
    /// `p` is inside it.
    fn object_at(&self, p: PseudoId) -> Option<(&'a [u8], usize)> {
        let loc = self.am.object_of(self.func, p);
        let MemBase::Global(name) = loc.base else {
            return None;
        };
        let bytes = self.data.objects.get(&name)?;
        let at = usize::try_from(loc.offset?).ok()?;
        (at < bytes.len()).then_some((bytes.as_slice(), at))
    }

    /// What `p` points at, when it is inside a known object.
    pub(crate) fn string_at(&self, p: PseudoId) -> Option<StrRef<'a>> {
        let (bytes, at) = self.object_at(p)?;
        Some(StrRef { rest: &bytes[at..] })
    }

    /// The length of the string `p` points at, when every value `p` can
    /// have gives the same one.
    pub(crate) fn string_len(&self, p: PseudoId) -> Option<Len> {
        self.walk_from(p, Joint::Same)
    }

    /// The length of the longest string `p` can point at, when every value
    /// `p` can have points at a string of a constant length: gcc's
    /// `get_maxval_strlen`, which bounds what a `strcpy` writes when the
    /// source is one of several strings.
    pub(crate) fn longest_len(&self, p: PseudoId) -> Option<u64> {
        match self.walk_from(p, Joint::Longest)? {
            Len::Const(len) => Some(len),
            Len::MinusOffset { .. } => None,
        }
    }

    fn walk_from(&self, p: PseudoId, joint: Joint) -> Option<Len> {
        let mut state = WalkState {
            open: HashSet::new(),
            budget: MAX_WALK,
            joint,
        };
        match self.walk(p, &mut state)? {
            Walk::Len(len) => Some(len),
            Walk::Cycle => None,
        }
    }

    fn walk(&self, p: PseudoId, state: &mut WalkState) -> Option<Walk> {
        state.budget = state.budget.checked_sub(1)?;
        if let Some(s) = self.string_at(p) {
            return Some(Walk::Len(Len::Const(s.c_str()?.len() as u64)));
        }
        // An address with a place -- a local, or outside the object -- is
        // not a string this knows, whatever its arithmetic looks like;
        // unless it is a local whose bytes are known here.
        let loc = self.am.object_of(self.func, p);
        match loc.base {
            MemBase::Local(_) => return self.local_len(&loc).map(|n| Walk::Len(Len::Const(n))),
            MemBase::Global(_) => return None,
            MemBase::Unknown => {}
        }
        let def = self.am.def(self.func, p)?;
        match (def.op, def.src.as_slice()) {
            (Opcode::Copy | Opcode::PhiSource, &[src]) => self.walk(src, state),
            (Opcode::Select, &[_, a, b]) => self.join(&[a, b], state),
            (Opcode::Phi, _) => {
                if !state.open.insert(p) {
                    return Some(Walk::Cycle);
                }
                let arms: Vec<PseudoId> = def.phi_list().iter().map(|&(_, v)| v).collect();
                let joined = self.join(&arms, state);
                state.open.remove(&p);
                joined
            }
            (Opcode::Add, &[a, b]) if def.size == self.ptr_bits => {
                self.minus_offset(a, b).or_else(|| self.minus_offset(b, a))
            }
            _ => None,
        }
    }

    /// The length of the string at `at`, in a local array, when every byte
    /// from there to a terminator is a constant just before the call; never
    /// reading past the array's end.
    fn local_len(&self, at: &MemLoc) -> Option<u64> {
        let locals = self.locals.as_ref()?;
        let MemBase::Local(sym) = at.base else {
            return None;
        };
        let size = locals
            .types
            .byte_size(self.func.local_of(sym)?.typ)
            .to_usize();
        let start = usize::try_from(at.offset?).ok()?;
        let end = size.min(start.saturating_add(MAX_LOCAL_STRING));
        for (len, offset) in (start..end).enumerate() {
            let byte = MemLoc {
                base: at.base.clone(),
                offset: Some(i64::try_from(offset).ok()?),
                size: Bits::new(8),
                typ: Some(locals.types.uchar_id),
            };
            if locals
                .oracle
                .byte_at(locals.site, &byte, locals.little_endian)?
                == 0
            {
                return Some(len as u64);
            }
        }
        None
    }

    /// The one length every arm gives, or the longest constant one, as
    /// `state` joins them, ignoring the arms that only cycle.
    fn join(&self, arms: &[PseudoId], state: &mut WalkState) -> Option<Walk> {
        let mut found: Option<Len> = None;
        for &arm in arms {
            match (self.walk(arm, state)?, found, state.joint) {
                (Walk::Cycle, ..) => {}
                (Walk::Len(len), None, _) => found = Some(len),
                (Walk::Len(len), Some(f), Joint::Same) if f == len => {}
                (Walk::Len(Len::Const(a)), Some(Len::Const(b)), Joint::Longest) => {
                    found = Some(Len::Const(a.max(b)));
                }
                (Walk::Len(_), Some(_), _) => return None,
            }
        }
        Some(found.map_or(Walk::Cycle, Walk::Len))
    }

    /// `base + var`, when `base` points into a known object that holds one
    /// string ending exactly at its last byte: whatever `var` is, if the
    /// sum is still inside the string the length is the rest less `var`,
    /// and if it is not the program is undefined. An embedded NUL makes the
    /// answer depend on which side of it `var` lands, so it refuses.
    fn minus_offset(&self, base: PseudoId, var: PseudoId) -> Option<Walk> {
        let rest = self.string_at(base)?.bytes();
        let len = rest.len() - 1;
        (rest.iter().position(|&b| b == 0) == Some(len)).then_some(Walk::Len(Len::MinusOffset {
            len: len as u64,
            var,
        }))
    }
}

/// A module of one function, one block, built an instruction at a time, for
/// the tests here and in `libcall_fold`. Nothing about the block is a real
/// control flow graph: the passes under test read definitions, not paths.
#[cfg(test)]
pub(crate) mod fixture {
    use super::*;
    use crate::ir::{BasicBlock, BasicBlockId, Instruction, Pseudo};
    use crate::target::Target;
    use crate::types::{Type, TypeId};

    pub(crate) struct Fixture {
        pub(crate) module: Module,
        pub(crate) types: TypeTable,
    }

    impl Fixture {
        pub(crate) fn new() -> Self {
            let types = TypeTable::new(&Target::host());
            let mut module = Module::default();
            let mut f = Function::new("f", types.int_id);
            f.add_block(BasicBlock::new(BasicBlockId(0)));
            module.functions.push(f);
            Fixture { module, types }
        }

        pub(crate) fn func(&mut self) -> &mut Function {
            &mut self.module.functions[0]
        }

        pub(crate) fn push(&mut self, insn: Instruction) {
            self.func().blocks[0].insns.push(insn);
        }

        /// A string literal with these bytes, and its label.
        pub(crate) fn literal(&mut self, text: &str) -> String {
            self.module.add_string(text.to_string())
        }

        /// A `const char name[size]` initialized by `init`, adjusted by
        /// `tweak`.
        pub(crate) fn const_array(
            &mut self,
            name: &str,
            size: usize,
            init: Initializer,
            tweak: impl FnOnce(&mut GlobalDef),
        ) {
            let arr = self.types.intern(Type::array(self.types.char_id, size));
            let mut g = GlobalDef::new(name, arr, init);
            g.is_const = true;
            tweak(&mut g);
            self.module.globals.push(g);
        }

        /// The address of the symbol `name`.
        pub(crate) fn addr(&mut self, name: &str) -> PseudoId {
            let f = self.func();
            let sym = f.alloc_pseudo();
            f.add_pseudo(Pseudo::sym(sym, name.to_string()));
            let p = f.alloc_pseudo();
            let ptr = self.types.char_ptr_id;
            self.push(Instruction::sym_addr(p, sym, ptr));
            p
        }

        pub(crate) fn konst(&mut self, v: i128) -> PseudoId {
            self.func().create_const_pseudo(v)
        }

        /// A value nothing here defines: an argument, as far as any pass
        /// can tell.
        pub(crate) fn unknown(&mut self) -> PseudoId {
            let f = self.func();
            let p = f.alloc_pseudo();
            f.add_pseudo(Pseudo::arg(p, 0));
            p
        }

        pub(crate) fn op(&mut self, op: Opcode, a: PseudoId, b: PseudoId) -> PseudoId {
            let t = self.func().alloc_pseudo();
            let ulong = self.types.ulong_id;
            self.push(Instruction::binop(op, t, a, b, ulong, Bits::new(64)));
            t
        }

        pub(crate) fn select(&mut self, a: PseudoId, b: PseudoId) -> PseudoId {
            let cond = self.unknown();
            let t = self.func().alloc_pseudo();
            let ptr = self.types.char_ptr_id;
            self.push(Instruction::select(t, cond, a, b, ptr, Bits::new(64)));
            t
        }

        /// `target = phi(arms...)`, each arm through its `PhiSource`.
        pub(crate) fn phi_into(&mut self, target: PseudoId, arms: &[PseudoId]) {
            let ptr = self.types.char_ptr_id;
            let mut phi = Instruction::phi(target, ptr, Bits::new(64));
            for &arm in arms {
                let src = self.func().alloc_pseudo();
                self.push(Instruction::phi_source(src, arm, ptr, Bits::new(64)));
                phi.phi_list_mut().push((BasicBlockId(0), src));
            }
            self.push(phi);
        }

        /// A local `char name[size]`, and its address.
        pub(crate) fn local_array(&mut self, name: &str, size: usize) -> PseudoId {
            let arr = self.types.intern(Type::array(self.types.char_id, size));
            let f = self.func();
            let sym = f.alloc_pseudo();
            f.add_pseudo(Pseudo::sym(sym, name.to_string()));
            f.add_local(name, sym, arr, None, None);
            let p = f.alloc_pseudo();
            let ptr = self.types.char_ptr_id;
            self.push(Instruction::sym_addr(p, sym, ptr));
            p
        }

        /// `p[at] = v`, one `char` wide.
        pub(crate) fn store_byte(&mut self, p: PseudoId, at: i64, v: PseudoId) {
            let c = self.types.char_id;
            self.push(Instruction::store(v, p, at, c, Bits::new(8)));
        }

        pub(crate) fn fresh(&mut self) -> PseudoId {
            self.func().alloc_pseudo()
        }

        /// A call of `ret` to `known`, as the linearizer makes one, each
        /// argument passed as its own type.
        ///
        /// A fold that reads a variadic argument asks what type it was
        /// passed as -- `%s` takes a pointer -- so a test of one has to say.
        pub(crate) fn call_typed(
            &mut self,
            known: crate::parse::ast::LibFn,
            name: &str,
            args: &[(PseudoId, TypeId)],
            ret: TypeId,
        ) -> PseudoId {
            let t = self.func().alloc_pseudo();
            let (srcs, arg_types): (Vec<_>, Vec<_>) = args.iter().copied().unzip();
            let size = self.types.value_bits(ret);
            let mut call = Instruction::call(Some(t), name, srcs, arg_types, ret, size);
            call.extra_mut().known = Some(known);
            self.push(call);
            t
        }

        /// The same, with every argument passed as `unsigned long`.
        pub(crate) fn call(
            &mut self,
            known: crate::parse::ast::LibFn,
            name: &str,
            args: &[PseudoId],
            ret: TypeId,
        ) -> PseudoId {
            let ulong = self.types.ulong_id;
            let typed: Vec<_> = args.iter().map(|&a| (a, ulong)).collect();
            self.call_typed(known, name, &typed, ret)
        }

        /// What `string_len` answers for `p`.
        pub(crate) fn len(&self, p: PseudoId) -> Option<Len> {
            let bytes = ConstBytes::build(&self.module, &self.types);
            let f = &self.module.functions[0];
            let am = AddrMap::build(f);
            StrReader::new(&bytes, f, &am, &self.types).string_len(p)
        }

        /// What `string_len` answers for `p` reading local arrays too, as
        /// they are after the last instruction.
        pub(crate) fn len_here(&self, p: PseudoId) -> Option<Len> {
            let bytes = ConstBytes::build(&self.module, &self.types);
            let f = &self.module.functions[0];
            let am = AddrMap::build(f);
            let mi = crate::ir::memloc::ModuleInfo::build(&self.module, &self.types);
            let oracle = MemOracle::new(f, &self.types, &mi, &am);
            let locals = LocalBytes {
                oracle: &oracle,
                types: &self.types,
                site: (0, f.blocks[0].insns.len()),
                little_endian: true,
            };
            StrReader::new(&bytes, f, &am, &self.types)
                .with_locals(locals)
                .string_len(p)
        }

        /// The C string `string_at` finds at `p`.
        pub(crate) fn c_str(&self, p: PseudoId) -> Option<Vec<u8>> {
            let bytes = ConstBytes::build(&self.module, &self.types);
            let f = &self.module.functions[0];
            let am = AddrMap::build(f);
            let s = StrReader::new(&bytes, f, &am, &self.types).string_at(p)?;
            s.c_str().map(<[u8]>::to_vec)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::fixture::Fixture;
    use super::*;

    #[test]
    fn a_literal_reads_as_its_bytes_at_any_offset_inside_it() {
        let mut fx = Fixture::new();
        let lc = fx.literal("hello");
        let p = fx.addr(&lc);
        let four = fx.konst(4);
        let q = fx.op(Opcode::Add, p, four);
        let five = fx.konst(5);
        let end = fx.op(Opcode::Add, p, five);
        let six = fx.konst(6);
        let past = fx.op(Opcode::Add, p, six);
        assert_eq!(fx.c_str(p).as_deref(), Some(&b"hello"[..]));
        assert_eq!(fx.len(p), Some(Len::Const(5)));
        assert_eq!(fx.len(q), Some(Len::Const(1)));
        // The terminator is inside the object; one past it is not.
        assert_eq!(fx.len(end), Some(Len::Const(0)));
        assert_eq!(fx.len(past), None);
    }

    /// A `const` array is its initializer zero-filled to its size, and cut
    /// to it: `char s[3] = "abc"` has no terminator to find.
    #[test]
    fn a_const_array_is_its_initializer_to_its_size() {
        let mut fx = Fixture::new();
        fx.const_array("padded", 8, Initializer::String("ab".into()), |_| {});
        fx.const_array("cut", 3, Initializer::String("abc".into()), |_| {});
        let elements = vec![
            (ByteSize::new(0), Initializer::Int(b'x'.into())),
            (ByteSize::new(1), Initializer::Int(-1)),
        ];
        fx.const_array(
            "listed",
            4,
            Initializer::Array {
                elem_size: ByteSize::new(1),
                total_size: ByteSize::new(4),
                elements,
            },
            |_| {},
        );
        let padded = fx.addr("padded");
        let cut = fx.addr("cut");
        let listed = fx.addr("listed");
        assert_eq!(fx.len(padded), Some(Len::Const(2)));
        assert_eq!(fx.len(cut), None);
        assert_eq!(fx.c_str(listed).as_deref(), Some(&b"x\xff"[..]));
    }

    /// An object whose value may change reads as nothing: not `const`,
    /// `volatile`, weak, thread-local, or a tentative definition.
    #[test]
    fn an_object_that_may_change_is_not_read() {
        let mut fx = Fixture::new();
        let s = || Initializer::String("abc".into());
        fx.const_array("plain", 32, s(), |g| g.is_const = false);
        fx.const_array("weak", 4, s(), |g| g.symbol_attrs.weak = true);
        fx.const_array("tls", 4, s(), |g| g.is_thread_local = true);
        fx.const_array("tentative", 4, Initializer::None, |g| g.is_tentative = true);
        let vchar = fx.types.intern(crate::types::Type::with_modifiers(
            crate::types::TypeKind::Char,
            crate::types::TypeModifiers::VOLATILE | crate::types::TypeModifiers::CONST,
        ));
        let varr = fx.types.intern(crate::types::Type::array(vchar, 4));
        fx.const_array("volatile", 4, s(), |g| g.typ = varr);
        for name in ["plain", "weak", "tls", "tentative", "volatile"] {
            let p = fx.addr(name);
            assert_eq!(fx.len(p), None, "{name}");
        }
    }

    /// `p + i` of a string that fills its object is the whole length less
    /// `i`; an embedded terminator makes it depend on `i`, and refuses.
    #[test]
    fn a_variable_offset_subtracts_only_from_a_string_filling_its_object() {
        let mut fx = Fixture::new();
        let whole = fx.literal("abcd");
        let split = fx.literal("ab\0cd");
        let i = fx.unknown();
        let w = fx.addr(&whole);
        let two = fx.konst(2);
        let w2 = fx.op(Opcode::Add, w, two);
        let wi = fx.op(Opcode::Add, w2, i);
        let s = fx.addr(&split);
        let si = fx.op(Opcode::Add, s, i);
        assert_eq!(fx.len(wi), Some(Len::MinusOffset { len: 2, var: i }));
        assert_eq!(fx.len(si), None);
    }

    /// Every arm of a `Select` or a phi must agree; an arm that only comes
    /// back to the phi brings nothing new, so a loop over strings of one
    /// length has that length.
    #[test]
    fn arms_must_agree_and_a_loop_adds_nothing() {
        let mut fx = Fixture::new();
        let (foo, bar, four) = (fx.literal("foo"), fx.literal("bar"), fx.literal("four"));
        let (a, b, c) = (fx.addr(&foo), fx.addr(&bar), fx.addr(&four));
        let same = fx.select(a, b);
        let differ = fx.select(a, c);
        assert_eq!(fx.len(same), Some(Len::Const(3)));
        assert_eq!(fx.len(differ), None);

        // p = phi(a, q); q = cond ? p : b
        let p = fx.fresh();
        let q = fx.select(p, b);
        fx.phi_into(p, &[a, q]);
        assert_eq!(fx.len(p), Some(Len::Const(3)));

        // r = phi(a, s); s = cond ? r : c -- a loop that can bring "four".
        let r = fx.fresh();
        let s = fx.select(r, c);
        fx.phi_into(r, &[a, s]);
        assert_eq!(fx.len(r), None);
    }

    /// The longest of several strings is the longest any arm brings, a loop
    /// included; an arm whose string is not known leaves no bound, and
    /// neither does a pointer an unknown distance into a string.
    #[test]
    fn the_longest_of_several_strings() {
        let mut fx = Fixture::new();
        let (foo, four) = (fx.literal("foo"), fx.literal("four"));
        let (a, c) = (fx.addr(&foo), fx.addr(&four));
        let longest = |fx: &Fixture, p| {
            let bytes = ConstBytes::build(&fx.module, &fx.types);
            let f = &fx.module.functions[0];
            let am = AddrMap::build(f);
            StrReader::new(&bytes, f, &am, &fx.types).longest_len(p)
        };
        assert_eq!(longest(&fx, a), Some(3));
        let differ = fx.select(a, c);
        assert_eq!(longest(&fx, differ), Some(4));

        let r = fx.fresh();
        let s = fx.select(r, c);
        fx.phi_into(r, &[a, s]);
        assert_eq!(longest(&fx, r), Some(4));

        let u = fx.unknown();
        let unknown_arm = fx.select(a, u);
        assert_eq!(longest(&fx, unknown_arm), None);
        let i = fx.unknown();
        let into = fx.op(Opcode::Add, c, i);
        assert_eq!(longest(&fx, into), None);
    }

    /// A local array's string is read a byte at a time from the stores
    /// before the point asked about -- and only by a reader told to.
    #[test]
    fn a_local_array_reads_as_what_was_stored_in_it() {
        let mut fx = Fixture::new();
        let s = fx.local_array("s.0", 8);
        for (at, v) in [(0, b'n'), (1, b't'), (2, 0)] {
            let v = fx.konst(v.into());
            fx.store_byte(s, at, v);
        }
        let one = fx.konst(1);
        let s1 = fx.op(Opcode::Add, s, one);
        assert_eq!(fx.len_here(s), Some(Len::Const(2)));
        assert_eq!(fx.len_here(s1), Some(Len::Const(1)));
        assert_eq!(fx.len(s), None, "without the locals, nothing");

        // Both arms of a choice read the same local memory.
        let lit = fx.literal("ab");
        let l = fx.addr(&lit);
        let either = fx.select(s, l);
        assert_eq!(fx.len_here(either), Some(Len::Const(2)));
    }

    /// Every byte up to the terminator must be known; the array's end comes
    /// first when none is found; and an unknown offset into a local says
    /// nothing, however full its string is.
    #[test]
    fn a_local_array_refuses_what_it_does_not_know() {
        let mut fx = Fixture::new();
        let (a, z) = (fx.konst(b'a'.into()), fx.konst(0));
        let gap = fx.local_array("gap.0", 4);
        fx.store_byte(gap, 0, a);
        fx.store_byte(gap, 2, z);
        let full = fx.local_array("full.0", 2);
        fx.store_byte(full, 0, a);
        fx.store_byte(full, 1, a);
        let odd = fx.local_array("odd.0", 4);
        let u = fx.unknown();
        fx.store_byte(odd, 0, u);
        fx.store_byte(odd, 1, z);
        let ok = fx.local_array("ok.0", 4);
        fx.store_byte(ok, 0, a);
        fx.store_byte(ok, 1, z);
        let i = fx.unknown();
        let oki = fx.op(Opcode::Add, ok, i);
        for (what, p) in [("gap", gap), ("full", full), ("odd", odd), ("ok + i", oki)] {
            assert_eq!(fx.len_here(p), None, "{what}");
        }
        assert_eq!(fx.len_here(ok), Some(Len::Const(1)));
    }
}
