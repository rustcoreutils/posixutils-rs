//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT

//! Initializer and global declaration linearization

use super::linearize::*;
use super::{GlobalStorage, Initializer, SectionUse, SymbolAlias};
use crate::constexpr;
use crate::constexpr::ConstScope;
use crate::diag::error;
use crate::float::FloatVal;
use crate::parse::ast::{
    AliasForm, BinaryOp, Declaration, Designator, Expr, ExprKind, InitElement, UnaryOp,
};
use crate::strings::StringId;
use crate::symbol::Linkage;
use crate::target::ByteOrder;
use crate::token::lexer::Position;
use crate::types::{MemberInfo, Type, TypeId, TypeKind, TypeModifiers, TypeTable};
use crate::units::Bits;
use crate::units::ByteSize;
use std::collections::{BTreeMap, HashMap, HashSet};

/// Determine whether a declared object type is `const`-qualified for the
/// purpose of section selection.
///
/// For scalars/pointers/structs the top-level CONST modifier is decisive.
/// For arrays, C semantics put the qualifier on the element type (e.g.
/// `const int a[10]` declares an array of const int), but the array as
/// a whole must still be treated as read-only. We therefore look through
/// nested array types until we hit a non-array type.
pub(crate) fn is_const_object_type(types: &TypeTable, typ: TypeId) -> bool {
    let mut cur = typ;
    loop {
        if types.modifiers(cur).contains(TypeModifiers::CONST) {
            return true;
        }
        if types.kind(cur) == TypeKind::Array {
            if let Some(base) = types.base_type(cur) {
                cur = base;
                continue;
            }
        }
        return false;
    }
}

/// The bytes a bit-field's own bits occupy, as `(byte offset from the field's
/// own offset, the bits `value` puts there, the mask of the bits the field
/// owns)`.
///
/// Only the bytes the field's bits reach. Its access span is wider and
/// generally starts earlier -- `unsigned a:1` after a `char` sits at bit 8 of
/// a span based at byte 0 -- and writing the whole span would blank the
/// members sharing it.
///
/// `order` is the order the field's struct stores its scalars in, which
/// decides the end of each byte the field's bits are counted from: the least
/// significant for little-endian, the most significant for big-endian, where
/// the field's own most significant bit comes first.
fn bitfield_carrier_bytes(
    bit_offset: u32,
    bit_width: u32,
    value: i128,
    order: ByteOrder,
) -> Vec<(usize, u8, u8)> {
    // A field with no bits, or one no carrier could hold, occupies no byte.
    if bit_width == 0 || u64::from(bit_offset) + u64::from(bit_width) > 128 {
        return Vec::new();
    }
    let value = value as u128;
    let (lo, hi) = (bit_offset, bit_offset + bit_width);
    (lo / 8..hi.div_ceil(8))
        .map(|byte| {
            let (mut bits, mut mask) = (0u8, 0u8);
            for t in 0..8 {
                // Bit `t` of the byte, counted from its least significant,
                // is bit `place` of the object, counted in `order`.
                let place = match order {
                    ByteOrder::LittleEndian => byte * 8 + t,
                    ByteOrder::BigEndian => byte * 8 + 7 - t,
                };
                if !(lo..hi).contains(&place) {
                    continue;
                }
                // And bit `j` of the value, which runs up from the field's
                // first bit, or down from it.
                let j = match order {
                    ByteOrder::LittleEndian => place - lo,
                    ByteOrder::BigEndian => hi - 1 - place,
                };
                mask |= 1 << t;
                if (value >> j) & 1 != 0 {
                    bits |= 1 << t;
                }
            }
            (byte as usize, bits, mask)
        })
        .collect()
}

/// The bytes a bit-field member's own bits occupy, measured from the first
/// byte of the struct that declares it. `None` for anything but a bit-field.
fn bitfield_byte_span(member: &crate::types::StructMember) -> Option<std::ops::Range<usize>> {
    let r = member.bitfield()?.own_bytes();
    Some((r.start as usize)..(r.end as usize))
}

/// Give the carrier byte at `offset` of a struct initializer the bits `bits`
/// in place of the ones `mask` marks, leaving the neighbouring bit-fields
/// that share the byte as they are.
///
/// False when the byte is not a carrier byte the lowering wrote -- an entry
/// for an ordinary member covering it, or something other than an integer --
/// which leaves the caller to discard the earlier initializer whole.
fn replace_carrier_bits(
    fields: &mut Vec<(ByteSize, ByteSize, Initializer)>,
    offset: ByteSize,
    bits: u8,
    mask: u8,
) -> bool {
    match fields
        .iter()
        .position(|(off, size, _)| *off <= offset && offset < off.offset_by(*size))
    {
        Some(index) => {
            if (fields[index].0, fields[index].1) != (offset, ByteSize::new(1)) {
                return false;
            }
            let Initializer::Int(held) = fields[index].2 else {
                return false;
            };
            fields[index].2 = Initializer::Int(i128::from((held as u8 & !mask) | bits));
            true
        }
        None => {
            // The byte holds no bit-field the earlier initializer gave a
            // value to, so the bits around this field's are zero.
            fields.push((offset, ByteSize::new(1), Initializer::Int(i128::from(bits))));
            fields.sort_by_key(|(off, _, _)| *off);
            true
        }
    }
}

/// Name an expression the way a C programmer would, for a diagnostic.
///
/// The alternative these messages used was `{:?}` on the AST node, which
/// prints interned ids, `FloatVal` internals and a `Position` struct for every
/// subexpression -- pages of compiler internals for a one-line mistake.
fn describe_expr(kind: &ExprKind) -> &'static str {
    match kind {
        ExprKind::Call { .. } => "a function call",
        ExprKind::Assign { .. } => "an assignment",
        ExprKind::Unary {
            op: UnaryOp::PreInc | UnaryOp::PreDec,
            ..
        }
        | ExprKind::PostInc(_)
        | ExprKind::PostDec(_) => "an increment or decrement",
        ExprKind::Unary {
            op: UnaryOp::Deref, ..
        } => "a pointer dereference",
        ExprKind::Index { .. } => "an array subscript",
        ExprKind::Member { .. } => "a member access",
        ExprKind::Ident(_) => "the value of a variable",
        ExprKind::Comma { .. } => "a comma expression",
        ExprKind::Binary { .. } => "this arithmetic",
        ExprKind::Conditional { .. } | ExprKind::CondElvis { .. } => "this conditional",
        _ => "this expression",
    }
}

impl<'a> super::linearize::Linearizer<'a> {
    // Global declarations

    pub(crate) fn linearize_global_decl(&mut self, decl: &Declaration) {
        for declarator in &decl.declarators {
            // Use storage_class from declarator (extern, static, _Thread_local, etc.)
            // These are NOT stored in the type system
            let storage_class = declarator.storage_class;
            let name = self.symbol_name(declarator.symbol);

            // Skip typedef declarations - they don't define storage.
            if storage_class.contains(crate::types::StorageClass::TYPEDEF) {
                continue;
            }
            // Nor does a register variable, which is its register: one the
            // whole unit leaves alone.
            if storage_class.contains(crate::types::StorageClass::REGISTER) {
                let reg = self.symbols.get(declarator.symbol).global_register();
                if let Some(reg) = reg.filter(|r| !self.module.global_registers.contains(r)) {
                    self.module.global_registers.push(reg);
                }
                continue;
            }

            // A second name for a definition: neither storage of its own nor
            // a reference to storage elsewhere, so none of the paths below.
            if declarator.symbol_attrs.alias.is_some() {
                if declarator.init.is_some() {
                    crate::diag::error_args(
                        declarator.pos,
                        "'{0}' defined both normally and as 'alias' attribute",
                        &[&name],
                    );
                    continue;
                }
                if storage_class.contains(crate::types::StorageClass::THREAD_LOCAL) {
                    // Accessed as a thread-local, whatever it names.
                    self.module.extern_tls_symbols.insert(name.clone());
                }
                self.declare_alias(
                    &name,
                    &declarator.symbol_attrs,
                    storage_class.contains(crate::types::StorageClass::STATIC),
                    declarator.typ,
                    declarator.pos,
                );
                continue;
            }

            // Function declarations without bodies are external functions
            // Track them in extern_symbols so codegen uses GOT access
            if self.types.kind(declarator.typ) == TypeKind::Function {
                // Check if not defined in this module (forward refs will be
                // cleaned up later). An inline definition defines no symbol,
                // so the name is still a reference to one defined elsewhere --
                // or, made an alias, here -- with this declaration's
                // attributes.
                if !self.module.has_emitted_function(&name) {
                    self.module
                        .set_declared_symbol_attrs(&name, declarator.symbol_attrs.clone());
                    if declarator.fn_effect != crate::parse::ast::MemEffect::Unknown {
                        self.module
                            .declared_fn_effects
                            .insert(name.clone(), declarator.fn_effect);
                    }
                    self.module.extern_symbols.insert(name);
                } else {
                    self.module
                        .add_call_diagnostics(&name, &declarator.symbol_attrs.call_diagnostics);
                }
                continue;
            }

            // An `extern` declaration without an initializer defines no
            // storage, but is tracked so codegen can use GOT access on macOS.
            // Only add to extern_symbols if not already defined (handles both cases:
            // extern int x; int x = 1;  - x is defined, not extern
            // int x = 1; extern int x;  - x is defined, not extern)
            // With an initializer it is an external definition (C17 6.9.2p1,
            // `extern int i3 = 3;` in 6.9.2p4), defined below like any other.
            if storage_class.contains(crate::types::StorageClass::EXTERN)
                && declarator.init.is_none()
            {
                // Check if this symbol is already defined in globals
                if self.module.has_global(&name) {
                    // An attribute on a declaration after the definition is
                    // still the object's, as in gcc.
                    self.module
                        .set_symbol_attrs(&name, declarator.symbol_attrs.clone());
                } else {
                    self.module
                        .set_declared_symbol_attrs(&name, declarator.symbol_attrs.clone());
                    self.module.extern_symbols.insert(name.clone());
                    self.module.extern_object_align.insert(
                        name.clone(),
                        declarator
                            .explicit_align
                            .unwrap_or(self.types.align(declarator.typ).bytes() as u32),
                    );
                    self.module
                        .extern_object_types
                        .insert(name.clone(), declarator.typ);
                    // Track extern thread-local symbols separately for TLS access
                    if storage_class.contains(crate::types::StorageClass::THREAD_LOCAL) {
                        self.module.extern_tls_symbols.insert(name);
                    }
                }
                continue;
            }

            let init = declarator.init.as_ref().map_or(Initializer::None, |e| {
                self.ast_init_to_ir(e, declarator.typ)
            });

            // Internal linkage comes from `static` here or, for an `extern`
            // definition, from a prior `static` declaration (6.2.2p4).
            let is_static = storage_class.contains(crate::types::StorageClass::STATIC)
                || self.symbols.get(declarator.symbol).linkage == Linkage::Internal;

            // Track file-scope static variables for inline semantic checks
            if is_static {
                self.file_scope_statics.insert(name.clone());
            }

            // The definition takes over what the declarations before it asked
            // for -- `extern int x __attribute__((visibility("default")));`
            // then `int x = 1;` is a default-visibility `x`, which is how
            // CPython's PyAPI_DATA exports its objects -- and its own
            // attributes come last, so they win.
            let mut attrs = self
                .module
                .declared_symbol_attrs
                .remove(&name)
                .unwrap_or_default();
            attrs.merge(&declarator.symbol_attrs);
            self.module.extern_symbols.remove(&name);
            self.module.extern_object_align.remove(&name);
            self.module.extern_object_types.remove(&name);

            // Const-qualified at the object level. For arrays, the element type
            // carries the qualifier (e.g., `const int a[10]`), so look through
            // arrays to their element type.
            let is_const = is_const_object_type(self.types, declarator.typ);
            let storage = GlobalStorage {
                is_static,
                is_const,
                is_thread_local: storage_class.contains(crate::types::StorageClass::THREAD_LOCAL),
                is_tentative: declarator.init.is_none(),
            };
            self.module.define_global(
                self.types,
                &name,
                declarator.typ,
                init,
                declarator.explicit_align,
                storage,
            );
            let global_c_name = {
                let sym = self.symbols.get(declarator.symbol);
                sym.asm_label
                    .is_some()
                    .then(|| self.str(sym.name).to_string())
            };
            if let Some(global) = self.module.global_mut(&name) {
                global.decl_pos.get_or_insert(declarator.pos);
                if global_c_name.is_some() {
                    global.c_name = global_c_name;
                }
            }
            if attrs.section.is_some() {
                let shown = self
                    .str(self.symbols.get(declarator.symbol).name)
                    .to_string();
                self.record_section_definition(&name, declarator.pos, shown);
            }
            self.module.set_symbol_attrs(&name, attrs);
        }
    }

    /// Note where a definition placed in a named section was written, and
    /// its name as the program spells it -- the first definition of it, for
    /// a tentative one completed later.
    pub(crate) fn record_section_definition(&mut self, name: &str, pos: Position, shown: String) {
        self.section_definitions
            .entry(name.to_string())
            .or_insert((pos, shown));
    }

    /// Report a named section asked to hold definitions that cannot share
    /// one: writable data beside read-only data, data beside code, a
    /// thread-local beside an ordinary object. One ELF section has one set of
    /// flags, and the assembler would otherwise stop at the second with
    /// "changed section attributes" -- or, as `as` does for some pairs, give
    /// the section the first set silently.
    ///
    /// gcc's order, so the same pair is named: the functions claim their
    /// sections first, then the objects from the end of the unit back, and a
    /// section is reported once, at the definition that met another's claim.
    /// Mach-O sections carry no flags, so nothing conflicts there.
    pub(crate) fn check_section_conflicts(&self) {
        if self.target.os == crate::target::Os::MacOS || self.section_definitions.is_empty() {
            return;
        }
        let functions = self
            .module
            .functions
            .iter()
            .filter(|f| f.emit)
            .filter_map(|f| {
                Some((
                    f.symbol_attrs.section.as_deref()?,
                    &f.name,
                    SectionUse::Code,
                ))
            });
        let objects =
            self.module.globals.iter().rev().filter_map(|g| {
                Some((g.symbol_attrs.section.as_deref()?, &g.name, g.section_use()))
            });
        let mut claims: HashMap<&str, (&String, SectionUse)> = HashMap::new();
        let mut reported: HashSet<&str> = HashSet::new();
        for (section, name, asks) in functions.chain(objects) {
            let Some(&(owner, held)) = claims.get(section) else {
                claims.insert(section, (name, asks));
                continue;
            };
            if held.compatible(asks) || !reported.insert(section) {
                continue;
            }
            let at = |n: &String| self.section_definitions.get(n.as_str()).cloned();
            let Some((pos, shown)) = at(name) else {
                continue;
            };
            let (owner_pos, owner_shown) =
                at(owner).unwrap_or_else(|| (Position::default(), owner.clone()));
            crate::diag::error_args(
                pos,
                "'{0}' causes a section type conflict with '{1}'",
                &[&shown, &owner_shown],
            );
            crate::diag::note_args(owner_pos, "'{0}' was declared here", &[&owner_shown]);
        }
    }

    /// Convert an AST initializer expression to an IR Initializer
    ///
    /// This handles:
    /// - Scalar initializers (int, float, char literals)
    /// - String literals (for char arrays or char pointers)
    /// - Array initializers with designated and positional elements
    /// - Struct initializers with designated and positional fields
    /// - Address-of expressions (&symbol)
    /// - Nested initializers
    /// - Compound literals (C99 6.5.2.5)
    ///
    /// An address is as wide as a pointer, so an integer object narrower
    /// than one cannot hold it: gcc rejects `char k = (long)arr;` as not
    /// computable at load time, where emitting the relocation wrote eight
    /// bytes over a one-byte object and its neighbours.
    ///
    /// An address cannot be stored in reverse order -- the linker writes it
    /// in the target's -- so gcc refuses one for a reversed scalar, as
    /// [`Self::reject_address_in_reversed`] does for the other members of a
    /// reversed aggregate.
    pub(crate) fn ast_init_to_ir(&mut self, expr: &Expr, typ: TypeId) -> Initializer {
        let init = self.ast_init_in_native_order(expr, typ);
        if self.types.reverses_storage(typ) && init.holds_address() {
            error(self.expr_pos(expr), "initializer element is not constant");
            return Initializer::None;
        }
        self.in_storage_order(init, typ)
    }

    /// [`Self::ast_init_to_ir`], with the value in the target's byte order
    /// whatever order `typ` is stored in: what a bit-field's initializer
    /// needs, since its bits are placed by the struct's own lowering, and
    /// what a conversion or a conditional folds to before the one reversal
    /// at the end.
    fn ast_init_in_native_order(&mut self, expr: &Expr, typ: TypeId) -> Initializer {
        let init = self.ast_init_value(expr, typ);
        let is_address = matches!(
            init,
            Initializer::SymAddr(_) | Initializer::SymAddrOffset(..)
        );
        if is_address && !self.can_hold_address(typ) {
            self.reject_initializer(expr);
            return Initializer::None;
        }
        init
    }

    /// [`Self::ast_init_to_ir`] before the check that an address fits the
    /// object.
    fn ast_init_value(&mut self, expr: &Expr, typ: TypeId) -> Initializer {
        // An object of complex type needs both halves, whatever shape the
        // initializer takes, so it is handled before the by-expression arms
        // below -- several of which would otherwise match and keep only the
        // real part.
        if self.types.is_complex(typ) {
            if let Some(init) = self.complex_initializer(expr, typ) {
                return init;
            }
        }

        // GNU `&&a - &&b`: before the arithmetic fold below, which would give
        // up on the label addresses and diagnose them, or read one as a
        // non-null address for a `_Bool`.
        if let Some(init) = self.label_difference_init(expr, typ) {
            return init;
        }

        // An arithmetic object is initialized with the *object's* encoding,
        // whatever the constant's own type is (C17 6.7.9p11: the initializer
        // is converted as in assignment). `int c = 1.0 + 2.0;` stores 3, not
        // the IEEE bits of 3.0, and `double d = 1 + 2;` stores 3.0, not the
        // integer 3. Deciding that here, from the type, keeps every expression
        // arm below from having to decide it again -- and differently.
        if self.types.is_integer(typ) || self.types.is_float(typ) {
            if let Some(init) = self.fold_scalar_init(expr, typ, None) {
                return init;
            }
        }

        match &expr.kind {
            ExprKind::IntLit(v) => Initializer::Int(*v as i128),
            ExprKind::Int128Lit(v) => Initializer::Int(*v),
            ExprKind::FloatLit(v) => Initializer::Float(*v),
            ExprKind::CharLit(c) => Initializer::Int(*c as i128),

            // GNU `&&label` in a static initializer -- `static void *t[] =
            // {&&a, &&b};`, which is how an interpreter builds its dispatch
            // table. The label is a real assembler symbol, so this is the same
            // shape as a string-literal reference.
            //
            // Every initializer that reaches here has static storage duration,
            // so the function can no longer be copied: see
            // `Function::saves_label_in_static`.
            ExprKind::LabelAddr(label) => match self.take_label_address(*label, expr.pos) {
                Some(sym) => {
                    if let Some(func) = &mut self.state.current_func {
                        func.saves_label_in_static = true;
                    }
                    Initializer::SymAddr(sym)
                }
                None => Initializer::Int(0),
            },

            // String literal - for arrays, store as String; for pointers, create label reference
            ExprKind::StringLit(s) => {
                let type_kind = self.types.kind(typ);
                if type_kind == TypeKind::Array {
                    // char array - embed the string directly
                    Initializer::String(s.clone())
                } else {
                    // Pointer - create a string constant and reference it
                    Initializer::SymAddr(self.module.add_string(s.clone()))
                }
            }

            // `__func__` is a static array (C17 6.4.2.2p1), so its address is
            // an address constant: `static const char *p = __func__;`.
            ExprKind::FuncName if self.types.kind(typ) != TypeKind::Array => {
                Initializer::SymAddr(self.func_name_label())
            }

            // Prefixed string literals: embedded for an array, interned and
            // referenced otherwise.
            ExprKind::Utf16StringLit(units) => {
                if self.types.kind(typ) == TypeKind::Array {
                    Initializer::Utf16String(units.clone())
                } else {
                    let label = self.module.add_utf16_string(units.clone());
                    Initializer::SymAddr(label)
                }
            }

            // `wchar_t` is 4 bytes on every target, so a wide literal is laid
            // out exactly as a `char32_t` one.
            ExprKind::WideStringLit(units) | ExprKind::Utf32StringLit(units) => {
                if self.types.kind(typ) == TypeKind::Array {
                    Initializer::Utf32String(units.clone())
                } else {
                    let label = self.module.add_utf32_string(units.clone());
                    Initializer::SymAddr(label)
                }
            }

            // Negative literal (fast path for simple cases)
            ExprKind::Unary {
                op: UnaryOp::Neg,
                operand,
            } => match &operand.kind {
                ExprKind::IntLit(v) => Initializer::Int(-(*v as i128)),
                ExprKind::Int128Lit(v) => Initializer::Int(v.wrapping_neg()),
                ExprKind::FloatLit(v) => Initializer::Float(v.negated()),
                // For more complex expressions like -(1+2), try constant evaluation
                _ => {
                    // An arithmetic object folded above, at its own type; what
                    // is left is a negation initializing something else.
                    if let Some(val) = self.eval_const_init_expr(expr) {
                        Initializer::Int(val)
                    } else {
                        // Returning `Initializer::None` here would put the
                        // object in .bss and make it silently zero.
                        self.reject_initializer(expr);
                        Initializer::None
                    }
                }
            },

            // Address-of expression
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => {
                // Try to compute the address as symbol + offset
                if let Some((name, offset)) = self.eval_static_lvalue_address(operand) {
                    if offset == 0 {
                        Initializer::SymAddr(name)
                    } else {
                        Initializer::SymAddrOffset(name, offset)
                    }
                } else if let Some(val) = self.eval_const_init_expr(expr) {
                    // Not every address-of is a relocation: the address of a
                    // member of a null pointer is an integer constant, and a
                    // pointer object may be initialized with one.
                    Initializer::Int(val)
                } else {
                    // Returning `Initializer::None` here would put the object
                    // in .bss and make the pointer null, which is what made
                    // `&(struct P){1, 2}` segfault rather than fail to build.
                    self.reject_initializer(expr);
                    Initializer::None
                }
            }

            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } if expr.typ.is_some_and(|t| self.types.decays(t)) => {
                // C17 6.6p9: `*array` and `*func` decay to address constants.
                if let Some((name, offset)) = self.eval_static_rvalue_address(operand) {
                    if offset == 0 {
                        Initializer::SymAddr(name)
                    } else {
                        Initializer::SymAddrOffset(name, offset)
                    }
                } else {
                    self.reject_initializer(expr);
                    Initializer::None
                }
            }

            // A cast to `_Bool` asks whether the operand is zero, and an
            // address constant never is (C17 6.3.1.2): stripping the cast
            // initialized `int n = (_Bool)arr;` with the address itself.
            ExprKind::Cast {
                expr: inner,
                cast_type,
            } if self.types.kind(*cast_type) == TypeKind::Bool => {
                match self.const_condition(inner) {
                    Some(truth) => Initializer::Int(i128::from(truth)),
                    None => {
                        self.reject_initializer(expr);
                        Initializer::None
                    }
                }
            }

            // Cast expression: evaluate the inner expression at `cast_type` so
            // narrowing casts like `(unsigned int)(unsigned long)&x` or
            // `(char)(long)&x` reject relocatable addresses rather than
            // stripping the cast.
            ExprKind::Cast {
                expr: inner,
                cast_type,
            } => self.ast_init_in_native_order(inner, *cast_type),

            // Initializer list for arrays/structs
            ExprKind::InitList { elements } => self.ast_init_list_to_ir(elements, typ),

            // Compound literal in initializer context (C99 6.5.2.5)
            ExprKind::CompoundLiteral {
                typ: cl_type,
                elements,
            } => {
                // Check if compound literal type matches target type (ignoring
                // top-level qualifiers such as `const struct S`).
                if *cl_type == typ || self.types.types_compatible(*cl_type, typ) {
                    // Direct value - treat like InitList
                    self.ast_init_list_to_ir(elements, typ)
                } else if self.types.kind(typ) == TypeKind::Pointer {
                    // Pointer initialization - create anonymous static global
                    // and return its address
                    let anon_name = format!(".CL{}", self.compound_literal_counter);
                    self.compound_literal_counter += 1;

                    // Create the anonymous global
                    let init = self.new_static_object_init(elements, *cl_type);
                    self.module.add_global(&anon_name, *cl_type, init);

                    // Return address of the anonymous global
                    Initializer::SymAddr(anon_name)
                } else {
                    // Type mismatch - use the compound literal's own type
                    self.ast_init_list_to_ir(elements, *cl_type)
                }
            }

            // Identifier: an address constant when it names an array or a
            // function, which decay to their address (C17 6.3.2.1p3-4), or an
            // enum constant.
            //
            // The name's own type decides, not the type it initializes.
            // Asking the target made `long l = (long)f;` a diagnostic, when
            // it is as much a relocation as `long (*p)(void) = f;`, and made
            // `int *q = p;` for a pointer object `p` initialize `q` with the
            // address of `p` rather than reject a value read.
            ExprKind::Ident(symbol_id) => {
                // A frame local has no address a relocation can name, so its
                // array decays to nothing constant.
                let global = self
                    .types
                    .decays(self.expr_type(expr))
                    .then(|| self.global_name_of(*symbol_id))
                    .flatten();
                if let Some(name) = global {
                    Initializer::SymAddr(name)
                } else {
                    // Check if it's an enum constant
                    let sym = self.symbols.get(*symbol_id);
                    if let Some(val) = sym.enum_value {
                        Initializer::Int(val)
                    } else {
                        // Not an enum constant, and `fold_scalar_init` has
                        // already tried the `const`-object folding gcc does
                        // here -- so this reads the value of an object that
                        // has none to read, which 6.7.9p4 does not permit to
                        // initialize one with static storage duration.
                        // Returning `Initializer::None` put the object in .bss
                        // and said nothing, so `int v; int w = v;` silently
                        // became zero.
                        self.reject_initializer(expr);
                        Initializer::None
                    }
                }
            }

            // Binary add/sub with pointer operand → SymAddrOffset
            ExprKind::Binary {
                op: op @ (BinaryOp::Add | BinaryOp::Sub),
                left,
                right,
            } => {
                // Pure difference of two addresses into the same object.
                if *op == BinaryOp::Sub {
                    if let Some(diff) = self.pure_static_address_difference(left, right) {
                        return Initializer::Int(diff);
                    }
                }

                // Which side is an *address* value (not a pointer variable read
                // or scalar lvalue).
                let (ptr_expr, int_expr, is_sub) = if self.is_address_valued(left) {
                    (left.as_ref(), right.as_ref(), *op == BinaryOp::Sub)
                } else if self.is_address_valued(right) && *op == BinaryOp::Add {
                    (right.as_ref(), left.as_ref(), false)
                } else {
                    if let Some(val) = self.eval_const_init_expr(expr) {
                        return Initializer::Int(val);
                    }
                    self.reject_initializer(expr);
                    return Initializer::None;
                };

                // Evaluate the pointer side as a static rvalue address.
                if let Some((name, base_off)) = self.eval_static_rvalue_address(ptr_expr) {
                    if let Some(int_val) = self.eval_const_init_expr(int_expr) {
                        let Some(byte_offset) =
                            self.checked_ptr_byte_offset(ptr_expr, base_off, int_val, is_sub)
                        else {
                            error(
                                self.expr_pos(expr),
                                "overflow in pointer arithmetic initializer",
                            );
                            return Initializer::None;
                        };
                        if byte_offset == 0 {
                            Initializer::SymAddr(name)
                        } else {
                            Initializer::SymAddrOffset(name, byte_offset)
                        }
                    } else if let Some(val) = self.eval_const_init_expr(expr) {
                        Initializer::Int(val)
                    } else {
                        error(
                            self.expr_pos(expr),
                            "non-constant offset in pointer arithmetic initializer",
                        );
                        Initializer::None
                    }
                } else if let Some(val) = self.eval_const_init_expr(expr) {
                    Initializer::Int(val)
                } else {
                    error(
                        self.expr_pos(expr),
                        "non-constant pointer expression in global initializer",
                    );
                    Initializer::None
                }
            }

            // `a ?: b` in a static initializer. The condition is also the
            // value of the true arm, so folding it needs no temporary.
            ExprKind::CondElvis {
                cond, else_expr, ..
            } => {
                match self.const_condition(cond) {
                    Some(true) => return self.ast_init_in_native_order(cond, typ),
                    Some(false) => return self.ast_init_in_native_order(else_expr, typ),
                    None => self.reject_initializer(cond),
                }
                Initializer::None
            }

            // `cond ? a : b`, as CPython's _Py_LATIN1_CHR() writes it.
            ExprKind::Conditional {
                cond,
                then_expr,
                else_expr,
                ..
            } => {
                match self.const_condition(cond) {
                    Some(true) => return self.ast_init_in_native_order(then_expr, typ),
                    Some(false) => return self.ast_init_in_native_order(else_expr, typ),
                    None => self.reject_initializer(cond),
                }
                Initializer::None
            }

            // Other constant expressions: fold as integer constant or as a
            // static *rvalue* address (decaying array/function member, etc.).
            // Never take the address of a non-decaying lvalue such as `s.b`,
            // `arr[2]`, or `t.p`.
            _ => {
                if let Some(val) = self.eval_const_init_expr(expr) {
                    Initializer::Int(val)
                } else if let Some((name, offset)) = self.eval_static_rvalue_address(expr) {
                    if offset != 0 {
                        Initializer::SymAddrOffset(name, offset)
                    } else {
                        Initializer::SymAddr(name)
                    }
                } else {
                    self.reject_initializer(expr);
                    Initializer::None
                }
            }
        }
    }

    /// Build the initializer for an object of complex type.
    ///
    /// A complex value is two reals laid out end to end, which
    /// `Initializer::Struct` already describes, so no new variant is needed and
    /// `emit_float_initializer` handles every base width.
    fn complex_initializer(&mut self, expr: &Expr, typ: TypeId) -> Option<Initializer> {
        // `double _Complex z = {1.0};` -- a *scalar* initializer that happens
        // to be braced, because a complex type is a scalar type (C11 6.2.5p21).
        // Only the first element initializes the object; gcc warns "excess
        // elements in scalar initializer" for any others and ignores them, so
        // `{1.0, 2.0}` is 1.0 + 0.0i rather than 1.0 + 2.0i.
        let value = if let ExprKind::InitList { elements } = &expr.kind {
            &elements.first()?.value
        } else {
            expr
        };
        // Converted as in assignment (C17 6.7.9p11), from the initializer's
        // own type to the object's.
        let base = self.types.complex_base(typ);
        let (re, im) =
            constexpr::eval_complex_as(self, ConstScope::StaticInitializer, value, base)?;

        let base_bytes = self.types.byte_size(base);
        // A GNU complex integer's halves are integers. Emitting them as
        // floats laid an eight-byte floating image over a four-byte half, so
        // `_Complex int b = 8;` wrote past its own object and zeroed whatever
        // the frame had put next to it.
        let half = |v: FloatVal| {
            if self.types.is_integer(base) {
                // Already an integer of `base`'s range: converting it is exact.
                constexpr::float_to_integer(self.types, v, base).map(Initializer::Int)
            } else {
                Some(Initializer::Float(v))
            }
        };
        let (re_init, im_init) = (half(re)?, half(im)?);
        Some(Initializer::Struct {
            total_size: base_bytes
                .checked_mul(2)
                .expect("a complex type's size is twice its base's"),
            fields: vec![
                (ByteSize::ZERO, base_bytes, re_init),
                (base_bytes, base_bytes, im_init),
            ],
        })
    }

    /// Which way a constant controlling expression goes, or None if it is not
    /// a constant this compiler can fold.
    ///
    /// A conditional in a static initializer is folded rather than emitted, so
    /// its condition has to be decided here. Asking `eval_const_init_expr`
    /// alone made that test i128-only, which rejected
    /// `static double d = 1.5 ?: 2.5;` and `static const char *g = "a" ?: "b";`
    /// -- neither of which is an integer, and both of which C17 6.6 makes
    /// perfectly constant.
    fn const_condition(&self, cond: &Expr) -> Option<bool> {
        if let Some(truth) = constexpr::eval_truth(self, ConstScope::StaticInitializer, cond) {
            return Some(truth);
        }
        // An address constant. A string literal has storage of its own and the
        // address of an object or a function is never null, so all of these are
        // true without needing a value.
        match &cond.kind {
            ExprKind::StringLit(_)
            | ExprKind::FuncName
            | ExprKind::WideStringLit(_)
            | ExprKind::Utf16StringLit(_)
            | ExprKind::Utf32StringLit(_) => Some(true),
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                ..
            } => Some(true),
            // A bare identifier is an address constant only when it decays --
            // an array or a function. Anything else is an object's *value*,
            // which is not a constant expression at file scope.
            ExprKind::Ident(_) => self.types.decays(cond.typ?).then_some(true),
            // A conversion between pointer types keeps a null pointer null
            // and any other pointer non-null (C17 6.3.2.3p4).
            ExprKind::Cast { expr: inner, .. }
                if self.types.kind(cond.typ?) == TypeKind::Pointer =>
            {
                self.const_condition(inner)
            }
            _ => None,
        }
    }

    /// gcc.dg/sso-1.c: an address constant cannot initialize a member of a
    /// struct or union stored in reverse order -- gcc refuses it whether the
    /// member is a pointer (which it stores natively) or an array of them.
    /// A member that is itself a struct or union, or an array of them, has
    /// its own order, and its own members answer to it. `init` is the
    /// member's initializer, which is dropped once refused.
    fn reject_address_in_reversed(
        &self,
        aggregate: TypeId,
        member: TypeId,
        init: Initializer,
        pos: Position,
    ) -> Initializer {
        let reversed = self
            .types
            .composite(aggregate)
            .is_some_and(|c| c.reverse_order);
        let mut element = member;
        while self.types.kind(element) == TypeKind::Array {
            element = self.types.base_type(element).unwrap_or(self.types.int_id);
        }
        if !reversed
            || matches!(self.types.kind(element), TypeKind::Struct | TypeKind::Union)
            || !init.holds_address()
        {
            return init;
        }
        error(pos, "initializer element is not constant");
        Initializer::None
    }

    /// Report an initializer that is not a constant expression we can fold:
    /// gcc's words, then which part of the expression is to blame.
    fn reject_initializer(&self, expr: &Expr) {
        error(
            self.expr_pos(expr),
            &format!(
                "initializer element is not constant: {} is not a constant expression",
                describe_expr(&expr.kind)
            ),
        );
    }

    /// Fold a constant expression into an initializer for an *arithmetic*
    /// object of type `typ` -- a bit-field of `bit_width` bits, when it
    /// initializes one -- converting as an assignment would.
    ///
    /// Returns None when the expression is not a constant this compiler can
    /// fold, leaving the caller's own diagnostics to run.
    fn fold_scalar_init(
        &mut self,
        expr: &Expr,
        typ: TypeId,
        bit_width: Option<u32>,
    ) -> Option<Initializer> {
        if self.types.is_float(typ) {
            let wrap = |val| {
                if self.types.kind(typ) == TypeKind::Float128 {
                    Initializer::Float128(val)
                } else {
                    Initializer::Float(val)
                }
            };
            // Converted as in assignment (C17 6.7.9p11), from the
            // initializer's own type: `double d = 0.1f;` holds 0.1f widened,
            // not 0.1, and a `double` signalling NaN initializing a `long
            // double` is quieted as the conversion at run time quiets it. An
            // integer constant is exact however wide it is, and rounds once:
            // `long double x = 1;`. A complex constant gives its real part.
            let val = constexpr::eval_as_float(self, ConstScope::StaticInitializer, expr, typ)?;
            return Some(wrap(val));
        }

        // Converting to `_Bool` is not a truncation: every non-zero value
        // becomes 1, so 0.5 is `true` where `(int)0.5` is 0 (C17 6.3.1.2).
        // An address constant is never null, so it is `true` too: an array
        // or a function initializing a `_Bool` took the address's low byte,
        // which is 0 for one aligned to 256.
        let is_bool = self.types.kind(typ) == TypeKind::Bool;
        if is_bool {
            if let Some(truth) = self.const_condition(expr) {
                return Some(Initializer::Int(i128::from(truth)));
            }
        }

        // Converted to the object's type, which the emitted data has to
        // hold: `char z = 300;` is 44, not a `.byte 300` for the assembler
        // to truncate.
        if let Some(val) = self.eval_const_init_expr(expr) {
            return Some(Initializer::Int(
                self.convert_integer_constant(expr, val, typ, bit_width),
            ));
        }
        // C17 6.3.1.4: converting a floating constant to an integer type
        // discards the fractional part; a complex one converts its real part.
        let v = match constexpr::eval_as_integer(self, ConstScope::StaticInitializer, expr, typ)? {
            constexpr::IntConversion::InRange(v) => return Some(Initializer::Int(v)),
            constexpr::IntConversion::Saturated(v) => v,
        };
        // Out of range, where C gives no value: gcc's, with gcc's warning.
        self.warn_saturated_conversion(expr, typ);
        Some(Initializer::Int(v))
    }

    /// gcc's warning for a floating constant that an implicit conversion
    /// takes out of the range of the integer type `typ`, folding it to the
    /// saturated value. An explicit cast says the program means it, and gcc
    /// is silent there.
    pub(crate) fn warn_saturated_conversion(&self, expr: &Expr, typ: TypeId) {
        let to = self.types.gcc_type_name(typ, Some(self.strings));
        self.warn_changed_conversion(expr, "overflow in conversion", &to, None);
    }

    /// `value`, the value of the integer constant expression `expr`,
    /// converted to the integer type `to` -- a bit-field of `bit_width` bits,
    /// when it initializes or is assigned to one -- as an implicit conversion
    /// converts it: modulo 2^N, which C17 6.3.1.3p3 leaves to the
    /// implementation and gcc defines. `_Bool` asks whether it is zero
    /// (6.3.1.2).
    ///
    /// The one place the conversion of an integer constant is decided, so
    /// that what a static initializer emits and what gcc's `-Woverflow` says
    /// about it cannot disagree. gcc warns when the value fits neither the
    /// target type nor the other signedness of its width -- `char c = 300;`,
    /// `unsigned char u = -129;` -- and is silent on `unsigned u = -1;` and
    /// `signed char c = 200;`, unless `-pedantic` and the conversion narrows,
    /// where it warns on the second as well.
    pub(crate) fn convert_integer_constant(
        &self,
        expr: &Expr,
        value: i128,
        to: TypeId,
        bit_width: Option<u32>,
    ) -> i128 {
        if self.types.kind(to) == TypeKind::Bool {
            return i128::from(value != 0);
        }
        let full = self.types.value_bits(to);
        let bits = bit_width.map_or(full, |w| Bits::new(w.min(full.get())));
        let unsigned = self.types.is_unsigned(to);
        let converted = constexpr::reduce_to_width(value, bits.get(), unsigned);
        if converted == value {
            return converted;
        }
        let Some(from) = expr.typ.filter(|&t| self.types.is_integer(t)) else {
            return converted;
        };
        let fits_signed = constexpr::reduce_to_width(value, bits.get(), false) == value;
        let fits_unsigned = constexpr::reduce_to_width(value, bits.get(), true) == value;
        let prefix = if unsigned {
            if fits_signed {
                // A change of sign only, which is `-Wsign-conversion`'s.
                return converted;
            }
            if self.types.is_unsigned(from) {
                "conversion"
            } else {
                "unsigned conversion"
            }
        } else if !fits_unsigned || (crate::diag::pedantic() && self.types.value_bits(from) != bits)
        {
            "overflow in conversion"
        } else {
            return converted;
        };
        let to_name = if bits < full {
            self.types.gcc_bitfield_type_name(bits.get(), unsigned)
        } else {
            self.types.gcc_type_name(to, Some(self.strings))
        };
        let values = format!("'{value}' to '{converted}'");
        self.warn_changed_conversion(expr, prefix, &to_name, Some(&values));
        converted
    }

    /// gcc's `-Woverflow` warning for a constant `expr` that an implicit
    /// conversion to the type named `to` changes, worded by `prefix`, and
    /// naming the value before and after when `values` gives them.
    fn warn_changed_conversion(&self, expr: &Expr, prefix: &str, to: &str, values: Option<&str>) {
        let from = expr.typ.map_or_else(String::new, |t| {
            self.types.gcc_type_name(t, Some(self.strings))
        });
        let mut msg = format!("{prefix} from '{from}' to '{to}' changes value");
        if let Some(values) = values {
            msg.push_str(" from ");
            msg.push_str(values);
        }
        crate::diag::group_warning(constexpr::OVERFLOW_WARNING, self.expr_pos(expr), &msg);
    }

    /// [`Self::convert_integer_constant`]'s warning for an implicit
    /// conversion in code -- initialization, assignment, `return`, a
    /// prototyped argument -- of an `expr` that is an integer constant
    /// expression, where the conversion itself is an instruction.
    pub(crate) fn warn_converted_integer_constant(
        &self,
        expr: &Expr,
        to: TypeId,
        bit_width: Option<u32>,
    ) {
        let t = self.types;
        let integer = |typ: TypeId| t.is_integer(typ) && !t.is_complex(typ);
        if !expr.typ.is_some_and(integer) || !integer(to) {
            return;
        }
        if let Some(value) = constexpr::eval(self, ConstScope::Standard, expr) {
            self.convert_integer_constant(expr, value, to, bit_width);
        }
    }

    /// The position to report for `expr`.
    ///
    /// `linearize_global_decl` has no statement to set `current_pos` from, so
    /// at file scope it stays `None` and a diagnostic reads `file:0`. The
    /// expression carries its own position; prefer it.
    pub(crate) fn expr_pos(&self, expr: &Expr) -> Position {
        if expr.pos != Position::default() {
            expr.pos
        } else {
            self.state.current_pos.unwrap_or_default()
        }
    }

    /// Does `element`, landing in a subobject of type `target_type`, start
    /// brace elision into it? See [`crate::parse::ast::is_brace_elision_candidate`].
    pub(crate) fn is_brace_elision_candidate(
        &self,
        element: &InitElement,
        target_type: TypeId,
    ) -> bool {
        crate::parse::ast::is_brace_elision_candidate(self.types, element, target_type)
    }

    /// Consume elements from `elements[elem_idx..]` via brace elision to fill
    /// an aggregate `target_type`. Returns the collected sub-elements.
    /// Advances `elem_idx` past the consumed elements.
    pub(crate) fn consume_brace_elision(
        &self,
        elements: &[InitElement],
        elem_idx: &mut usize,
        target_type: TypeId,
    ) -> Vec<InitElement> {
        let span =
            crate::parse::ast::brace_elision_span(self.types, elements, *elem_idx, target_type);
        *elem_idx = span.end;
        elements[span]
            .iter()
            .map(|e| InitElement {
                designators: vec![],
                value: e.value.clone(),
            })
            .collect()
    }

    /// Group array init elements by index, handling designators, brace elision,
    /// and nested InitList flattening. Shared between static and runtime paths.
    ///
    /// `array_typ` is the array being initialized, not its element type: the
    /// bound is needed as well as the element type, because an initializer
    /// past the last element is excess (C17 6.7.9p2) and must be *discarded*.
    /// Grouping it anyway gave it an offset beyond the object and both lowering
    /// paths then wrote there -- `int a[2] = {1, 2, 3};` stored the 3 over
    /// whatever the frame put after `a`, and the file-scope form emitted a
    /// third `.long` under a two-element symbol. c17 already warns about the
    /// excess element; this is where it stops mattering.
    /// Expand a string literal initializing a 1-D character/integer array into
    /// per-element designated integer literals so later overrides into the same
    /// slot (`char bb[2][3] = {"ab", [0][1] = 'z'};`) overlay individual code
    /// units on both static and automatic paths.
    fn expand_string_init_elements(
        &self,
        str_expr: &Expr,
        arr_typ: TypeId,
    ) -> Option<Vec<InitElement>> {
        if self.types.kind(arr_typ) != TypeKind::Array {
            return None;
        }
        let char_typ = self.types.base_type(arr_typ)?;
        if !self.types.is_integer(char_typ) {
            return None;
        }
        let units = Self::string_literal_units(&str_expr.kind)?;
        let cap = self
            .types
            .array_extent(arr_typ)
            .known()
            .map_or(units.len() + 1, |n| n.to_usize());
        let mut out = Vec::with_capacity(cap.min(units.len() + 1));
        for (i, &unit) in units.iter().take(cap).enumerate() {
            out.push(InitElement {
                designators: vec![Designator::Index(i as i64)],
                value: Box::new(Expr::typed(
                    ExprKind::IntLit(unit as i64),
                    char_typ,
                    str_expr.pos,
                )),
            });
        }
        if units.len() < cap {
            out.push(InitElement {
                designators: vec![Designator::Index(units.len() as i64)],
                value: Box::new(Expr::typed(ExprKind::IntLit(0), char_typ, str_expr.pos)),
            });
        }
        Some(out)
    }

    pub(crate) fn group_array_init_elements(
        &self,
        elements: &[InitElement],
        array_typ: TypeId,
    ) -> ArrayInitGroups {
        let elem_type = self.types.base_type(array_typ).unwrap_or(self.types.int_id);

        // Only an `Unknown` bound is sized by this initializer (`int a[]` or a
        // flexible array member). A GNU zero-length array (`Known(0)`) has
        // known capacity 0 (`LINB-10`).
        let last_index = self
            .types
            .array_extent(array_typ)
            .known()
            .map(|n| n.to_i64() - 1);
        let in_bounds = |idx: i64| last_index.is_none_or(|last| (0..=last).contains(&idx));

        let mut element_lists: HashMap<i64, Vec<InitElement>> = HashMap::new();
        let mut element_indices: Vec<i64> = Vec::new();
        let mut current_idx: i64 = 0;
        let mut elem_idx = 0;

        while elem_idx < elements.len() {
            let element = &elements[elem_idx];
            let (element_index, span_end, index_pos) =
                crate::parse::ast::array_slot(&element.designators, &mut current_idx);

            let remaining_designators = match index_pos {
                Some(pos) => element.designators[pos + 1..].to_vec(),
                None => element.designators.clone(),
            };

            // Brace elision (C99 6.7.8p20): positional scalar for aggregate element
            if remaining_designators.is_empty()
                && self.is_brace_elision_candidate(element, elem_type)
            {
                // Consumed either way: the elements belong to this slot, and
                // leaving them in the list would make the next iteration read
                // them as initializers for the enclosing array.
                let mut sub_elements =
                    self.consume_brace_elision(elements, &mut elem_idx, elem_type);
                if !in_bounds(element_index) {
                    continue;
                }
                let entry = element_lists.entry(element_index).or_insert_with(|| {
                    element_indices.push(element_index);
                    Vec::new()
                });
                // Over what an earlier element -- a range -- put in the slot,
                // the elided values start again at its first subobject, and
                // overwrite only as far as they go: gcc's `{[0 ... 2] = {1,
                // 2, 3}, [1] = 7}` leaves `{7, 2, 3}` in the middle.
                if !entry.is_empty() {
                    if let Some(first) = sub_elements.first_mut() {
                        first.designators =
                            crate::parse::ast::first_subobject(self.types, elem_type)
                                .into_iter()
                                .collect();
                    }
                }
                entry.extend(sub_elements);
                continue;
            }

            // A GNU range `[lo ... hi] = v` initializes every element it
            // covers with the same value, so it becomes one entry per element.
            // Expanding here keeps both lowering paths -- the static data
            // image and the runtime stores -- unchanged, and matches how c17
            // already lowers a bulk initializer element by element.
            //
            // A range is clamped rather than dropped whole, so that
            // `[0 ... 4] = 1` on a three-element array still initializes the
            // three elements the array has. Clamping the high endpoint also
            // keeps the loop off the excess indices rather than walking one
            // iteration per discarded element, which matters for an endpoint
            // far past the array.
            // `[i].m = v` addresses part of the slot, and the positional
            // elements after it that continue inside the slot or elide into
            // its part (6.7.9p17, p20) go with it.
            let span = if remaining_designators.is_empty() {
                elem_idx..elem_idx + 1
            } else {
                crate::parse::ast::designated_span(
                    self.types,
                    elements,
                    elem_idx,
                    elem_type,
                    &remaining_designators,
                )
            };
            let continuation = &elements[span.start + 1..span.end];
            let span_end = last_index.map_or(span_end, |last| span_end.min(last));
            if in_bounds(element_index) {
                for target_index in element_index..=span_end {
                    let entry = element_lists.entry(target_index).or_insert_with(|| {
                        element_indices.push(target_index);
                        Vec::new()
                    });

                    if remaining_designators.is_empty() {
                        // Top-level 1-D char/int array initialized with a
                        // string literal alongside later designated overrides
                        // (`char b[4] = {"ab", [1] = 'z'};`): expand code units
                        // across element slots so subsequent designators
                        // overlay individual characters.
                        if self.types.is_integer(elem_type)
                            && element_index == 0
                            && elements.len() > 1
                        {
                            if let Some(units) = Self::string_literal_units(&element.value.kind) {
                                let cap = last_index
                                    .map(|last| (last + 1) as usize)
                                    .unwrap_or(units.len() + 1);
                                for (i, &unit) in units.iter().take(cap).enumerate() {
                                    let idx = i as i64;
                                    let slot = element_lists.entry(idx).or_insert_with(|| {
                                        element_indices.push(idx);
                                        Vec::new()
                                    });
                                    slot.clear();
                                    slot.push(InitElement {
                                        designators: Vec::new(),
                                        value: Box::new(Expr::typed(
                                            ExprKind::IntLit(unit as i64),
                                            elem_type,
                                            element.value.pos,
                                        )),
                                    });
                                }
                                if units.len() < cap {
                                    let idx = units.len() as i64;
                                    let slot = element_lists.entry(idx).or_insert_with(|| {
                                        element_indices.push(idx);
                                        Vec::new()
                                    });
                                    slot.clear();
                                    slot.push(InitElement {
                                        designators: Vec::new(),
                                        value: Box::new(Expr::typed(
                                            ExprKind::IntLit(0),
                                            elem_type,
                                            element.value.pos,
                                        )),
                                    });
                                }
                                continue;
                            }
                        }
                        // The value initializes the whole slot -- a braced
                        // list, a string for a character array, a scalar --
                        // so it replaces whatever an earlier element, a
                        // range, put there (C17 6.7.9p19). Appended, Linux's
                        // `{[0 ... 63] = "??", [2] = "rd"}` gave the slot two
                        // strings, and the second was "not constant".
                        entry.clear();
                        match &element.value.kind {
                            ExprKind::InitList {
                                elements: nested_elements,
                            } => {
                                entry.extend(nested_elements.clone());
                                continue;
                            }
                            ExprKind::CompoundLiteral {
                                typ: cl_type,
                                elements: nested_elements,
                            } if matches!(
                                self.types.kind(elem_type),
                                TypeKind::Struct
                                    | TypeKind::Union
                                    | TypeKind::Array
                                    | TypeKind::Vector
                            ) && self.types.types_compatible(*cl_type, elem_type) =>
                            {
                                entry.extend(nested_elements.clone());
                                continue;
                            }
                            _ => {}
                        }
                    } else if entry.len() == 1 && entry[0].designators.is_empty() {
                        // If a string literal initialized this 1-D character
                        // array slot and a later designator overrides into it
                        // (`char bb[2][3] = {"ab", [0][1] = 'z'};`), expand
                        // the string into per-character elements first.
                        if let Some(expanded) =
                            self.expand_string_init_elements(&entry[0].value, elem_type)
                        {
                            *entry = expanded;
                        }
                    }

                    entry.push(InitElement {
                        designators: remaining_designators.clone(),
                        value: element.value.clone(),
                    });
                    // A range is continued in its last element alone.
                    if target_index == span_end {
                        entry.extend(continuation.iter().cloned());
                    }
                }
            }
            elem_idx = span.end;
        }

        element_indices.sort();
        ArrayInitGroups {
            element_lists,
            indices: element_indices,
        }
    }

    /// Walk struct/union init elements and produce field visits.
    /// Handles positional iteration, anonymous struct continuation, designators,
    /// and brace elision. Shared between static and runtime init paths.
    pub(crate) fn walk_struct_init_fields(
        &self,
        typ: TypeId,
        members: &[crate::types::StructMember],
        is_union: bool,
        elements: &[InitElement],
    ) -> Vec<StructFieldVisit> {
        let mut visits = Vec::new();
        let mut current_field_idx = 0;
        let mut anon_cont: Option<AnonContinuation> = None;
        let mut elem_idx = 0;

        while elem_idx < elements.len() {
            let element = &elements[elem_idx];
            if element.designators.is_empty() {
                // Positional: check anonymous struct continuation, then next member
                let mut member = None;
                let mut member_index = None;
                if anon_cont.is_some() {
                    // A continuation is filling the anonymous aggregate at
                    // `outer_idx`, so that is the member this element lands in.
                    member_index = anon_cont.as_ref().map(|cont| cont.outer_idx);
                    member =
                        self.get_anon_continuation_member(&mut anon_cont, &mut current_field_idx);
                    if member.is_none() {
                        member_index = None;
                    }
                }
                if member.is_none() {
                    let picked =
                        self.next_positional_member(members, is_union, &mut current_field_idx);
                    member_index = picked.as_ref().map(|(_, index)| *index);
                    member = picked.map(|(member, _)| member);
                }
                let Some(member) = member else {
                    elem_idx += 1;
                    continue;
                };
                let field_size = self.types.byte_size(member.typ).to_usize();

                // Brace elision: scalar for aggregate member
                let kind = if self.is_brace_elision_candidate(element, member.typ) {
                    let sub_elements =
                        self.consume_brace_elision(elements, &mut elem_idx, member.typ);
                    StructFieldVisitKind::BraceElision(sub_elements)
                } else {
                    elem_idx += 1;
                    StructFieldVisitKind::Expr(element.value.clone())
                };
                visits.push(StructFieldVisit {
                    offset: member.offset.to_usize(),
                    typ: member.typ,
                    field_size,
                    kind,
                    bitfield: member.bitfield,
                    member_index,
                    unions: UnionMembers::default(),
                    quals: member.quals,
                });
                continue;
            }

            // Designated path
            let resolved = self.resolve_designator_chain(typ, 0, &element.designators);
            let Some(ResolvedDesignator {
                offset,
                typ: field_type,
                bitfield,
                unions,
                quals,
            }) = resolved
            else {
                elem_idx += 1;
                continue;
            };
            let mut member_index = None;
            // An anonymous member named by its place: the next positional
            // element takes the member after it.
            if let Some(Designator::Member(position)) = element.designators.first() {
                member_index = Some(*position);
                current_field_idx = position + 1;
                anon_cont = None;
            }
            if let Some(Designator::Field(name)) = element.designators.first() {
                if let Some(result) = self.member_index_for_designator(members, *name) {
                    match result {
                        MemberDesignatorResult::Direct(next_idx) => {
                            member_index = Some(next_idx - 1);
                            current_field_idx = next_idx;
                            anon_cont = None;
                        }
                        MemberDesignatorResult::Anonymous { outer_idx, levels } => {
                            member_index = Some(outer_idx);
                            current_field_idx = outer_idx;
                            anon_cont = Some(AnonContinuation { outer_idx, levels });
                        }
                    }
                }
            }
            let field_size = self.types.byte_size(field_type).to_usize();
            // `.m = v, w` elides braces into `m` as a positional `v, w` would.
            let kind = if self.is_brace_elision_candidate(element, field_type) {
                let sub_elements = self.consume_brace_elision(elements, &mut elem_idx, field_type);
                StructFieldVisitKind::BraceElision(sub_elements)
            } else {
                elem_idx += 1;
                StructFieldVisitKind::Expr(element.value.clone())
            };
            visits.push(StructFieldVisit {
                offset,
                typ: field_type,
                field_size,
                kind,
                bitfield,
                member_index,
                unions,
                quals,
            });
        }

        visits
    }

    /// Drop every visit that initializes a flexible array member where gcc
    /// does not allow one to be, reporting each at its initializer.
    ///
    /// Initializing a flexible array member at all is a GNU extension (C17
    /// 6.7.2.1p18 gives it no storage); see [`fam_init_violation`] for where
    /// gcc draws the line. A dropped visit leaves the object's bytes as if
    /// the member had not been named, so nothing further is reported.
    pub(crate) fn admit_fam_visits(
        &self,
        visits: &mut Vec<StructFieldVisit>,
        members: &[crate::types::StructMember],
        storage: InitStorage,
    ) {
        visits.retain(|visit| {
            let Some(message) = self
                .fam_init_form(visit, members)
                .and_then(|form| fam_init_violation(form, storage))
            else {
                return true;
            };
            error(self.visit_pos(visit), &gettextrs::gettext(message));
            false
        });
    }

    /// How `visit` initializes a flexible array member, or `None` if it
    /// initializes some other member.
    fn fam_init_form(
        &self,
        visit: &StructFieldVisit,
        members: &[crate::types::StructMember],
    ) -> Option<FamInit> {
        let member = members.get(visit.member_index?)?;
        if !self.types.is_flexible_array_member(member) {
            return None;
        }
        let form = match &visit.kind {
            // A designator into the member, `.s[1] = c`, initializes elements.
            StructFieldVisitKind::Expr(expr) if self.types.is_incomplete_array(visit.typ) => {
                match &expr.kind {
                    ExprKind::InitList { elements } if elements.is_empty() => FamInit::Empty,
                    ExprKind::InitList { elements } => match elements.as_slice() {
                        [only] if only.designators.is_empty() && only.value.is_string_literal() => {
                            FamInit::String
                        }
                        _ => FamInit::Elements,
                    },
                    _ if expr.is_string_literal() => FamInit::String,
                    _ => FamInit::Elements,
                }
            }
            _ => FamInit::Elements,
        };
        Some(form)
    }

    /// The position of the initializer a visit stands for.
    fn visit_pos(&self, visit: &StructFieldVisit) -> Position {
        match &visit.kind {
            StructFieldVisitKind::Expr(expr) => self.expr_pos(expr),
            StructFieldVisitKind::BraceElision(elements) => elements
                .first()
                .map_or(self.state.current_pos.unwrap_or_default(), |e| {
                    self.expr_pos(&e.value)
                }),
        }
    }

    /// The member each union inside the subobject a visit initializes comes
    /// to hold, by byte offset within the object being initialized.
    ///
    /// Answered from the initializer list rather than from the lowered
    /// `Initializer`, so that the static and the automatic path get the same
    /// answer from the same walk. Both need it to resolve a later initializer
    /// naming something inside a union against this one: only where the union
    /// still holds the same member does the rest of that member survive.
    pub(crate) fn held_union_members(
        &self,
        typ: TypeId,
        kind: &StructFieldVisitKind,
        base: usize,
    ) -> UnionMembers {
        let mut held = UnionMembers::default();
        // The walk costs a second pass over the initializer, so it is only
        // made where there is a union to find.
        if self.type_holds_union(typ) {
            self.record_held_unions_of(typ, kind, base, &mut held);
        }
        held
    }

    /// Whether an object of type `typ` has a union anywhere inside it, itself
    /// included. Pointers are not looked through, so this terminates on the
    /// self-referential types C allows.
    fn type_holds_union(&self, typ: TypeId) -> bool {
        match self.types.kind(typ) {
            TypeKind::Union => true,
            TypeKind::Struct => self.types.composite(typ).is_some_and(|composite| {
                composite
                    .members
                    .iter()
                    .any(|member| self.type_holds_union(member.typ))
            }),
            TypeKind::Array => self
                .types
                .base_type(typ)
                .is_some_and(|elem| self.type_holds_union(elem)),
            _ => false,
        }
    }

    fn record_held_unions(
        &self,
        typ: TypeId,
        elements: &[InitElement],
        base: usize,
        held: &mut UnionMembers,
    ) {
        match self.types.kind(typ) {
            TypeKind::Struct | TypeKind::Union => {
                let Some(composite) = self.types.composite(typ) else {
                    return;
                };
                let members = composite.members.clone();
                let is_union = self.types.kind(typ) == TypeKind::Union;
                let visits = self.walk_struct_init_fields(typ, &members, is_union, elements);
                if is_union {
                    // Each element of a union's initializer list replaces what
                    // the one before it put there, so the union ends up
                    // holding whichever member the last of them named.
                    if let Some(index) = visits.last().and_then(|visit| visit.member_index) {
                        held.record(base, typ, index);
                    }
                }
                for visit in &visits {
                    self.record_held_unions_of(visit.typ, &visit.kind, base + visit.offset, held);
                }
            }
            TypeKind::Array => {
                let Some(elem_type) = self.types.base_type(typ) else {
                    return;
                };
                let elem_size = self.types.byte_size(elem_type).to_usize();
                let groups = self.group_array_init_elements(elements, typ);
                for index in groups.indices {
                    let Some(list) = groups.element_lists.get(&index) else {
                        continue;
                    };
                    self.record_held_unions(
                        elem_type,
                        list,
                        base + index as usize * elem_size,
                        held,
                    );
                }
            }
            _ => {}
        }
    }

    fn record_held_unions_of(
        &self,
        typ: TypeId,
        kind: &StructFieldVisitKind,
        base: usize,
        held: &mut UnionMembers,
    ) {
        match kind {
            StructFieldVisitKind::BraceElision(elements) => {
                self.record_held_unions(typ, elements, base, held);
            }
            StructFieldVisitKind::Expr(expr) => {
                if let ExprKind::InitList { elements } = &expr.kind {
                    self.record_held_unions(typ, elements, base, held);
                } else {
                    self.record_value_unions(typ, base, held);
                }
            }
        }
    }

    /// Every union inside an object of type `typ` at `base` holds the bytes
    /// of the one value that initialized the object whole. See
    /// [`Held::Value`].
    fn record_value_unions(&self, typ: TypeId, base: usize, held: &mut UnionMembers) {
        if self.type_holds_union(typ) {
            held.record_value(base..base + self.types.byte_size(typ).to_usize());
        }
    }

    /// Where the byte range `offset..offset + size` sits inside an object of
    /// type `typ`, with `offset` measured from that object's first byte.
    ///
    /// Two initializers in one list can describe overlapping storage, and
    /// C17 6.7.9p19 resolves that by *subobject*, not by bytes: given
    /// `{ .t = {1, 2}, .t.y = 9 }` the second names a member of the first and
    /// replaces only it, while given `{ .u.i = 1, .u.s.b = 9 }` the second
    /// names a different member of a union and so replaces the whole of what
    /// the first wrote. The spans are identical in shape -- one inside the
    /// other -- so only the type can tell the two cases apart.
    ///
    /// `unions` says which member each union on the way holds; a union it has
    /// nothing to say about is answered [`SubobjectPlace::ThroughUnion`],
    /// which discards its contents.
    pub(crate) fn classify_subobject(
        &self,
        typ: TypeId,
        offset: usize,
        size: usize,
        unions: UnionFold<'_>,
    ) -> SubobjectPlace {
        self.classify_range(typ, offset, size, false, unions)
    }

    /// The same question for the bytes a *bit-field's* own bits occupy.
    ///
    /// A bit-field is not addressable storage, so it is never a subobject of
    /// its own and the answer wanted is the struct that declares it, whose
    /// initializer holds the carrier the field shares with its neighbours.
    /// An exact byte match is no reason to stop early: `struct { unsigned
    /// char a : 4, b : 4; }` is one byte wide, and replacing it whole would
    /// take `b` with it.
    pub(crate) fn classify_bitfield_carrier(
        &self,
        typ: TypeId,
        offset: usize,
        size: usize,
        unions: UnionFold<'_>,
    ) -> SubobjectPlace {
        self.classify_range(typ, offset, size, true, unions)
    }

    fn classify_range(
        &self,
        typ: TypeId,
        offset: usize,
        size: usize,
        bitfield: bool,
        unions: UnionFold<'_>,
    ) -> SubobjectPlace {
        let mut typ = typ;
        let mut base = 0usize;
        let mut unions = unions;

        loop {
            let is_flexible_array = self.types.kind(typ) == TypeKind::Array
                && self.types.array_extent(typ) == crate::types::ArrayExtent::Unknown;
            let type_size = self.types.byte_size(typ).to_usize();
            if !bitfield && !is_flexible_array && offset == base && size == type_size {
                return SubobjectPlace::Member;
            }
            if size == 0
                || offset < base
                || (!is_flexible_array && offset + size > base + type_size)
            {
                return SubobjectPlace::NotASubobject;
            }

            match self.types.kind(typ) {
                // Reached a union without having named it exactly, so the
                // range lies inside one of its members. Which member the union
                // holds is not decidable from the span -- every member starts
                // at the same byte -- so unless both initializers agree on it,
                // giving this range an initializer discards what the union
                // held before.
                TypeKind::Union => {
                    let Some(member) = self.agreed_union_member(typ, base, offset, size, unions)
                    else {
                        return SubobjectPlace::ThroughUnion {
                            offset: base,
                            size: type_size,
                        };
                    };
                    base += member.0;
                    unions = unions.inside(member.0);
                    typ = member.1;
                }
                TypeKind::Struct => {
                    let Some(composite) = self.types.composite(typ) else {
                        return SubobjectPlace::NotASubobject;
                    };
                    // A bit-field is not addressable storage of its own, so a
                    // range inside its carrier is not a subobject.
                    let found = composite.members.iter().find(|member| {
                        !member.is_bitfield() && {
                            let member_start = base + member.offset.to_usize();
                            let member_end =
                                member_start + self.types.byte_size(member.typ).to_usize();
                            offset >= member_start && offset + size <= member_end
                        }
                    });
                    let Some(member) = found else {
                        // No ordinary member holds these bytes. For a
                        // bit-field's bits that is expected, and this is the
                        // struct that declares it.
                        let declares = bitfield
                            && composite.members.iter().any(|member| {
                                bitfield_byte_span(member)
                                    .is_some_and(|span| self.holds(base, &span, offset, size))
                            });
                        return if declares {
                            SubobjectPlace::BitfieldCarrier {
                                offset: base,
                                size: type_size,
                            }
                        } else {
                            SubobjectPlace::NotASubobject
                        };
                    };
                    base += member.offset.to_usize();
                    unions = unions.inside(member.offset.to_usize());
                    typ = member.typ;
                }
                TypeKind::Array => {
                    let Some(elem_type) = self.types.base_type(typ) else {
                        return SubobjectPlace::NotASubobject;
                    };
                    let elem_size = self.types.byte_size(elem_type).to_usize();
                    if elem_size == 0 {
                        return SubobjectPlace::NotASubobject;
                    }
                    let elem_start = base + ((offset - base) / elem_size) * elem_size;
                    if offset + size > elem_start + elem_size {
                        return SubobjectPlace::NotASubobject;
                    }
                    unions = unions.inside(elem_start - base);
                    base = elem_start;
                    typ = elem_type;
                }
                // A scalar with something strictly inside it: only a union or
                // a bit-field carrier can produce that, and neither is a
                // subobject relation.
                _ => return SubobjectPlace::NotASubobject,
            }
        }
    }

    /// Whether the member span `span`, measured from a struct beginning at
    /// `base`, holds all of `offset..offset + size`.
    fn holds(
        &self,
        base: usize,
        span: &std::ops::Range<usize>,
        offset: usize,
        size: usize,
    ) -> bool {
        offset >= base + span.start && offset + size <= base + span.end
    }

    /// The member a union of type `typ`, beginning at `base`, is agreed to
    /// hold -- as `(its offset, its type)` -- when that member holds all of
    /// `offset..offset + size`.
    fn agreed_union_member(
        &self,
        typ: TypeId,
        base: usize,
        offset: usize,
        size: usize,
        unions: UnionFold<'_>,
    ) -> Option<(usize, TypeId)> {
        let index = unions.agreed(typ)?;
        let member = self
            .types
            .composite(typ)?
            .members
            .get(index)
            .filter(|member| !member.is_bitfield())?;
        let span = member.offset.to_usize()
            ..member.offset.to_usize() + self.types.byte_size(member.typ).to_usize();
        self.holds(base, &span, offset, size)
            .then_some((member.offset.to_usize(), member.typ))
    }

    /// An initializer that writes nothing, shaped for `typ` so that
    /// [`Self::subobject_init_mut`] can place entries into it.
    fn empty_aggregate_init(&self, typ: TypeId) -> Option<Initializer> {
        match self.types.kind(typ) {
            TypeKind::Struct | TypeKind::Union => Some(Initializer::Struct {
                total_size: self.types.byte_size(typ),
                fields: Vec::new(),
            }),
            TypeKind::Array | TypeKind::Vector => {
                let elem_type = self.types.base_type(typ)?;
                Some(Initializer::Array {
                    elem_size: self.types.byte_size(elem_type),
                    total_size: self.types.byte_size(typ),
                    elements: Vec::new(),
                })
            }
            _ => None,
        }
    }

    /// Fold `new_init` into `init`, the initializer for an object of type
    /// `typ`, so that it initializes the subobject at `offset..offset + size`
    /// and leaves every other subobject as it was.
    ///
    /// The caller has already established with [`Self::classify_subobject`]
    /// that the range *is* such a subobject. Returns false when the existing
    /// initializer's shape cannot express the replacement -- a string literal
    /// standing for a character array, say -- in which case the caller falls
    /// back to discarding the earlier initializer whole.
    pub(crate) fn overlay_subobject(
        &self,
        typ: TypeId,
        init: &mut Initializer,
        offset: usize,
        size: usize,
        new_init: &Initializer,
        unions: UnionFold<'_>,
    ) -> bool {
        match self.subobject_init_mut(typ, init, offset, size, unions) {
            Some(slot) => {
                *slot = new_init.clone();
                true
            }
            None => false,
        }
    }

    /// The initializer for the subobject at `offset..offset + size` of an
    /// object of type `typ` initialized by `init`, to be read or replaced in
    /// place. A subobject the initializer left out gains an empty one, so
    /// that what is written there leaves the rest of its parent alone.
    ///
    /// A string literal is taken apart into its elements first, so that one
    /// of them can be replaced.
    ///
    /// `None` when the existing initializer's shape cannot express the
    /// subobject -- an entry for a bit-field carrier rather than for a
    /// member -- in which case the
    /// caller discards the earlier initializer whole. It may by then have
    /// gained an empty initializer for a member on the way down, which is
    /// harmless precisely because the whole of it is discarded.
    fn subobject_init_mut<'i>(
        &self,
        typ: TypeId,
        init: &'i mut Initializer,
        offset: usize,
        size: usize,
        unions: UnionFold<'_>,
    ) -> Option<&'i mut Initializer> {
        if offset == 0 && size == self.types.byte_size(typ).to_usize() {
            return Some(init);
        }

        match self.types.kind(typ) {
            TypeKind::Struct | TypeKind::Union => {
                let (slot_offset, slot_type) = if self.types.kind(typ) == TypeKind::Union {
                    // Every member of a union begins at the same byte, so the
                    // range cannot say which one it is in. Only the member the
                    // two initializers agree the union holds will do.
                    self.agreed_union_member(typ, 0, offset, size, unions)?
                } else {
                    self.types
                        .composite(typ)?
                        .members
                        .iter()
                        .find(|member| {
                            !member.is_bitfield() && {
                                let span = member.offset.to_usize()
                                    ..member.offset.to_usize()
                                        + self.types.byte_size(member.typ).to_usize();
                                self.holds(0, &span, offset, size)
                            }
                        })
                        .map(|member| (member.offset.to_usize(), member.typ))?
                };
                let slot_size = self.types.byte_size(slot_type).to_usize();
                let Initializer::Struct { fields, .. } = init else {
                    return None;
                };
                let (at, len) = (
                    ByteSize::from_usize(slot_offset),
                    ByteSize::from_usize(slot_size),
                );
                let slot = self.member_entry_init_mut(fields, at, len, slot_type, unions)?;
                self.subobject_init_mut(
                    slot_type,
                    slot,
                    offset - slot_offset,
                    size,
                    unions.inside(slot_offset),
                )
            }
            TypeKind::Array | TypeKind::Vector => {
                let elem_type = self.types.base_type(typ)?;
                let elem_size = self.types.byte_size(elem_type).to_usize();
                if elem_size == 0 {
                    return None;
                }
                let elem_offset = (offset / elem_size) * elem_size;
                if offset + size > elem_offset + elem_size {
                    return None;
                }
                let whole = self.types.byte_size(typ);
                if let Some(exploded) = init.string_as_array(ByteSize::from_usize(elem_size), whole)
                {
                    *init = exploded;
                }
                let Initializer::Array { elements, .. } = init else {
                    return None;
                };
                // An array's entries carry no width, so give each one the
                // element width it implicitly has and borrow the struct
                // path's bookkeeping.
                let at = ByteSize::from_usize(elem_offset);
                let slot =
                    Self::element_init_mut(elements, at, || self.empty_aggregate_init(elem_type))?;
                self.subobject_init_mut(
                    elem_type,
                    slot,
                    offset - elem_offset,
                    size,
                    unions.inside(elem_offset),
                )
            }
            _ => None,
        }
    }

    /// Obtain a mutable reference to the initializer entry in `fields` for the
    /// member at `slot_offset..slot_offset + slot_size` of type `slot_type`,
    /// adding an empty initializer if the list has none.
    ///
    /// If `fields` holds flattened sub-object entries strictly inside
    /// `slot_offset..slot_offset + slot_size` (e.g. `{ .K[0] = 4, .K[1] = 4 }`
    /// emitted as element entries inside an enclosing struct's field list),
    /// repack those entries into a structured initializer for `slot_type` so
    /// subsequent overrides preserve sibling elements instead of discarding
    /// the enclosing initializer.
    ///
    /// Returns `None` when an entry overlaps the member without lying strictly
    /// inside it (a bit-field carrier or an entry spanning several members).
    fn member_entry_init_mut<'i>(
        &self,
        fields: &'i mut Vec<(ByteSize, ByteSize, Initializer)>,
        slot_offset: ByteSize,
        slot_size: ByteSize,
        slot_type: TypeId,
        unions: UnionFold<'_>,
    ) -> Option<&'i mut Initializer> {
        let slot_end = slot_offset.offset_by(slot_size);
        let first_overlap = fields
            .iter()
            .position(|(off, sz, _)| *off < slot_end && slot_offset < off.offset_by(*sz));
        let Some(index) = first_overlap else {
            // A scalar member has no aggregate to make empty; whatever is
            // put here is about to be replaced outright, since nothing
            // lies inside a scalar to descend to.
            fields.push((
                slot_offset,
                slot_size,
                self.empty_aggregate_init(slot_type).unwrap_or_default(),
            ));
            fields.sort_by_key(|(off, _, _)| *off);
            let idx = fields.iter().position(|(off, _, _)| *off == slot_offset)?;
            return Some(&mut fields[idx].2);
        };
        if (fields[index].0, fields[index].1) == (slot_offset, slot_size) {
            return Some(&mut fields[index].2);
        }

        let overlapping: Vec<usize> = fields
            .iter()
            .enumerate()
            .filter_map(|(i, (off, sz, _))| {
                (*off < slot_end && slot_offset < off.offset_by(*sz)).then_some(i)
            })
            .collect();
        if overlapping.iter().any(|&i| {
            let (off, sz, _) = &fields[i];
            sz.is_zero() || *off < slot_offset || off.offset_by(*sz) > slot_end
        }) {
            return None;
        }

        let mut agg = self.empty_aggregate_init(slot_type)?;
        let inner_unions = unions.inside(slot_offset.to_usize());
        match &mut agg {
            Initializer::Struct {
                fields: sub_fields, ..
            } => {
                for &i in &overlapping {
                    let (off, sz, ref init) = fields[i];
                    let rel = off.checked_sub(slot_offset)?;
                    sub_fields.push((rel, sz, init.clone()));
                }
                sub_fields.sort_by_key(|(off, _, _)| *off);
            }
            Initializer::Array { .. } => {
                for &i in &overlapping {
                    let (off, sz, ref init) = fields[i];
                    let rel = off.checked_sub(slot_offset)?.to_usize();
                    let slot = self.subobject_init_mut(
                        slot_type,
                        &mut agg,
                        rel,
                        sz.to_usize(),
                        inner_unions,
                    )?;
                    *slot = init.clone();
                }
            }
            _ => return None,
        }

        for &i in overlapping.iter().rev() {
            fields.remove(i);
        }
        fields.push((slot_offset, slot_size, agg));
        fields.sort_by_key(|(off, _, _)| *off);
        let idx = fields.iter().position(|(off, _, _)| *off == slot_offset)?;
        Some(&mut fields[idx].2)
    }

    /// The same for an array initializer's element list, whose entries are
    /// one element wide by construction.
    fn element_init_mut(
        elements: &mut Vec<(ByteSize, Initializer)>,
        elem_offset: ByteSize,
        empty: impl FnOnce() -> Option<Initializer>,
    ) -> Option<&mut Initializer> {
        let index = match elements.iter().position(|(off, _)| *off == elem_offset) {
            Some(index) => index,
            None => {
                elements.push((elem_offset, empty().unwrap_or_default()));
                elements.sort_by_key(|(off, _)| *off);
                elements.iter().position(|(off, _)| *off == elem_offset)?
            }
        };
        Some(&mut elements[index].1)
    }

    /// Apply C17 6.7.9p19 to the initializers one struct or union
    /// initializer list produced, in the order the list wrote them.
    ///
    /// An initializer for a subobject overrides any previously listed
    /// initializer *for that subobject*, and leaves initializers for other
    /// subobjects alone. So a later entry is folded into an earlier one it is
    /// a member of, replaces an earlier one it contains, and -- when the two
    /// are related only through a union or a bit-field carrier, where no
    /// structural fold exists -- discards it.
    ///
    /// "Later" means later in the list. The entries arrive in that order and
    /// the sort into address order, which the emitter needs, runs afterwards.
    pub(crate) fn merge_raw_field_inits(&self, raw: Vec<RawFieldInit>) -> Vec<RawFieldInit> {
        let mut merged: Vec<RawFieldInit> = Vec::with_capacity(raw.len());

        for later in raw {
            let later_span = later.byte_span();
            let later_is_whole_fam = later.bitfield.is_none()
                && later.field_size == 0
                && self.types.kind(later.typ) == TypeKind::Array
                && self.types.array_extent(later.typ) == crate::types::ArrayExtent::Unknown;
            let mut folded = false;
            let mut idx = 0;

            while idx < merged.len() {
                let earlier = &merged[idx];
                // A whole-FAM initializer (`.b = "ab"`) supersedes every
                // earlier initializer at or past the FAM's start offset,
                // regardless of whether the earlier initializer was longer
                // (`.b = "abcd"`) or at a higher element index (`.b[5] = 'z'`).
                if later_is_whole_fam && earlier.offset >= later.offset {
                    merged.remove(idx);
                    continue;
                }
                let earlier_span = earlier.byte_span();
                if earlier_span.start >= later_span.end || later_span.start >= earlier_span.end {
                    // Even when two union members' byte spans are disjoint
                    // (e.g. `{ .i = 1, .p.y = 5 }`), naming a different member
                    // of the same union supersedes the earlier member (`LINB-1`).
                    if earlier.held.conflicts_with(&later.named)
                        || earlier.named.conflicts_with(&later.named)
                    {
                        merged.remove(idx);
                    } else {
                        idx += 1;
                    }
                    continue;
                }
                // Two *distinct* bit-fields are different objects even when
                // they share a carrier byte, so both survive.
                if let (Some(e_bf), Some(l_bf)) = (earlier.bitfield, later.bitfield) {
                    if (earlier.offset, e_bf.bit_offset) != (later.offset, l_bf.bit_offset) {
                        idx += 1;
                        continue;
                    }
                }
                // A bit-field never supersedes an initializer for an object
                // containing it, however the two spans compare: it is narrower
                // than the storage they share -- `struct { unsigned char a : 4,
                // b : 4; }` is one byte -- so what it does not name stands, and
                // it is folded into the carrier instead.
                let inside = earlier_span.start <= later_span.start
                    && later_span.end <= earlier_span.end
                    && earlier.bitfield.is_none();
                if !(inside && later.bitfield.is_some())
                    && later_span.start <= earlier_span.start
                    && earlier_span.end <= later_span.end
                {
                    merged.remove(idx);
                    continue;
                }
                let foldable = !folded && inside && self.fold_field_init(&mut merged[idx], &later);
                if foldable {
                    folded = true;
                    idx += 1;
                    continue;
                }
                merged.remove(idx);
            }

            if !folded {
                merged.push(later);
            }
        }

        merged
    }

    /// Fold `later`, whose bytes lie inside `earlier`'s, into `earlier`.
    /// Returns false when no structural fold exists, which leaves the caller
    /// to discard `earlier`.
    fn fold_field_init(&self, earlier: &mut RawFieldInit, later: &RawFieldInit) -> bool {
        // `unions` borrows what the earlier entry holds, which the fold then
        // updates, so it reads from a copy.
        let held = earlier.held.clone();
        let unions = UnionFold::new(&held, &later.named, earlier.offset);
        let span = later.byte_span();
        let inner_offset = span.start - earlier.offset;
        let inner_size = span.end - span.start;

        let place = if later.bitfield.is_some() {
            self.classify_bitfield_carrier(earlier.typ, inner_offset, inner_size, unions)
        } else {
            self.classify_subobject(earlier.typ, inner_offset, inner_size, unions)
        };
        let folded = match place {
            SubobjectPlace::Member => self.overlay_subobject(
                earlier.typ,
                &mut earlier.init,
                inner_offset,
                inner_size,
                &later.init,
                unions,
            ),
            // Not storage of its own: only the bits the field names change,
            // inside the carrier its declaring struct's initializer wrote.
            SubobjectPlace::BitfieldCarrier { offset, size } => {
                self.fold_bitfield_init(earlier, later, offset, size, unions)
            }
            // The union stops holding what it held: everything it contained
            // goes, and it comes to hold just this one initializer.
            SubobjectPlace::ThroughUnion { offset, size } => {
                let Some(fields) = self.union_replacement_fields(earlier, later, offset) else {
                    return false;
                };
                let replacement = Initializer::Struct {
                    total_size: ByteSize::from_usize(size),
                    fields,
                };
                let replaced = self.overlay_subobject(
                    earlier.typ,
                    &mut earlier.init,
                    offset,
                    size,
                    &replacement,
                    unions,
                );
                if replaced {
                    let start = earlier.offset + offset;
                    earlier.held.clear_range(start..start + size);
                }
                replaced
            }
            SubobjectPlace::NotASubobject => false,
        };

        if folded {
            // What the later initializer says about the unions it wrote or
            // passed through is the last word on them.
            earlier.held.absorb(&later.held);
            earlier.held.absorb(&later.named);
        }
        folded
    }

    /// The entries a union comes to hold once `later` replaces its contents:
    /// the initializer itself, or the bytes of a bit-field's carrier, placed
    /// at their offsets within the union beginning at `offset` of `earlier`.
    fn union_replacement_fields(
        &self,
        earlier: &RawFieldInit,
        later: &RawFieldInit,
        offset: usize,
    ) -> Option<Vec<(ByteSize, ByteSize, Initializer)>> {
        let union_start = earlier.offset + offset;
        let Some(bf) = later.bitfield else {
            let inner = later.offset.checked_sub(union_start)?;
            return Some(vec![(
                ByteSize::from_usize(inner),
                ByteSize::from_usize(later.field_size),
                later.init.clone(),
            )]);
        };
        let Initializer::Int(value) = later.init else {
            return None;
        };
        bitfield_carrier_bytes(
            bf.bit_offset,
            bf.bit_width,
            value,
            self.bit_order(later.typ),
        )
        .into_iter()
        .map(|(byte, bits, _)| {
            let inner = (later.offset + byte).checked_sub(union_start)?;
            Some((
                ByteSize::from_usize(inner),
                ByteSize::new(1),
                Initializer::Int(i128::from(bits)),
            ))
        })
        .collect()
    }

    /// Replace the bits `later` names inside the carrier bytes the struct
    /// declaring it -- at `offset..offset + size` of `earlier`'s object --
    /// already has an initializer for.
    ///
    /// The carrier is whole bytes by the time it reaches here: a struct's
    /// bit-fields are merged into one byte apiece as the last step of lowering
    /// it, downstream of the `Initializer` tree, so there is no bit-field left
    /// in the tree to replace -- only the bits of it that a byte holds.
    fn fold_bitfield_init(
        &self,
        earlier: &mut RawFieldInit,
        later: &RawFieldInit,
        offset: usize,
        size: usize,
        unions: UnionFold<'_>,
    ) -> bool {
        let Some(bf) = later.bitfield else {
            return false;
        };
        let Initializer::Int(value) = later.init else {
            return false;
        };
        let Some(carrier) =
            self.subobject_init_mut(earlier.typ, &mut earlier.init, offset, size, unions)
        else {
            return false;
        };
        let Initializer::Struct { fields, .. } = carrier else {
            return false;
        };
        // Where the field's own storage begins within the declaring struct.
        let Some(base) = later.offset.checked_sub(earlier.offset + offset) else {
            return false;
        };
        let order = self.bit_order(later.typ);
        for (byte, bits, mask) in bitfield_carrier_bytes(bf.bit_offset, bf.bit_width, value, order)
        {
            if !replace_carrier_bits(fields, ByteSize::from_usize(base + byte), bits, mask) {
                return false;
            }
        }
        true
    }

    /// Convert an AST initializer list to an IR Initializer
    /// Lower the initializer of a new object with static storage duration --
    /// a compound literal -- met while lowering another one: it is at its own
    /// top level, not at the enclosing initializer's.
    pub(crate) fn new_static_object_init(
        &mut self,
        elements: &[InitElement],
        typ: TypeId,
    ) -> Initializer {
        let outer = std::mem::take(&mut self.static_init_nesting);
        let init = self.ast_init_list_to_ir(elements, typ);
        self.static_init_nesting = outer;
        init
    }

    /// Mark the levels below as inside a subobject -- an array element if
    /// `array` -- returning the nesting to restore once they are lowered.
    fn enter_static_subobject(&mut self, array: bool) -> StaticInitNesting {
        let outer = self.static_init_nesting;
        self.static_init_nesting = StaticInitNesting {
            nested: true,
            in_array: outer.in_array || array,
        };
        outer
    }

    pub(crate) fn ast_init_list_to_ir(
        &mut self,
        elements: &[InitElement],
        typ: TypeId,
    ) -> Initializer {
        let type_kind = self.types.kind(typ);
        let total_size = self.types.byte_size(typ);

        match type_kind {
            TypeKind::Array | TypeKind::Vector => {
                let elem_type = self.types.base_type(typ).unwrap_or(self.types.int_id);

                // `char b[] = {"hi"}` -- C17 6.7.9p14 lets the string literal
                // initializing a character array be enclosed in braces, and it
                // still initializes *this* array. Treated as an ordinary
                // element list it became one element, so the characters were
                // never copied in and the array held whatever a truncated
                // pointer left behind. The same look-through already exists
                // one level down for `char names[3][4] = {"Sun", "Mon"}`.
                if self.types.is_integer(elem_type) {
                    if let [only] = elements {
                        if only.designators.is_empty()
                            && matches!(
                                only.value.kind,
                                ExprKind::StringLit(_)
                                    | ExprKind::WideStringLit(_)
                                    | ExprKind::Utf16StringLit(_)
                                    | ExprKind::Utf32StringLit(_)
                            )
                        {
                            return self.ast_init_to_ir(&only.value, typ);
                        }
                    }
                }

                let elem_size = self.types.byte_size(elem_type);
                let elem_is_aggregate = matches!(
                    self.types.kind(elem_type),
                    TypeKind::Array | TypeKind::Vector | TypeKind::Struct | TypeKind::Union
                );

                let groups = self.group_array_init_elements(elements, typ);
                let mut init_elements = Vec::new();
                let outer = self.enter_static_subobject(true);
                for element_index in groups.indices {
                    let Some(list) = groups.element_lists.get(&element_index) else {
                        continue;
                    };
                    let Some(offset) = u64::try_from(element_index)
                        .ok()
                        .and_then(|idx| elem_size.checked_mul(idx))
                    else {
                        let pos = list.first().map_or_else(Position::default, |e| e.value.pos);
                        error(pos, "size of array is too large");
                        continue;
                    };
                    // When a string literal initializes a 1-D char/wchar_t
                    // array element (e.g., `char names[3][4] = {"Sun", "Mon"}`),
                    // handle it directly with the ARRAY type. Otherwise
                    // `ast_init_list_to_ir` recurses: for a 2-D+ array element
                    // like `char[2][3]`, recursion descends to `char[3]` so
                    // brace-elided strings clamp to the innermost array bound.
                    let is_string_for_char_array = elem_is_aggregate
                        && list.len() == 1
                        && list[0].designators.is_empty()
                        && matches!(
                            list[0].value.kind,
                            ExprKind::StringLit(_)
                                | ExprKind::WideStringLit(_)
                                | ExprKind::Utf16StringLit(_)
                                | ExprKind::Utf32StringLit(_)
                        )
                        && self.types.kind(elem_type) == TypeKind::Array
                        && self
                            .types
                            .base_type(elem_type)
                            .is_some_and(|e| self.types.is_integer(e));
                    let elem_init = if is_string_for_char_array {
                        self.ast_init_to_ir(&list[0].value, elem_type)
                    } else if elem_is_aggregate {
                        self.ast_init_list_to_ir(list, elem_type)
                    } else if let Some(last) = list.last() {
                        self.ast_init_to_ir(&last.value, elem_type)
                    } else {
                        Initializer::None
                    };
                    init_elements.push((offset, elem_init));
                }
                self.static_init_nesting = outer;

                init_elements.sort_by_key(|(offset, _)| *offset);

                Initializer::Array {
                    elem_size,
                    total_size,
                    elements: init_elements,
                }
            }

            TypeKind::Struct | TypeKind::Union => {
                let struct_size = self.types.byte_size(typ);
                if let Some(composite) = self.types.composite(typ) {
                    let members: Vec<_> = composite.members.clone();
                    let is_union = self.types.kind(typ) == TypeKind::Union;

                    let mut visits =
                        self.walk_struct_init_fields(typ, &members, is_union, elements);
                    let storage = InitStorage::Static(self.static_init_nesting);
                    self.admit_fam_visits(&mut visits, &members, storage);

                    // Convert field visits to RawFieldInit by evaluating expressions
                    let mut raw_fields: Vec<RawFieldInit> = Vec::new();
                    let outer = self.enter_static_subobject(false);
                    for visit in visits {
                        let held = self.held_union_members(visit.typ, &visit.kind, visit.offset);
                        let pos = self.visit_pos(&visit);
                        let field_init = match visit.kind {
                            StructFieldVisitKind::BraceElision(sub_elements) => {
                                self.ast_init_list_to_ir(&sub_elements, visit.typ)
                            }
                            // A bit-field's value is placed bit by bit
                            // below, in the struct's order, converted to the
                            // field's own width.
                            StructFieldVisitKind::Expr(expr) if visit.bitfield.is_some() => {
                                let bf = visit.bitfield.unwrap();
                                let init = self
                                    .fold_scalar_init(&expr, visit.typ, Some(bf.bit_width))
                                    .unwrap_or_else(|| {
                                        self.ast_init_in_native_order(&expr, visit.typ)
                                    });
                                if init.holds_address()
                                    && (bf.bit_offset != 0
                                        || bf.bit_width != self.target.pointer_width)
                                {
                                    self.reject_initializer(&expr);
                                    Initializer::None
                                } else {
                                    init
                                }
                            }
                            StructFieldVisitKind::Expr(expr) => {
                                self.ast_init_to_ir(&expr, visit.typ)
                            }
                        };
                        let field_init =
                            self.reject_address_in_reversed(typ, visit.typ, field_init, pos);
                        raw_fields.push(RawFieldInit {
                            offset: visit.offset,
                            field_size: visit.field_size,
                            typ: visit.typ,
                            init: field_init,
                            bitfield: visit.bitfield,
                            held,
                            named: visit.unions,
                        });
                    }
                    self.static_init_nesting = outer;

                    // Initializing the same object twice: the later one wins
                    // (C17 6.7.9p19), and one that names a *subobject* of an
                    // earlier one replaces only that subobject. Resolved in
                    // the order the list wrote them, before the sort below
                    // reorders them by address.
                    let mut raw_fields = self.merge_raw_field_inits(raw_fields);

                    // Sort by the bit each field starts at, so that designated
                    // initializers emit in address order however they were
                    // written -- the emitter fills the gaps between fields and
                    // so requires them sorted and non-overlapping.
                    raw_fields.sort_by_key(|f| {
                        f.offset * 8 + f.bitfield.map_or(0, |bf| bf.bit_offset) as usize
                    });

                    // Merge bitfields byte by byte rather than one storage unit
                    // at a time. A unit is `sizeof(T)` wide and aligned, so it
                    // routinely spans bytes that belong to other members --
                    // `unsigned a:1` after a `char` sits at bit 8 of a unit
                    // based at byte 0, which also holds the `char` and whatever
                    // follows. Emitting whole units here would blank them; the
                    // units of two fields with different declared types can
                    // also be different sizes at the same byte offset, leaving
                    // no single width to emit.
                    let mut bitfield_bytes: BTreeMap<usize, u8> = BTreeMap::new();
                    let mut init_fields: Vec<(ByteSize, ByteSize, Initializer)> = Vec::new();

                    for field in &raw_fields {
                        let Some(bf) = field.bitfield else {
                            init_fields.push((
                                ByteSize::from_usize(field.offset),
                                ByteSize::from_usize(field.field_size),
                                field.init.clone(),
                            ));
                            continue;
                        };
                        let (bit_off, bit_width) = (bf.bit_offset, bf.bit_width);
                        // A byte-aligned pointer-width bit-field initialized
                        // with a link-time address emits directly as a
                        // relocation field (matching GCC).
                        if bit_off == 0
                            && bit_width == self.target.pointer_width
                            && matches!(
                                field.init,
                                Initializer::SymAddr(_) | Initializer::SymAddrOffset(..)
                            )
                        {
                            init_fields.push((
                                ByteSize::from_usize(field.offset),
                                ByteSize::new(u64::from(bit_width) / 8),
                                field.init.clone(),
                            ));
                            continue;
                        }
                        let Initializer::Int(value) = field.init else {
                            continue;
                        };
                        let order = self.bit_order(field.typ);
                        for (byte, bits, _) in
                            bitfield_carrier_bytes(bit_off, bit_width, value, order)
                        {
                            *bitfield_bytes.entry(field.offset + byte).or_default() |= bits;
                        }
                    }

                    init_fields.extend(bitfield_bytes.into_iter().map(|(offset, bits)| {
                        let at = ByteSize::from_usize(offset);
                        (at, ByteSize::new(1), Initializer::Int(bits as i128))
                    }));
                    init_fields.sort_by_key(|(offset, _, _)| *offset);

                    Initializer::Struct {
                        total_size: struct_size,
                        fields: init_fields,
                    }
                } else {
                    Initializer::None
                }
            }

            _ => {
                if let Some(element) = elements.first() {
                    self.ast_init_to_ir(&element.value, typ)
                } else {
                    Initializer::None
                }
            }
        }
    }

    pub(crate) fn resolve_designator_chain(
        &self,
        base_type: TypeId,
        base_offset: usize,
        designators: &[Designator],
    ) -> Option<ResolvedDesignator> {
        let mut offset = base_offset;
        let mut typ = base_type;
        let mut bitfield = None;
        let mut unions = UnionMembers::default();
        // Qualifiers picked up below `base_type`: `.m.x` inside a `volatile`
        // member `m` reaches a volatile `x`.
        let mut quals = TypeModifiers::empty();

        for (idx, designator) in designators.iter().enumerate() {
            match designator {
                Designator::Field(name) => {
                    let mut resolved = typ;
                    if self.types.kind(resolved) == TypeKind::Array {
                        resolved = self.types.base_type(resolved)?;
                    }
                    // Naming a member of a union says which member the
                    // initializer is for, and nothing downstream can recover
                    // that: every member of a union begins at `offset`.
                    if self.types.kind(resolved) == TypeKind::Union {
                        if let Some(index) = self.designated_member_index(resolved, *name) {
                            unions.record(offset, resolved, index);
                        }
                    }
                    let member = self.types.find_member(resolved, *name)?;
                    if idx > 0 {
                        quals |= self.types.qualifiers(typ);
                    }
                    quals |= member.quals;
                    offset += member.offset.to_usize();
                    typ = member.typ;
                    bitfield = if idx + 1 == designators.len() {
                        member.bitfield.map(|bf| crate::types::Bitfield {
                            offset: ByteSize::from_usize(offset),
                            ..bf
                        })
                    } else {
                        None
                    };
                }
                // An anonymous member, named by its place in the member list
                // because it has no name (see `Designator::Member`).
                Designator::Member(position) => {
                    let resolved = if self.types.kind(typ) == TypeKind::Array {
                        self.types.base_type(typ)?
                    } else {
                        typ
                    };
                    let member = self.types.composite(resolved)?.members.get(*position)?;
                    if self.types.kind(resolved) == TypeKind::Union {
                        unions.record(offset, resolved, *position);
                    }
                    if idx > 0 {
                        quals |= self.types.qualifiers(typ);
                    }
                    offset += member.offset.to_usize();
                    typ = member.typ;
                    bitfield = None;
                }
                // A range inside a *chain* -- `.m[0 ... 3] = v` -- names many
                // offsets, and this resolves to one. Refused rather than
                // silently collapsed to the low endpoint, which would drop
                // every element but the first. A range in a nested list,
                // `.m = {[0 ... 3] = v}`, is the common spelling and goes
                // through `group_array_init_elements` instead.
                Designator::IndexRange(..) => return None,
                Designator::Index(index) => {
                    if !matches!(self.types.kind(typ), TypeKind::Array | TypeKind::Vector)
                        || *index < 0
                    {
                        return None;
                    }
                    if let Some(len) = self.types.array_extent(typ).known() {
                        if (*index as u64) >= len.get() {
                            return None;
                        }
                    }
                    let elem_type = self.types.base_type(typ)?;
                    let elem_size = self.types.byte_size(elem_type).to_usize();
                    offset = offset.checked_add((*index as usize).checked_mul(elem_size)?)?;
                    typ = elem_type;
                    bitfield = None;
                }
            }
        }

        Some(ResolvedDesignator {
            offset,
            typ,
            bitfield,
            unions,
            quals: quals & Type::MEMBER_QUALIFIERS,
        })
    }

    /// The index, in `composite_typ`'s member list, of the member a `.name`
    /// designator names -- or of the anonymous member that contains it.
    fn designated_member_index(&self, composite_typ: TypeId, name: StringId) -> Option<usize> {
        let members = &self.types.composite(composite_typ)?.members;
        match self.member_index_for_designator(members, name)? {
            MemberDesignatorResult::Direct(next_idx) => Some(next_idx - 1),
            MemberDesignatorResult::Anonymous { outer_idx, .. } => Some(outer_idx),
        }
    }

    /// The member the next positional element initializes, and its index in
    /// `members`.
    ///
    /// The index is what tells two members of a union apart: they share a byte
    /// offset, so nothing downstream can recover which one an initializer
    /// chose.
    pub(crate) fn next_positional_member(
        &self,
        members: &[crate::types::StructMember],
        is_union: bool,
        current_field_idx: &mut usize,
    ) -> Option<(MemberInfo, usize)> {
        if is_union {
            if *current_field_idx > 0 {
                return None;
            }
            // C17 6.7.9p17 initializes a union's first member, and 6.7.2.1p13
            // makes the members of an anonymous structure members of the
            // union itself -- so an anonymous aggregate *is* that first
            // member. Requiring a name skipped it and initialized whatever
            // came after:
            //
            //   union { struct { int a, b; }; long q; } u = {{1,2}};
            //
            // wrote `{1,2}` into `q` and left `b` zero, and a union whose
            // members are *all* anonymous found none at all and stayed zero
            // entirely. Unnamed bit-field padding is not a member and is
            // still skipped.
            let (index, member) = members
                .iter()
                .enumerate()
                .find(|(_, m)| m.is_initializable())?;
            *current_field_idx = members.len();
            return Some((
                MemberInfo {
                    offset: member.offset,
                    typ: member.typ,
                    bitfield: member.bitfield(),
                    quals: TypeModifiers::empty(),
                },
                index,
            ));
        }

        while *current_field_idx < members.len() {
            let index = *current_field_idx;
            let member = &members[index];
            *current_field_idx += 1;
            if member.is_initializable() {
                return Some((
                    MemberInfo {
                        offset: member.offset,
                        typ: member.typ,
                        bitfield: member.bitfield(),
                        quals: TypeModifiers::empty(),
                    },
                    index,
                ));
            }
        }

        None
    }

    /// Get the next positional member from an anonymous struct continuation.
    /// Walks the stack of anonymous struct levels from innermost to outermost.
    /// If the innermost level is exhausted, pops it and tries the next outer level.
    /// When all levels are exhausted, clears the continuation and returns None.
    pub(crate) fn get_anon_continuation_member(
        &self,
        cont: &mut Option<AnonContinuation>,
        current_field_idx: &mut usize,
    ) -> Option<MemberInfo> {
        let c = cont.as_mut()?;

        loop {
            let Some(level) = c.levels.last() else {
                // All levels exhausted
                *current_field_idx = c.outer_idx + 1;
                *cont = None;
                return None;
            };
            let anon_type_id = level.anon_type;
            let base_offset = level.base_offset;
            let mut idx = level.inner_next_idx;

            let is_anon_union = self.types.kind(anon_type_id) == TypeKind::Union;
            let Some(composite) = self.types.composite(anon_type_id) else {
                c.levels.pop();
                continue;
            };
            let members = composite.members.clone();

            // Scan members at this level
            let mut found_member = None;
            let mut descend_into = None;

            while idx < members.len() {
                let inner = &members[idx];
                // Skip unnamed bitfield padding
                if !inner.is_initializable() {
                    idx += 1;
                    continue;
                }
                let next_after = if is_anon_union {
                    members.len()
                } else {
                    idx + 1
                };
                // Nested anonymous aggregate — descend into it
                if self.types.is_anonymous_aggregate(inner) {
                    descend_into =
                        Some((inner.typ, base_offset + inner.offset.to_usize(), next_after));
                    break;
                }
                // Found a valid named member
                found_member = Some((next_after, inner.clone()));
                break;
            }

            if let Some((next_idx, inner)) = found_member {
                // Update the current level's index
                c.levels.last_mut().unwrap().inner_next_idx = next_idx;
                // Every level is an anonymous aggregate the member lives
                // inside, so each one's qualifiers reach it, exactly as
                // `TypeTable::find_member` gathers them for a lookup by name.
                let quals = c.levels.iter().fold(TypeModifiers::empty(), |q, l| {
                    q | (self.types.qualifiers(l.anon_type) & Type::MEMBER_QUALIFIERS)
                });
                let offset = ByteSize::from_usize(base_offset + inner.offset.to_usize());
                let bitfield = inner
                    .bitfield()
                    .map(|bf| crate::types::Bitfield { offset, ..bf });
                return Some(MemberInfo {
                    offset,
                    typ: inner.typ,
                    bitfield,
                    quals,
                });
            }

            if let Some((nested_type, nested_offset, next_idx)) = descend_into {
                // Advance past the anon struct at this level, then descend
                c.levels.last_mut().unwrap().inner_next_idx = next_idx;
                c.levels.push(AnonLevel {
                    anon_type: nested_type,
                    base_offset: nested_offset,
                    inner_next_idx: 0,
                });
                continue;
            }

            // This level is exhausted — pop it
            c.levels.pop();
        }
    }

    pub(crate) fn member_index_for_designator(
        &self,
        members: &[crate::types::StructMember],
        name: StringId,
    ) -> Option<MemberDesignatorResult> {
        for (idx, member) in members.iter().enumerate() {
            if member.name == name {
                return Some(MemberDesignatorResult::Direct(idx + 1));
            }
            if self.types.is_anonymous_aggregate(member) {
                // Recursively search for the field, building the nesting path
                let mut path = Vec::new();
                if self.find_anon_field_path(member.typ, member.offset.to_usize(), name, &mut path)
                {
                    return Some(MemberDesignatorResult::Anonymous {
                        outer_idx: idx,
                        levels: path,
                    });
                }
            }
        }

        None
    }

    /// Recursively search for `name` inside an anonymous aggregate, building
    /// the path of `AnonLevel`s needed for positional continuation.
    /// Returns true if the field was found.
    pub(crate) fn find_anon_field_path(
        &self,
        anon_type: TypeId,
        base_offset: usize,
        name: StringId,
        path: &mut Vec<AnonLevel>,
    ) -> bool {
        let is_union = self.types.kind(anon_type) == TypeKind::Union;
        let Some(composite) = self.types.composite(anon_type) else {
            return false;
        };
        for (inner_idx, inner_member) in composite.members.iter().enumerate() {
            // Initializing one member of an anonymous union exhausts the union
            // (C17 6.7.9p17), so subsequent positional elements continue in
            // the enclosing struct rather than overwriting another union member.
            let next_idx = if is_union {
                composite.members.len()
            } else {
                inner_idx + 1
            };
            if inner_member.name == name {
                // Found it directly at this level
                path.push(AnonLevel {
                    anon_type,
                    base_offset,
                    inner_next_idx: next_idx,
                });
                return true;
            }
            // Check if this is a nested anonymous aggregate
            if self.types.is_anonymous_aggregate(inner_member) {
                // Push this level pointing PAST the nested anon aggregate.
                path.push(AnonLevel {
                    anon_type,
                    base_offset,
                    inner_next_idx: next_idx,
                });
                if self.find_anon_field_path(
                    inner_member.typ,
                    base_offset + inner_member.offset.to_usize(),
                    name,
                    path,
                ) {
                    return true;
                }
                path.pop(); // not found in this branch
            }
        }
        false
    }
}

/// Whether an alias, or what it names, is code or data.
///
/// gcc refuses to make one name for the other: a function symbol's value is
/// an address in `.text`, and treating it as an object -- or calling an
/// object -- is never what the program meant.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AliasKind {
    Function,
    Object,
}

/// An `__attribute__((alias))` or `__attribute__((ifunc))` declaration,
/// awaiting the end of the unit.
#[derive(Debug, Clone)]
pub(crate) struct DeclaredAlias {
    /// The alias, as emitted.
    name: String,
    /// The target -- for an `ifunc`, the resolver -- as written in the
    /// attribute.
    target: String,
    form: AliasForm,
    /// The declared type: what an `ifunc` resolver has to return a pointer
    /// to, and whether an `alias` names code or data.
    typ: TypeId,
    kind: AliasKind,
    is_static: bool,
    weak: bool,
    visibility: Option<crate::token::preprocess::SymbolVisibility>,
    pos: Position,
}

/// Why an alias's target is not something it can name.
enum AliasFault {
    /// Nothing in this unit defines it.
    Undefined,
    /// Defined only as an inline definition, which emits no symbol here.
    External,
}

impl<'a> super::linearize::Linearizer<'a> {
    /// Record `name`, of type `typ`, as `__attribute__((alias))` or
    /// `__attribute__((ifunc))` for the symbol named in `attrs`.
    ///
    /// Every declaration of the alias may repeat the attribute; the first is
    /// the one recorded.
    pub(crate) fn declare_alias(
        &mut self,
        name: &str,
        attrs: &crate::parse::ast::SymbolAttrs,
        is_static: bool,
        typ: TypeId,
        pos: Position,
    ) {
        let Some(attr) = attrs.alias.clone() else {
            return;
        };
        if self.declared_aliases.iter().any(|a| a.name == name) {
            return;
        }
        let kind = if self.types.kind(typ) == TypeKind::Function {
            AliasKind::Function
        } else {
            AliasKind::Object
        };
        self.declared_aliases.push(DeclaredAlias {
            name: name.to_string(),
            target: attr.target,
            form: attr.form,
            typ,
            kind,
            is_static,
            weak: attrs.weak,
            visibility: attrs.visibility,
            pos,
        });
    }

    /// Check every alias against the finished unit and hand the good ones to
    /// the module.
    ///
    /// Done last because C lets the target be defined after the alias, and
    /// because an ordinary redeclaration of the alias -- `extern int b;` after
    /// `extern int b __attribute__((alias("a")));` -- records it as an
    /// external reference, which it is not.
    pub(crate) fn resolve_aliases(&mut self) {
        let mut declared = std::mem::take(&mut self.declared_aliases);
        for a in &mut declared {
            self.module.extern_symbols.remove(&a.name);
            self.module.extern_object_align.remove(&a.name);
            self.module.extern_object_types.remove(&a.name);
            // The other declarations of the name are the alias's too: glibc
            // declares `__GI_g` hidden with `hidden_proto` and only then makes
            // it an alias with `weak_alias`, and gcc's alias is hidden.
            if let Some(attrs) = self.module.declared_symbol_attrs.remove(&a.name) {
                a.weak |= attrs.weak;
                if a.visibility.is_none() {
                    a.visibility = attrs.visibility;
                }
            }
        }
        // Mach-O has neither symbol aliases nor indirect functions -- clang
        // refuses `alias` on Darwin for the same reason -- so there is
        // nothing correct to emit.
        if self.target.os == crate::target::Os::MacOS {
            for a in &declared {
                let msg = match a.form {
                    AliasForm::Alias => "aliases are not supported on darwin",
                    AliasForm::Ifunc => "ifunc is not supported on this target",
                };
                error(a.pos, &gettextrs::gettext(msg));
            }
            return;
        }
        for a in &declared {
            if let Some(alias) = self.resolve_alias(&declared, a) {
                // An indirect function is reached the way a symbol from
                // another module is, as gcc reaches it: through the GOT for
                // its address, so the dynamic linker's (or the static
                // startup code's) IRELATIVE binding is what the program
                // sees. A call already goes through the PLT.
                if alias.form == AliasForm::Ifunc {
                    self.module.extern_symbols.insert(alias.name.clone());
                }
                self.module.aliases.push(alias);
            }
        }
    }

    /// Check one alias, diagnosing it if it cannot be made.
    fn resolve_alias(&self, declared: &[DeclaredAlias], a: &DeclaredAlias) -> Option<SymbolAlias> {
        let shown = a.name.as_str();
        // The dynamic linker binds an indirect function once, in the module
        // that defines it; there is no weak resolution of one to fall back to.
        if a.form == AliasForm::Ifunc && a.weak {
            crate::diag::error_args(a.pos, "weak '{0}' cannot be defined 'ifunc'", &[shown]);
            return None;
        }
        // An inline definition emits no symbol, so it and an alias of the
        // same name coexist: the body is there to inline, and the alias is
        // what an out-of-line call reaches (gcc.c-torture `20011119-1`).
        let defined_here = self
            .module
            .functions
            .iter()
            .any(|f| f.name == a.name && f.emit)
            || self.module.has_global(&a.name);
        if defined_here {
            match a.form {
                AliasForm::Alias => crate::diag::error_args(
                    a.pos,
                    "'{0}' defined both normally and as 'alias' attribute",
                    &[shown],
                ),
                // gcc counts the `ifunc` declaration as the definition, and
                // the body as the second one.
                AliasForm::Ifunc => {
                    crate::diag::error_args(a.pos, "redefinition of '{0}'", &[shown])
                }
            }
            return None;
        }
        let (target, kind) = match self.alias_target(declared, &a.target) {
            Ok(found) => found,
            Err(AliasFault::Undefined) => {
                crate::diag::error_args(
                    a.pos,
                    "'{0}' aliased to undefined symbol '{1}'",
                    &[shown, &a.target],
                );
                return None;
            }
            Err(AliasFault::External) => {
                crate::diag::error_args(
                    a.pos,
                    "'{0}' aliased to external symbol '{1}'",
                    &[shown, &a.target],
                );
                return None;
            }
        };
        if kind != a.kind {
            crate::diag::error_args(
                a.pos,
                "'{0}' alias between function and variable is not supported",
                &[shown],
            );
            return None;
        }
        if a.form == AliasForm::Ifunc {
            self.check_resolver_type(declared, a);
        }
        Some(SymbolAlias {
            name: a.name.clone(),
            target,
            form: a.form,
            is_static: a.is_static,
            weak: a.weak,
            visibility: a.visibility,
        })
    }

    /// Check that an `ifunc` resolver returns a pointer to the indirect
    /// function's type, as gcc does: anything but a pointer is an error,
    /// and a pointer to anything but that type or `void` a warning.
    fn check_resolver_type(&self, declared: &[DeclaredAlias], a: &DeclaredAlias) {
        // The resolver as the unit declares it -- the first hop, not the
        // definition at the end of an alias chain: gcc reads the type off
        // the name the attribute gives.
        let ret = match self.module.functions.iter().find(|f| f.name == a.target) {
            Some(f) => Some(f.return_type),
            None => declared
                .iter()
                .find(|d| d.name == a.target)
                .and_then(|d| self.types.base_type(d.typ)),
        };
        let Some(ret) = ret else {
            return;
        };
        let shown = a.name.as_str();
        let want = self.types.format_pointer_to(a.typ);
        if self.types.kind(ret) != TypeKind::Pointer {
            crate::diag::error_args(
                a.pos,
                "'ifunc' resolver for '{0}' must return '{1}'",
                &[shown, &want],
            );
            return;
        }
        let pointee = self.types.base_type(ret);
        let fits = pointee.is_none_or(|p| {
            self.types.kind(p) == TypeKind::Void || self.types.types_compatible(p, a.typ)
        });
        if !fits {
            crate::diag::warning_args(
                a.pos,
                "'ifunc' resolver for '{0}' should return '{1}'",
                &[shown, &want],
            );
        }
    }

    /// The emitted name `target` refers to, and what kind of symbol it
    /// finally names.
    ///
    /// The target is matched by its assembler name, as gcc matches it. It may
    /// itself be an alias: the `.set` names that alias, and the kind is read
    /// off the definition at the end of the chain.
    fn alias_target(
        &self,
        declared: &[DeclaredAlias],
        target: &str,
    ) -> Result<(String, AliasKind), AliasFault> {
        let mut emitted: Option<String> = None;
        let mut cur = target;
        // One hop per alias at most; anything longer is a cycle, which
        // defines nothing.
        for _ in 0..=declared.len() {
            let function = self.module.functions.iter().find(|f| f.name == cur);
            if let Some(f) = function.filter(|f| f.emit) {
                return Ok((
                    emitted.unwrap_or_else(|| f.name.clone()),
                    AliasKind::Function,
                ));
            }
            if let Some(g) = self.module.globals.iter().find(|g| g.name == cur) {
                return Ok((emitted.unwrap_or_else(|| g.name.clone()), AliasKind::Object));
            }
            // A name may have an inline definition, which emits no symbol,
            // and be an alias as well -- glibc's `libc_hidden_weak` aliases
            // `__GI_getc_unlocked`, which is also the asm name of the
            // `gnu_inline` body <bits/stdio.h> gives `getc_unlocked`. The
            // alias is the symbol.
            let Some(next) = declared.iter().find(|d| d.name == cur) else {
                return Err(if function.is_some() {
                    AliasFault::External
                } else {
                    AliasFault::Undefined
                });
            };
            emitted.get_or_insert_with(|| next.name.clone());
            cur = &next.target;
        }
        Err(AliasFault::Undefined)
    }
}

/// What initializes a flexible array member, as far as where it may appear
/// depends on it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FamInit {
    /// `{}`: nothing, which gcc discards wherever the object is static.
    Empty,
    /// A string literal, braced or not.
    String,
    /// Elements: a braced list, brace-elided values, or a designator into it.
    Elements,
}

/// The diagnostic gcc gives for initializing a flexible array member with
/// `form` in an object of `storage`, or `None` where gcc accepts it.
///
/// An automatic object cannot be given one at all, not even `{}`. In a static
/// object a list of elements is allowed only at the object's own top level,
/// and a string literal anywhere but inside an array element -- each element
/// would have a different size.
fn fam_init_violation(form: FamInit, storage: InitStorage) -> Option<&'static str> {
    let nesting = match storage {
        InitStorage::Automatic => {
            return Some("non-static initialization of a flexible array member")
        }
        InitStorage::Static(nesting) => nesting,
    };
    let rejected = match form {
        FamInit::Empty => false,
        FamInit::String => nesting.in_array,
        FamInit::Elements => nesting.nested,
    };
    rejected.then_some("initialization of flexible array member in a nested context")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse::ast::Expr;
    use crate::symbol::SymbolTable;
    use crate::target::Target;
    use crate::types::{ArrayExtent, Type};

    /// A bit-field's bytes, counted from the least significant bit of each
    /// byte for a little-endian struct and from the most significant for a
    /// big-endian one: gcc's 20230630-2 shape, `short i : 12` then
    /// `char c : 1`, holding 341 and 1.
    #[test]
    fn a_bitfields_bits_are_placed_in_its_structs_order() {
        let little = |k, w, v| bitfield_carrier_bytes(k, w, v, ByteOrder::LittleEndian);
        let big = |k, w, v| bitfield_carrier_bytes(k, w, v, ByteOrder::BigEndian);
        assert_eq!(little(0, 12, 341), vec![(0, 0x55, 0xff), (1, 0x01, 0x0f)]);
        assert_eq!(little(12, 1, 1), vec![(1, 0x10, 0x10)]);
        assert_eq!(big(0, 12, 341), vec![(0, 0x15, 0xff), (1, 0x50, 0xf0)]);
        assert_eq!(big(12, 1, 1), vec![(1, 0x08, 0x08)]);
        // Wider than the carrier can hold, or no bits at all: no bytes.
        assert!(big(120, 16, 1).is_empty());
        assert!(big(3, 0, 1).is_empty());
    }

    /// A positional initializer element holding an `int` constant.
    fn positional(value: i64, types: &TypeTable) -> InitElement {
        InitElement {
            designators: vec![],
            value: Box::new(Expr::int(value, types)),
        }
    }

    /// The same, addressed by a designator.
    fn designated(designator: Designator, value: i64, types: &TypeTable) -> InitElement {
        InitElement {
            designators: vec![designator],
            value: Box::new(Expr::int(value, types)),
        }
    }

    /// The indices `group_array_init_elements` keeps for `elements` when they
    /// initialize an `int` array of `size` elements (`None`: a bound derived
    /// from the initializer itself, as for `int a[] = {1, 2, 3}`).
    fn kept_indices(
        size: Option<usize>,
        build: impl Fn(&TypeTable) -> Vec<InitElement>,
    ) -> Vec<i64> {
        let target = Target::host();
        let mut types = TypeTable::new(&target);
        let elements = build(&types);
        let extent = size.map_or(ArrayExtent::Unknown, |n| {
            ArrayExtent::Known(crate::units::ElemCount::from_usize(n))
        });
        let array = types.intern(Type::array_of(types.int_id, extent));
        let symbols = SymbolTable::new();
        let strings = crate::strings::StringTable::new();
        let lin = Linearizer::new(&symbols, &types, &strings, &target);
        let groups = lin.group_array_init_elements(&elements, array);
        assert_eq!(groups.indices.len(), groups.element_lists.len());
        groups.indices
    }

    #[test]
    fn excess_array_elements_are_discarded() {
        // `int a[2] = {1, 2, 3};` -- the third element has nowhere to go.
        let indices = kept_indices(Some(2), |types| {
            (1..=3).map(|v| positional(v, types)).collect()
        });
        assert_eq!(indices, vec![0, 1]);
    }

    #[test]
    fn a_positional_element_past_a_designator_can_be_excess() {
        // `int a[3] = {[2] = 3, 1};` -- C17 6.7.9p17 resumes at index 3, so
        // the `1` is excess although the list is shorter than the array.
        let indices = kept_indices(Some(3), |types| {
            vec![
                designated(Designator::Index(2), 3, types),
                positional(1, types),
            ]
        });
        assert_eq!(indices, vec![2]);
    }

    #[test]
    fn a_range_designator_is_clamped_to_the_array() {
        // `int a[3] = {[0 ... 4] = 7};` initializes the three elements it has.
        let indices = kept_indices(Some(3), |types| {
            vec![designated(Designator::IndexRange(0, 4), 7, types)]
        });
        assert_eq!(indices, vec![0, 1, 2]);
    }

    /// `int m[3][2] = {[0 ... 2] = {1, 2}, [1] = {7}, [2] = 9}`: a braced
    /// list for a slot the range filled replaces the range's elements, and a
    /// brace-elided value overwrites from the slot's first element, as gcc
    /// does; both were appended after the range's, where they were excess.
    #[test]
    fn an_element_after_a_range_overrides_its_slot() {
        let target = Target::host();
        let mut types = TypeTable::new(&target);
        let row = types.intern(Type::array(types.int_id, 2));
        let matrix = types.intern(Type::array(row, 3));
        let list = |values: &[i64], types: &TypeTable| {
            let elements = values.iter().map(|&v| positional(v, types)).collect();
            Box::new(Expr::new(
                ExprKind::InitList { elements },
                Position::default(),
            ))
        };
        let elements = vec![
            InitElement {
                designators: vec![Designator::IndexRange(0, 2)],
                value: list(&[1, 2], &types),
            },
            InitElement {
                designators: vec![Designator::Index(1)],
                value: list(&[7], &types),
            },
            designated(Designator::Index(2), 9, &types),
        ];
        let symbols = SymbolTable::new();
        let strings = crate::strings::StringTable::new();
        let lin = Linearizer::new(&symbols, &types, &strings, &target);
        let groups = lin.group_array_init_elements(&elements, matrix);
        let shape = |index: i64| -> Vec<(Vec<Designator>, Option<i64>)> {
            groups.element_lists[&index]
                .iter()
                .map(|e| {
                    let value = match e.value.kind {
                        ExprKind::IntLit(v) => Some(v),
                        _ => None,
                    };
                    (e.designators.clone(), value)
                })
                .collect()
        };
        assert_eq!(shape(0), [(vec![], Some(1)), (vec![], Some(2))]);
        assert_eq!(shape(1), [(vec![], Some(7))]);
        assert_eq!(
            shape(2),
            [
                (vec![], Some(1)),
                (vec![], Some(2)),
                (vec![Designator::Index(0)], Some(9))
            ]
        );
    }

    #[test]
    fn an_initializer_derived_bound_has_no_excess() {
        // `int a[] = {1, 2, 3};` and a flexible array member (`Unknown`) are
        // sized by the initializer, so every element belongs to the object.
        let indices = kept_indices(None, |types| {
            (1..=3).map(|v| positional(v, types)).collect()
        });
        assert_eq!(indices, vec![0, 1, 2]);
        // A GNU zero-length array (`Known(0)`) has known capacity 0, so
        // elements are excess and discarded (`LINB-10`).
        let indices = kept_indices(Some(0), |types| {
            (1..=3).map(|v| positional(v, types)).collect()
        });
        assert_eq!(indices, Vec::<i64>::new());
    }

    /// The static image of `int a[2] = {1, 2, 3};` is two elements wide, not
    /// three: the excess element used to become a third `.long` under a
    /// two-element symbol, which the next symbol in the section absorbed.
    #[test]
    fn a_static_array_image_holds_no_excess_element() {
        let target = Target::host();
        let mut types = TypeTable::new(&target);
        let elements: Vec<_> = (1..=3).map(|v| positional(v, &types)).collect();
        let array = types.intern(Type::array(types.int_id, 2));
        let symbols = SymbolTable::new();
        let strings = crate::strings::StringTable::new();
        let mut lin = Linearizer::new(&symbols, &types, &strings, &target);
        let init = lin.ast_init_list_to_ir(&elements, array);
        let Initializer::Array {
            elem_size,
            total_size,
            elements,
        } = init
        else {
            panic!("an array initializer lowers to Initializer::Array, got {init:?}");
        };
        assert_eq!(elem_size, ByteSize::new(4));
        assert_eq!(total_size, ByteSize::new(8));
        assert_eq!(
            elements
                .iter()
                .map(|(offset, init)| (*offset, init.clone()))
                .collect::<Vec<_>>(),
            vec![
                (ByteSize::new(0), Initializer::Int(1)),
                (ByteSize::new(4), Initializer::Int(2))
            ],
        );
    }

    #[test]
    fn a_flexible_array_member_initializer_is_placed_as_gcc_places_it() {
        use FamInit::{Elements, Empty, String};
        let top = InitStorage::Static(StaticInitNesting::default());
        let member = InitStorage::Static(StaticInitNesting {
            nested: true,
            in_array: false,
        });
        let element = InitStorage::Static(StaticInitNesting {
            nested: true,
            in_array: true,
        });
        let nested = Some("initialization of flexible array member in a nested context");
        for form in [Empty, String, Elements] {
            assert_eq!(fam_init_violation(form, top), None, "{form:?} at top level");
        }
        assert_eq!(fam_init_violation(Empty, member), None);
        assert_eq!(fam_init_violation(String, member), None);
        assert_eq!(fam_init_violation(Elements, member), nested);
        assert_eq!(fam_init_violation(Empty, element), None);
        assert_eq!(fam_init_violation(String, element), nested);
        assert_eq!(fam_init_violation(Elements, element), nested);
        for form in [Empty, String, Elements] {
            assert_eq!(
                fam_init_violation(form, InitStorage::Automatic),
                Some("non-static initialization of a flexible array member"),
            );
        }
    }

    /// `struct V { int n; char s[]; }` initialized `{1, "x"}`: the string is
    /// laid out after `n` at the object's top level, and dropped -- leaving
    /// `n` alone -- in an array element, where it is rejected.
    #[test]
    fn a_rejected_flexible_array_member_initializer_lays_out_nothing() {
        let target = Target::host();
        let mut types = TypeTable::new(&target);
        let mut strings = crate::strings::StringTable::new();
        let (n, s) = (strings.intern("n"), strings.intern("s"));
        let chars = types.intern(Type::array_of(types.char_id, ArrayExtent::Unknown));
        let v = types.intern_struct(composite(
            vec![member(n, types.int_id, 0), member(s, chars, 4)],
            4,
            4,
        ));
        let v_array = types.intern(Type::array(v, 1));
        let list = |elements: Vec<InitElement>| InitElement {
            designators: vec![],
            value: Box::new(Expr::new_unpositioned(ExprKind::InitList { elements })),
        };
        let fields = vec![
            positional(1, &types),
            InitElement {
                designators: vec![],
                value: Box::new(Expr::new_unpositioned(ExprKind::StringLit("x".into()))),
            },
        ];
        let symbols = SymbolTable::new();
        let mut lin = Linearizer::new(&symbols, &types, &strings, &target);
        let offsets = |init: &Initializer| match init {
            Initializer::Struct { fields, .. } => {
                fields.iter().map(|f| f.0.get()).collect::<Vec<_>>()
            }
            other => panic!("a struct initializer lowers to Initializer::Struct, got {other:?}"),
        };

        let top = lin.ast_init_list_to_ir(&fields, v);
        assert_eq!(offsets(&top), vec![0, 4]);

        let init = lin.ast_init_list_to_ir(&[list(fields)], v_array);
        let Initializer::Array { elements, .. } = init else {
            panic!("an array initializer lowers to Initializer::Array, got {init:?}");
        };
        assert_eq!(elements.len(), 1);
        assert_eq!(offsets(&elements[0].1), vec![0]);
        assert_eq!(lin.static_init_nesting, StaticInitNesting::default());
    }

    // Resolving two initializers that describe overlapping storage
    // (C17 6.7.9p19).

    /// Types for the override tests:
    ///
    /// ```c
    /// struct T { int x, y; };
    /// struct S { struct T t; int z; };
    /// struct A { int a[3]; int z; };
    /// struct W { union { int i; struct { char a, b, c, d; } s; } u; };
    /// struct B { unsigned a : 4, b : 4; };
    /// struct C { struct B t; int z; };
    /// struct N { union { struct T p; int i; } u; };
    /// ```
    struct OverrideTypes {
        target: Target,
        types: TypeTable,
        strings: crate::strings::StringTable,
        symbols: SymbolTable,
        t: TypeId,
        s: TypeId,
        a: TypeId,
        w: TypeId,
        v: TypeId,
        b: TypeId,
        c: TypeId,
        n: TypeId,
        /// The `union { struct T p; int i; }` inside `struct N`.
        n_union: TypeId,
        int_array: TypeId,
    }

    fn member(name: StringId, typ: TypeId, offset: usize) -> crate::types::StructMember {
        crate::types::StructMember {
            name,
            typ,
            offset: ByteSize::from_usize(offset),
            bitfield: None,
            align: crate::types::MemberAlign::NATURAL,
        }
    }

    /// A bit-field of `width` bits at `bit_offset` of a four-byte access span
    /// based at byte 0.
    fn bitfield(
        name: StringId,
        typ: TypeId,
        bit_offset: u32,
        width: u32,
    ) -> crate::types::StructMember {
        crate::types::StructMember {
            name,
            typ,
            offset: ByteSize::ZERO,
            bitfield: Some(crate::types::BitfieldPlacement::placed(
                bit_offset, width, 4,
            )),
            align: crate::types::MemberAlign::NATURAL,
        }
    }

    fn composite(
        members: Vec<crate::types::StructMember>,
        size: usize,
        align: usize,
    ) -> crate::types::RecordDef {
        crate::types::RecordDef {
            members,
            size: ByteSize::from_usize(size),
            align: crate::units::Align::of_bytes(align as u64),
            member_align: crate::units::Align::of_bytes(align as u64),
            user_align: None,
            is_complete: true,
            ..crate::types::RecordDef::incomplete(None)
        }
    }

    impl OverrideTypes {
        fn new() -> Self {
            let target = Target::host();
            let mut types = TypeTable::new(&target);
            let mut strings = crate::strings::StringTable::new();
            let name = |strings: &mut crate::strings::StringTable, s: &str| strings.intern(s);

            let int = types.int_id;
            let ch = types.char_id;

            let (x, y) = (name(&mut strings, "x"), name(&mut strings, "y"));
            let t =
                types.intern_struct(composite(vec![member(x, int, 0), member(y, int, 4)], 8, 4));

            let (t_name, z) = (name(&mut strings, "t"), name(&mut strings, "z"));
            let s = types.intern_struct(composite(
                vec![member(t_name, t, 0), member(z, int, 8)],
                12,
                4,
            ));

            let int_array = types.intern(Type::array(int, 3));
            let a_name = name(&mut strings, "a");
            let a = types.intern_struct(composite(
                vec![member(a_name, int_array, 0), member(z, int, 12)],
                16,
                4,
            ));

            let (b, c, d) = (
                name(&mut strings, "b"),
                name(&mut strings, "c"),
                name(&mut strings, "d"),
            );
            let chars = types.intern_struct(composite(
                vec![
                    member(a_name, ch, 0),
                    member(b, ch, 1),
                    member(c, ch, 2),
                    member(d, ch, 3),
                ],
                4,
                1,
            ));
            let (i, s_name) = (name(&mut strings, "i"), name(&mut strings, "s"));
            let union_u = types.intern_union(composite(
                vec![member(i, int, 0), member(s_name, chars, 0)],
                4,
                4,
            ));
            let u_name = name(&mut strings, "u");
            let w = types.intern_struct(composite(vec![member(u_name, union_u, 0)], 4, 4));

            // `struct V { int k; union { int i; struct { char a, b, c, d; } s; } u; }`
            // -- the union has a sibling, so resetting it must leave `k` be.
            let k = name(&mut strings, "k");
            let v = types.intern_struct(composite(
                vec![member(k, int, 0), member(u_name, union_u, 4)],
                8,
                4,
            ));

            // `struct B { unsigned a : 4, b : 4; }` and the `struct C { struct
            // B t; int z; }` that holds it: two bit-fields in one carrier byte,
            // with an ordinary member beside them.
            let uint = types.uint_id;
            let bits = types.intern_struct(composite(
                vec![bitfield(a_name, uint, 0, 4), bitfield(b, uint, 4, 4)],
                4,
                4,
            ));
            let bits_holder = types.intern_struct(composite(
                vec![member(t_name, bits, 0), member(z, int, 4)],
                8,
                4,
            ));

            // `struct N { union { struct T p; int i; } u; }` -- a union whose
            // members differ in size, so that an override naming a subobject
            // of the one it holds has somewhere to fold into.
            let p_name = name(&mut strings, "p");
            let n_union = types.intern_union(composite(
                vec![member(p_name, t, 0), member(i, int, 0)],
                8,
                4,
            ));
            let n = types.intern_struct(composite(vec![member(u_name, n_union, 0)], 8, 4));

            Self {
                target,
                types,
                strings,
                symbols: SymbolTable::new(),
                t,
                s,
                a,
                w,
                v,
                b: bits,
                c: bits_holder,
                n,
                n_union,
                int_array,
            }
        }

        fn linearizer(&self) -> Linearizer<'_> {
            Linearizer::new(&self.symbols, &self.types, &self.strings, &self.target)
        }
    }

    /// One entry of a struct initializer list, as `walk_struct_init_fields`
    /// hands it over: the subobject it names and the value for it.
    fn raw(offset: usize, typ: TypeId, size: usize, init: Initializer) -> RawFieldInit {
        RawFieldInit {
            offset,
            field_size: size,
            typ,
            init,
            bitfield: None,
            held: UnionMembers::default(),
            named: UnionMembers::default(),
        }
    }

    /// The same for a bit-field: `offset` is its access span's first byte and
    /// the value goes at `bit_offset..bit_offset + width` of that span.
    fn raw_bits(
        offset: usize,
        typ: TypeId,
        bit_offset: u32,
        width: u32,
        value: i128,
    ) -> RawFieldInit {
        RawFieldInit {
            bitfield: Some(crate::types::Bitfield {
                offset: ByteSize::from_usize(offset),
                bit_offset,
                bit_width: width,
                access_bytes: 4,
            }),
            ..raw(offset, typ, 4, Initializer::Int(value))
        }
    }

    /// One `(byte offset, union type, member index)` recorded for a union.
    fn union_member(offset: usize, typ: TypeId, index: usize) -> UnionMembers {
        let mut members = UnionMembers::default();
        members.record(offset, typ, index);
        members
    }

    fn struct_init(total_size: u64, fields: &[(u64, u64, i128)]) -> Initializer {
        Initializer::Struct {
            total_size: ByteSize::new(total_size),
            fields: fields
                .iter()
                .map(|&(off, size, value)| {
                    (
                        ByteSize::new(off),
                        ByteSize::new(size),
                        Initializer::Int(value),
                    )
                })
                .collect(),
        }
    }

    /// `(offset, size, initializer)` for each entry the merge kept, in the
    /// order it kept them.
    fn kept(merged: &[RawFieldInit]) -> Vec<(usize, usize, Initializer)> {
        merged
            .iter()
            .map(|f| (f.offset, f.field_size, f.init.clone()))
            .collect()
    }

    #[test]
    fn a_range_is_a_member_when_struct_members_and_array_elements_reach_it() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();

        // The whole object, the member `t`, and `t.y` inside it.
        assert_eq!(
            lin.classify_subobject(fixture.s, 0, 12, UnionFold::default()),
            SubobjectPlace::Member
        );
        assert_eq!(
            lin.classify_subobject(fixture.s, 0, 8, UnionFold::default()),
            SubobjectPlace::Member
        );
        assert_eq!(
            lin.classify_subobject(fixture.s, 4, 4, UnionFold::default()),
            SubobjectPlace::Member
        );
        // `a[1]` of `struct A`.
        assert_eq!(
            lin.classify_subobject(fixture.a, 4, 4, UnionFold::default()),
            SubobjectPlace::Member
        );
        // The four bytes straddling `t.y` and `z` are no object at all.
        assert_eq!(
            lin.classify_subobject(fixture.s, 6, 4, UnionFold::default()),
            SubobjectPlace::NotASubobject
        );
    }

    #[test]
    fn a_range_inside_a_union_member_is_reached_through_the_union() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();

        // `u.s.b` -- one byte, reached only by choosing a union member.
        assert_eq!(
            lin.classify_subobject(fixture.w, 1, 1, UnionFold::default()),
            SubobjectPlace::ThroughUnion { offset: 0, size: 4 }
        );
        // The union named exactly is an ordinary member of `struct W`.
        assert_eq!(
            lin.classify_subobject(fixture.w, 0, 4, UnionFold::default()),
            SubobjectPlace::Member
        );
    }

    /// When both initializers name the same member of a union, the range is
    /// an ordinary subobject reached through it and the rest of that member
    /// stands. When they name different ones, it is not.
    #[test]
    fn a_union_is_descended_into_only_where_both_sides_name_the_same_member() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();

        // `n.u.p.y` of `struct N`, with the union holding `p`.
        let holds_p = union_member(0, fixture.n_union, 0);
        let names_p = union_member(0, fixture.n_union, 0);
        let names_i = union_member(0, fixture.n_union, 1);
        assert_eq!(
            lin.classify_subobject(fixture.n, 4, 4, UnionFold::new(&holds_p, &names_p, 0)),
            SubobjectPlace::Member
        );
        assert_eq!(
            lin.classify_subobject(fixture.n, 4, 4, UnionFold::new(&holds_p, &names_i, 0)),
            SubobjectPlace::ThroughUnion { offset: 0, size: 8 }
        );
        // And with nothing said about it at all.
        assert_eq!(
            lin.classify_subobject(fixture.n, 4, 4, UnionFold::default()),
            SubobjectPlace::ThroughUnion { offset: 0, size: 8 }
        );
    }

    /// `struct S s = { .t = {1, 2}, .t.y = 9, .z = 7 };` -- the override
    /// names `t.y`, so `t.x` keeps the 1 it was given.
    #[test]
    fn a_contained_override_replaces_only_the_subobject_it_names() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.t, 8, struct_init(8, &[(0, 4, 1), (4, 4, 2)])),
            raw(4, int, 4, Initializer::Int(9)),
            raw(8, int, 4, Initializer::Int(7)),
        ]);

        assert_eq!(
            kept(&merged),
            vec![
                (0, 8, struct_init(8, &[(0, 4, 1), (4, 4, 9)])),
                (8, 4, Initializer::Int(7)),
            ]
        );
    }

    /// The same one level further down: `{ .a = {1,2,3}, .a[1] = 9 }` keeps
    /// elements 0 and 2.
    #[test]
    fn a_contained_override_replaces_only_the_array_element_it_names() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let array = Initializer::Array {
            elem_size: ByteSize::new(4),
            total_size: ByteSize::new(12),
            elements: vec![
                (ByteSize::new(0), Initializer::Int(1)),
                (ByteSize::new(4), Initializer::Int(2)),
                (ByteSize::new(8), Initializer::Int(3)),
            ],
        };
        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.int_array, 12, array),
            raw(4, int, 4, Initializer::Int(9)),
        ]);

        assert_eq!(
            kept(&merged),
            vec![(
                0,
                12,
                Initializer::Array {
                    elem_size: ByteSize::new(4),
                    total_size: ByteSize::new(12),
                    elements: vec![
                        (ByteSize::new(0), Initializer::Int(1)),
                        (ByteSize::new(4), Initializer::Int(9)),
                        (ByteSize::new(8), Initializer::Int(3)),
                    ],
                }
            )]
        );
    }

    /// An initializer for a whole subobject replaces every earlier one for a
    /// part of it.
    #[test]
    fn a_containing_override_replaces_the_earlier_entry_whole() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(4, int, 4, Initializer::Int(9)),
            raw(0, fixture.t, 8, struct_init(8, &[(0, 4, 1), (4, 4, 2)])),
        ]);

        assert_eq!(
            kept(&merged),
            vec![(0, 8, struct_init(8, &[(0, 4, 1), (4, 4, 2)]))]
        );
    }

    /// Initializers for different members stand side by side.
    #[test]
    fn disjoint_entries_are_all_kept() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(0, int, 4, Initializer::Int(1)),
            raw(4, int, 4, Initializer::Int(2)),
            raw(8, int, 4, Initializer::Int(7)),
        ]);

        assert_eq!(
            kept(&merged),
            vec![
                (0, 4, Initializer::Int(1)),
                (4, 4, Initializer::Int(2)),
                (8, 4, Initializer::Int(7)),
            ]
        );
    }

    /// `{ .u.i = 0x01020304, .u.s.b = 9 }` -- a union holds one member at a
    /// time, so naming a second discards what the first wrote rather than
    /// overlaying it.
    #[test]
    fn initializing_a_second_union_member_discards_the_first() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let (int, ch) = (fixture.types.int_id, fixture.types.char_id);

        let merged = lin.merge_raw_field_inits(vec![
            raw(0, int, 4, Initializer::Int(0x01020304)),
            raw(1, ch, 1, Initializer::Int(9)),
        ]);

        assert_eq!(kept(&merged), vec![(1, 1, Initializer::Int(9))]);
    }

    /// An initializer for a whole struct, then one byte of a different member
    /// of a union inside it: only that union is reset, and the struct's other
    /// members keep what they were given.
    ///
    /// `struct V v = { .k = 5, .u.i = 0x01020304 }` followed by `.u.s.b = 9`.
    #[test]
    fn an_override_through_a_nested_union_resets_only_that_union() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let ch = fixture.types.char_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(
                0,
                fixture.v,
                8,
                struct_init(8, &[(0, 4, 5), (4, 4, 0x01020304)]),
            ),
            raw(5, ch, 1, Initializer::Int(9)),
        ]);

        assert_eq!(
            kept(&merged),
            vec![(
                0,
                8,
                Initializer::Struct {
                    total_size: ByteSize::new(8),
                    fields: vec![
                        (ByteSize::new(0), ByteSize::new(4), Initializer::Int(5)),
                        (
                            ByteSize::new(4),
                            ByteSize::new(4),
                            struct_init(4, &[(1, 1, 9)])
                        ),
                    ],
                }
            )]
        );
    }

    /// A struct whose only member is a union is the union, byte for byte, so
    /// resetting the union replaces the whole entry.
    #[test]
    fn an_override_through_a_union_filling_its_struct_replaces_the_entry() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let ch = fixture.types.char_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.w, 4, struct_init(4, &[(0, 4, 0x01020304)])),
            raw(1, ch, 1, Initializer::Int(9)),
        ]);

        assert_eq!(kept(&merged), vec![(0, 4, struct_init(4, &[(1, 1, 9)]))]);
    }

    /// "Later wins" is later in the list, not at a higher address:
    /// `{ .z = 7, .t.y = 9, .t = {1, 2} }` ends with `t` holding `{1, 2}`.
    #[test]
    fn the_override_rule_is_applied_in_source_order() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(8, int, 4, Initializer::Int(7)),
            raw(4, int, 4, Initializer::Int(9)),
            raw(0, fixture.t, 8, struct_init(8, &[(0, 4, 1), (4, 4, 2)])),
        ]);

        assert_eq!(
            kept(&merged),
            vec![
                (8, 4, Initializer::Int(7)),
                (0, 8, struct_init(8, &[(0, 4, 1), (4, 4, 2)])),
            ]
        );

        // And the other order, where the narrower one is written last.
        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.t, 8, struct_init(8, &[(0, 4, 1), (4, 4, 2)])),
            raw(8, int, 4, Initializer::Int(7)),
            raw(4, int, 4, Initializer::Int(9)),
        ]);

        assert_eq!(
            kept(&merged),
            vec![
                (0, 8, struct_init(8, &[(0, 4, 1), (4, 4, 9)])),
                (8, 4, Initializer::Int(7)),
            ]
        );
    }

    /// A member the earlier initializer left out gains an entry of its own
    /// rather than costing the whole earlier initializer: `{ .t = {1}, .t.y
    /// = 9 }` keeps `t.x`.
    #[test]
    fn an_override_of_an_uninitialized_member_is_added_to_the_earlier_entry() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.t, 8, struct_init(8, &[(0, 4, 1)])),
            raw(4, int, 4, Initializer::Int(9)),
        ]);

        assert_eq!(
            kept(&merged),
            vec![(0, 8, struct_init(8, &[(0, 4, 1), (4, 4, 9)]))]
        );
    }

    /// A bit-field's bytes are its carrier's, not its own, so the answer for
    /// them is the struct that declares it -- and they are no subobject at
    /// all when asked for as an object.
    #[test]
    fn a_bitfields_bytes_name_the_struct_that_declares_it() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();

        // `t.a` of `struct C`: byte 0, inside `t` at 0..4.
        assert_eq!(
            lin.classify_bitfield_carrier(fixture.c, 0, 1, UnionFold::default()),
            SubobjectPlace::BitfieldCarrier { offset: 0, size: 4 }
        );
        // Asked for `struct B` itself, the carrier byte is the whole of the
        // declaring struct and still must not be replaced whole.
        assert_eq!(
            lin.classify_bitfield_carrier(fixture.b, 0, 1, UnionFold::default()),
            SubobjectPlace::BitfieldCarrier { offset: 0, size: 4 }
        );
        assert_eq!(
            lin.classify_subobject(fixture.c, 0, 1, UnionFold::default()),
            SubobjectPlace::NotASubobject
        );
        // Padding inside a struct with bit-fields is still nothing at all.
        assert_eq!(
            lin.classify_bitfield_carrier(fixture.c, 1, 1, UnionFold::default()),
            SubobjectPlace::NotASubobject
        );
    }

    /// `struct C c = { .t = {1, 2}, .t.a = 3 };` -- the override names one
    /// bit-field, so the one sharing its carrier keeps its value.
    #[test]
    fn a_designated_override_of_a_bitfield_replaces_only_its_bits() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let uint = fixture.types.uint_id;

        // `{1, 2}` has already been lowered to the carrier byte it produces.
        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.b, 4, struct_init(4, &[(0, 1, 0x21)])),
            raw_bits(0, uint, 0, 4, 3),
        ]);
        assert_eq!(kept(&merged), vec![(0, 4, struct_init(4, &[(0, 1, 0x23)]))]);

        // And the other bit-field of the pair.
        let merged = lin.merge_raw_field_inits(vec![
            raw(0, fixture.b, 4, struct_init(4, &[(0, 1, 0x21)])),
            raw_bits(0, uint, 4, 4, 5),
        ]);
        assert_eq!(kept(&merged), vec![(0, 4, struct_init(4, &[(0, 1, 0x51)]))]);
    }

    /// A bit-field never supersedes an initializer for an object containing
    /// it, but a whole-struct initializer written after one does.
    #[test]
    fn a_whole_struct_initializer_supersedes_an_earlier_bitfield() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let uint = fixture.types.uint_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw_bits(0, uint, 4, 4, 5),
            raw(0, fixture.b, 4, struct_init(4, &[(0, 1, 0x21)])),
        ]);
        assert_eq!(kept(&merged), vec![(0, 4, struct_init(4, &[(0, 1, 0x21)]))]);
    }

    /// `struct N n = { .u = {1, 2}, .u.p.y = 9 };` -- the union still holds
    /// `p`, and the override names a member *of* `p`, so `p.x` keeps its 1.
    #[test]
    fn an_override_inside_the_held_union_member_folds_into_it() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let held = union_member(0, fixture.n_union, 0);
        let named = union_member(0, fixture.n_union, 0);
        let merged = lin.merge_raw_field_inits(vec![
            RawFieldInit {
                held,
                ..raw(
                    0,
                    fixture.n_union,
                    8,
                    Initializer::Struct {
                        total_size: ByteSize::new(8),
                        fields: vec![(
                            ByteSize::new(0),
                            ByteSize::new(8),
                            struct_init(8, &[(0, 4, 1), (4, 4, 2)]),
                        )],
                    },
                )
            },
            RawFieldInit {
                named,
                ..raw(4, int, 4, Initializer::Int(9))
            },
        ]);

        assert_eq!(
            kept(&merged),
            vec![(
                0,
                8,
                Initializer::Struct {
                    total_size: ByteSize::new(8),
                    fields: vec![(
                        ByteSize::new(0),
                        ByteSize::new(8),
                        struct_init(8, &[(0, 4, 1), (4, 4, 9)])
                    )],
                }
            )]
        );
    }

    /// The companion case that makes the rule a rule: naming a *different*
    /// member discards what the union held, however the two spans overlap.
    #[test]
    fn an_override_naming_a_different_union_member_still_resets_it() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            RawFieldInit {
                held: union_member(0, fixture.n_union, 0),
                ..raw(
                    0,
                    fixture.n_union,
                    8,
                    Initializer::Struct {
                        total_size: ByteSize::new(8),
                        fields: vec![(
                            ByteSize::new(0),
                            ByteSize::new(8),
                            struct_init(8, &[(0, 4, 1), (4, 4, 2)]),
                        )],
                    },
                )
            },
            RawFieldInit {
                // `.u.i`, the union's other member.
                named: union_member(0, fixture.n_union, 1),
                ..raw(0, int, 4, Initializer::Int(7))
            },
        ]);

        assert_eq!(kept(&merged), vec![(0, 8, struct_init(8, &[(0, 4, 7)]))]);
    }

    /// With nothing said about the union, the merge cannot tell "the same
    /// member, deeper" from "a different member" and takes the reset, which
    /// is the answer that discards rather than invents.
    #[test]
    fn an_override_through_a_union_nothing_names_resets_it() {
        let fixture = OverrideTypes::new();
        let lin = fixture.linearizer();
        let int = fixture.types.int_id;

        let merged = lin.merge_raw_field_inits(vec![
            raw(
                0,
                fixture.n_union,
                8,
                Initializer::Struct {
                    total_size: ByteSize::new(8),
                    fields: vec![(
                        ByteSize::new(0),
                        ByteSize::new(8),
                        struct_init(8, &[(0, 4, 1), (4, 4, 2)]),
                    )],
                },
            ),
            raw(4, int, 4, Initializer::Int(9)),
        ]);

        assert_eq!(kept(&merged), vec![(0, 8, struct_init(8, &[(4, 4, 9)]))]);
    }

    #[test]
    fn array_group_unwraps_compatible_struct_compound_literal() {
        let mut fixture = OverrideTypes::new();
        let arr = fixture.types.intern(Type::array(fixture.s, 2));
        let int = fixture.types.int_id;

        let inner_elem = InitElement {
            designators: vec![],
            value: Box::new(Expr::typed(ExprKind::IntLit(42), int, Position::default())),
        };
        let cl = Expr::typed(
            ExprKind::CompoundLiteral {
                typ: fixture.s,
                elements: vec![inner_elem],
            },
            fixture.s,
            Position::default(),
        );
        let elements = vec![InitElement {
            designators: vec![],
            value: Box::new(cl),
        }];

        let lin = fixture.linearizer();
        let groups = lin.group_array_init_elements(&elements, arr);

        assert_eq!(groups.indices, vec![0]);
        assert_eq!(groups.element_lists[&0].len(), 1);
        assert!(matches!(
            groups.element_lists[&0][0].value.kind,
            ExprKind::IntLit(42)
        ));
    }

    /// Positional continuation after a designator inside an anonymous union
    /// must advance into the enclosing struct, not into the union's next
    /// member.
    #[test]
    fn anon_union_designator_continuation_advances_to_enclosing_struct() {
        let src = "struct A { int a; union { int b; float f; }; int c; };\n\
                   static struct A sv = {.b = 2, 3};\n";
        let module = crate::ir::linearize::test_linearize::linearize_source(src, &Target::host());
        let g = module.globals.iter().find(|g| g.name == "sv").unwrap();
        let Initializer::Struct { fields, .. } = &g.init else {
            panic!("expected Struct initializer, got {:?}", g.init);
        };
        // b is at offset 4 (value 2), c is at offset 8 (value 3).
        assert_eq!(
            fields,
            &vec![
                (ByteSize::new(4), ByteSize::new(4), Initializer::Int(2)),
                (ByteSize::new(8), ByteSize::new(4), Initializer::Int(3)),
            ]
        );
    }

    /// A string initializing a char-array slot followed by a designator into
    /// that slot must overlay the designated character on both static and
    /// automatic paths.
    #[test]
    fn string_slot_followed_by_designator_overlays_character() {
        let src = "static char sb[2][3] = {\"ab\", [0][1] = 'z'};\n\
                   int f(void) { char bb[2][3] = {\"ab\", [0][1] = 'z'}; return bb[0][0] + bb[0][1]; }\n";
        let before = crate::diag::error_count();
        let module = crate::ir::linearize::test_linearize::linearize_source(src, &Target::host());
        assert_eq!(
            crate::diag::error_count(),
            before,
            "valid string + designator override should not diagnose errors"
        );
        let g = module.globals.iter().find(|g| g.name == "sb").unwrap();
        let Initializer::Array { elements, .. } = &g.init else {
            panic!("expected Array initializer, got {:?}", g.init);
        };
        let Initializer::Array { elements: row0, .. } = &elements[0].1 else {
            panic!("expected row0 Array initializer, got {:?}", elements[0].1);
        };
        assert_eq!(
            row0,
            &vec![
                (ByteSize::new(0), Initializer::Int(b'a' as i128)),
                (ByteSize::new(1), Initializer::Int(b'z' as i128)),
                (ByteSize::new(2), Initializer::Int(0)),
            ]
        );
    }

    /// Out-of-bounds nested array designators and huge FAM indices must be
    /// diagnosed instead of corrupting adjacent fields or panicking.
    #[test]
    fn nested_oob_designators_and_huge_fam_index_are_rejected() {
        for src in [
            "struct S { char c[4]; int n; }; static struct S s1 = {.c[5] = 1};\n",
            "void f(void) { struct S { char c[4]; int n; } s = {.n = 7, .c[4] = 9}; (void)s; }\n",
            "union U { int i; char c[8]; }; static union U u = {.c[9] = 1};\n",
            "struct F { int n; long a[]; }; static struct F w = {1, {[0x2000000000000000] = 5}};\n",
        ] {
            let before = crate::diag::error_count();
            let _ = crate::ir::linearize::test_linearize::linearize_source(src, &Target::host());
            assert!(
                crate::diag::error_count() > before,
                "expected error for: {src}"
            );
        }
    }

    /// Typed address-difference folding, casts, float conversions, pure
    /// compound-literal probing, 64-bit address bit-fields, and reversed
    /// scalar_storage_order const read-back.
    #[test]
    fn static_const_addr_diff_bitfield_and_sso_readback() {
        let src = "static int a[400];\n\
                   static int x;\n\
                   long d1 = (char)(&a[300] - &a[0]);\n\
                   double d2 = &a[3] - &a[0];\n\
                   long op_shl = (&a[3] - &a[0]) << 2;\n\
                   long op_neg = -(&a[3] - &a[0]);\n\
                   int op_eq = (&a[3] - &a[0]) == 3;\n\
                   unsigned op_u = ((unsigned)(&a[1] - &a[0]) - 2) / 2;\n\
                   float op_f = (float)(&a[5] - &a[0]) / 2;\n\
                   int *cl_ptr = &(int){41} - 1;\n\
                   struct { long p : 64; int q; } bf = { (long)&x, 5 };\n\
                   struct __attribute__((scalar_storage_order(\"big-endian\"))) B { int x; short h; };\n\
                   static const struct B cb = {1, 2};\n\
                   int sso_y = cb.x;\n\
                   int sso_h = cb.h;\n";
        let before = crate::diag::error_count();
        let module = crate::ir::linearize::test_linearize::linearize_source(src, &Target::host());
        assert_eq!(
            crate::diag::error_count(),
            before,
            "valid initializers failed"
        );

        let init_of = |name: &str| {
            &module
                .globals
                .iter()
                .find(|g| g.name == name)
                .unwrap_or_else(|| panic!("missing global {name}"))
                .init
        };
        assert_eq!(init_of("d1"), &Initializer::Int(44));
        assert_eq!(
            init_of("d2"),
            &Initializer::Float(crate::float::FloatVal::from_f64(3.0))
        );
        assert_eq!(init_of("op_shl"), &Initializer::Int(12));
        assert_eq!(init_of("op_neg"), &Initializer::Int(-3));
        assert_eq!(init_of("op_eq"), &Initializer::Int(1));
        assert_eq!(init_of("op_u"), &Initializer::Int(2147483647));
        assert_eq!(
            init_of("op_f"),
            &Initializer::Float(crate::float::FloatVal::from_f64(2.5))
        );
        // Pure probing: `&(int){41} - 1` must emit only one `.CL` global.
        let cl_count = module
            .globals
            .iter()
            .filter(|g| g.name.starts_with(".CL"))
            .count();
        assert_eq!(cl_count, 1, "expected 1 .CL global, got {cl_count}");
        // 64-bit address bit-field stores SymAddr("x").
        let Initializer::Struct { fields, .. } = init_of("bf") else {
            panic!("expected struct init for bf");
        };
        assert!(
            fields.iter().any(|(off, _, init)| *off == ByteSize::ZERO
                && init == &Initializer::SymAddr("x".into())),
            "64-bit address bit-field lost relocation: {fields:?}"
        );
        // Reversed scalar_storage_order const struct reads back native values.
        assert_eq!(init_of("sso_y"), &Initializer::Int(1));
        assert_eq!(init_of("sso_h"), &Initializer::Int(2));
    }

    /// Non-constant lvalue reads, narrowing address casts, and float address
    /// initializers must be rejected.
    #[test]
    fn non_const_lvalues_and_invalid_address_casts_are_rejected() {
        for src in [
            "struct S { long a, b; } s; long y = s.b;\n",
            "long arr[4]; long z = arr[2];\n",
            "struct T { int *p; } t; int *q = t.p;\n",
            "int x; unsigned long u = (unsigned int)(unsigned long)&x;\n",
            "int x; long l = (char)(long)&x;\n",
            "int s; float f = (long)&s;\n",
        ] {
            let before = crate::diag::error_count();
            let _ = crate::ir::linearize::test_linearize::linearize_source(src, &Target::host());
            assert!(
                crate::diag::error_count() > before,
                "expected error for: {src}"
            );
        }
    }
}
