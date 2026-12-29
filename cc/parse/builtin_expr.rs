//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// GCC/clang __builtin_* expressions, and the object-size and _chk
// support they need
//

use super::ast::{
    BinaryOp, CalleeBinding, Expr, ExprKind, FpCompare, GnuAtomicOp, LibFn, OffsetOfPath, UnaryOp,
};
use super::builtin_args::ConstantArgument;
use super::library_builtin::LibraryBuiltin;
use super::lowering_builtin::CEXPI_BUILTINS;
use super::parser::{ParseError, ParseResult, Parser};
use crate::diag;
use crate::float::{FloatVal, NanKind};
use crate::strings::StringId;
use crate::symbol::{Namespace, Symbol, SymbolId};
use crate::token::lexer::Position;
use crate::types::{FloatClass, Type, TypeId, TypeKind, TypeModifiers};
use crate::units::ByteSize;
use gettextrs::gettext;

/// What is statically known about the object a pointer points into, and
/// where inside it the pointer points.
///
/// `whole` / `offset` describe the complete object; `sub` / `sub_offset`
/// describe the innermost aggregate containing the designated byte. For a
/// plain array the two coincide.
///
/// Through a pointer -- `p->name`, `(*p).name`, `p[1].name` -- the complete
/// object is unknown (`whole` is `None`) while the member named is not: its
/// declared size is the subobject, which is what `__builtin_object_size`
/// types 1 and 3 answer with, as gcc does once optimizing. A trailing array
/// of such an object is not: it may be a flexible array in all but name
/// (`open_end`), so its subobject is unknown too.
#[derive(Clone, Copy)]
pub(crate) struct ObjectExtent {
    whole: Option<u64>,
    offset: u64,
    sub: Option<u64>,
    sub_offset: u64,
    /// The current subobject reaches the end of an object whose size is not
    /// known, so storage may continue past its declared end.
    open_end: bool,
}

impl ObjectExtent {
    /// A pointer to the start of an object of `size` bytes.
    fn whole_of(size: u64) -> Option<Self> {
        Some(ObjectExtent {
            whole: Some(size),
            offset: 0,
            sub: Some(size),
            sub_offset: 0,
            open_end: false,
        })
    }

    /// What a pointer of unknown provenance points at: an object of unknown
    /// size, nothing yet known about its subobjects.
    fn pointee() -> Self {
        ObjectExtent {
            whole: None,
            offset: 0,
            sub: None,
            sub_offset: 0,
            open_end: true,
        }
    }

    /// Whether the complete object is one the expression names, so that the
    /// answer needs no optimization to find: gcc answers through a pointer
    /// only once optimizing.
    pub(super) fn names_the_object(&self) -> bool {
        self.whole.is_some()
    }

    /// Move the pointer by `bytes`, staying inside both objects.
    fn advance(self, bytes: i128) -> Option<Self> {
        let offset = i128::from(self.offset).checked_add(bytes)?;
        let sub_offset = i128::from(self.sub_offset).checked_add(bytes)?;
        // Out of bounds either way: gcc gives up rather than reporting a size
        // that would licence an overrun. An unknown object has no bound to
        // leave, and an unknown subobject none to check.
        if let Some(whole) = self.whole {
            if offset < 0 || offset > i128::from(whole) {
                return None;
            }
        }
        if let Some(sub) = self.sub {
            if sub_offset < 0 || sub_offset > i128::from(sub) {
                return None;
            }
        }
        Some(ObjectExtent {
            offset: u64::try_from(offset).unwrap_or(0),
            sub_offset: u64::try_from(sub_offset).unwrap_or(0),
            ..self
        })
    }

    /// Step into a member at `offset` bytes with size `size`, which becomes
    /// the new innermost subobject. `at_end` says the member ends its
    /// container, and `array` that it is an array: one at the end of an
    /// object of unknown size is not bounded by its declared size.
    fn narrow(self, offset: u64, size: u64, at_end: bool, array: bool) -> Option<Self> {
        let open_end = self.open_end && at_end;
        Some(ObjectExtent {
            whole: self.whole,
            offset: self.offset.checked_add(offset)?,
            sub: (!(open_end && array)).then_some(size),
            sub_offset: 0,
            open_end,
        })
    }

    /// Bytes from the pointer to the end of the selected object, when that
    /// object's size is known.
    pub(super) fn remaining(self, closest_subobject: bool) -> Option<u64> {
        if closest_subobject {
            Some(self.sub?.saturating_sub(self.sub_offset))
        } else {
            Some(self.whole?.saturating_sub(self.offset))
        }
    }
}

impl Parser<'_> {
    /// `__builtin_constant_p(arg)`: the answer, or the operand deferred.
    ///
    /// gcc's rules (`fold_builtin_constant_p`), in its order:
    ///
    /// 1. A constant is 1. Constant-ness, not integer-ness:
    ///    `__builtin_constant_p(3.14)` is 1 in gcc. The integer folder
    ///    deliberately refuses a floating literal, since 6.6 makes one an
    ///    integer constant expression only as the operand of a cast, so the
    ///    floating fold has to be asked as well.
    /// 2. The address of a string literal's first character is 1
    ///    ([`Self::is_string_literal_start`]).
    /// 3. Anything else of pointer or aggregate type is 0 at once -- even
    ///    `char *p = (char *)16;` asked about `p` -- and so is everything at
    ///    `-O0`, where no optimization will run to prove it constant. gcc
    ///    then answers on the spot: the answer is a constant, and
    ///    `if (__builtin_constant_p(n))` drops its arm as any other constant
    ///    condition does (gcc.c-torture 20030330-1).
    /// 4. The rest is deferred. Answering 1 here is final -- nothing later
    ///    makes a constant unconstant -- but answering 0 is not: gcc decides
    ///    *after* optimization, so `int x = 42; __builtin_constant_p(x)` is 1
    ///    at `-O1` and above, and only propagation knows. The linearizer
    ///    answers an operand with side effects 0, and `sccp` the rest.
    fn constant_p(&self, arg: Expr) -> ExprKind {
        let is_constant = self.eval_const_expr(&arg).is_some()
            || crate::constexpr::eval_float(self, crate::constexpr::ConstScope::Standard, &arg)
                .is_some();
        if is_constant || self.is_string_literal_start(&arg) {
            ExprKind::IntLit(1)
        } else if !self.library_call_policy.optimizing
            || arg.typ.is_some_and(|t| {
                // A GNU vector is a value (`TypeKind::Vector`), not an
                // aggregate: gcc answers 1 for a vector of constants once optimized.
                matches!(
                    self.types.kind(t),
                    TypeKind::Pointer
                        | TypeKind::Array
                        | TypeKind::Struct
                        | TypeKind::Union
                        | TypeKind::Function
                )
            })
        {
            ExprKind::IntLit(0)
        } else {
            ExprKind::ConstantP(Box::new(arg))
        }
    }

    /// Whether `expr` is the address of a string literal's first character,
    /// which `__builtin_constant_p` answers 1 as gcc does: the literal itself
    /// (`"hi"`, which decays to it), `&"hi"`, `&"hi"[0]`, `&*"hi"` and
    /// `"hi" + 0`, through any conversion that keeps the representation --
    /// to a pointer, or to an integer as wide as one (gcc's `STRIP_NOPS`).
    /// `(int)"hi"` on LP64 truncates, and `"hi" + 1` is not the start.
    fn is_string_literal_start(&self, expr: &Expr) -> bool {
        let is_zero = |e: &Expr| self.eval_const_expr(e) == Some(0);
        match &expr.kind {
            _ if expr.is_string_literal() => true,
            ExprKind::Cast {
                cast_type,
                expr: inner,
            } => {
                let keeps = match self.types.kind(*cast_type) {
                    TypeKind::Pointer => true,
                    _ => {
                        self.types.is_integer(*cast_type)
                            && self.types.value_bits(*cast_type)
                                == self.types.value_bits(self.types.void_ptr_id)
                    }
                };
                keeps && self.is_string_literal_start(inner)
            }
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => match &operand.kind {
                _ if operand.is_string_literal() => true,
                ExprKind::Index { array, index } => array.is_string_literal() && is_zero(index),
                ExprKind::Unary {
                    op: UnaryOp::Deref,
                    operand: inner,
                } => self.is_string_literal_start(inner),
                _ => false,
            },
            ExprKind::Binary {
                op: BinaryOp::Add | BinaryOp::Sub,
                left,
                right,
                ..
            } => self.is_string_literal_start(left) && is_zero(right),
            _ => false,
        }
    }

    /// Whether an expression is a literal constant, with nothing to evaluate.
    ///
    /// Used to decide whether a discarded operand can be dropped outright or
    /// has to be kept for its side effects. Deliberately conservative: it
    /// answers `true` only for the shapes that plainly compute nothing, so a
    /// wrong answer keeps a harmless dead operand rather than losing a side
    /// effect.
    pub(super) fn is_literal_constant(expr: &Expr) -> bool {
        match &expr.kind {
            ExprKind::IntLit(_)
            | ExprKind::FloatLit(_)
            | ExprKind::CharLit(_)
            | ExprKind::StringLit(_) => true,
            ExprKind::Cast { expr: inner, .. } => Self::is_literal_constant(inner),
            ExprKind::Unary { op, operand } => {
                matches!(op, UnaryOp::Neg | UnaryOp::BitNot | UnaryOp::Not)
                    && Self::is_literal_constant(operand)
            }
            _ => false,
        }
    }

    /// Whether a declaration in scope displaces the builtin meaning the parser
    /// would otherwise give `name_id`.
    ///
    /// `offsetof` and `alignof` are not C17 keywords -- the first is a macro,
    /// the second a C23 spelling -- so a program may use either as an
    /// identifier, and gcc accepts that. `alloca` yields to an object but not
    /// to a function declaration, which is what <alloca.h> provides. The
    /// library builtins (`abs`, `fabs`, `floor`, ...) survive a function
    /// declaration only if it is compatible with the prototype their table
    /// gives (see `library_prototype_matches`), and the functions gcc expands
    /// late (`sqrt`, `floor`, `memcpy`, ...) not a definition of the function
    /// at all.
    ///
    /// The reserved spellings (`__builtin_*`, `_Alignof`, `__alignof__`) are
    /// never displaced: C17 7.1.3 reserves them to the implementation in every
    /// scope, so a program that declares one has no claim on the name.
    pub(super) fn builtin_is_shadowed(&self, name_id: StringId) -> bool {
        let shadowed_by_any_decl = matches!(name_id, crate::kw::OFFSETOF | crate::kw::ALIGNOF_C23);
        let library = LibraryBuiltin::by_bare_name(name_id);
        let shadowable = shadowed_by_any_decl || library.is_some() || name_id == crate::kw::ALLOCA;
        if !shadowable {
            return false;
        }

        // `-fno-builtin` / `-fno-builtin-NAME` turn the bare spellings off
        // outright, whether or not anything declares them. gcc's rule is that
        // the flag disables builtins not beginning with `__builtin_`, and
        // `shadowable` is exactly that set -- the names that are not reserved
        // to the implementation, and so are the user's to mean something else
        // by.
        if let Some(name) = self.idents.get_opt(name_id) {
            if crate::builtins::bare_builtin_disabled(name) {
                return true;
            }
        }
        // A definition in this translation unit is the function called; one
        // further down is found by the linearizer instead.
        if library.is_some_and(|lb| lb.is_displaced(&self.defined_functions)) {
            return true;
        }

        let Some(symbol_id) = self.symbols.lookup_id(name_id, Namespace::Ordinary) else {
            // Strict C requires a declaration even for a library function.
            return self.idents.strict;
        };
        let sym = self.symbols.get(symbol_id);
        let typ = sym.typ;
        // A `static` declaration or definition gives internal linkage, which
        // C17 7.1.3 allows for any non-reserved identifier: it names the
        // translation unit's own function, never the C library builtin.
        shadowed_by_any_decl
            || sym.linkage == crate::symbol::Linkage::Internal
            || self.types.kind(typ) != TypeKind::Function
            || library.is_some_and(|lb| !self.library_prototype_matches(lb, typ))
    }

    /// The parenthesised level of `__builtin_frame_address` or
    /// `__builtin_return_address`.
    ///
    /// It must be a non-negative integer constant: the backend walks that
    /// many frame records, and there is no loop for a run-time count. gcc
    /// rejects anything else with the same "invalid argument" wording.
    fn parse_frame_level(&mut self, builtin: &str) -> ParseResult<u32> {
        self.expect_special(b'(')?;
        let level = self.parse_assignment_expr()?;
        self.expect_special(b')')?;
        self.eval_const_expr(&level)
            .and_then(|n| u32::try_from(n).ok())
            .ok_or_else(|| {
                ParseError::new(
                    format!(
                        "invalid argument to '{builtin}': \
                         the level must be a non-negative integer constant"
                    ),
                    level.pos,
                )
            })
    }

    /// One of the C99 7.12.14 relations: `__builtin_isgreater` and its five
    /// siblings, and C23's `__builtin_iseqsig`.
    ///
    /// C17 7.12.14p1 requires real floating arguments. gcc relaxes that to
    /// "both real, at least one of them floating": an integer operand beside a
    /// floating one is accepted, and two integers, a pointer, a complex value
    /// or a structure is the error reported below, in gcc's words.
    ///
    /// The operands go through the usual arithmetic conversions, as the
    /// relational operators they stand for do, so `isless(1, 2.0)` compares
    /// two `double`s rather than reading an `int` as one. The result is `int`,
    /// 0 or 1.
    ///
    /// The comparison itself is desugared in the linearizer: writing it out as
    /// `a < b` here would duplicate the operand expressions, and
    /// `isunordered(f(), g())` must call each function once.
    fn parse_fp_compare(
        &mut self,
        name_id: StringId,
        token_pos: Position,
        cmp: FpCompare,
    ) -> ParseResult<Expr> {
        self.expect_special(b'(')?;
        let lhs = self.parse_assignment_expr()?;
        self.expect_special(b',')?;
        let rhs = self.parse_assignment_expr()?;
        self.expect_special(b')')?;

        let common = match (lhs.typ, rhs.typ) {
            (Some(l), Some(r)) if self.fp_compare_operands_valid(l, r) => {
                self.usual_arithmetic_conversions(l, r)
            }
            (Some(_), Some(_)) => {
                let name = self.idents.get_opt(name_id).unwrap_or("").to_string();
                diag::error_args(
                    token_pos,
                    "non-floating-point arguments in call to function '{0}'",
                    &[&name],
                );
                self.types.double_id
            }
            // An operand whose type is unknown has been diagnosed already.
            (Some(t), None) | (None, Some(t)) if self.types.is_float(t) => t,
            _ => self.types.double_id,
        };

        let lhs = self.convert_operand(lhs, common);
        let rhs = self.convert_operand(rhs, common);
        Ok(Self::typed_expr(
            ExprKind::FpCompare {
                cmp,
                lhs: Box::new(lhs),
                rhs: Box::new(rhs),
            },
            self.types.int_id,
            token_pos,
        ))
    }

    /// Whether `l` and `r` may be the operands of an fp comparison builtin:
    /// both real (integer or real floating), and at least one floating.
    fn fp_compare_operands_valid(&self, l: TypeId, r: TypeId) -> bool {
        let t = &self.types;
        // `is_integer` asks only the kind, so `_Complex int` and a vector of
        // `int` would pass it; neither is real.
        let real =
            |id| !t.is_complex(id) && !t.is_vector(id) && (t.is_integer(id) || t.is_float(id));
        real(l) && real(r) && (t.is_float(l) || t.is_float(r))
    }

    /// `__builtin_va_*`: the variadic-argument builtins, plus `_Generic`.
    fn parse_varargs_builtin(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        match name_id {
            crate::kw::BUILTIN_VA_ARG_PACK | crate::kw::BUILTIN_VA_ARG_PACK_LEN => Some((|| {
                let is_len = name_id == crate::kw::BUILTIN_VA_ARG_PACK_LEN;
                let spelling = if is_len {
                    "__builtin_va_arg_pack_len"
                } else {
                    "__builtin_va_arg_pack"
                };
                self.expect_special(b'(')?;
                self.expect_special(b')')?;

                // Both name the *caller's* variadic arguments, so there has to
                // be a caller whose arguments are known: the enclosing
                // function must be variadic, and must be `always_inline` so
                // that the call site is substituted in. Checked here because
                // this is the last point where either fact is visible --
                // `ir::Function` records neither, and the backends infer
                // variadic-ness from the presence of `va_start`.
                if !self.enclosing_function.forwarding {
                    crate::diag::error_args(
                        token_pos,
                        "'{0}' may only be used in a variadic function declared __attribute__((always_inline))",
                        &[spelling],
                    );
                }

                let (kind, typ) = if is_len {
                    (ExprKind::VaArgPackLen, self.types.int_id)
                } else {
                    (ExprKind::VaArgPack, self.types.void_id)
                };
                Ok(Self::typed_expr(kind, typ, token_pos))
            })(
            )),

            crate::kw::BUILTIN_VA_START | crate::kw::BUILTIN_MS_VA_START => Some((|| {
                // __builtin_va_start(ap, last_param), or the Microsoft
                // flavour of it, which only an `ms_abi` function may use.
                let wants = if name_id == crate::kw::BUILTIN_MS_VA_START {
                    crate::abi::CallingConv::Win64
                } else {
                    crate::abi::CallingConv::C
                };
                self.expect_special(b'(')?;
                let ap = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                // Second arg is a parameter name
                let last_param_pos = self.current_pos();
                let last_param = self.expect_identifier()?;
                self.expect_special(b')')?;
                if !self.check_va_start(last_param, token_pos, last_param_pos)
                    || !self.check_va_start_convention(wants, &ap, token_pos)
                {
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::VaStart {
                        ap: Box::new(ap),
                        last_param,
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::GENERIC => Some(self.parse_generic_selection(token_pos)),
            crate::kw::BUILTIN_VA_ARG => Some((|| {
                // __builtin_va_arg(ap, type)
                self.expect_special(b'(')?;
                let ap = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                // Second arg is a type, whose extents the value carries.
                let type_pos = self.current_pos();
                let (arg_type, dims) = self.parse_type_name_vm()?;
                self.expect_special(b')')?;
                if !self.check_va_arg_type(arg_type, type_pos) {
                    return Ok(self.diagnosed_call(self.types.int_id, token_pos));
                }
                let value = Self::typed_expr(
                    ExprKind::VaArg {
                        ap: Box::new(ap),
                        arg_type,
                    },
                    arg_type,
                    token_pos,
                );
                Ok(self.with_type_name_extents(dims, value))
            })()),
            crate::kw::BUILTIN_VA_END | crate::kw::BUILTIN_MS_VA_END => Some((|| {
                // __builtin_va_end(ap)
                self.expect_special(b'(')?;
                let ap = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::VaEnd { ap: Box::new(ap) },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_VA_COPY | crate::kw::BUILTIN_MS_VA_COPY => Some((|| {
                // __builtin_va_copy(dest, src)
                self.expect_special(b'(')?;
                let dest = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let src = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::VaCopy {
                        dest: Box::new(dest),
                        src: Box::new(src),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            _ => None,
        }
    }

    /// gcc's rules for `__builtin_va_start(ap, last)`: the enclosing
    /// function must be variadic (an error), and `last` should be its last
    /// named parameter (a warning: `last` locates nothing here, the ABI's
    /// register save area does). `false` once the error is reported.
    fn check_va_start(&self, last: StringId, pos: Position, last_pos: Position) -> bool {
        let function = self.enclosing_function;
        if !function.variadic {
            diag::error(
                pos,
                &gettext("'va_start' used in function with fixed arguments"),
            );
            return false;
        }
        if function.last_param != Some(last) {
            diag::group_warning(
                "varargs",
                last_pos,
                &gettext("second parameter of 'va_start' not last named argument"),
            );
        }
        true
    }

    /// Each `va_start` belongs to one convention: `__builtin_va_start` lays
    /// out a System V `va_list` from the register save area, and
    /// `__builtin_ms_va_start` points a `__builtin_ms_va_list` at the stacked
    /// arguments of an `ms_abi` function. Either in the other kind of function
    /// is an error, as clang makes it -- gcc accepts both and emits code that
    /// reads the wrong frame -- and so is the Microsoft one on a list that is
    /// not a `__builtin_ms_va_list`. `false` once one is reported.
    fn check_va_start_convention(
        &self,
        wants: crate::abi::CallingConv,
        ap: &Expr,
        pos: Position,
    ) -> bool {
        use crate::abi::CallingConv;
        let message = match (wants, self.enclosing_function.conv) {
            (CallingConv::C, CallingConv::Win64) => "'va_start' used in Win64 ABI function",
            (CallingConv::Win64, CallingConv::C) => {
                "'__builtin_ms_va_start' used in System V ABI function"
            }
            (CallingConv::Win64, _) if !ap.typ.is_some_and(|t| self.types.is_ms_va_list(t)) => {
                "first argument to '__builtin_ms_va_start' not of type '__builtin_ms_va_list'"
            }
            _ => return true,
        };
        diag::error(pos, message);
        false
    }

    /// gcc's rules for `__builtin_va_arg(ap, type)`: the type must be a
    /// complete object type (C17 7.16.1.1p2), so an incomplete or function
    /// type is an error; one the default argument promotions change can
    /// never match what a caller passed, a warning. `false` once the error is
    /// reported. Types are named unqualified, as gcc names them.
    fn check_va_arg_type(&mut self, typ: TypeId, pos: Position) -> bool {
        let typ = self.types.unqualified(typ);
        let named = self.types.format_type(typ, Some(self.idents));
        if self.types.kind(typ) == TypeKind::Function {
            diag::error_args(
                pos,
                "second argument to 'va_arg' is a function type '{0}'",
                &[&named],
            );
            return false;
        }
        if self.type_name_is_incomplete(typ) {
            diag::error_args(
                pos,
                "second argument to 'va_arg' is of incomplete type '{0}'",
                &[&named],
            );
            return false;
        }
        let promoted = self.types.default_argument_promote(typ);
        let promotes = matches!(
            self.types.kind(typ),
            TypeKind::Bool | TypeKind::Char | TypeKind::Short | TypeKind::Float
        );
        if promotes && promoted != typ {
            let promoted = self.types.format_type(promoted, Some(self.idents));
            diag::warning_args(
                pos,
                "'{0}' is promoted to '{1}' when passed through '...'",
                &[&named, &promoted],
            );
            // gcc's second note, that the call will abort, is not given:
            // c17 reads the promoted value and converts it.
            diag::note_args(
                pos,
                "(so you should pass '{1}' not '{0}' to 'va_arg')",
                &[&named, &promoted],
            );
        }
        true
    }

    /// `__builtin_choose_expr`.
    fn parse_choose_expr(&mut self, name_id: StringId) -> Option<ParseResult<Expr>> {
        match name_id {
            crate::kw::BUILTIN_CHOOSE_EXPR => Some((|| {
                // __builtin_choose_expr(c, a, b) - selects at parse time.
                //
                // Unlike `?:` the condition must be a constant expression and
                // only the selected arm is kept, so the other one need not
                // even type-check. That is the whole point of it: glibc uses
                // it to pick between expressions that are valid for different
                // argument types. The selection therefore happens here, next
                // to `_Generic`, rather than anywhere downstream.
                self.expect_special(b'(')?;
                let cond_pos = self.current_pos();
                let cond = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let then_mark = self.reverse_atomic_mark();
                let then_expr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let else_mark = self.reverse_atomic_mark();
                let else_expr = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                match self.eval_const_expr(&cond) {
                    Some(v) => {
                        // The arm not chosen accesses nothing, as in gcc.
                        let else_held = self.take_reverse_atomic_members(else_mark);
                        if v != 0 {
                            Ok(then_expr)
                        } else {
                            self.take_reverse_atomic_members(then_mark);
                            self.reverse_atomic_members.extend(else_held);
                            Ok(else_expr)
                        }
                    }
                    None => {
                        diag::error(
                            cond_pos,
                            &gettext(
                                "first argument to '__builtin_choose_expr' must be a constant expression",
                            ),
                        );
                        Ok(then_expr)
                    }
                }
            })()),
            _ => None,
        }
    }

    /// `alloca`, bare or reserved, the stack pointer's save and restore,
    /// and `__builtin_clear_padding`.
    fn parse_memory_builtin(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        match name_id {
            crate::kw::BUILTIN_STACK_SAVE => Some((|| {
                // gcc's `void *__builtin_stack_save(void)`.
                use super::library_builtin::ProtoType::VoidPtr;
                let void_ptr = self.types.void_ptr_id;
                if self
                    .parse_prototyped_builtin(name_id, VoidPtr, &[], false)?
                    .is_none()
                {
                    return Ok(self.diagnosed_call(void_ptr, token_pos));
                }
                Ok(Self::typed_expr(ExprKind::StackSave, void_ptr, token_pos))
            })()),
            crate::kw::BUILTIN_STACK_RESTORE => Some((|| {
                // gcc's `void __builtin_stack_restore(void *)`.
                use super::library_builtin::ProtoType::{Void, VoidPtr};
                let void = self.types.void_id;
                let args = self.parse_prototyped_builtin(name_id, Void, &[VoidPtr], false)?;
                let Some(ptr) = args.and_then(|args| args.into_iter().next()) else {
                    return Ok(self.diagnosed_call(void, token_pos));
                };
                Ok(Self::typed_expr(
                    ExprKind::StackRestore { ptr: Box::new(ptr) },
                    void,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_CLEAR_PADDING => Some(self.parse_clear_padding(token_pos)),
            crate::kw::BUILTIN_HAS_ATTRIBUTE => Some(self.parse_has_attribute(token_pos)),
            crate::kw::BUILTIN_ALLOCA | crate::kw::ALLOCA => Some((|| {
                // gcc's prototype is `void *(size_t)`, for either spelling.
                use super::library_builtin::ProtoType::{SizeT, VoidPtr};
                let args = self.parse_prototyped_builtin(name_id, VoidPtr, &[SizeT], false)?;
                let Some(size) = args.and_then(|args| args.into_iter().next()) else {
                    return Ok(self.diagnosed_call(self.types.void_ptr_id, token_pos));
                };
                Ok(Self::typed_expr(
                    ExprKind::Alloca {
                        size: Box::new(size),
                    },
                    self.types.void_ptr_id,
                    token_pos,
                ))
            })()),
            _ => None,
        }
    }

    /// Floating-point constants, classification and sign tests.
    fn parse_float_builtin(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        if let Some(&(_, real, complex, cexp)) = CEXPI_BUILTINS.iter().find(|row| row.0 == name_id)
        {
            return Some(self.parse_cexpi(name_id, real, complex, cexp, token_pos));
        }
        if let Some(&(_, value, suffix)) = FLOAT_CONSTANT_BUILTINS
            .iter()
            .find(|(id, _, _)| *id == name_id)
        {
            return Some(self.parse_float_constant_builtin(name_id, value, suffix, token_pos));
        }
        match name_id {
            // FLT_ROUNDS - returns current rounding mode (1 = to nearest)
            crate::kw::BUILTIN_FLT_ROUNDS => Some((|| {
                self.expect_special(b'(')?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::IntLit(1), // IEEE 754 default: round to nearest
                    self.types.int_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_ISGREATER
            | crate::kw::BUILTIN_ISGREATEREQUAL
            | crate::kw::BUILTIN_ISLESS
            | crate::kw::BUILTIN_ISLESSEQUAL
            | crate::kw::BUILTIN_ISLESSGREATER
            | crate::kw::BUILTIN_ISUNORDERED
            | crate::kw::BUILTIN_ISEQSIG => {
                let cmp = match name_id {
                    crate::kw::BUILTIN_ISGREATER => FpCompare::Greater,
                    crate::kw::BUILTIN_ISGREATEREQUAL => FpCompare::GreaterEqual,
                    crate::kw::BUILTIN_ISLESS => FpCompare::Less,
                    crate::kw::BUILTIN_ISLESSEQUAL => FpCompare::LessEqual,
                    crate::kw::BUILTIN_ISLESSGREATER => FpCompare::LessGreater,
                    crate::kw::BUILTIN_ISEQSIG => FpCompare::Equal,
                    _ => FpCompare::Unordered,
                };
                Some(self.parse_fp_compare(name_id, token_pos, cmp))
            }
            _ => None,
        }
    }

    /// Optimiser hints, stack introspection, `setjmp`/`longjmp` and `offsetof`.
    fn parse_misc_builtin(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        match name_id {
            crate::kw::BUILTIN_UNREACHABLE => Some((|| {
                // __builtin_unreachable() - marks code as unreachable
                // Takes no arguments, returns void
                // Behavior is undefined if actually reached at runtime
                self.expect_special(b'(')?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::Unreachable,
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_TRAP => Some((|| {
                // __builtin_trap() - the target's trap instruction. Takes no
                // arguments, returns void, never returns.
                let call_pos = self.current_pos();
                self.expect_special(b'(')?;
                let args = self.parse_argument_list()?;
                self.expect_special(b')')?;
                self.check_argument_count(Some(name_id), args.len(), 0, Some(0), call_pos);
                Ok(Self::typed_expr(
                    ExprKind::Trap,
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_TGMATH => Some(self.parse_tgmath(token_pos)),
            crate::kw::BUILTIN_UNWIND_INIT => Some((|| {
                self.expect_special(b'(')?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::UnwindInit,
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_CONSTANT_P => Some((|| {
                // __builtin_constant_p(expr) - returns 1 if expr is a constant, 0 otherwise
                // This is evaluated at compile time, not runtime
                self.expect_special(b'(')?;
                let arg = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                let kind = self.constant_p(arg);
                Ok(Self::typed_expr(kind, self.types.int_id, token_pos))
            })()),
            crate::kw::BUILTIN_EXPECT => Some((|| {
                // `__builtin_expect(long expr, long c)` returns `long` (an
                // rvalue, decaying arrays/functions and converting `expr` to
                // `long`), and still evaluates `c` when it may have side effects.
                self.expect_special(b'(')?;
                let expr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let expected = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                self.check_register_array_decay(&expr);
                let long_id = self.types.long_id;
                let pos = expr.pos;
                let mut cast_expr = Self::typed_expr(
                    ExprKind::Cast {
                        expr: Box::new(expr),
                        cast_type: long_id,
                    },
                    long_id,
                    pos,
                );
                if Self::is_literal_constant(&expected) {
                    cast_expr.unlikely = matches!(expected.kind, ExprKind::IntLit(0));
                    return Ok(cast_expr);
                }
                Ok(Self::typed_expr(
                    ExprKind::Comma(vec![expected, cast_expr]),
                    long_id,
                    pos,
                ))
            })()),
            // `__builtin_expect_with_probability(long expr, long c, double p)`
            crate::kw::BUILTIN_EXPECT_WITH_PROBABILITY => Some((|| {
                self.expect_special(b'(')?;
                let expr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let expected = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let probability = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                self.check_register_array_decay(&expr);
                let in_range = crate::constexpr::eval_float(
                    &*self,
                    crate::constexpr::ConstScope::Standard,
                    &probability,
                )
                .map(|v| v.to_f64())
                .is_some_and(|p| (0.0..=1.0).contains(&p));
                if !in_range {
                    diag::error(
                        probability.pos,
                        &gettext("probability must be a constant floating-point expression between 0 and 1"),
                    );
                }
                let long_id = self.types.long_id;
                let pos = expr.pos;
                let cast_expr = Self::typed_expr(
                    ExprKind::Cast {
                        expr: Box::new(expr),
                        cast_type: long_id,
                    },
                    long_id,
                    pos,
                );
                if Self::is_literal_constant(&expected) {
                    return Ok(cast_expr);
                }
                Ok(Self::typed_expr(
                    ExprKind::Comma(vec![expected, cast_expr]),
                    long_id,
                    pos,
                ))
            })()),
            // Where the call is written, as gcc answers them in C: the
            // presumed file name and line (after `#line`), and the enclosing
            // function's name, or "" outside one.
            crate::kw::BUILTIN_FILE | crate::kw::BUILTIN_FUNCTION => Some((|| {
                self.expect_special(b'(')?;
                self.expect_special(b')')?;
                let text = if name_id == crate::kw::BUILTIN_FILE {
                    diag::effective_position(token_pos).0
                } else {
                    self.enclosing_function
                        .name
                        .and_then(|n| self.idents.get_opt(n))
                        .unwrap_or("")
                        .to_string()
                };
                let payload = crate::token::lexer::literal_payload(&text);
                let len = payload.chars().count() + 1;
                let const_char = self
                    .types
                    .qualified_with(self.types.char_id, TypeModifiers::CONST);
                let typ = self.types.intern(Type::array(const_char, len));
                Ok(Self::typed_expr(
                    ExprKind::StringLit(payload),
                    typ,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_LINE => Some((|| {
                self.expect_special(b'(')?;
                self.expect_special(b')')?;
                let line = diag::effective_position(token_pos).1;
                Ok(Self::typed_expr(
                    ExprKind::IntLit(i64::from(line)),
                    self.types.int_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_ASSUME_ALIGNED => Some(self.parse_assume_aligned(token_pos)),
            crate::kw::BUILTIN_EXTRACT_RETURN_ADDR => Some((|| {
                // Identity on both targets c17 has. The builtin exists for
                // architectures that encode a flag in the return address --
                // ARM Thumb sets bit 0 -- and there is nothing to strip on
                // x86-64 or AArch64, which is exactly what gcc does there.
                // Returning the argument keeps it evaluated exactly once.
                self.expect_special(b'(')?;
                let addr = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(addr)
            })()),
            crate::kw::BUILTIN_CLEAR_CACHE => Some((|| {
                // `__builtin___clear_cache(begin, end)` -- make instructions
                // written as data visible to the fetcher. A JIT is wrong
                // without it on AArch64, where the caches are not coherent;
                // on x86-64 they are, and gcc expands it to nothing.
                //
                // Lowered to libgcc's `__clear_cache`, which every target
                // provides and which is the no-op on x86-64. One spelling,
                // both targets, and correct on the one where it matters.
                self.expect_special(b'(')?;
                let begin = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let end = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                let void_id = self.types.void_id;
                let void_ptr = self.types.void_ptr_id;
                let sym = self
                    .declare_libm_function("__clear_cache", void_id, &[void_ptr, void_ptr])
                    .ok_or_else(|| ParseError::new("cannot declare __clear_cache", token_pos))?;
                Ok(Self::typed_expr(
                    ExprKind::Call {
                        func: Box::new(Self::typed_expr(ExprKind::Ident(sym), void_id, token_pos)),
                        args: vec![begin, end],
                        binding: CalleeBinding::Library,
                        known: None,
                    },
                    void_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_CLASSIFY_TYPE => Some((|| {
                // __builtin_classify_type(expr) -- a compile-time code for the
                // argument's type family. Like `sizeof`, the argument is not
                // evaluated; unlike `sizeof`, gcc takes an expression rather
                // than a type name.
                //
                // The codes are gcc's, and were read off gcc rather than from
                // its source: the conversions happen first, so a `char`, an
                // enumeration and a `_Bool` all answer 1, and an array, a
                // function and a string literal all answer 5 because they
                // decay. Only the families below are reachable from C.
                self.expect_special(b'(')?;
                let arg = self.unevaluated_if(true, Self::parse_assignment_expr)?;
                self.expect_special(b')')?;
                let typ = arg.typ.unwrap_or(self.types.int_id);
                if self.types.kind(typ) == TypeKind::Void {
                    diag::error(arg.pos, &gettext("invalid use of void expression"));
                }
                let code = if self.types.is_complex(typ) {
                    9
                } else if self.types.is_vector(typ) {
                    -1
                } else {
                    match self.types.kind(typ) {
                        TypeKind::Void => 0,
                        TypeKind::Struct => 12,
                        TypeKind::Union => 13,
                        TypeKind::Pointer | TypeKind::Array | TypeKind::Function => 5,
                        k if self.types.is_float(typ) => {
                            let _ = k;
                            8
                        }
                        // Every remaining arithmetic type is an integer one by
                        // the time the conversions are done with it.
                        _ => 1,
                    }
                };
                Ok(Self::typed_expr(
                    ExprKind::IntLit(code),
                    self.types.int_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_TYPES_COMPATIBLE_P => Some((|| {
                // __builtin_types_compatible_p(type1, type2) - returns 1 if types are compatible
                // This is evaluated at compile time, ignoring top-level qualifiers
                self.expect_special(b'(')?;
                let type1 = self.parse_type_name()?;
                self.expect_special(b',')?;
                let type2 = self.parse_type_name()?;
                self.expect_special(b')')?;
                // Check type compatibility (ignoring qualifiers)
                let compatible = self.types.types_compatible(type1, type2);
                Ok(Self::typed_expr(
                    ExprKind::IntLit(if compatible { 1 } else { 0 }),
                    self.types.int_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_FRAME_ADDRESS => Some((|| {
                // __builtin_frame_address(level) - returns void*, address of frame at level
                // Level 0 is the current frame, 1 is the caller's frame, etc.
                let level = self.parse_frame_level("__builtin_frame_address")?;
                Ok(Self::typed_expr(
                    ExprKind::FrameAddress { level },
                    self.types.void_ptr_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_RETURN_ADDRESS => Some((|| {
                // __builtin_return_address(level) - returns void*, return address at level
                // Level 0 is the current function's return address
                let level = self.parse_frame_level("__builtin_return_address")?;
                Ok(Self::typed_expr(
                    ExprKind::ReturnAddress { level },
                    self.types.void_ptr_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_SETJMP => Some((|| {
                // gcc's `int __builtin_setjmp(void *)`: 0 directly, 1 when
                // `__builtin_longjmp` resumes it.
                use super::library_builtin::ProtoType::{Int, VoidPtr};
                let args = self.parse_prototyped_builtin(name_id, Int, &[VoidPtr], false)?;
                let Some(env) = args.and_then(|args| args.into_iter().next()) else {
                    return Ok(self.diagnosed_call(self.types.int_id, token_pos));
                };
                Ok(Self::typed_expr(
                    ExprKind::Setjmp { env: Box::new(env) },
                    self.types.int_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_LONGJMP => Some((|| {
                // gcc's `void __builtin_longjmp(void *, int)`. The value is
                // not passed anywhere: the setjmp it resumes always returns
                // 1, and gcc rejects any other.
                use super::library_builtin::ProtoType::{Int, Void, VoidPtr};
                let args = self.parse_prototyped_builtin(name_id, Void, &[VoidPtr, Int], false)?;
                let Some([env, val]) = args.and_then(|args| <[Expr; 2]>::try_from(args).ok())
                else {
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                };
                if self.constant_argument(&val, 1..=1) != ConstantArgument::InRange(1) {
                    diag::error(
                        token_pos,
                        &gettext("'__builtin_longjmp' second argument must be 1"),
                    );
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::Longjmp {
                        env: Box::new(env),
                        val: Box::new(val),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::BUILTIN_OFFSETOF | crate::kw::OFFSETOF => {
                Some((|| {
                    // __builtin_offsetof(type, member-designator)
                    // Returns the byte offset of a member within a struct/union
                    // member-designator can be .field or [index] chains
                    self.expect_special(b'(')?;
                    // Parse the type name
                    let type_id = self.parse_type_name()?;
                    self.expect_special(b',')?;
                    // Parse member-designator starting with field name (no dot prefix for first field)
                    // Subsequent components use .field or [index] syntax
                    let mut path = Vec::new();
                    // The indices that are not constants, by their place in
                    // `path`, where each stands as index 0.
                    let mut variable: Vec<(usize, Expr)> = Vec::new();
                    // Expect identifier for first member
                    let first_field = self.expect_identifier()?;
                    path.push(OffsetOfPath::Field(first_field));
                    // Parse subsequent designators
                    loop {
                        if self.is_special(b'.') {
                            self.advance();
                            let field = self.expect_identifier()?;
                            path.push(OffsetOfPath::Field(field));
                        } else if self.is_special(b'[') {
                            self.advance();
                            let index_expr = self.parse_expression()?;
                            let index_pos = index_expr.pos;
                            self.expect_special(b']')?;
                            if !index_expr.typ.is_some_and(|t| self.types.is_integer(t)) {
                                return Err(ParseError::new(
                                    "array index in offsetof is not an integer",
                                    index_pos,
                                ));
                            }
                            match self.eval_const_expr(&index_expr) {
                                Some(index_val) => path.push(OffsetOfPath::Index(index_val as i64)),
                                // A GNU extension: C17 7.19p3 makes the
                                // designator one whose address is a constant.
                                None => {
                                    variable.push((path.len(), index_expr));
                                    path.push(OffsetOfPath::Index(0));
                                }
                            }
                        } else {
                            break;
                        }
                    }
                    self.expect_special(b')')?;
                    // C17 7.19p3: the member designator is one whose address
                    // `&(t.member-designator)` is a constant -- so never a
                    // bit-field.
                    let mut current = type_id;
                    let mut path_valid = true;
                    // The element size each variable index scales by.
                    let mut scales: Vec<(Expr, ByteSize)> = Vec::new();
                    let mut variable = variable.into_iter().peekable();
                    for (at, step) in path.iter().enumerate() {
                        if let (OffsetOfPath::Index(_), Some(elem)) =
                            (step, self.types.base_type(current))
                        {
                            if let Some((_, index)) = variable.next_if(|(place, _)| *place == at) {
                                scales.push((index, self.types.byte_size(elem)));
                            }
                        }
                        current = match step {
                            OffsetOfPath::Field(name) => {
                                let kind = self.types.kind(current);
                                if !matches!(kind, TypeKind::Struct | TypeKind::Union) {
                                    diag::error(
                                    token_pos,
                                    &gettext("request for member in something not a structure or union"),
                                );
                                    path_valid = false;
                                    break;
                                }
                                if !self.types.is_composite_complete(current) {
                                    let tname = self.types.format_type(current, Some(self.idents));
                                    diag::error_args(
                                        token_pos,
                                        "invalid use of undefined type '{0}'",
                                        &[&tname],
                                    );
                                    path_valid = false;
                                    break;
                                }
                                match self.types.find_member(current, *name) {
                                    Some(m) if m.bitfield.is_some() => {
                                        diag::error_args(
                                        token_pos,
                                        "attempt to take address of bit-field structure member '{0}'",
                                        &[self.idents.get_opt(*name).unwrap_or("")],
                                    );
                                        path_valid = false;
                                        break;
                                    }
                                    Some(m) => m.typ,
                                    None => {
                                        let tname =
                                            self.types.format_type(current, Some(self.idents));
                                        let fname = self.idents.get_opt(*name).unwrap_or("");
                                        diag::error_args(
                                            token_pos,
                                            "'{0}' has no member named '{1}'",
                                            &[&tname, fname],
                                        );
                                        path_valid = false;
                                        break;
                                    }
                                }
                            }
                            OffsetOfPath::Index(_) => {
                                if self.types.kind(current) != TypeKind::Array {
                                    diag::error(
                                    token_pos,
                                    &gettext("subscripted value is neither array nor pointer nor vector"),
                                );
                                    path_valid = false;
                                    break;
                                }
                                match self.types.base_type(current) {
                                    Some(elem) => elem,
                                    None => {
                                        path_valid = false;
                                        break;
                                    }
                                }
                            }
                        };
                    }
                    if !path_valid {
                        return Ok(Self::typed_expr(
                            ExprKind::IntLit(0),
                            self.types.ulong_id,
                            token_pos,
                        ));
                    }
                    let constant = Self::typed_expr(
                        ExprKind::OffsetOf { type_id, path },
                        self.types.ulong_id, // size_t is typically unsigned long
                        token_pos,
                    );
                    Ok(self.offsetof_plus_variable_indices(constant, scales))
                })())
            }
            // Atomic builtins (Clang __c11_atomic_* for C11 stdatomic.h)
            _ => None,
        }
    }

    /// `offsetof` whose designator has array indices that are not constants
    /// (a GNU extension): `constant`, the offset with each of them taken as
    /// 0, plus each index converted to `size_t` times its element size --
    /// an ordinary run-time `size_t` expression. With no such index it is
    /// `constant` itself, an integer constant expression.
    fn offsetof_plus_variable_indices(
        &self,
        constant: Expr,
        scales: Vec<(Expr, ByteSize)>,
    ) -> Expr {
        let size_t = self.types.ulong_id;
        scales.into_iter().fold(constant, |sum, (index, scale)| {
            let pos = index.pos;
            let index = Self::typed_expr(
                ExprKind::Cast {
                    cast_type: size_t,
                    expr: Box::new(index),
                },
                size_t,
                pos,
            );
            let scale = Self::typed_expr(ExprKind::IntLit(scale.get() as i64), size_t, pos);
            let term = Self::typed_expr(
                ExprKind::Binary {
                    op: BinaryOp::Mul,
                    left: Box::new(index),
                    right: Box::new(scale),
                },
                size_t,
                pos,
            );
            Self::typed_expr(
                ExprKind::Binary {
                    op: BinaryOp::Add,
                    left: Box::new(sum),
                    right: Box::new(term),
                },
                size_t,
                pos,
            )
        })
    }

    /// `__c11_atomic_fetch_<op>(ptr, val, order)`: apply the operation and
    /// return the old value.  The result type is the pointed-to type.
    /// Validate that `ptr` is a pointer to an object for a C11 atomic builtin.
    fn check_c11_atomic_ptr(&mut self, ptr: &Expr, name: StringId, arg_index: usize) -> bool {
        let Some(typ) = ptr.typ else {
            return true;
        };
        let typ = self.decayed_type(typ);
        let valid = self.types.kind(typ) == TypeKind::Pointer
            && self.types.base_type(typ).is_some_and(|p| {
                !matches!(self.types.kind(p), TypeKind::Void | TypeKind::Function)
            });
        if !valid {
            let type_name = self.types.format_type(typ, Some(self.idents));
            let name_s = self.idents.get_opt(name).unwrap_or("");
            diag::error_args(
                ptr.pos,
                "operand type '{0}' is incompatible with argument {1} of '{2}'",
                &[&type_name, &arg_index.to_string(), name_s],
            );
        }
        valid
    }

    fn parse_atomic_fetch_op(
        &mut self,
        name_id: StringId,
        token_pos: Position,
        kind: fn(Box<Expr>, Box<Expr>, Box<Expr>) -> ExprKind,
    ) -> ParseResult<Expr> {
        self.expect_special(b'(')?;
        let ptr = self.parse_assignment_expr()?;
        self.expect_special(b',')?;
        let val = self.parse_assignment_expr()?;
        self.expect_special(b',')?;
        let order = self.parse_assignment_expr()?;
        self.expect_special(b')')?;
        let result_type = self.pointee_or_int(&ptr);
        if !self.check_atomic_object(&ptr, name_id, true) {
            return Ok(self.diagnosed_call(result_type, token_pos));
        }
        Ok(Self::typed_expr(
            kind(Box::new(ptr), Box::new(val), Box::new(order)),
            result_type,
            token_pos,
        ))
    }

    /// Clang's `__c11_atomic_*` family, behind C11 <stdatomic.h>.
    fn parse_atomic_builtin(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        match name_id {
            crate::kw::C11_ATOMIC_INIT => Some((|| {
                // __c11_atomic_init(ptr, val) - initialize atomic (no ordering)
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let val = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                if !self.check_c11_atomic_ptr(&ptr, name_id, 1) {
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicInit {
                        ptr: Box::new(ptr),
                        val: Box::new(val),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_LOAD => Some((|| {
                // __c11_atomic_load(ptr, order) - returns *ptr atomically
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                let result_type = self.pointee_or_int(&ptr);
                if !self.check_c11_atomic_ptr(&ptr, name_id, 1) {
                    return Ok(self.diagnosed_call(result_type, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicLoad {
                        ptr: Box::new(ptr),
                        order: Box::new(order),
                    },
                    result_type,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_STORE => Some((|| {
                // __c11_atomic_store(ptr, val, order) - *ptr = val atomically
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let val = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                if !self.check_c11_atomic_ptr(&ptr, name_id, 1) {
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicStore {
                        ptr: Box::new(ptr),
                        val: Box::new(val),
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_EXCHANGE => Some((|| {
                // __c11_atomic_exchange(ptr, val, order) - swap and return old
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let val = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                let result_type = self.pointee_or_int(&ptr);
                if !self.check_c11_atomic_ptr(&ptr, name_id, 1) {
                    return Ok(self.diagnosed_call(result_type, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicExchange {
                        ptr: Box::new(ptr),
                        val: Box::new(val),
                        order: Box::new(order),
                    },
                    result_type,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_COMPARE_EXCHANGE_STRONG => Some((|| {
                // __c11_atomic_compare_exchange_strong(ptr, expected, desired, succ, fail)
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let expected = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let desired = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let succ_order = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let fail_order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                if !self.check_c11_atomic_ptr(&ptr, name_id, 1)
                    || !self.check_c11_atomic_ptr(&expected, name_id, 2)
                {
                    return Ok(self.diagnosed_call(self.types.bool_id, token_pos));
                }
                // Returns bool (_Bool)
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicCompareExchangeStrong {
                        ptr: Box::new(ptr),
                        expected: Box::new(expected),
                        desired: Box::new(desired),
                        succ_order: Box::new(succ_order),
                        fail_order: Box::new(fail_order),
                    },
                    self.types.bool_id,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_COMPARE_EXCHANGE_WEAK => Some((|| {
                // __c11_atomic_compare_exchange_weak(ptr, expected, desired, succ, fail)
                // Note: Implemented as strong (no spurious failures)
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let expected = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let desired = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let succ_order = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let fail_order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                if !self.check_c11_atomic_ptr(&ptr, name_id, 1)
                    || !self.check_c11_atomic_ptr(&expected, name_id, 2)
                {
                    return Ok(self.diagnosed_call(self.types.bool_id, token_pos));
                }
                // Returns bool (_Bool)
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicCompareExchangeWeak {
                        ptr: Box::new(ptr),
                        expected: Box::new(expected),
                        desired: Box::new(desired),
                        succ_order: Box::new(succ_order),
                        fail_order: Box::new(fail_order),
                    },
                    self.types.bool_id,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_FETCH_ADD => Some(self.parse_atomic_fetch_op(
                name_id,
                token_pos,
                |ptr, val, order| ExprKind::C11AtomicFetchAdd { ptr, val, order },
            )),
            crate::kw::C11_ATOMIC_FETCH_SUB => Some(self.parse_atomic_fetch_op(
                name_id,
                token_pos,
                |ptr, val, order| ExprKind::C11AtomicFetchSub { ptr, val, order },
            )),
            crate::kw::C11_ATOMIC_FETCH_AND => Some(self.parse_atomic_fetch_op(
                name_id,
                token_pos,
                |ptr, val, order| ExprKind::C11AtomicFetchAnd { ptr, val, order },
            )),
            crate::kw::C11_ATOMIC_FETCH_OR => Some(self.parse_atomic_fetch_op(
                name_id,
                token_pos,
                |ptr, val, order| ExprKind::C11AtomicFetchOr { ptr, val, order },
            )),
            crate::kw::C11_ATOMIC_FETCH_XOR => Some(self.parse_atomic_fetch_op(
                name_id,
                token_pos,
                |ptr, val, order| ExprKind::C11AtomicFetchXor { ptr, val, order },
            )),
            crate::kw::C11_ATOMIC_THREAD_FENCE => Some((|| {
                // __c11_atomic_thread_fence(order) - memory fence
                self.expect_special(b'(')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicThreadFence {
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::C11_ATOMIC_SIGNAL_FENCE => Some((|| {
                // __c11_atomic_signal_fence(order) - compiler barrier
                self.expect_special(b'(')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicSignalFence {
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::SYNC_FETCH_AND_ADD => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Add, false, false))
            }
            crate::kw::SYNC_ADD_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Add, true, false))
            }
            crate::kw::ATOMIC_FETCH_ADD => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Add, false, true))
            }
            crate::kw::ATOMIC_ADD_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Add, true, true))
            }
            crate::kw::SYNC_FETCH_AND_SUB => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Sub, false, false))
            }
            crate::kw::SYNC_SUB_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Sub, true, false))
            }
            crate::kw::ATOMIC_FETCH_SUB => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Sub, false, true))
            }
            crate::kw::ATOMIC_SUB_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Sub, true, true))
            }
            crate::kw::SYNC_FETCH_AND_AND => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::And, false, false))
            }
            crate::kw::SYNC_AND_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::And, true, false))
            }
            crate::kw::ATOMIC_FETCH_AND => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::And, false, true))
            }
            crate::kw::ATOMIC_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::And, true, true))
            }
            crate::kw::SYNC_FETCH_AND_OR => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Or, false, false))
            }
            crate::kw::SYNC_OR_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Or, true, false))
            }
            crate::kw::ATOMIC_FETCH_OR => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Or, false, true))
            }
            crate::kw::ATOMIC_OR_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Or, true, true))
            }
            crate::kw::SYNC_FETCH_AND_XOR => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Xor, false, false))
            }
            crate::kw::SYNC_XOR_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Xor, true, false))
            }
            crate::kw::ATOMIC_FETCH_XOR => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Xor, false, true))
            }
            crate::kw::ATOMIC_XOR_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Xor, true, true))
            }
            crate::kw::SYNC_FETCH_AND_NAND => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Nand, false, false))
            }
            crate::kw::SYNC_NAND_AND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Nand, true, false))
            }
            crate::kw::ATOMIC_FETCH_NAND => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Nand, false, true))
            }
            crate::kw::ATOMIC_NAND_FETCH => {
                Some(self.parse_gnu_atomic_rmw(name_id, token_pos, GnuAtomicOp::Nand, true, true))
            }
            crate::kw::SYNC_BOOL_COMPARE_AND_SWAP => {
                Some(self.parse_gnu_atomic_cas(name_id, token_pos, false))
            }
            crate::kw::SYNC_VAL_COMPARE_AND_SWAP => {
                Some(self.parse_gnu_atomic_cas(name_id, token_pos, true))
            }
            crate::kw::SYNC_LOCK_TEST_AND_SET => Some((|| {
                // An acquire exchange. `__sync_*` predates the C11 orders and
                // this one is documented as acquire rather than sequentially
                // consistent; c17's exchange is sequentially consistent, which
                // is stronger and therefore correct.
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let val = self.parse_assignment_expr()?;
                self.skip_trailing_sync_args()?;
                let result_type = self.pointee_or_int(&ptr);
                if !self.check_atomic_object(&ptr, name_id, false) {
                    return Ok(self.diagnosed_call(result_type, token_pos));
                }
                let order = self.seq_cst_literal(token_pos);
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicExchange {
                        ptr: Box::new(ptr),
                        val: Box::new(val),
                        order: Box::new(order),
                    },
                    result_type,
                    token_pos,
                ))
            })()),
            crate::kw::SYNC_LOCK_RELEASE => Some((|| {
                // A release store of zero.
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.skip_trailing_sync_args()?;
                if !self.check_atomic_object(&ptr, name_id, false) {
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                }
                let zero = Self::typed_expr(ExprKind::IntLit(0), self.types.int_id, token_pos);
                let order = self.seq_cst_literal(token_pos);
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicStore {
                        ptr: Box::new(ptr),
                        val: Box::new(zero),
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::SYNC_SYNCHRONIZE => Some((|| {
                self.expect_special(b'(')?;
                self.expect_special(b')')?;
                let order = self.seq_cst_literal(token_pos);
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicThreadFence {
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::ATOMIC_LOAD_N => Some((|| {
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                let result_type = self.pointee_or_int(&ptr);
                if !self.check_atomic_object(&ptr, name_id, false) {
                    return Ok(self.diagnosed_call(result_type, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicLoad {
                        ptr: Box::new(ptr),
                        order: Box::new(order),
                    },
                    result_type,
                    token_pos,
                ))
            })()),
            crate::kw::ATOMIC_STORE_N => Some((|| {
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let val = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                if !self.check_atomic_object(&ptr, name_id, false) {
                    return Ok(self.diagnosed_call(self.types.void_id, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicStore {
                        ptr: Box::new(ptr),
                        val: Box::new(val),
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::ATOMIC_EXCHANGE_N => Some((|| {
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let val = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                let result_type = self.pointee_or_int(&ptr);
                if !self.check_atomic_object(&ptr, name_id, false) {
                    return Ok(self.diagnosed_call(result_type, token_pos));
                }
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicExchange {
                        ptr: Box::new(ptr),
                        val: Box::new(val),
                        order: Box::new(order),
                    },
                    result_type,
                    token_pos,
                ))
            })()),
            crate::kw::ATOMIC_COMPARE_EXCHANGE_N => Some((|| {
                // (ptr, expected, desired, weak, success_order, failure_order)
                // `expected` is a pointer here, exactly as in the C11 builtin,
                // so the node is the same one.
                self.expect_special(b'(')?;
                let ptr = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let expected = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let desired = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let weak = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let succ_order = self.parse_assignment_expr()?;
                self.expect_special(b',')?;
                let fail_order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                if !self.check_atomic_object(&ptr, name_id, false) {
                    return Ok(self.diagnosed_call(self.types.int_id, token_pos));
                }
                // c17 implements both as strong, so the flag chooses only
                // which node is built; a weak exchange that never fails
                // spuriously is a conforming weak exchange. If `weak` is not
                // a constant expression, preserve its side effects before the
                // exchange.
                let weak_const = self.eval_const_expr(&weak);
                let is_weak = weak_const.is_some_and(|v| v != 0);
                let (ptr, expected, desired, succ_order, fail_order) = (
                    Box::new(ptr),
                    Box::new(expected),
                    Box::new(desired),
                    Box::new(succ_order),
                    Box::new(fail_order),
                );
                let kind = if is_weak {
                    ExprKind::C11AtomicCompareExchangeWeak {
                        ptr,
                        expected,
                        desired,
                        succ_order,
                        fail_order,
                    }
                } else {
                    ExprKind::C11AtomicCompareExchangeStrong {
                        ptr,
                        expected,
                        desired,
                        succ_order,
                        fail_order,
                    }
                };
                let cas = Self::typed_expr(kind, self.types.bool_id, token_pos);
                if weak_const.is_none() {
                    Ok(Self::typed_expr(
                        ExprKind::Comma(vec![weak, cas]),
                        self.types.bool_id,
                        token_pos,
                    ))
                } else {
                    Ok(cas)
                }
            })()),
            crate::kw::ATOMIC_TEST_AND_SET | crate::kw::ATOMIC_CLEAR => {
                Some(self.parse_atomic_flag_op(name_id, token_pos))
            }
            crate::kw::ATOMIC_THREAD_FENCE => Some((|| {
                self.expect_special(b'(')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicThreadFence {
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::ATOMIC_SIGNAL_FENCE => Some((|| {
                self.expect_special(b'(')?;
                let order = self.parse_assignment_expr()?;
                self.expect_special(b')')?;
                Ok(Self::typed_expr(
                    ExprKind::C11AtomicSignalFence {
                        order: Box::new(order),
                    },
                    self.types.void_id,
                    token_pos,
                ))
            })()),
            crate::kw::ATOMIC_ALWAYS_LOCK_FREE | crate::kw::ATOMIC_IS_LOCK_FREE => {
                Some(self.parse_lock_free_query(name_id, token_pos))
            }
            _ => None,
        }
    }

    /// `__atomic_test_and_set(ptr, order)` and `__atomic_clear(ptr, order)`,
    /// which gcc declares `bool (volatile void *, int)` and
    /// `void (volatile void *, int)`.
    ///
    /// Each works on the one byte at `ptr`, whatever it points to: the
    /// test-and-set exchanges 1 into it and reports whether it was already
    /// set (gcc documents "some non-zero value"; 1 is the one every target
    /// uses), the clear stores 0 into it.
    fn parse_atomic_flag_op(&mut self, name_id: StringId, pos: Position) -> ParseResult<Expr> {
        use super::library_builtin::ProtoType::{Bool, Int, Void, VolatileVoidPtr};
        let set = name_id == crate::kw::ATOMIC_TEST_AND_SET;
        let (ret, result) = if set {
            (Bool, self.types.int_id)
        } else {
            (Void, self.types.void_id)
        };
        let args = self.parse_prototyped_builtin(name_id, ret, &[VolatileVoidPtr, Int], false)?;
        let Some([ptr, order]) = args.and_then(|args| <[Expr; 2]>::try_from(args).ok()) else {
            return Ok(self.diagnosed_call(result, pos));
        };
        let uchar = self.types.uchar_id;
        let flag = self.types.intern(Type::pointer(uchar));
        let (ptr, order) = (Box::new(self.convert_operand(ptr, flag)), Box::new(order));
        let value = Self::typed_expr(ExprKind::IntLit(i64::from(set)), uchar, pos);
        if !set {
            let store = ExprKind::C11AtomicStore {
                ptr,
                val: Box::new(value),
                order,
            };
            return Ok(Self::typed_expr(store, result, pos));
        }
        let exchange = ExprKind::C11AtomicExchange {
            ptr,
            val: Box::new(value),
            order,
        };
        let swapped = Self::typed_expr(exchange, uchar, pos);
        let zero = Self::typed_expr(ExprKind::IntLit(0), uchar, pos);
        let was_set = ExprKind::Binary {
            op: BinaryOp::Ne,
            left: Box::new(swapped),
            right: Box::new(zero),
        };
        Ok(Self::typed_expr(was_set, result, pos))
    }

    /// `__atomic_always_lock_free(size, ptr)` and `__atomic_is_lock_free`,
    /// which gcc declares `bool (size_t, const volatile void *)`.
    ///
    /// Answered at parse time from the size alone, which is what both
    /// reduce to here: c17's atomics are lock-free exactly at the machine
    /// integer widths, and an over-aligned pointer cannot make a 16-byte
    /// object lock-free when the target has no 16-byte atomic. The `always`
    /// form is a constant, so its size must be one.
    fn parse_lock_free_query(&mut self, name_id: StringId, pos: Position) -> ParseResult<Expr> {
        use super::library_builtin::ProtoType::{Bool, ConstVolatileVoidPtr, SizeT};
        let bool_id = self.types.bool_id;
        let params = [SizeT, ConstVolatileVoidPtr];
        let args = self.parse_prototyped_builtin(name_id, Bool, &params, false)?;
        let Some(size) = args.and_then(|args| args.into_iter().next()) else {
            return Ok(self.diagnosed_call(bool_id, pos));
        };
        let size = match self.constant_argument(&size, i128::MIN..=i128::MAX) {
            ConstantArgument::InRange(n) => Some(n),
            _ if name_id == crate::kw::ATOMIC_ALWAYS_LOCK_FREE => {
                diag::error_args(
                    size.pos,
                    "non-constant argument 1 to '{0}'",
                    &["__atomic_always_lock_free"],
                );
                return Ok(self.diagnosed_call(bool_id, pos));
            }
            _ => None,
        };
        let lock_free = size
            .and_then(|n| u64::try_from(n).ok())
            .is_some_and(crate::target::atomic_is_lock_free);
        Ok(Self::typed_expr(
            ExprKind::IntLit(i64::from(lock_free)),
            bool_id,
            pos,
        ))
    }

    /// Whether `ptr` may be the object operand of the `__atomic_*` or
    /// `__sync_*` builtin `name`, which is overloaded on it: gcc requires a
    /// pointer to an integer or a pointer, of a size an atomic operation
    /// has -- and, for an `arithmetic` operation, not to a `_Bool`. Reported
    /// in gcc's words when it is not.
    fn check_atomic_object(&mut self, ptr: &Expr, name: StringId, arithmetic: bool) -> bool {
        let Some(typ) = ptr.typ else {
            return true;
        };
        let typ = self.decayed_type(typ);
        let pointee = (self.types.kind(typ) == TypeKind::Pointer)
            .then(|| self.types.base_type(typ))
            .flatten();
        let valid = pointee.is_some_and(|p| {
            let kind = self.types.kind(p);
            let operand = (self.is_integral(p) && !(arithmetic && kind == TypeKind::Bool))
                || kind == TypeKind::Pointer;
            operand && matches!(self.types.byte_size(p).get(), 1 | 2 | 4 | 8 | 16)
        });
        if !valid {
            let type_name = self.types.format_type(typ, Some(self.idents));
            let name = self.idents.get_opt(name).unwrap_or("");
            diag::error_args(
                ptr.pos,
                "operand type '{0}' is incompatible with argument 1 of '{1}'",
                &[&type_name, name],
            );
        }
        valid
    }

    /// The pointee type of `ptr`, or `int` when it is not a pointer. The
    /// diagnostic for the non-pointer case comes from the argument check.
    fn pointee_or_int(&self, ptr: &Expr) -> TypeId {
        let ptr_type = ptr.typ.unwrap_or(self.types.void_ptr_id);
        self.types.base_type(ptr_type).unwrap_or(self.types.int_id)
    }

    /// The `memory_order_seq_cst` constant, for the `__sync_*` builtins, which
    /// predate the C11 orders and are all sequentially consistent.
    fn seq_cst_literal(&self, pos: Position) -> Expr {
        Self::typed_expr(
            ExprKind::IntLit(crate::ir::MemoryOrder::SeqCst as i64),
            self.types.int_id,
            pos,
        )
    }

    /// Consume the optional trailing arguments a `__sync_*` builtin accepts.
    ///
    /// gcc documents every one of them as taking "an optional list of
    /// variables protected by the memory barrier", which it then ignores. A
    /// call that passes them must still parse.
    fn skip_trailing_sync_args(&mut self) -> ParseResult<()> {
        while self.is_special(b',') {
            self.advance();
            let _ = self.parse_assignment_expr()?;
        }
        self.expect_special(b')')?;
        Ok(())
    }

    /// `__sync_fetch_and_op` / `__sync_op_and_fetch` and their `__atomic_`
    /// counterparts.
    ///
    /// The `__atomic_` forms carry an explicit memory order; the `__sync_`
    /// ones are sequentially consistent and instead accept the trailing
    /// variable list gcc ignores.
    fn parse_gnu_atomic_rmw(
        &mut self,
        name_id: StringId,
        token_pos: Position,
        op: GnuAtomicOp,
        returns_new: bool,
        has_order: bool,
    ) -> ParseResult<Expr> {
        self.expect_special(b'(')?;
        let ptr = self.parse_assignment_expr()?;
        self.expect_special(b',')?;
        let val = self.parse_assignment_expr()?;
        let order = if has_order {
            self.expect_special(b',')?;
            let o = self.parse_assignment_expr()?;
            self.expect_special(b')')?;
            o
        } else {
            self.skip_trailing_sync_args()?;
            self.seq_cst_literal(token_pos)
        };
        let result_type = self.pointee_or_int(&ptr);
        if !self.check_atomic_object(&ptr, name_id, true) {
            return Ok(self.diagnosed_call(result_type, token_pos));
        }
        Ok(Self::typed_expr(
            ExprKind::GnuAtomicRmw {
                op,
                ptr: Box::new(ptr),
                val: Box::new(val),
                order: Box::new(order),
                returns_new,
            },
            result_type,
            token_pos,
        ))
    }

    /// `__sync_bool_compare_and_swap` and `__sync_val_compare_and_swap`.
    fn parse_gnu_atomic_cas(
        &mut self,
        name_id: StringId,
        token_pos: Position,
        returns_old: bool,
    ) -> ParseResult<Expr> {
        self.expect_special(b'(')?;
        let ptr = self.parse_assignment_expr()?;
        self.expect_special(b',')?;
        let expected = self.parse_assignment_expr()?;
        self.expect_special(b',')?;
        let desired = self.parse_assignment_expr()?;
        self.skip_trailing_sync_args()?;
        let result_type = if returns_old {
            self.pointee_or_int(&ptr)
        } else {
            self.types.int_id
        };
        if !self.check_atomic_object(&ptr, name_id, false) {
            return Ok(self.diagnosed_call(result_type, token_pos));
        }
        Ok(Self::typed_expr(
            ExprKind::GnuAtomicCas {
                ptr: Box::new(ptr),
                expected: Box::new(expected),
                desired: Box::new(desired),
                returns_old,
            },
            result_type,
            token_pos,
        ))
    }

    /// The floating type `suffix` names, or `None` where the target has no
    /// such type: `_Float128` is `__float128`, which macOS lacks, and
    /// `_Float64x` needs a format wider than `double`.
    fn float_suffix_type(&self, suffix: FloatSuffix) -> Option<TypeId> {
        let t = &self.types;
        Some(match suffix {
            FloatSuffix::Double => t.double_id,
            FloatSuffix::Float => t.float_id,
            FloatSuffix::F32 => t.floating(TypeKind::Float, FloatClass::Interchange),
            FloatSuffix::F64 => t.floating(TypeKind::Double, FloatClass::Interchange),
            FloatSuffix::F32x => t.floating(TypeKind::Double, FloatClass::Extended),
            FloatSuffix::F64x if t.has_float64x() => {
                t.floating(TypeKind::LongDouble, FloatClass::Extended)
            }
            FloatSuffix::F64x => return None,
            FloatSuffix::LongDouble => t.longdouble_id,
            FloatSuffix::F16 => t.float16_id,
            FloatSuffix::F128 if t.has_float128() => t.float128_id,
            FloatSuffix::F128 => return None,
        })
    }

    /// An infinity or NaN builtin ([`FLOAT_CONSTANT_BUILTINS`]): a constant
    /// of the type its suffix names.
    ///
    /// A NaN's string argument, when it is a literal that parses as gcc
    /// parses it (see [`nan_payload`]), is the payload -- quiet for `nan`,
    /// signalling for `nans`. Anything else is not folded, which is gcc's
    /// behaviour too: the `nan` forms become a call to the library function
    /// of the same name (`nanf16` and so on), which reads the string at run
    /// time, and the `nans` forms, which have no library function, are an
    /// error here where gcc's is a link failure.
    fn parse_float_constant_builtin(
        &mut self,
        name_id: StringId,
        value: FloatConstant,
        suffix: FloatSuffix,
        token_pos: Position,
    ) -> ParseResult<Expr> {
        let call_pos = self.current_pos();
        self.expect_special(b'(')?;
        let arg = match value {
            FloatConstant::Infinity => None,
            FloatConstant::Nan(_) => Some(self.parse_assignment_expr()?),
        };
        self.expect_special(b')')?;

        let Some(typ) = self.float_suffix_type(suffix) else {
            let name = self.idents.get(name_id).to_string();
            return Err(ParseError::new(
                format!("'{name}' is not supported on this target"),
                token_pos,
            ));
        };
        let fmt = self
            .types
            .fp_format(typ)
            .expect("a floating constant builtin's type is a floating type");
        let constant = |v| Ok(Self::typed_expr(ExprKind::FloatLit(v), typ, token_pos));
        let (FloatConstant::Nan(kind), Some(arg)) = (value, arg) else {
            return constant(FloatVal::infinity(false));
        };
        let payload = match &arg.kind {
            ExprKind::StringLit(s) => nan_payload(crate::token::lexer::payload_bytes(s)),
            _ => None,
        };
        match (payload, kind) {
            (Some(payload), _) => constant(FloatVal::nan_with_payload(fmt, payload, kind)),
            (None, NanKind::Quiet) => {
                let library = suffix.nan_library_function();
                Ok(self.call_library_function(&library, name_id, vec![arg], call_pos, token_pos))
            }
            (None, NanKind::Signalling) => {
                diag::error_args(
                    arg.pos,
                    "the argument of '__builtin_nans{0}' is not a string literal naming a NaN payload",
                    &[suffix.text()],
                );
                constant(FloatVal::nan())
            }
        }
    }

    /// A builtin that is nothing but the library function under a
    /// reserved name, including the fortified `__builtin___*_chk`
    /// family.  These ride a de-prefixing path rather than getting an
    /// `ExprKind` each: an expression node per builtin means a case in
    /// the linearizer and in both backends, for something that is
    /// already an ordinary call.
    fn parse_library_builtin(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        let name_str = self.idents.get_opt(name_id).unwrap_or("");
        // A builtin that is nothing but the library function under a
        // reserved name. gcc knows these intrinsically, and code that
        // uses them is usually inside the very header that declares
        // the real one, so the call is spelled `__builtin_` to avoid
        // depending on a declaration it is in the middle of making.
        //
        // They ride the same de-prefixing path as the `_chk` family
        // below rather than getting an `ExprKind` each: an expression
        // node per builtin means a case in the linearizer and in both
        // backends, for something that is already an ordinary call.
        if name_str.starts_with("__builtin___") || Self::is_library_builtin(name_id) {
            Some((|| {
                // Fortified builtins: __builtin___snprintf_chk etc.
                // Strip __builtin_ prefix → __snprintf_chk, which is a
                // real libc function (declared by macOS/glibc headers).
                // Everything else keeps its own name.
                let real_name = match name_str {
                    // gcc's own equality-only spelling of `memcmp`. There is
                    // no library entry point of that name; answering the
                    // ordering as well is a correct implementation of it.
                    "__builtin_memcmp_eq" => "memcmp",
                    _ => &name_str["__builtin_".len()..],
                };
                // Parse arguments first (must consume tokens regardless)
                let call_pos = self.current_pos();
                self.expect_special(b'(')?;
                let args = self.parse_argument_list()?;
                self.expect_special(b')')?;
                Ok(self.call_library_function(real_name, name_id, args, call_pos, token_pos))
            })())
        } else {
            None
        }
    }

    /// A call to the library function `real_name` with `args`, for the
    /// builtin `spelled` that stands for it. Diagnostics name `spelled`, as
    /// gcc's do.
    pub(super) fn call_library_function(
        &mut self,
        real_name: &str,
        spelled: StringId,
        args: Vec<Expr>,
        call_pos: Position,
        token_pos: Position,
    ) -> Expr {
        // Look up the real function by its name. A declaration in scope is
        // checked against exactly as an ordinary call to it would be.
        let real_name_id = self.idents.lookup(real_name);
        let row = real_name_id.and_then(LibraryBuiltin::by_bare_name);
        let symbol_id = real_name_id.and_then(|id| {
            self.symbols
                .lookup_id(id, crate::symbol::Namespace::Ordinary)
        });
        if let Some(symbol_id) = symbol_id {
            let func_expr = self.library_callee(symbol_id, token_pos);
            let func_type = self.resolved_function_type(&func_expr);
            self.check_call(func_type, Some(spelled), &args, call_pos);
            // The reserved spelling means the library function whatever the
            // program says about its bare name -- unless what it declared is
            // a different function altogether, whose arguments a fold would
            // misread.
            let typ = self.symbols.get(symbol_id).typ;
            let known = row
                .filter(|lb| self.library_prototype_matches(lb, typ))
                .and_then(LibraryBuiltin::called);
            return self.library_call(func_expr, args, known, token_pos);
        }
        // Not declared. gcc knows these intrinsically: a program may call
        // `__builtin_puts` without `<stdio.h>`, and glibc's
        // `bits/string_fortified.h` calls `__builtin___memcpy_chk` without
        // ever declaring `__memcpy_chk`. The function is declared with the
        // table's prototype, and the call checked against it.
        if let Some(lb) = row {
            if let Some(symbol_id) = self.declare_known_library_function(lb) {
                let func_expr = self.library_callee(symbol_id, token_pos);
                let func_type = self.resolved_function_type(&func_expr);
                self.check_call(func_type, Some(spelled), &args, call_pos);
                return self.library_call(func_expr, args, lb.called(), token_pos);
            }
        }
        diag::error_args(token_pos, "undeclared function '{0}'", &[real_name]);
        Self::typed_expr(ExprKind::IntLit(0), self.types.int_id, token_pos)
    }

    /// A function designator for `symbol_id`, typed with its declared type.
    fn library_callee(&self, symbol_id: SymbolId, pos: Position) -> Expr {
        let func_type = self.symbols.get(symbol_id).typ;
        Self::typed_expr(ExprKind::Ident(symbol_id), func_type, pos)
    }

    /// A call through `func` that reaches the library's function, never an
    /// inline definition of the same name (see `CalleeBinding::Library`),
    /// and is `known` to call that library function.
    fn library_call(
        &self,
        func: Expr,
        args: Vec<Expr>,
        known: Option<LibFn>,
        pos: Position,
    ) -> Expr {
        let ret_type = func
            .typ
            .and_then(|t| self.types.base_type(t))
            .unwrap_or(self.types.int_id);
        self.fold_zero_length_compare(Self::typed_expr(
            ExprKind::Call {
                func: Box::new(func),
                args,
                binding: CalleeBinding::Library,
                known,
            },
            ret_type,
            pos,
        ))
    }

    pub(super) fn parse_builtin_expr(
        &mut self,
        name_id: StringId,
        token_pos: Position,
    ) -> Option<ParseResult<Expr>> {
        // Each family answers `None` for a name it does not own.
        if let Some(result) = self.parse_library_builtin_call(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_varargs_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_bit_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_cpu_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_machine_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_choose_expr(name_id) {
            return Some(result);
        }
        if let Some(result) = self.parse_memory_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_float_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_misc_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_atomic_builtin(name_id, token_pos) {
            return Some(result);
        }
        if let Some(result) = self.parse_generic_builtin(name_id, token_pos) {
            return Some(result);
        }
        self.parse_library_builtin(name_id, token_pos)
    }

    /// What is statically known about the object a pointer expression
    /// designates, for `__builtin_object_size`.
    ///
    /// Tracks both the whole object and the innermost aggregate containing the
    /// designated byte, because the builtin's type argument selects between
    /// them: `__builtin_object_size(s.arr, 0)` is everything left in `s`,
    /// while type 1 is everything left in `arr`.
    pub(super) fn object_extent(&self, expr: &Expr) -> Option<ObjectExtent> {
        match &expr.kind {
            // An array name decays to a pointer to its first element, so it
            // designates the array itself. A pointer *variable* designates
            // whatever it was assigned, which is exactly what is not known.
            ExprKind::Ident(id) => {
                let sym = self.symbols.get(*id);
                if sym.is_weak || self.types.has_unbounded_tail(sym.typ) {
                    return None;
                }
                let typ = sym.typ;
                if self.types.kind(typ) != TypeKind::Array {
                    return None;
                }
                ObjectExtent::whole_of(self.byte_size(typ)?)
            }

            // A string literal is an array of its bytes plus the terminator.
            ExprKind::StringLit(s) => ObjectExtent::whole_of(s.chars().count() as u64 + 1),

            // `&lvalue` designates the lvalue, which may be a subobject.
            ExprKind::Unary {
                op: UnaryOp::AddrOf,
                operand,
            } => self.lvalue_extent(operand),

            // A cast does not move the pointer.
            ExprKind::Cast { expr, .. } => self.object_extent(expr),

            // Pointer arithmetic with a constant displacement.
            ExprKind::Binary {
                op: op @ (BinaryOp::Add | BinaryOp::Sub),
                left,
                right,
            } => {
                let base = self.object_extent(left)?;
                let elem = self.pointee_size(left)?;
                let n = self.eval_const_expr(right)?;
                let bytes = i128::from(elem).checked_mul(n)?;
                base.advance(if *op == BinaryOp::Sub { -bytes } else { bytes })
            }

            // Everything else -- a call, a dereference, an unknown pointer.
            _ => self.object_extent_of_lvalue_forms(expr),
        }
    }

    /// The extent of an lvalue: the object it names, and where inside its
    /// enclosing object it sits.
    fn lvalue_extent(&self, expr: &Expr) -> Option<ObjectExtent> {
        match &expr.kind {
            ExprKind::Ident(id) => {
                let sym = self.symbols.get(*id);
                if sym.is_weak || self.types.has_unbounded_tail(sym.typ) {
                    return None;
                }
                ObjectExtent::whole_of(self.byte_size(sym.typ)?)
            }

            ExprKind::Member { expr: base, member } => {
                let base_typ = self.lvalue_type(base)?;
                let outer = self.lvalue_extent(base)?;
                self.member_extent(outer, base_typ, *member)
            }

            // `p->m` is `(*p).m`.
            ExprKind::Arrow { expr: ptr, member } => {
                let base_typ = self.types.base_type(ptr.typ?)?;
                self.member_extent(ObjectExtent::pointee(), base_typ, *member)
            }

            // `*p` is an object of unknown size.
            ExprKind::Unary {
                op: UnaryOp::Deref,
                operand,
            } if operand
                .typ
                .is_some_and(|t| self.types.kind(t) == TypeKind::Pointer) =>
            {
                Some(ObjectExtent::pointee())
            }

            // `a[i]` with a constant index, where `a` is an array we can see
            // or a pointer into an object of unknown size.
            ExprKind::Index { array, index } => {
                let n = self.eval_const_expr(index)?;
                let outer = self.object_extent(array).or_else(|| {
                    let typ = array.typ?;
                    (self.types.kind(typ) == TypeKind::Pointer).then(ObjectExtent::pointee)
                })?;
                let elem = self.pointee_size(array)?;
                outer.advance(i128::from(elem).checked_mul(n)?)
            }

            _ => None,
        }
    }

    /// `outer` narrowed to its member `member`, `outer` being of type
    /// `container`.
    fn member_extent(
        &self,
        outer: ObjectExtent,
        container: TypeId,
        member: StringId,
    ) -> Option<ObjectExtent> {
        let info = self.types.find_member(container, member)?;
        // Nothing starts after it: the last member of a structure, any
        // member of a union.
        let at_end = self
            .types
            .composite(container)?
            .members
            .iter()
            .all(|m| m.offset <= info.offset);
        let is_array = self.types.kind(info.typ) == TypeKind::Array;
        let extent = self.types.array_extent(info.typ);
        let array = is_array && self.may_be_flexible(extent);
        // A zero-length array that is not taken for a flexible one is a
        // subobject of no bytes.
        let size = match self.byte_size(info.typ) {
            Some(size) => size,
            None if is_array
                && extent == crate::types::ArrayExtent::Known(crate::units::ElemCount::ZERO) =>
            {
                0
            }
            None => return None,
        };
        outer.narrow(info.offset.get(), size, at_end, array)
    }

    /// Whether a trailing array of `extent` may be a flexible array in all
    /// but name, at the `-fstrict-flex-arrays` level: any at 0, gcc's
    /// default; one of zero or one element at 1; of zero at 2; and at 3
    /// only a true flexible array member.
    fn may_be_flexible(&self, extent: crate::types::ArrayExtent) -> bool {
        use crate::types::ArrayExtent;
        match (self.strict_flex_arrays, extent) {
            (_, ArrayExtent::Unknown) | (0, _) => true,
            (1, ArrayExtent::Known(n)) => n.get() <= 1,
            (2, ArrayExtent::Known(n)) => n.get() == 0,
            _ => false,
        }
    }

    /// `Member`, `Arrow` and `Index` reached without an `&`, i.e. an
    /// array-typed subobject that decayed to a pointer.
    fn object_extent_of_lvalue_forms(&self, expr: &Expr) -> Option<ObjectExtent> {
        match &expr.kind {
            ExprKind::Member { .. } | ExprKind::Arrow { .. } | ExprKind::Index { .. } => {
                let typ = self.lvalue_type(expr)?;
                if self.types.kind(typ) != TypeKind::Array {
                    return None;
                }
                self.lvalue_extent(expr)
            }
            _ => None,
        }
    }

    /// The declared type of an lvalue expression, as far as it can be resolved
    /// from symbols and member lookups alone.
    fn lvalue_type(&self, expr: &Expr) -> Option<TypeId> {
        match &expr.kind {
            ExprKind::Ident(id) => Some(self.symbols.get(*id).typ),
            ExprKind::Member { expr, member } => {
                let base = self.lvalue_type(expr)?;
                Some(self.types.find_member(base, *member)?.typ)
            }
            ExprKind::Arrow { expr, member } => {
                let base = self.types.base_type(expr.typ?)?;
                Some(self.types.find_member(base, *member)?.typ)
            }
            ExprKind::Index { array, .. } => {
                let base = self.lvalue_type(array)?;
                self.types.base_type(base)
            }
            ExprKind::Cast { cast_type, .. } => Some(*cast_type),
            _ => expr.typ,
        }
    }

    /// Size in bytes of a type whose size is known and non-zero.
    fn byte_size(&self, typ: TypeId) -> Option<u64> {
        let bytes = self.types.byte_size(typ);
        if bytes.is_zero() {
            return None;
        }
        Some(bytes.get())
    }

    /// Size of what `expr` points at, for scaling pointer arithmetic.
    fn pointee_size(&self, expr: &Expr) -> Option<u64> {
        let typ = self.lvalue_type(expr)?;
        let elem = self.types.base_type(typ)?;
        self.byte_size(elem)
    }

    /// The return type the prototype table gives the library function
    /// `name`, if it has a row.
    pub(super) fn library_return_type(&self, name: &str) -> Option<TypeId> {
        let lb = LibraryBuiltin::by_bare_name(self.idents.lookup(name)?)?;
        Some(lb.return_type(self.types))
    }

    /// Builtins that are the library function of the same name.
    ///
    /// Keyed by identifier rather than by spelling so this list and the
    /// keyword table cannot drift apart -- naming them twice is how
    /// `__has_builtin` came to disagree with the parser before.
    fn is_library_builtin(name_id: StringId) -> bool {
        matches!(
            name_id,
            crate::kw::BUILTIN_STRLEN
                | crate::kw::BUILTIN_STRCMP
                | crate::kw::BUILTIN_FMAXL
                | crate::kw::BUILTIN_FMINL
                | crate::kw::BUILTIN_POW
                | crate::kw::BUILTIN_POWF
                | crate::kw::BUILTIN_POWL
                | crate::kw::BUILTIN_CPOW
                | crate::kw::BUILTIN_CPOWF
                | crate::kw::BUILTIN_CPOWL
                | crate::kw::BUILTIN_FMAL
                | crate::kw::BUILTIN_BCMP
                | crate::kw::BUILTIN_BZERO
                | crate::kw::BUILTIN_STPNCPY
                | crate::kw::BUILTIN_CBRT
                | crate::kw::BUILTIN_CBRTF
                | crate::kw::BUILTIN_CBRTL
                | crate::kw::BUILTIN_CEILL
                | crate::kw::BUILTIN_FLOORL
                | crate::kw::BUILTIN_TRUNCL
                | crate::kw::BUILTIN_ROUNDL
                | crate::kw::BUILTIN_RINTL
                | crate::kw::BUILTIN_NEARBYINTL
                | crate::kw::BUILTIN_SIN
                | crate::kw::BUILTIN_SINF
                | crate::kw::BUILTIN_SINL
                | crate::kw::BUILTIN_COS
                | crate::kw::BUILTIN_COSF
                | crate::kw::BUILTIN_COSL
                | crate::kw::BUILTIN_TAN
                | crate::kw::BUILTIN_TANF
                | crate::kw::BUILTIN_TANL
                | crate::kw::BUILTIN_ASIN
                | crate::kw::BUILTIN_ASINF
                | crate::kw::BUILTIN_ASINL
                | crate::kw::BUILTIN_ACOS
                | crate::kw::BUILTIN_ACOSF
                | crate::kw::BUILTIN_ACOSL
                | crate::kw::BUILTIN_ATAN
                | crate::kw::BUILTIN_ATANF
                | crate::kw::BUILTIN_ATANL
                | crate::kw::BUILTIN_SINH
                | crate::kw::BUILTIN_SINHF
                | crate::kw::BUILTIN_SINHL
                | crate::kw::BUILTIN_COSH
                | crate::kw::BUILTIN_COSHF
                | crate::kw::BUILTIN_COSHL
                | crate::kw::BUILTIN_TANH
                | crate::kw::BUILTIN_TANHF
                | crate::kw::BUILTIN_TANHL
                | crate::kw::BUILTIN_ASINH
                | crate::kw::BUILTIN_ASINHF
                | crate::kw::BUILTIN_ASINHL
                | crate::kw::BUILTIN_ACOSH
                | crate::kw::BUILTIN_ACOSHF
                | crate::kw::BUILTIN_ACOSHL
                | crate::kw::BUILTIN_ATANH
                | crate::kw::BUILTIN_ATANHF
                | crate::kw::BUILTIN_ATANHL
                | crate::kw::BUILTIN_EXP
                | crate::kw::BUILTIN_EXPF
                | crate::kw::BUILTIN_EXPL
                | crate::kw::BUILTIN_EXP2
                | crate::kw::BUILTIN_EXP2F
                | crate::kw::BUILTIN_EXP2L
                | crate::kw::BUILTIN_EXPM1
                | crate::kw::BUILTIN_EXPM1F
                | crate::kw::BUILTIN_EXPM1L
                | crate::kw::BUILTIN_LOG
                | crate::kw::BUILTIN_LOGF
                | crate::kw::BUILTIN_LOGL
                | crate::kw::BUILTIN_LOG2
                | crate::kw::BUILTIN_LOG2F
                | crate::kw::BUILTIN_LOG2L
                | crate::kw::BUILTIN_LOG10
                | crate::kw::BUILTIN_LOG10F
                | crate::kw::BUILTIN_LOG10L
                | crate::kw::BUILTIN_LOG1P
                | crate::kw::BUILTIN_LOG1PF
                | crate::kw::BUILTIN_LOG1PL
                | crate::kw::BUILTIN_LOGB
                | crate::kw::BUILTIN_LOGBF
                | crate::kw::BUILTIN_LOGBL
                | crate::kw::BUILTIN_ILOGB
                | crate::kw::BUILTIN_ILOGBF
                | crate::kw::BUILTIN_ILOGBL
                | crate::kw::BUILTIN_TGAMMA
                | crate::kw::BUILTIN_TGAMMAF
                | crate::kw::BUILTIN_TGAMMAL
                | crate::kw::BUILTIN_LGAMMA
                | crate::kw::BUILTIN_LGAMMAF
                | crate::kw::BUILTIN_LGAMMAL
                | crate::kw::BUILTIN_ERF
                | crate::kw::BUILTIN_ERFF
                | crate::kw::BUILTIN_ERFL
                | crate::kw::BUILTIN_ERFC
                | crate::kw::BUILTIN_ERFCF
                | crate::kw::BUILTIN_ERFCL
                | crate::kw::BUILTIN_FMOD
                | crate::kw::BUILTIN_FMODF
                | crate::kw::BUILTIN_FMODL
                | crate::kw::BUILTIN_ATAN2
                | crate::kw::BUILTIN_ATAN2F
                | crate::kw::BUILTIN_ATAN2L
                | crate::kw::BUILTIN_HYPOT
                | crate::kw::BUILTIN_HYPOTF
                | crate::kw::BUILTIN_HYPOTL
                | crate::kw::BUILTIN_FDIM
                | crate::kw::BUILTIN_FDIMF
                | crate::kw::BUILTIN_FDIML
                | crate::kw::BUILTIN_REMAINDER
                | crate::kw::BUILTIN_REMAINDERF
                | crate::kw::BUILTIN_REMAINDERL
                | crate::kw::BUILTIN_NEXTAFTER
                | crate::kw::BUILTIN_NEXTAFTERF
                | crate::kw::BUILTIN_NEXTAFTERL
                | crate::kw::BUILTIN_MODF
                | crate::kw::BUILTIN_MODFF
                | crate::kw::BUILTIN_MODFL
                | crate::kw::BUILTIN_FREXP
                | crate::kw::BUILTIN_FREXPF
                | crate::kw::BUILTIN_FREXPL
                | crate::kw::BUILTIN_LDEXP
                | crate::kw::BUILTIN_LDEXPF
                | crate::kw::BUILTIN_LDEXPL
                | crate::kw::BUILTIN_SQRTF128
                | crate::kw::BUILTIN_FMAF128
                | crate::kw::BUILTIN_ROUNDEVENL
                | crate::kw::BUILTIN_ROUNDEVENF64X
                | crate::kw::BUILTIN_ROUNDEVENF128
                | crate::kw::BUILTIN_LRINTL
                | crate::kw::BUILTIN_LRINTF32
                | crate::kw::BUILTIN_LRINTF64
                | crate::kw::BUILTIN_LRINTF32X
                | crate::kw::BUILTIN_LRINTF64X
                | crate::kw::BUILTIN_LRINTF128
                | crate::kw::BUILTIN_LLRINTL
                | crate::kw::BUILTIN_LLRINTF32
                | crate::kw::BUILTIN_LLRINTF64
                | crate::kw::BUILTIN_LLRINTF32X
                | crate::kw::BUILTIN_LLRINTF64X
                | crate::kw::BUILTIN_LLRINTF128
                | crate::kw::BUILTIN_LROUNDL
                | crate::kw::BUILTIN_LROUNDF32
                | crate::kw::BUILTIN_LROUNDF64
                | crate::kw::BUILTIN_LROUNDF32X
                | crate::kw::BUILTIN_LROUNDF64X
                | crate::kw::BUILTIN_LROUNDF128
                | crate::kw::BUILTIN_LLROUNDL
                | crate::kw::BUILTIN_LLROUNDF32
                | crate::kw::BUILTIN_LLROUNDF64
                | crate::kw::BUILTIN_LLROUNDF32X
                | crate::kw::BUILTIN_LLROUNDF64X
                | crate::kw::BUILTIN_LLROUNDF128
                | crate::kw::BUILTIN_SCALBN
                | crate::kw::BUILTIN_SCALBNF
                | crate::kw::BUILTIN_SCALBNL
                | crate::kw::BUILTIN_SCALBNF32
                | crate::kw::BUILTIN_SCALBNF64
                | crate::kw::BUILTIN_SCALBNF32X
                | crate::kw::BUILTIN_SCALBNF64X
                | crate::kw::BUILTIN_SCALBNF128
                | crate::kw::BUILTIN_SCALBLN
                | crate::kw::BUILTIN_SCALBLNF
                | crate::kw::BUILTIN_SCALBLNL
                | crate::kw::BUILTIN_SCALBLNF32
                | crate::kw::BUILTIN_SCALBLNF64
                | crate::kw::BUILTIN_SCALBLNF32X
                | crate::kw::BUILTIN_SCALBLNF64X
                | crate::kw::BUILTIN_SCALBLNF128
                | crate::kw::BUILTIN_ROUNDF64X
                | crate::kw::BUILTIN_ROUNDF128
                | crate::kw::BUILTIN_RINTF64X
                | crate::kw::BUILTIN_RINTF128
                | crate::kw::BUILTIN_NEARBYINTF64X
                | crate::kw::BUILTIN_NEARBYINTF128
                | crate::kw::BUILTIN_TRUNCF64X
                | crate::kw::BUILTIN_TRUNCF128
                | crate::kw::BUILTIN_FLOORF64X
                | crate::kw::BUILTIN_FLOORF128
                | crate::kw::BUILTIN_CEILF64X
                | crate::kw::BUILTIN_CEILF128
                | crate::kw::BUILTIN_LOGBF32
                | crate::kw::BUILTIN_LOGBF64
                | crate::kw::BUILTIN_LOGBF32X
                | crate::kw::BUILTIN_LOGBF64X
                | crate::kw::BUILTIN_LOGBF128
                | crate::kw::BUILTIN_CBRTF32
                | crate::kw::BUILTIN_CBRTF64
                | crate::kw::BUILTIN_CBRTF32X
                | crate::kw::BUILTIN_CBRTF64X
                | crate::kw::BUILTIN_CBRTF128
                | crate::kw::BUILTIN_FMINF64X
                | crate::kw::BUILTIN_FMINF128
                | crate::kw::BUILTIN_FMAXF64X
                | crate::kw::BUILTIN_FMAXF128
                | crate::kw::BUILTIN_FMAF64X
                | crate::kw::BUILTIN_ILOGBF32
                | crate::kw::BUILTIN_ILOGBF64
                | crate::kw::BUILTIN_ILOGBF32X
                | crate::kw::BUILTIN_ILOGBF64X
                | crate::kw::BUILTIN_ILOGBF128
                | crate::kw::BUILTIN_LDEXPF32
                | crate::kw::BUILTIN_LDEXPF64
                | crate::kw::BUILTIN_LDEXPF32X
                | crate::kw::BUILTIN_LDEXPF64X
                | crate::kw::BUILTIN_LDEXPF128
                | crate::kw::BUILTIN_FREXPF32
                | crate::kw::BUILTIN_FREXPF64
                | crate::kw::BUILTIN_FREXPF32X
                | crate::kw::BUILTIN_FREXPF64X
                | crate::kw::BUILTIN_FREXPF128
                | crate::kw::BUILTIN_MODFF32
                | crate::kw::BUILTIN_MODFF64
                | crate::kw::BUILTIN_MODFF32X
                | crate::kw::BUILTIN_MODFF64X
                | crate::kw::BUILTIN_MODFF128
                | crate::kw::BUILTIN_NEXTAFTERF32
                | crate::kw::BUILTIN_NEXTAFTERF64
                | crate::kw::BUILTIN_NEXTAFTERF32X
                | crate::kw::BUILTIN_NEXTAFTERF64X
                | crate::kw::BUILTIN_NEXTAFTERF128
                | crate::kw::BUILTIN_FDIMF32
                | crate::kw::BUILTIN_FDIMF64
                | crate::kw::BUILTIN_FDIMF32X
                | crate::kw::BUILTIN_FDIMF64X
                | crate::kw::BUILTIN_FDIMF128
                | crate::kw::BUILTIN_HYPOTF32
                | crate::kw::BUILTIN_HYPOTF64
                | crate::kw::BUILTIN_HYPOTF32X
                | crate::kw::BUILTIN_HYPOTF64X
                | crate::kw::BUILTIN_HYPOTF128
                | crate::kw::BUILTIN_STRCASECMP
                | crate::kw::BUILTIN_STRNCASECMP
                | crate::kw::BUILTIN_STRDUP
                | crate::kw::BUILTIN_STRNDUP
                | crate::kw::BUILTIN_MEMCMP_EQ
                | crate::kw::BUILTIN_ABORT
                | crate::kw::BUILTIN_EXIT
                | crate::kw::BUILTIN_PRINTF
                | crate::kw::BUILTIN_SPRINTF
                | crate::kw::BUILTIN_SNPRINTF
                | crate::kw::BUILTIN_PUTS
                | crate::kw::BUILTIN_MALLOC
                | crate::kw::BUILTIN_CALLOC
                | crate::kw::BUILTIN_REALLOC
                | crate::kw::BUILTIN_FREE
                | crate::kw::BUILTIN_MEMCMP
                | crate::kw::BUILTIN_STRCPY
                | crate::kw::BUILTIN_STRNCPY
                | crate::kw::BUILTIN_STPCPY
                | crate::kw::BUILTIN_STRCAT
                | crate::kw::BUILTIN_STRNCAT
                | crate::kw::BUILTIN_STRNCMP
                | crate::kw::BUILTIN_STRCHR
                | crate::kw::BUILTIN_STRRCHR
                | crate::kw::BUILTIN_STRSTR
                | crate::kw::BUILTIN_MEMCHR
                | crate::kw::BUILTIN_INDEX
                | crate::kw::BUILTIN_RINDEX
                | crate::kw::BUILTIN_PUTCHAR
                | crate::kw::BUILTIN_STRCSPN
                | crate::kw::BUILTIN_STRSPN
                | crate::kw::BUILTIN_STRPBRK
                | crate::kw::BUILTIN_PRINTF_UNLOCKED
                | crate::kw::BUILTIN_FPRINTF_UNLOCKED
                | crate::kw::BUILTIN_FPRINTF
                | crate::kw::BUILTIN_FPUTS
                | crate::kw::BUILTIN_FPUTC
                | crate::kw::BUILTIN_FWRITE
                | crate::kw::BUILTIN_FPUTS_UNLOCKED
        )
    }

    /// Lower a math builtin to an ordinary call to the library function
    /// `name_id` that implements it, declaring that function if the
    /// translation unit has not. `args` are already converted to `params`.
    ///
    /// A zero of the return type stands in if the name cannot be declared,
    /// which the symbol table has already diagnosed.
    pub(super) fn libm_call(
        &mut self,
        name_id: StringId,
        ret_type: TypeId,
        params: &[TypeId],
        args: Vec<Expr>,
        pos: Position,
    ) -> Expr {
        let func_type = self
            .types
            .intern(Type::function(ret_type, params.to_vec(), false, false));
        let Some(symbol_id) = self.declare_library_function_id(name_id, func_type) else {
            let zero = Self::typed_expr(ExprKind::IntLit(0), self.types.int_id, pos);
            return self.convert_operand(zero, ret_type);
        };
        let func_type = self.symbols.get(symbol_id).typ;
        let func_expr = Self::typed_expr(ExprKind::Ident(symbol_id), func_type, pos);
        Self::typed_expr(
            ExprKind::Call {
                func: Box::new(func_expr),
                args,
                binding: CalleeBinding::Library,
                known: None,
            },
            ret_type,
            pos,
        )
    }

    /// Declare `name` with a real prototype, reusing any existing declaration.
    fn declare_libm_function(
        &mut self,
        name: &str,
        ret_type: TypeId,
        params: &[TypeId],
    ) -> Option<SymbolId> {
        let name_id = self.idents.lookup(name)?;
        let func_type = self
            .types
            .intern(Type::function(ret_type, params.to_vec(), false, false));
        self.declare_library_function_id(name_id, func_type)
    }

    /// Declare the library function `name_id` as of the function type
    /// `func_type`, reusing any existing declaration.
    pub(super) fn declare_library_function_id(
        &mut self,
        name_id: StringId,
        func_type: TypeId,
    ) -> Option<SymbolId> {
        if let Some(existing) = self.symbols.lookup_id(name_id, Namespace::Ordinary) {
            // What the name already means may not be a function at all --
            // `int puts;` binds a name C17 7.1.3 reserves to an object. There
            // is then no library function here to call, and handing back the
            // object's symbol makes a call through its storage. This is the
            // same test `builtin_is_shadowed` ends with.
            //
            // Declining is what every caller expects: the libm path
            // substitutes a zero, `__builtin___clear_cache` raises a parse
            // error, and a `__builtin_X` call falls through to `_chk`
            // synthesis and then a diagnostic.
            if self.types.kind(self.symbols.get(existing).typ) != TypeKind::Function {
                return None;
            }
            return Some(existing);
        }
        let sym =
            Symbol::function(name_id, func_type, 0).with_linkage(crate::symbol::Linkage::External);
        self.symbols.declare(sym).ok()
    }
}

/// The floating type a builtin's suffix names: `__builtin_inf` is a
/// `double`, `__builtin_inff16` a `_Float16`, `__builtin_inff32x` a
/// `_Float32x`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FloatSuffix {
    Double,
    Float,
    LongDouble,
    F16,
    F32,
    F64,
    F32x,
    F64x,
    F128,
}

impl FloatSuffix {
    /// How the suffix is spelled at the end of a function's name.
    fn text(self) -> &'static str {
        match self {
            FloatSuffix::Double => "",
            FloatSuffix::Float => "f",
            FloatSuffix::LongDouble => "l",
            FloatSuffix::F16 => "f16",
            FloatSuffix::F32 => "f32",
            FloatSuffix::F64 => "f64",
            FloatSuffix::F32x => "f32x",
            FloatSuffix::F64x => "f64x",
            FloatSuffix::F128 => "f128",
        }
    }

    /// The library function a quiet NaN builtin of this suffix calls for a
    /// string it cannot fold, as gcc's does.
    fn nan_library_function(self) -> String {
        format!("nan{}", self.text())
    }
}

/// The value an infinity or NaN builtin produces.
#[derive(Debug, Clone, Copy)]
enum FloatConstant {
    /// `__builtin_inf` and `__builtin_huge_val`, which are the same thing
    /// on every IEEE format.
    Infinity,
    /// `__builtin_nan` (quiet) and `__builtin_nans` (signalling), whose
    /// string argument names the payload.
    Nan(NanKind),
}

/// Every infinity and NaN builtin: what it produces, and in which type.
#[rustfmt::skip]
const FLOAT_CONSTANT_BUILTINS: &[(StringId, FloatConstant, FloatSuffix)] = {
    use crate::kw::*;
    use FloatConstant::{Infinity as Inf, Nan};
    use FloatSuffix::*;
    const QUIET: FloatConstant = Nan(NanKind::Quiet);
    const SIGNALLING: FloatConstant = Nan(NanKind::Signalling);
    &[
        (BUILTIN_INF,           Inf,        Double),
        (BUILTIN_INFF,          Inf,        Float),
        (BUILTIN_INFL,          Inf,        LongDouble),
        (BUILTIN_INFF16,        Inf,        F16),
        (BUILTIN_INFF32,        Inf,        F32),
        (BUILTIN_INFF64,        Inf,        F64),
        (BUILTIN_INFF128,       Inf,        F128),
        (BUILTIN_HUGE_VAL,      Inf,        Double),
        (BUILTIN_HUGE_VALF,     Inf,        Float),
        (BUILTIN_HUGE_VALL,     Inf,        LongDouble),
        (BUILTIN_HUGE_VALF16,   Inf,        F16),
        (BUILTIN_HUGE_VALF32,   Inf,        F32),
        (BUILTIN_HUGE_VALF64,   Inf,        F64),
        (BUILTIN_HUGE_VALF128,  Inf,        F128),
        (BUILTIN_INFF32X,       Inf,        F32x),
        (BUILTIN_INFF64X,       Inf,        F64x),
        (BUILTIN_HUGE_VALF32X,  Inf,        F32x),
        (BUILTIN_HUGE_VALF64X,  Inf,        F64x),
        (BUILTIN_INFQ,          Inf,        F128),
        (BUILTIN_HUGE_VALQ,     Inf,        F128),
        (BUILTIN_NANQ,          QUIET,      F128),
        (BUILTIN_NANSQ,         SIGNALLING, F128),
        (BUILTIN_NAN,           QUIET,      Double),
        (BUILTIN_NANF,          QUIET,      Float),
        (BUILTIN_NANL,          QUIET,      LongDouble),
        (BUILTIN_NANF16,        QUIET,      F16),
        (BUILTIN_NANF32,        QUIET,      F32),
        (BUILTIN_NANF64,        QUIET,      F64),
        (BUILTIN_NANF128,       QUIET,      F128),
        (BUILTIN_NANF32X,       QUIET,      F32x),
        (BUILTIN_NANF64X,       QUIET,      F64x),
        (BUILTIN_NANS,          SIGNALLING, Double),
        (BUILTIN_NANSF,         SIGNALLING, Float),
        (BUILTIN_NANSL,         SIGNALLING, LongDouble),
        (BUILTIN_NANSF16,       SIGNALLING, F16),
        (BUILTIN_NANSF32,       SIGNALLING, F32),
        (BUILTIN_NANSF64,       SIGNALLING, F64),
        (BUILTIN_NANSF128,      SIGNALLING, F128),
        (BUILTIN_NANSF32X,      SIGNALLING, F32x),
        (BUILTIN_NANSF64X,      SIGNALLING, F64x),
    ]
};

/// The payload a `__builtin_nan` string names, or `None` if the string is
/// not one gcc folds.
///
/// Parsed as gcc's `real_nan` parses it, which is `strtoull` with base 0 and
/// no overflow check: leading white space, an optional sign that is then
/// ignored, `0x` for hexadecimal or a leading `0` for octal, and digits that
/// must run to the end of the string. An empty string, and a bare `0x`, are
/// zero. Digits past the 128th bit wrap, which drops only bits that no
/// format's payload has room for. A C string ends at its first NUL.
fn nan_payload(bytes: impl Iterator<Item = u8>) -> Option<u128> {
    let s: Vec<u8> = bytes.take_while(|&b| b != 0).collect();
    let mut rest = s.as_slice();
    while let [b' ' | b'\t' | b'\n' | b'\x0b' | b'\x0c' | b'\r', tail @ ..] = rest {
        rest = tail;
    }
    if let [b'-' | b'+', tail @ ..] = rest {
        rest = tail;
    }
    let base = match rest {
        [b'0', b'x' | b'X', tail @ ..] => {
            rest = tail;
            16
        }
        [b'0', tail @ ..] => {
            rest = tail;
            8
        }
        _ => 10,
    };
    let mut value: u128 = 0;
    for &c in rest {
        let digit = char::from(c).to_digit(16).filter(|&d| d < base)?;
        value = value
            .wrapping_mul(u128::from(base))
            .wrapping_add(u128::from(digit));
    }
    Some(value)
}
