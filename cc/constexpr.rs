//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
//! The C17 6.6 constant-expression walk, written once.
//!
//! There were two of these: one in the parser, for array bounds, enumerators,
//! `case` labels, bit-field widths and `_Static_assert`, and one in the
//! linearizer, for static initializers and branch folding. They started as
//! copies and drifted -- the parser grew a floating-comparison arm, the
//! linearizer grew `_Alignof` and a `const`-object scope, and each acquired
//! fixes the other did not -- so the same expression could be one value in a
//! declaration and another in the initializer beside it.
//!
//! What the two hosts genuinely need to answer differently is small: what an
//! identifier means, and which struct a member path starts from. That is the
//! [`ConstEnv`] trait; everything else is here.

use crate::float::{Complex, FloatVal, FpFormat, FpRounding, Rounded};
use crate::ir::constfold::{eval_bit_op, BitOp};
use crate::parse::ast::{
    BinaryOp, CheckedOp, Expr, ExprKind, FpTest, InlineLibraryFn, OffsetOfPath, UnaryOp,
};
use crate::strings::StringId;
use crate::symbol::SymbolId;
use crate::target::Target;
use crate::types::{TypeId, TypeKind, TypeTable};

/// Which constant expression is asked for: which identifiers carry a value
/// in it, and whether a conversion C leaves undefined still gives one.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum ConstScope {
    /// C's own rule: an enumeration constant is the only identifier with a
    /// value here. `case` labels, `_Static_assert`, enumerators, bit-field
    /// widths and `_Alignas` all ask this one, and gcc is equally strict.
    Standard,
    /// Runtime folds bypass the nearest-rounded cache under dynamic rounding.
    Dynamic,
    /// FENV_ACCESS also exposes exception flags. Even an exact result
    /// can raise a flag, so leave floating operations to the IR.
    Observed,
    /// An array's size: [`Self::Standard`], except that a floating value out
    /// of the integer type it converts to makes the expression no constant,
    /// and the array a VLA. gcc marks the saturated value it folds as an
    /// overflow; an enumerator or a `case` label takes it with a warning,
    /// and the array size alone refuses it -- `int a[(int)1e300 > 0];` is
    /// "variably modified" at file scope.
    ///
    /// Refusing every such conversion is the uniform rule nearest gcc's,
    /// not gcc's exactly: some of its folds drop the overflow mark again --
    /// a comparison of a value saturated low (`(int)-1e300 < 0`), a NaN from
    /// `__builtin_nan`, and on x86-64 alone a negative value converted to
    /// `unsigned` -- and gcc then takes the size as a constant.
    ///
    /// Signed arithmetic that overflows ([`eval_noting_overflow`]) is refused
    /// here for the same reason: `int a[INT_MAX + 2 > 0];` is a VLA to gcc.
    ArrayBound,
    /// Additionally a `const`-qualified object with a visible constant
    /// initializer, which gcc folds in a static initializer and nowhere else.
    StaticInitializer,
}

/// What the shared walk needs from whichever half of the compiler is asking.
pub(crate) trait ConstEnv {
    fn types(&self) -> &TypeTable;

    /// The value of an identifier, or `None` when it is not a constant in this
    /// scope. An enumeration constant answers in every scope; a `const` object
    /// answers only in [`ConstScope::StaticInitializer`].
    fn ident_value(&self, sym: SymbolId, scope: ConstScope) -> Option<i128>;

    /// The value of a deferred builtin -- `__builtin_constant_p` or
    /// `__builtin_object_size` -- or `None` where the question is better
    /// left to the optimizer. `settled` is what the builtin answers when
    /// nothing more is learnt about its operand: 0 for the first, the
    /// unknown object's size for the second.
    ///
    /// The parser builds such a node only for an operand it could not fold,
    /// so `settled` is its honest answer -- and where C *requires* a
    /// constant expression there has to be one: `__builtin_choose_expr`'s
    /// condition, an array bound, a `case` label, a static initializer. gcc
    /// answers it in every one of them.
    ///
    /// Where a fold is merely an optimization the answer must be withheld,
    /// or the builtin is resolved before propagation has run and gives the
    /// wrong one. `linearize_ternary` is the case that matters:
    /// `__builtin_constant_p(x) ? a : b` is the idiom the builtin exists for,
    /// and folding its condition here decides it as 0 forever.
    fn deferred_builtin(&self, settled: i128, scope: ConstScope) -> Option<i128>;

    /// The value of an identifier of floating type, or `None` when it is not
    /// a constant in this scope: [`Self::ident_value`] for a `const double`.
    fn float_ident_value(&self, sym: SymbolId, scope: ConstScope) -> Option<FloatVal>;

    /// The value of an element or member of an object -- `a[1]`, `s.m` --
    /// or `None` when it is not a constant in this scope. Like a `const`
    /// object named whole ([`Self::ident_value`]), one answers only in
    /// [`ConstScope::StaticInitializer`].
    fn subobject_value(&self, expr: &Expr, scope: ConstScope) -> Option<i128>;

    /// [`Self::subobject_value`] for a floating subobject.
    fn float_subobject_value(&self, expr: &Expr, scope: ConstScope) -> Option<FloatVal>;

    /// Constant difference of two addresses into the same static object
    /// (`&a[3] - &a[0]`, `(char *)&s.b - (char *)&s.a`), evaluated purely
    /// without mutating the module. Only queried in
    /// [`ConstScope::StaticInitializer`].
    fn static_address_difference(
        &self,
        _left: &Expr,
        _right: &Expr,
        _scope: ConstScope,
    ) -> Option<i128> {
        None
    }
}

impl ConstScope {
    fn rounding(self) -> FpRounding {
        match self {
            Self::Dynamic | Self::Observed => FpRounding::Dynamic,
            _ => FpRounding::ToNearest,
        }
    }
}

/// Reduce a value to what its type can hold.
///
/// C evaluates every operation *in* a type, and the result of one is an
/// operand of the next. Carrying a full-width `i128` through instead answered
/// `-1u / 3u` with 0 rather than 1431655765, `(unsigned)-1 % 7u` with
/// 4294967295 rather than 3, and `(unsigned char)-1` with -1 rather than 255:
/// the negative was still negative when the division saw it. Applied at every
/// node, this is also what makes a cast convert, since a cast node's type is
/// the type cast to.
///
/// A type wider than the `i128` the walk carries -- `unsigned __int128` --
/// is left alone: there is nothing to reduce it to. The unsigned arms of
/// [`eval_binary`] handle that case directly instead.
fn normalize(types: &TypeTable, typ: Option<TypeId>, value: i128) -> i128 {
    let Some(t) = typ else { return value };
    if !types.is_integer(t) {
        return value;
    }
    // A conversion to `_Bool` yields 0 or 1 (6.3.1.2), not the low byte:
    // `(_Bool)2` is 1, where masking to eight bits left it 2.
    if types.kind(t) == TypeKind::Bool {
        return (value != 0) as i128;
    }
    reduce_to_width(value, types.effective_integer_bits(t), types.is_unsigned(t))
}

/// `value` converted to the integer type of `bits` bits and the signedness
/// `unsigned` says: modulo 2^bits, as C17 6.3.1.3p2 converts to an unsigned
/// type and as gcc defines the conversion p3 leaves to the implementation.
/// What [`normalize`] does for a type, for a width no type has -- a
/// bit-field's.
pub(crate) fn reduce_to_width(value: i128, bits: u32, unsigned: bool) -> i128 {
    if bits == 0 || bits >= 128 {
        return value;
    }
    let shift = 128 - bits;
    if unsigned {
        (((value as u128) << shift) >> shift) as i128
    } else {
        (value << shift) >> shift
    }
}

/// gcc's warning group for a constant that a conversion changes -- a
/// floating one out of an integer type's range, an integer one its type
/// cannot hold -- and for signed arithmetic on constants that overflows:
/// `-Wno-overflow` silences them all.
pub(crate) const OVERFLOW_WARNING: &str = "overflow";

thread_local! {
    /// Whether the walk has evaluated a signed operation whose result its
    /// type cannot hold, since [`eval_noting_overflow`] last asked.
    static OVERFLOWED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Record a signed operation that overflowed (C17 6.5p5), and answer whether
/// the walk may still give a value in `scope`: an array size whose
/// computation overflows is not an integer constant expression to gcc, which
/// makes the array variable, while every other context takes the wrapped
/// value.
fn note_overflow(scope: ConstScope) -> bool {
    OVERFLOWED.set(true);
    scope != ConstScope::ArrayBound
}

/// [`eval`], and whether any signed operation it evaluated overflowed --
/// gcc's `TREE_OVERFLOW`, which its `-Woverflow` reports once, at the
/// operation that overflowed: a value computed from an overflowed operand
/// carries the mark without being reported again.
///
/// Only the operations evaluated count, so the arm a constant condition
/// discards, and the right operand of a `&&` or `||` the left decides, do
/// not.
pub(crate) fn eval_noting_overflow(
    env: &impl ConstEnv,
    scope: ConstScope,
    expr: &Expr,
) -> Option<(i128, bool)> {
    let outer = OVERFLOWED.replace(false);
    let value = eval(env, scope, expr);
    let overflowed = OVERFLOWED.get();
    OVERFLOWED.set(outer || overflowed);
    value.map(|v| (v, overflowed))
}

/// Whether `left op right`, both already in the signed integer type `typ`,
/// has a value that type cannot hold. The remainder overflows wherever the
/// quotient does: gcc reports `INT_MIN % -1` as it reports `INT_MIN / -1`.
fn signed_op_overflows(
    types: &TypeTable,
    typ: TypeId,
    op: BinaryOp,
    left: i128,
    right: i128,
) -> bool {
    let exact = match op {
        BinaryOp::Add => left.checked_add(right),
        BinaryOp::Sub => left.checked_sub(right),
        BinaryOp::Mul => left.checked_mul(right),
        BinaryOp::Div | BinaryOp::Mod if right == 0 => return false,
        BinaryOp::Div | BinaryOp::Mod => left.checked_div(right),
        _ => return false,
    };
    exact.is_none_or(|v| normalize(types, Some(typ), v) != v)
}

/// Does either operand of a comparison have floating or complex type?
///
/// Asked of the operands rather than the node, because a comparison's own type
/// is `int` whatever it compares.
fn has_float_operand(env: &impl ConstEnv, left: &Expr, right: &Expr) -> bool {
    let types = env.types();
    [left, right].iter().any(|e| {
        e.typ
            .is_some_and(|t| types.is_float(t) || types.is_complex(t))
    })
}

/// Evaluate `expr` for populating `Expr::const_cache`.
///
/// Expressions whose value depends on a deferred builtin (`__builtin_constant_p`
/// or `__builtin_object_size`) must stay `ConstCache::Unknown`, because the
/// parser settles them for required constant expressions while the linearizer
/// withholds the answer in runtime control flow so the optimizer can resolve
/// them after inlining and constant propagation.
pub(crate) fn eval_for_cache(env: &impl ConstEnv, expr: &Expr) -> crate::parse::ast::ConstCache {
    struct CacheEnv<'a, E: ConstEnv> {
        inner: &'a E,
        hit_deferred: std::cell::Cell<bool>,
    }

    impl<E: ConstEnv> ConstEnv for CacheEnv<'_, E> {
        fn types(&self) -> &TypeTable {
            self.inner.types()
        }

        fn ident_value(&self, sym: SymbolId, scope: ConstScope) -> Option<i128> {
            self.inner.ident_value(sym, scope)
        }

        fn deferred_builtin(&self, _settled: i128, _scope: ConstScope) -> Option<i128> {
            self.hit_deferred.set(true);
            None
        }

        fn float_ident_value(&self, sym: SymbolId, scope: ConstScope) -> Option<FloatVal> {
            self.inner.float_ident_value(sym, scope)
        }

        fn subobject_value(&self, expr: &Expr, scope: ConstScope) -> Option<i128> {
            self.inner.subobject_value(expr, scope)
        }

        fn float_subobject_value(&self, expr: &Expr, scope: ConstScope) -> Option<FloatVal> {
            self.inner.float_subobject_value(expr, scope)
        }

        fn static_address_difference(
            &self,
            left: &Expr,
            right: &Expr,
            scope: ConstScope,
        ) -> Option<i128> {
            self.inner.static_address_difference(left, right, scope)
        }
    }

    let cache_env = CacheEnv {
        inner: env,
        hit_deferred: std::cell::Cell::new(false),
    };
    match eval_noting_overflow(&cache_env, ConstScope::Standard, expr) {
        Some((value, overflowed)) => crate::parse::ast::ConstCache::from_value(value, overflowed),
        None if cache_env.hit_deferred.get() => crate::parse::ast::ConstCache::Unknown,
        None => crate::parse::ast::ConstCache::NonConst,
    }
}

/// Evaluate an integer constant expression, or `None` if it is not one.
///
/// The answer is reduced to what the expression's own type can hold, which is
/// what makes arithmetic wrap where C wraps and a cast convert where C
/// converts. See [`normalize`].
pub(crate) fn eval(env: &impl ConstEnv, scope: ConstScope, expr: &Expr) -> Option<i128> {
    if scope == ConstScope::Standard {
        if expr.const_cache == crate::parse::ast::ConstCache::NonConst {
            return None;
        }
        if let Some((value, overflowed)) = expr.const_cache.as_int() {
            if overflowed {
                note_overflow(scope);
            }
            return Some(value);
        }
    }
    Some(normalize(
        env.types(),
        expr.typ,
        eval_unnormalized(env, scope, expr)?,
    ))
}

fn eval_unnormalized(env: &impl ConstEnv, scope: ConstScope, expr: &Expr) -> Option<i128> {
    if let Some((op, arg)) = bit_builtin(&expr.kind) {
        return eval_bit_builtin(env, scope, op, arg);
    }
    // Note the absence of a `FloatLit` arm: a floating literal is deliberately
    // *not* an integer constant expression. 6.6p6 admits one only as the
    // immediate operand of a cast, which the `Cast` arm below handles. Folding
    // it here made `int a[1.5];`, `enum E { X = 1.5 };`, `struct S { int b:1.5; };`
    // and `_Static_assert(1.5, "")` all compile, where gcc rejects each.
    match &expr.kind {
        ExprKind::IntLit(val) => Some(*val as i128),
        ExprKind::Int128Lit(val) => Some(*val),
        ExprKind::CharLit(c) => Some(*c as i128),

        // GNU static initializers can discard a constant, as in
        // CPython's ((void)sizeof(...), 0). Check every operand so a
        // discarded call or a VLA bound never disappears.
        ExprKind::Comma(items) if scope == ConstScope::StaticInitializer => {
            let mut value = None;
            for item in items {
                value = Some(eval(env, scope, item)?);
            }
            crate::diag::pedwarn(expr.pos, "comma operator in a constant initializer");
            value
        }

        ExprKind::Ident(symbol_id) => env.ident_value(*symbol_id, scope),
        ExprKind::Index { .. } | ExprKind::Member { .. } => env.subobject_value(expr, scope),

        // A deferred `__builtin_constant_p` or `__builtin_object_size`.
        // Whether it answers at all is the asker's business: see
        // [`ConstEnv::deferred_builtin`].
        ExprKind::ConstantP(_) => env.deferred_builtin(0, scope),
        ExprKind::ObjectSize { otype, .. } => {
            env.deferred_builtin(i128::from(otype.unknown()), scope)
        }

        // The address of a member of a pointer constant is itself an integer
        // constant; see [`eval_pointer`].
        ExprKind::Unary {
            op: UnaryOp::AddrOf,
            operand,
        } => eval_pointer(env, scope, operand),

        // `!` asks whether its operand is zero, which a floating or complex
        // operand answers too.
        ExprKind::Unary {
            op: UnaryOp::Not,
            operand,
        } => Some(i128::from(!eval_truth(env, scope, operand)?)),

        // `__real__` and `__imag__` of an integer: a GNU complex integer's
        // half, or a real integer and its zero imaginary part.
        ExprKind::Unary {
            op: op @ (UnaryOp::Real | UnaryOp::Imag),
            operand,
        } => {
            let typ = expr.typ.filter(|&t| env.types().is_integer(t))?;
            let (re, im) = eval_complex(env, scope, operand)?;
            let half = if *op == UnaryOp::Real { re } else { im };
            float_to_integer(env.types(), half, typ)
        }

        ExprKind::Unary { op, operand } => {
            let val = eval(env, scope, operand)?;
            match op {
                // Negating the minimum of a signed type overflows it.
                UnaryOp::Neg => {
                    let types = env.types();
                    let signed = expr
                        .typ
                        .filter(|&t| types.is_integer(t) && !types.is_unsigned(t));
                    if signed.is_some_and(|t| normalize(types, Some(t), val.wrapping_neg()) == val)
                        && val != 0
                        && !note_overflow(scope)
                    {
                        return None;
                    }
                    Some(val.wrapping_neg())
                }
                UnaryOp::BitNot => Some(!val),
                _ => None,
            }
        }

        ExprKind::Binary {
            op: BinaryOp::Sub,
            left,
            right,
        } if scope == ConstScope::StaticInitializer => {
            if let Some(diff) = env.static_address_difference(left, right, scope) {
                return Some(diff);
            }
            eval_binary(env, scope, BinaryOp::Sub, left, right)
        }

        ExprKind::Binary { op, left, right } => eval_binary(env, scope, *op, left, right),

        // `signbit` of a floating constant. gcc makes it an integer constant
        // expression, so `enum { E = __builtin_signbit(-1.0) };` and a `case`
        // label of one are accepted in both scopes, as there.
        ExprKind::FpTest {
            test: FpTest::SignBit,
            arg,
        } => Some(i128::from(eval_float(env, scope, arg)?.sign_bit())),

        // `issignaling` of a floating constant, which gcc folds the same way:
        // `enum { E = __builtin_issignaling(__builtin_nans("")) };` is 1. The
        // constant walk quiets a NaN wherever the program would -- a
        // conversion, arithmetic -- so `(float)__builtin_nans("")` is 0.
        ExprKind::FpTest {
            test: FpTest::IsSignaling,
            arg,
        } => Some(i128::from(eval_float(env, scope, arg)?.is_signalling_nan())),

        // `abs` of a constant, in a static initializer only: a call is not an
        // integer constant expression, and gcc rejects `int a[abs(-2)];` at
        // file scope while folding `static int b = abs(-2);`. The argument
        // is at this node's type, and `abs(INT_MIN)` wraps.
        ExprKind::InlineLibraryCall {
            func: InlineLibraryFn::IntAbs,
            args,
            ..
        } if scope == ConstScope::StaticInitializer => match args.as_slice() {
            [x] => Some(eval(env, scope, x)?.wrapping_abs()),
            _ => None,
        },

        // `a ?: b` folds like `a ? a : b`; at constant-evaluation time `a`
        // has no side effects to duplicate.
        ExprKind::CondElvis {
            cond, else_expr, ..
        } => {
            let cond_val = eval(env, scope, cond)?;
            if cond_val != 0 {
                Some(cond_val)
            } else {
                eval(env, scope, else_expr)
            }
        }

        ExprKind::Conditional {
            cond,
            then_expr,
            else_expr,
            ..
        } => {
            if eval_truth(env, scope, cond)? {
                eval(env, scope, then_expr)
            } else {
                eval(env, scope, else_expr)
            }
        }

        // sizeof(type), constant for a complete type but *not* for a variable
        // length array, whose size 6.5.3.4p2 computes at run time. The type
        // holds no size for `int[n]`, so answering from it alone gave 0 -- and
        // a 0 that was still an integer constant expression, so
        // `int z[sizeof(int[n])];` silently became a zero-length array.
        ExprKind::SizeofType(type_id, dims) => {
            if crate::parse::ast::sizeof_type_is_runtime(env.types(), *type_id, dims) {
                return None;
            }
            Some(i128::from(env.types().byte_size(*type_id).get()))
        }

        ExprKind::SizeofExpr(inner) => {
            // `sizeof a` where `a` is a variable-length array is computed at
            // run time (6.5.3.4p2) and is not an integer constant expression.
            //
            // Any variable level makes the size a run-time one: `int[3][n]`
            // as much as `int[n]`.
            let typ = inner.typ?;
            if env.types().variable_array_levels(typ) > 0 {
                return None;
            }
            Some(i128::from(env.types().byte_size(typ).get()))
        }

        ExprKind::AlignofType(type_id) => {
            Some(i128::from(env.types().alignof_value(*type_id).bytes()))
        }

        ExprKind::AlignofExpr(inner) => inner
            .typ
            .map(|typ| i128::from(env.types().alignof_value(typ).bytes())),

        ExprKind::Cast {
            expr: inner,
            cast_type,
        } => {
            // A cast *from* a floating operand truncates the floating value,
            // so the arithmetic below it has to be done in floating point:
            // folding `1.5 + 1.5` through the integer walk made it `1 + 1`,
            // and `(int)(1.5 + 1.5)` came out 2 rather than 3. A complex
            // operand converts by its real part, or to `_Bool` by both.
            let types = env.types();
            // A cast to a complex type is never an integer constant expression.
            if types.is_complex(*cast_type) {
                return None;
            }
            if inner
                .typ
                .is_some_and(|t| types.is_float(t) || types.is_complex(t))
                && types.is_integer(*cast_type)
            {
                return match (eval_as_integer(env, scope, inner, *cast_type)?, scope) {
                    (IntConversion::InRange(v), _) => Some(v),
                    // An array size refuses the value C does not define --
                    // gcc makes `int a[(int)1e300 > 0];` a VLA.
                    (IntConversion::Saturated(_), ConstScope::ArrayBound) => None,
                    // Every other context takes gcc's saturated one.
                    (IntConversion::Saturated(v), _) => Some(v),
                };
            }
            // An array converts to its address, which a member of a pointer
            // constant has as an integer: `(size_t)((T *)0)->array`.
            if inner.typ.is_some_and(|t| types.kind(t) == TypeKind::Array) {
                return eval_pointer(env, scope, inner);
            }
            eval(env, scope, inner)
        }

        ExprKind::OffsetOf { type_id, path } => offset_of(env, *type_id, path),

        ExprKind::CheckedArith {
            op,
            a,
            b,
            dest:
                crate::parse::ast::CheckedDest::TypeOf {
                    expr: res,
                    bits,
                    unsigned,
                },
        } => eval_overflow_p(env, scope, *op, a, b, res, *bits, *unsigned),

        _ => None,
    }
}

/// `__builtin_add_overflow_p(a, b, res)` and its `sub`/`mul` siblings, which
/// gcc makes an integer constant expression when `a` and `b` are: whether
/// the exact `a op b` fits `(bits, unsigned)`. gnulib's intprops.h builds
/// `INT_ADD_OVERFLOW` on it, and test-intprops.c puts that in `verify`.
///
/// `res` is read for its type (or bit-field precision), but it is evaluated,
/// so one with a side effect makes the call no constant; here it must be a
/// constant itself, which every `(T) 0` is.
#[allow(clippy::too_many_arguments)]
fn eval_overflow_p(
    env: &impl ConstEnv,
    scope: ConstScope,
    op: CheckedOp,
    a: &Expr,
    b: &Expr,
    res: &Expr,
    bits: u32,
    unsigned: bool,
) -> Option<i128> {
    let types = env.types();
    let dst = res.typ?;
    if !types.is_integer(dst) || types.kind(dst) == TypeKind::Bool {
        return None;
    }
    eval(env, scope, res)?;
    let a = Exact::of(types, a.typ?, eval(env, scope, a)?);
    let b = Exact::of(types, b.typ?, eval(env, scope, b)?);
    let exact = match op {
        CheckedOp::Add => a.add(b),
        CheckedOp::Sub => a.add(b.negated()),
        CheckedOp::Mul => a.mul(b),
    };
    // A magnitude past u128 fits no type.
    let fits = exact.is_some_and(|v| v.fits(bits, unsigned));
    Some(i128::from(!fits))
}

/// An exact integer, as sign and magnitude: every value of every C integer
/// type, `unsigned __int128`'s included, and their sums, differences and
/// products while the magnitude stays within 128 bits.
#[derive(Clone, Copy)]
struct Exact {
    negative: bool,
    magnitude: u128,
}

impl Exact {
    /// `value`, as [`eval`] gives it for an integer of type `typ`.
    fn of(types: &TypeTable, typ: TypeId, value: i128) -> Exact {
        if types.is_unsigned(typ) {
            // An `unsigned __int128` past `i128::MAX` arrives negative.
            Exact {
                negative: false,
                magnitude: value as u128,
            }
        } else {
            Exact {
                negative: value < 0,
                magnitude: value.unsigned_abs(),
            }
        }
    }

    fn negated(self) -> Exact {
        Exact {
            negative: !self.negative,
            ..self
        }
    }

    /// `None` when the magnitude passes 128 bits.
    fn add(self, other: Exact) -> Option<Exact> {
        if self.negative == other.negative {
            return Some(Exact {
                negative: self.negative,
                magnitude: self.magnitude.checked_add(other.magnitude)?,
            });
        }
        let (big, small) = if self.magnitude >= other.magnitude {
            (self, other)
        } else {
            (other, self)
        };
        Some(Exact {
            negative: big.negative,
            magnitude: big.magnitude - small.magnitude,
        })
    }

    /// `None` when the magnitude passes 128 bits.
    fn mul(self, other: Exact) -> Option<Exact> {
        Some(Exact {
            negative: self.negative != other.negative,
            magnitude: self.magnitude.checked_mul(other.magnitude)?,
        })
    }

    /// Whether the value is one an integer type of `bits` bits holds. A zero
    /// fits whatever its sign.
    fn fits(self, bits: u32, unsigned: bool) -> bool {
        if self.magnitude == 0 {
            return true;
        }
        if unsigned {
            !self.negative && (bits >= 128 || self.magnitude >> bits == 0)
        } else {
            let limit = 1u128 << (bits - 1);
            if self.negative {
                self.magnitude <= limit
            } else {
                self.magnitude < limit
            }
        }
    }
}

/// A bit builtin of a constant, which gcc makes an integer constant
/// expression in every context. The argument is already converted to the
/// builtin's parameter type, whose width the operation reads.
fn eval_bit_builtin(env: &impl ConstEnv, scope: ConstScope, op: BitOp, arg: &Expr) -> Option<i128> {
    let width = env.types().value_bits(arg.typ?).get();
    Some(eval_bit_op(op, width, eval(env, scope, arg)?))
}

/// The bit operation a bit builtin's node performs, and its argument.
fn bit_builtin(kind: &ExprKind) -> Option<(BitOp, &Expr)> {
    Some(match kind {
        ExprKind::Bswap16 { arg } | ExprKind::Bswap32 { arg } | ExprKind::Bswap64 { arg } => {
            (BitOp::Bswap, arg)
        }
        ExprKind::Ctz { arg } | ExprKind::Ctzl { arg } | ExprKind::Ctzll { arg } => {
            (BitOp::Ctz, arg)
        }
        ExprKind::Clz { arg } | ExprKind::Clzl { arg } | ExprKind::Clzll { arg } => {
            (BitOp::Clz, arg)
        }
        ExprKind::Clrsb { arg } | ExprKind::Clrsbl { arg } | ExprKind::Clrsbll { arg } => {
            (BitOp::Clrsb, arg)
        }
        ExprKind::Popcount { arg } | ExprKind::Popcountl { arg } | ExprKind::Popcountll { arg } => {
            (BitOp::Popcount, arg)
        }
        _ => return None,
    })
}

/// `offsetof(typ, path)`: the byte offset the member designator `path`
/// names inside an object of type `typ`, or `None` if it names nothing.
///
/// The one walk of an `offsetof` path. The linearizer, asked for the value
/// of the same expression outside a constant context, asks this too.
pub(crate) fn offset_of(env: &impl ConstEnv, typ: TypeId, path: &[OffsetOfPath]) -> Option<i128> {
    let mut offset: i128 = 0;
    let mut current = typ;
    for element in path {
        match element {
            OffsetOfPath::Field(field) => {
                let (at, typ) = member_at(env, current, *field)?;
                offset += at;
                current = typ;
            }
            OffsetOfPath::Index(index) => {
                let elem = env.types().base_type(current)?;
                offset += *index as i128 * i128::from(env.types().byte_size(elem).get());
                current = elem;
            }
        }
    }
    Some(offset)
}

/// The byte offset of `member` inside an object of type `aggregate`, and the
/// member's declared type. `None` if the aggregate has no such member.
///
/// The step `s.m`, `p->m` (with `aggregate` the pointee) and `offsetof` all
/// take, whether folding a constant or placing a static address.
pub(crate) fn member_at(
    env: &impl ConstEnv,
    aggregate: TypeId,
    member: StringId,
) -> Option<(i128, TypeId)> {
    let info = env.types().find_member(aggregate, member)?;
    Some((i128::from(info.offset.get()), info.typ))
}

fn eval_binary(
    env: &impl ConstEnv,
    scope: ConstScope,
    op: BinaryOp,
    left: &Expr,
    right: &Expr,
) -> Option<i128> {
    // A comparison of *floating* operands has an integer result, so it is an
    // integer constant expression even though neither operand is one --
    // `_Static_assert(1.5 > 1.0, "")` is legal and so is `int a[1.5 > 1.0 ? 4 : 8]`.
    // Truncating each side to `i128` first made `1.5 > 1.0` into `1 > 1`.
    if op.is_comparison() && has_float_operand(env, left, right) {
        return eval_float_comparison(env, scope, op, left, right);
    }
    // `&&` and `||` ask whether each operand is zero, which a floating or
    // complex operand answers as well as an integer one. The right operand
    // is not evaluated when the left decides (C17 6.5.13p4, 6.5.14p4), and
    // an operand that is not evaluated may be anything (6.6p3): `1 || 1/0`
    // is the constant 1, as `0 ? 1/0 : 2` is 2.
    if matches!(op, BinaryOp::LogAnd | BinaryOp::LogOr) {
        let l = eval_truth(env, scope, left)?;
        if l == (op == BinaryOp::LogOr) {
            return Some(i128::from(l));
        }
        return Some(i128::from(eval_truth(env, scope, right)?));
    }

    let l = eval(env, scope, left)?;
    let r = eval(env, scope, right)?;

    // C converts both operands to the common type before operating, so the
    // signedness of the operation is the common type's -- not "either operand
    // is unsigned", and not the left operand's.
    //
    // Both shortcuts get the promotions wrong. `(unsigned char)200 > -1` is a
    // *signed* comparison, because both operands promote to `int` (6.3.1.1p2)
    // and the answer is true; asking whether either operand is unsigned made
    // it false. `-1L < 1u` is *signed* on LP64, because `long` represents
    // every `unsigned int`; the same shortcut made it false.
    let common = match (left.typ, right.typ) {
        (Some(lt), Some(rt)) if env.types().is_integer(lt) && env.types().is_integer(rt) => {
            Some(env.types().common_type(lt, rt))
        }
        _ => None,
    };
    let unsigned = common.is_some_and(|t| env.types().is_unsigned(t));

    // Naming the common type is only half of it: C *converts* both operands to
    // it, and the walk carries each value reduced to its own type instead. For
    // `-1 / 2u` the left operand has to become 4294967295 before the unsigned
    // division, not stay an `i128` -1 whose `as u128` is 2^128-1. Likewise
    // `-1 > 4294967295u` is false, and comparing the raw values as `u128` made
    // it true.
    //
    // The shifts below deliberately use the raw `l` and `r`: 6.5.7p3 promotes
    // each operand separately, so there is no common type to convert to.
    let (lc, rc) = match common {
        Some(t) => (
            normalize(env.types(), Some(t), l),
            normalize(env.types(), Some(t), r),
        ),
        None => (l, r),
    };

    if op.is_comparison() {
        if unsigned {
            return Some(compare(op, (lc as u128).cmp(&(rc as u128))) as i128);
        }
        return Some(compare(op, lc.cmp(&rc)) as i128);
    }

    // Division and remainder are the other operations whose answer depends on
    // signedness. `normalize` has already made an unsigned operand
    // non-negative for every width it can represent, so this matters mainly at
    // 128 bits -- where it matters absolutely, since `(unsigned __int128)-1` is
    // a negative `i128` -- and wherever the common type's signedness differs
    // from the left operand's, as in `-1 / 2u`.
    //
    // The shifts below deliberately do *not* use it: 6.5.7p3 promotes each
    // operand separately and makes the result the left operand's type, so a
    // shift follows the left operand alone.
    let left_unsigned = left
        .typ
        .is_some_and(|t| env.types().is_integer(t) && env.types().is_unsigned(t));

    // Signed arithmetic whose result the common type cannot hold (6.5p5).
    // The value is the wrapped one below, as in gcc.
    if let Some(t) = common.filter(|_| !unsigned) {
        if signed_op_overflows(env.types(), t, op, lc, rc) && !note_overflow(scope) {
            return None;
        }
    }

    match op {
        BinaryOp::Add => Some(l.wrapping_add(r)),
        BinaryOp::Sub => Some(l.wrapping_sub(r)),
        BinaryOp::Mul => Some(l.wrapping_mul(r)),
        BinaryOp::Div if unsigned => {
            (rc != 0).then(|| ((lc as u128).wrapping_div(rc as u128)) as i128)
        }
        BinaryOp::Mod if unsigned => {
            (rc != 0).then(|| ((lc as u128).wrapping_rem(rc as u128)) as i128)
        }
        BinaryOp::Div => (r != 0).then(|| l.wrapping_div(r)),
        BinaryOp::Mod => (r != 0).then(|| l.wrapping_rem(r)),
        BinaryOp::BitAnd => Some(l & r),
        BinaryOp::BitOr => Some(l | r),
        BinaryOp::BitXor => Some(l ^ r),
        BinaryOp::Shl | BinaryOp::Shr => {
            // Mask the count the way the target hardware does -- 8/16/32-bit
            // masks 31, 64-bit masks 63, 128-bit masks 127 -- so a folded
            // shift agrees with the same shift computed at run time. The
            // operand is integer-promoted first, so the width is never
            // narrower than `int`.
            //
            // 6.5.7p3 makes a count outside [0, width) undefined and gcc
            // folds one to 0 for `<<` while leaving `-1 >> 64` at -1, so
            // there is no single gcc answer to match; c17 diverges knowingly
            // and consistently. The *warning* is emitted by
            // `check_shift_count`, where the shift's type is computed.
            //
            // A negative count is the exception: gcc does not fold that
            // shift at all, so where C requires a constant expression --
            // a static initializer, an enumerator, a `case` label, an array
            // size -- `1 << -1` is not one, while `1 << 40` is.
            if r < 0 {
                return None;
            }
            let width = left
                .typ
                .map(|t| env.types().value_bits(t).get())
                .unwrap_or(32)
                .max(32);
            let mask: i128 = if width > 64 {
                127
            } else if width > 32 {
                63
            } else {
                31
            };
            let amount = (r & mask) as u32;
            Some(match (op, left_unsigned) {
                (BinaryOp::Shl, _) => l.wrapping_shl(amount),
                // A logical shift, not an arithmetic one. Below 128 bits
                // `normalize` has already cleared the sign bit; at 128 the
                // value really is negative as an `i128`.
                (_, true) => ((l as u128).wrapping_shr(amount)) as i128,
                (_, false) => l.wrapping_shr(amount),
            })
        }
        // Every comparison and logical operator returned above.
        _ => None,
    }
}

/// Evaluate a constant expression of arithmetic type to its exact floating
/// value, or `None` if it is not one.
///
/// The value is the one the expression has *at its own type*: a `double`
/// literal is rounded to `double` here, an operation is done in its result
/// type's format (the one the usual arithmetic conversions gave the node), and
/// a cast converts. So whatever consumes the answer -- a conversion to an
/// integer, a comparison, a static initializer -- sees what the program would
/// compute, and none of it has passed through `f64`.
///
/// An expression of integer type has an integer value, so it is folded by
/// [`eval`] and converted exactly: `(1 / 2) + 0.5` is 0.5, and a cast to an
/// integer type truncates.
pub(crate) fn eval_float(env: &impl ConstEnv, scope: ConstScope, expr: &Expr) -> Option<FloatVal> {
    if scope == ConstScope::Observed {
        return None;
    }
    let types = env.types();
    // A complex value is two reals, which this has no way to answer with.
    if expr.typ.is_some_and(|t| types.is_complex(t)) {
        return None;
    }
    if let Some(t) = expr.typ.filter(|&t| types.is_integer(t)) {
        let v = eval(env, scope, expr)?;
        return Some(integer_to_float(types, t, v));
    }
    let fmt = expr.typ.and_then(|t| types.fp_format(t));
    match &expr.kind {
        ExprKind::FloatLit(v) => Some(fmt.map_or(*v, |f| v.round_to_format(f))),

        ExprKind::Ident(sym) => env.float_ident_value(*sym, scope),
        ExprKind::Index { .. } | ExprKind::Member { .. } => env.float_subobject_value(expr, scope),

        ExprKind::Unary {
            op: UnaryOp::Neg,
            operand,
        } => Some(eval_float(env, scope, operand)?.negated()),

        // A half of a complex value, already at the base type this node has;
        // of a real operand, the value itself and a zero.
        ExprKind::Unary {
            op: op @ (UnaryOp::Real | UnaryOp::Imag),
            operand,
        } => {
            let (re, im) = eval_complex(env, scope, operand)?;
            Some(if *op == UnaryOp::Real { re } else { im })
        }

        // Only an exact result where the rounding direction is the
        // program's to set.
        ExprKind::Binary { op, left, right } => {
            let l = eval_float(env, scope, left)?;
            let r = eval_float(env, scope, right)?;
            let fmt = fmt?;
            match op {
                BinaryOp::Add => l.add_rounded(r, fmt),
                BinaryOp::Sub => l.sub_rounded(r, fmt),
                BinaryOp::Mul => l.mul_rounded(r, fmt),
                BinaryOp::Div => l.div_rounded(r, fmt),
                _ => return None,
            }
            .under(scope.rounding())
        }

        // A cast converts to the target format. Discarding the cast type
        // let `(float)0.1q` keep every bit of its binary128 value in a static
        // initializer, where the same cast at run time rounds.
        ExprKind::Cast {
            expr: inner,
            cast_type,
        } if types.is_float(*cast_type) => eval_as_float(env, scope, inner, *cast_type),

        // The chosen arm, converted to the type the usual arithmetic
        // conversions gave the whole expression.
        ExprKind::Conditional { .. } | ExprKind::CondElvis { .. } => {
            eval_as_float(env, scope, chosen_arm(env, scope, expr)?, expr.typ?)
        }

        // `fabs`, `copysign`, `sqrt`, the roundings, `fmin`, `fmax` and
        // `fma` of constants, whose arguments are already at this node's
        // type. A call is never an integer constant expression, and gcc
        // agrees -- `int a[(int)fabs(-2.0)];` is a VLA there -- but it folds
        // one in a static initializer. One with no answer of its own -- a
        // root's domain error, a `rint(2.5)` that depends on the rounding
        // direction -- is not a constant, there as here.
        ExprKind::InlineLibraryCall { func, args, .. }
            if scope == ConstScope::StaticInitializer =>
        {
            match (func, args.as_slice()) {
                (InlineLibraryFn::Fabs, [x]) => Some(eval_float(env, scope, x)?.magnitude()),
                (InlineLibraryFn::CopySign, [x, y]) => {
                    let sign = eval_float(env, scope, y)?;
                    Some(eval_float(env, scope, x)?.with_sign_of(sign))
                }
                (InlineLibraryFn::Sqrt(_), [x]) => eval_float(env, scope, x)?.sqrt(fmt?),
                (InlineLibraryFn::RoundToIntegral(how), [x]) => {
                    eval_float(env, scope, x)?.round_to_integral(*how, fmt?)
                }
                // gcc does not take a NaN argument to either as a constant,
                // though the optimizer folds one to the other argument.
                (InlineLibraryFn::FMin | InlineLibraryFn::FMax, [x, y]) => {
                    let (x, y) = (eval_float(env, scope, x)?, eval_float(env, scope, y)?);
                    if x.is_nan() || y.is_nan() {
                        return None;
                    }
                    if *func == InlineLibraryFn::FMin {
                        x.fmin(y, fmt?)
                    } else {
                        x.fmax(y, fmt?)
                    }
                }
                (InlineLibraryFn::Fma, [x, y, z]) => {
                    let (x, y) = (eval_float(env, scope, x)?, eval_float(env, scope, y)?);
                    x.fma(y, eval_float(env, scope, z)?, fmt?)
                }
                _ => None,
            }
        }

        _ => None,
    }
}

/// An integer constant of type `typ` as a floating value: exactly, since a
/// 128-bit magnitude fits the significand. `v` is the two's-complement
/// pattern the integer walk carries, so an `unsigned __int128` at or above
/// 2^127 arrives negative and is read back as the unsigned value it is.
pub(crate) fn integer_to_float(types: &TypeTable, typ: TypeId, v: i128) -> FloatVal {
    if types.is_unsigned(typ) {
        FloatVal::from_parts(false, v as u128, 0)
    } else {
        FloatVal::from_i128(v)
    }
}

/// The constant `val`, the value of an expression of type `from`, converted
/// to the floating type `to` as the program converts it at run time: rounded
/// at `from`'s format first, and a NaN quieted when the format changes (see
/// [`FloatVal::convert`]). From an integer, whose value is exact here, it is
/// one rounding; to a type that is not floating, nothing. `None` for a
/// conversion that rounds where `rounding` leaves the direction to run time.
fn convert_float(
    types: &TypeTable,
    val: FloatVal,
    from: Option<TypeId>,
    to: TypeId,
    rounding: FpRounding,
) -> Option<FloatVal> {
    let src = from.and_then(|t| types.fp_format(t));
    match (src, types.fp_format(to)) {
        (Some(src), Some(dst)) => val.convert_rounded(src, dst),
        (None, Some(dst)) => val.rounded_to_format(dst),
        (_, None) => Rounded::exact(val),
    }
    .under(rounding)
}

/// The width and signedness [`FloatVal::to_integer`] converts to for the
/// integer type `to`, or `None` for `_Bool`, whose conversion is no
/// truncation: every non-zero value -- 0.5 and a NaN included -- becomes 1
/// (6.3.1.2).
fn integer_shape(types: &TypeTable, to: TypeId) -> Option<(u32, bool)> {
    if types.kind(to) == TypeKind::Bool {
        return None;
    }
    Some((
        types.effective_integer_bits(to).clamp(1, 128),
        !types.is_unsigned(to),
    ))
}

/// C's conversion of the constant `val` to the integer type `to` (6.3.1.2,
/// 6.3.1.4), or `None` where it is undefined because the value is out of
/// range. `val` is at its own type's format already, as [`eval_float`]
/// leaves it.
pub(crate) fn float_to_integer(types: &TypeTable, val: FloatVal, to: TypeId) -> Option<i128> {
    match integer_shape(types, to) {
        Some((bits, signed)) => val.to_integer(bits, signed),
        None => Some(i128::from(!val.is_zero())),
    }
}

/// [`float_to_integer`] with gcc's folded answer where C gives none,
/// saturated: see
/// [`FloatVal::to_integer_saturating`].
fn float_to_integer_saturating(types: &TypeTable, val: FloatVal, to: TypeId) -> i128 {
    match integer_shape(types, to) {
        Some((bits, signed)) => val.to_integer_saturating(bits, signed),
        None => i128::from(!val.is_zero()),
    }
}

/// Evaluate a constant expression of arithmetic type to its complex value,
/// or `None` if it is not one. A real expression is a complex one with a
/// zero imaginary part, which is also how the run-time lowering promotes it.
///
/// Each half is exact at the base of the expression's own type, as
/// [`eval_float`] leaves a real constant, and an operation is done in that
/// base's format by the algorithm c17 runs for the same operation at run
/// time -- componentwise for `+` and `-`, libgcc's for `*` and `/` (see
/// [`FloatVal::complex_mul`]). A GNU complex integer's halves are integers.
pub(crate) fn eval_complex(env: &impl ConstEnv, scope: ConstScope, expr: &Expr) -> Option<Complex> {
    if scope == ConstScope::Observed {
        return None;
    }
    let types = env.types();
    let typ = expr.typ?;
    if !types.is_complex(typ) {
        return Some((eval_float(env, scope, expr)?, FloatVal::ZERO));
    }
    let base = types.complex_base(typ);
    match &expr.kind {
        // `I` itself is `__builtin_complex(0.0, 1.0)`.
        ExprKind::BuiltinComplex { real, imag } => {
            let half = |e: &Expr| {
                let v = eval_float(env, scope, e)?;
                convert_complex_half(types, v, e.typ?, base, scope.rounding())
            };
            Some((half(real)?, half(imag)?))
        }

        ExprKind::Cast { expr: inner, .. } => eval_complex_as(env, scope, inner, base),

        ExprKind::Conditional { .. } | ExprKind::CondElvis { .. } => {
            eval_complex_as(env, scope, chosen_arm(env, scope, expr)?, base)
        }

        ExprKind::Unary {
            op: UnaryOp::Neg,
            operand,
        } => {
            let (re, im) = eval_complex_as(env, scope, operand, base)?;
            Some((re.negated(), im.negated()))
        }

        // GNU `~z` on a complex operand is the conjugate, as is `conj(z)`:
        // only the imaginary half is negated. On an integer operand `~` is
        // the bitwise complement, which is not a complex fold at all.
        ExprKind::Unary {
            op: UnaryOp::BitNot,
            operand,
        } if operand.typ.is_some_and(|t| types.is_complex(t)) => {
            let (re, im) = eval_complex_as(env, scope, operand, base)?;
            Some((re, im.negated()))
        }
        ExprKind::InlineLibraryCall {
            func: InlineLibraryFn::Conjugate,
            args,
            ..
        } => {
            let [operand] = args.as_slice() else {
                return None;
            };
            let (re, im) = eval_complex_as(env, scope, operand, base)?;
            Some((re, im.negated()))
        }

        // The usual arithmetic conversions have made `base` the type both
        // operands are converted to.
        // A floating one rounds in the run-time direction where that is the
        // program's to set, as `__mul?c3` and `__div?c3` do: not folded.
        ExprKind::Binary { op, left, right } => {
            let x = eval_complex_as(env, scope, left, base)?;
            let y = eval_complex_as(env, scope, right, base)?;
            match types.fp_format(base) {
                Some(_) if scope.rounding() == FpRounding::Dynamic => None,
                Some(fmt) => fold_complex_float(*op, x, y, fmt, types.target()),
                None => fold_complex_int(types, *op, x, y, base),
            }
        }

        _ => None,
    }
}

/// [`eval_complex`], converted to the complex type whose halves are `base`
/// (C17 6.3.1.6: each half converts as a real value of its type would).
pub(crate) fn eval_complex_as(
    env: &impl ConstEnv,
    scope: ConstScope,
    expr: &Expr,
    base: TypeId,
) -> Option<Complex> {
    let types = env.types();
    let (re, im) = eval_complex(env, scope, expr)?;
    let from = types.complex_base(expr.typ?);
    let rounding = scope.rounding();
    Some((
        convert_complex_half(types, re, from, base, rounding)?,
        convert_complex_half(types, im, from, base, rounding)?,
    ))
}

/// One half of a complex constant, of the real type `from`, converted to
/// the real type `to`. A GNU complex integer's halves are integers: one
/// converting to another wraps as any integer conversion does, and a
/// floating half converting to one truncates.
fn convert_complex_half(
    types: &TypeTable,
    v: FloatVal,
    from: TypeId,
    to: TypeId,
    rounding: FpRounding,
) -> Option<FloatVal> {
    if !types.is_integer(to) {
        return convert_float(types, v, Some(from), to, rounding);
    }
    let n = if types.is_integer(from) {
        normalize(types, Some(to), float_to_integer(types, v, from)?)
    } else {
        float_to_integer(types, v, to)?
    };
    Some(integer_to_float(types, to, n))
}

/// `x op y` for floating complex constants at `fmt`, as c17's run-time
/// lowering computes it: `+` and `-` componentwise, `*` and `/` by the
/// `__mul?c3` and `__div?c3` that lowering calls -- `target`'s own, since
/// Linux ships libgcc's and Apple and FreeBSD ship compiler-rt's, and the
/// two divide differently.
///
/// The optimizer asks the same question of the same method
/// (`ir::libcall_fold::complex`). It may decline where it cannot answer for
/// the routine; this cannot, because a static initializer has to fold or
/// the program does not compile -- which is why folding as libgcc divides
/// wherever the answer was wanted left a static quotient one place from the
/// `__divdc3` beside it on Darwin.
fn fold_complex_float(
    op: BinaryOp,
    x: Complex,
    y: Complex,
    fmt: FpFormat,
    target: &Target,
) -> Option<Complex> {
    Some(match op {
        BinaryOp::Add => (x.0.add(y.0, fmt), x.1.add(y.1, fmt)),
        BinaryOp::Sub => (x.0.sub(y.0, fmt), x.1.sub(y.1, fmt)),
        BinaryOp::Mul => FloatVal::complex_mul(x, y, fmt),
        BinaryOp::Div => {
            let division = target.complex_division(fmt.complex_routine_format());
            FloatVal::complex_div_on(x, y, fmt, division)
        }
        _ => return None,
    })
}

/// `x op y` for GNU complex integers whose halves are `base`, as c17's
/// run-time lowering computes it: the textbook product, and Smith's method
/// for the quotient (see `emit_complex_int_div`), every step at `base`'s
/// width and truncating.
fn fold_complex_int(
    types: &TypeTable,
    op: BinaryOp,
    x: Complex,
    y: Complex,
    base: TypeId,
) -> Option<Complex> {
    let unsigned = types.is_unsigned(base);
    let int = |v: FloatVal| float_to_integer(types, v, base);
    let (a, b, c, d) = (int(x.0)?, int(x.1)?, int(y.0)?, int(y.1)?);
    let w = |v: i128| normalize(types, Some(base), v);
    let add = |p: i128, q: i128| w(p.wrapping_add(q));
    let sub = |p: i128, q: i128| w(p.wrapping_sub(q));
    let mul = |p: i128, q: i128| w(p.wrapping_mul(q));
    // Division by zero has no value; leaving it unfolded leaves the
    // diagnosis to the caller.
    let div = |p: i128, q: i128| match (q, unsigned) {
        (0, _) => None,
        (_, false) => Some(w(p.wrapping_div(q))),
        (_, true) => Some(w((p as u128 / q as u128) as i128)),
    };
    let (re, im) = match op {
        BinaryOp::Add => (add(a, c), add(b, d)),
        BinaryOp::Sub => (sub(a, c), sub(b, d)),
        BinaryOp::Mul => (sub(mul(a, c), mul(b, d)), add(mul(a, d), mul(b, c))),
        BinaryOp::Div => {
            let c_smaller = if unsigned {
                (c as u128) < (d as u128)
            } else {
                w(c.wrapping_abs()) < w(d.wrapping_abs())
            };
            if c_smaller {
                let r = div(c, d)?;
                let denom = add(d, mul(c, r));
                (
                    div(add(mul(a, r), b), denom)?,
                    div(sub(mul(b, r), a), denom)?,
                )
            } else {
                let r = div(d, c)?;
                let denom = add(c, mul(d, r));
                (
                    div(add(a, mul(b, r)), denom)?,
                    div(sub(b, mul(a, r)), denom)?,
                )
            }
        }
        _ => return None,
    };
    Some((
        integer_to_float(types, base, re),
        integer_to_float(types, base, im),
    ))
}

/// The arm a constant `?:` or `?:`-elvis chooses, or `None` when `expr` is
/// neither or its condition is not a constant. The arm still has to be
/// converted to the node's type, which the caller knows how to do.
fn chosen_arm<'e>(env: &impl ConstEnv, scope: ConstScope, expr: &'e Expr) -> Option<&'e Expr> {
    match &expr.kind {
        ExprKind::Conditional {
            cond,
            then_expr,
            else_expr,
            ..
        } => Some(if eval_truth(env, scope, cond)? {
            then_expr
        } else {
            else_expr
        }),
        ExprKind::CondElvis {
            cond, else_expr, ..
        } => Some(if eval_truth(env, scope, cond)? {
            cond
        } else {
            else_expr
        }),
        _ => None,
    }
}

/// The value `expr` has once converted to a real type: its real part if it is
/// complex (6.3.1.7p2), and the real type that part has.
fn real_part(
    env: &impl ConstEnv,
    scope: ConstScope,
    expr: &Expr,
) -> Option<(FloatVal, Option<TypeId>)> {
    let types = env.types();
    match expr.typ {
        Some(t) if types.is_complex(t) => Some((
            eval_complex(env, scope, expr)?.0,
            Some(types.complex_base(t)),
        )),
        _ => Some((eval_float(env, scope, expr)?, expr.typ)),
    }
}

/// The constant `expr` converted to the real floating type `to`, as a cast
/// or an assignment converts it: rounded from its own type, and a complex
/// value's imaginary part discarded.
pub(crate) fn eval_as_float(
    env: &impl ConstEnv,
    scope: ConstScope,
    expr: &Expr,
    to: TypeId,
) -> Option<FloatVal> {
    let (v, from) = real_part(env, scope, expr)?;
    convert_float(env.types(), v, from, to, scope.rounding())
}

/// A constant converted to an integer type: in range, or out of range with
/// gcc's saturated value standing in for the one C does not define.
pub(crate) enum IntConversion {
    InRange(i128),
    Saturated(i128),
}

impl IntConversion {
    /// The converted value, whichever it is.
    pub(crate) fn value(self) -> i128 {
        match self {
            Self::InRange(v) | Self::Saturated(v) => v,
        }
    }
}

/// The constant `expr` of floating or complex type converted to the integer
/// type `to`, as a cast or an assignment converts it (6.3.1.2, 6.3.1.4,
/// 6.3.1.7): `_Bool` asks whether the value is zero, any other integer type
/// truncates the real part. A complex integer's real part is already an
/// integer, and the caller's reduction to `to` wraps it.
pub(crate) fn eval_as_integer(
    env: &impl ConstEnv,
    scope: ConstScope,
    expr: &Expr,
    to: TypeId,
) -> Option<IntConversion> {
    let types = env.types();
    if types.kind(to) == TypeKind::Bool {
        return Some(IntConversion::InRange(i128::from(eval_truth(
            env, scope, expr,
        )?)));
    }
    let (v, from) = real_part(env, scope, expr)?;
    if let Some(from) = from.filter(|&f| types.is_integer(f)) {
        return Some(IntConversion::InRange(float_to_integer(types, v, from)?));
    }
    Some(match float_to_integer(types, v, to) {
        Some(n) => IntConversion::InRange(n),
        None => IntConversion::Saturated(float_to_integer_saturating(types, v, to)),
    })
}

/// Whether a scalar constant is non-zero -- what `!`, `&&`, `||` and a
/// condition ask of it (6.5.3.3p5, 6.5.13, 6.5.15p4). A floating value is
/// zero only as either zero, so a NaN is true; a complex one is zero only
/// when both halves are.
pub(crate) fn eval_truth(env: &impl ConstEnv, scope: ConstScope, expr: &Expr) -> Option<bool> {
    let types = env.types();
    match expr.typ {
        Some(t) if types.is_complex(t) => {
            let (re, im) = eval_complex(env, scope, expr)?;
            Some(!re.is_zero() || !im.is_zero())
        }
        Some(t) if types.is_float(t) => Some(!eval_float(env, scope, expr)?.is_zero()),
        _ => Some(eval(env, scope, expr)? != 0),
    }
}

/// C's `op`, a relational or equality operator, on two floating values
/// already converted to their common real type. Exact, since `cmp_value`
/// is; unordered, a NaN is unequal to everything and ordered against
/// nothing, so only `!=` holds.
fn compare_floats(op: BinaryOp, l: FloatVal, r: FloatVal) -> bool {
    match l.cmp_value(r) {
        Some(ord) => compare(op, ord),
        None => op == BinaryOp::Ne,
    }
}

/// A comparison with a floating or complex operand. Both operands convert to
/// their common type first (6.5.8p3, 6.5.9p4; 6.3.1.8), then compare exactly
/// in it: a complex pair is equal when both halves are. Only `==` and `!=`
/// take a complex operand -- the parser rejects an ordering of one.
fn eval_float_comparison(
    env: &impl ConstEnv,
    scope: ConstScope,
    op: BinaryOp,
    left: &Expr,
    right: &Expr,
) -> Option<i128> {
    let types = env.types();
    let common = types.common_type(left.typ?, right.typ?);
    if types.is_complex(common) {
        if !matches!(op, BinaryOp::Eq | BinaryOp::Ne) {
            return None;
        }
        let base = types.complex_base(common);
        let x = eval_complex_as(env, scope, left, base)?;
        let y = eval_complex_as(env, scope, right, base)?;
        let equal =
            compare_floats(BinaryOp::Eq, x.0, y.0) && compare_floats(BinaryOp::Eq, x.1, y.1);
        return Some(i128::from(equal == (op == BinaryOp::Eq)));
    }
    let l = eval_as_float(env, scope, left, common)?;
    let r = eval_as_float(env, scope, right, common)?;
    Some(i128::from(compare_floats(op, l, r)))
}

/// Turn an ordering into the 0/1 a relational or equality operator yields.
fn compare(op: BinaryOp, ord: std::cmp::Ordering) -> bool {
    use std::cmp::Ordering::*;
    match op {
        BinaryOp::Lt => ord == Less,
        BinaryOp::Le => ord != Greater,
        BinaryOp::Gt => ord == Greater,
        BinaryOp::Ge => ord != Less,
        BinaryOp::Eq => ord == Equal,
        _ => ord != Equal,
    }
}

/// The address of `expr`, when it is an integer constant rather than a
/// symbol's address.
///
/// `(size_t)&((struct S *)0)->member` is how offsetof was spelled before
/// <stddef.h> was relied on to provide it, and it is still what a good many
/// headers expand to. Nothing is dereferenced -- the address of a member of a
/// null pointer is arithmetic on the null pointer -- so there is no symbol to
/// relocate against and the result is a plain integer, usable anywhere an
/// integer constant expression is: an array bound, a case label, a bit-field
/// width.
///
/// The recursion bottoms out only at an integer constant, so `&global.f` is
/// not folded here: that one *does* need a symbol.
pub(crate) fn eval_pointer(env: &impl ConstEnv, scope: ConstScope, expr: &Expr) -> Option<i128> {
    match &expr.kind {
        ExprKind::IntLit(v) => Some(*v as i128),
        ExprKind::Int128Lit(v) => Some(*v),

        ExprKind::Cast { expr: inner, .. } => eval_pointer(env, scope, inner),

        ExprKind::Unary {
            op: UnaryOp::AddrOf,
            operand,
        } => eval_pointer(env, scope, operand),

        // `*p` designates the object at `p`, so its address is `p`'s value:
        // `&(*(T *)0).m` is the `.` spelling of `&((T *)0)->m`, and the Linux
        // kernel's sysrq.c initializes a table with `&(*(const T *)NULL)`.
        ExprKind::Unary {
            op: UnaryOp::Deref,
            operand,
        } => eval_pointer(env, scope, operand),

        ExprKind::Member { expr: base, member } => {
            let base_offset = eval_pointer(env, scope, base)?;
            base_offset.checked_add(member_at(env, base.typ?, *member)?.0)
        }

        ExprKind::Arrow { expr: base, member } => {
            let base_offset = eval_pointer(env, scope, base)?;
            let pointee = env.types().base_type(base.typ?)?;
            base_offset.checked_add(member_at(env, pointee, *member)?.0)
        }

        ExprKind::Index { array, index } => {
            let base_offset = eval_pointer(env, scope, array)?;
            // The subscript is an ordinary constant expression, and it is in
            // whatever scope brought us here: routing it through the strict
            // entry point rejected `const int c = 5; int *p = &a[c - 3];`,
            // which the scope mechanism exists to accept.
            let idx = eval(env, scope, index)?;
            let elem_type = env.types().base_type(array.typ?)?;
            let byte_off = idx.checked_mul(i128::from(env.types().byte_size(elem_type).get()))?;
            base_offset.checked_add(byte_off)
        }

        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse::ast::{ConstCache, ExternalDecl, Stmt};
    use crate::parse::parser::Parser;
    use crate::strings::StringTable;
    use crate::symbol::SymbolTable;
    use crate::target::{Arch, Os};
    use crate::token::lexer::Tokenizer;
    use std::collections::HashMap;

    struct TestEnv<'a> {
        types: &'a TypeTable,
        enums: HashMap<SymbolId, i128>,
        consts: HashMap<SymbolId, i128>,
        const_floats: HashMap<SymbolId, FloatVal>,
        settle_deferred: bool,
    }

    impl<'a> TestEnv<'a> {
        fn new(types: &'a TypeTable) -> Self {
            Self {
                types,
                enums: HashMap::new(),
                consts: HashMap::new(),
                const_floats: HashMap::new(),
                settle_deferred: true,
            }
        }
    }

    impl ConstEnv for TestEnv<'_> {
        fn types(&self) -> &TypeTable {
            self.types
        }

        fn ident_value(&self, sym: SymbolId, scope: ConstScope) -> Option<i128> {
            if let Some(&v) = self.enums.get(&sym) {
                return Some(v);
            }
            if scope == ConstScope::StaticInitializer {
                return self.consts.get(&sym).copied();
            }
            None
        }

        fn deferred_builtin(&self, settled: i128, _scope: ConstScope) -> Option<i128> {
            self.settle_deferred.then_some(settled)
        }

        fn float_ident_value(&self, sym: SymbolId, scope: ConstScope) -> Option<FloatVal> {
            if scope == ConstScope::StaticInitializer {
                return self.const_floats.get(&sym).copied();
            }
            None
        }

        fn subobject_value(&self, _expr: &Expr, _scope: ConstScope) -> Option<i128> {
            None
        }

        fn float_subobject_value(&self, _expr: &Expr, _scope: ConstScope) -> Option<FloatVal> {
            None
        }
    }

    fn parse_stmt_expr_on(
        target: &Target,
        decls: &str,
        expr_src: &str,
    ) -> (Expr, TypeTable, StringTable, SymbolTable) {
        let src = format!("{decls}\nvoid _test_fn(void) {{ (void)({expr_src}); }}\n");
        let mut strings = StringTable::new();
        let mut tok = Tokenizer::new(src.as_bytes(), 0, &mut strings);
        let tokens = tok.tokenize();
        let mut symbols = SymbolTable::new();
        let mut types = TypeTable::new(target);
        let mut parser = Parser::new(&tokens, &strings, &mut symbols, &mut types, Vec::new());
        let tu = parser.parse_translation_unit().expect("parse TU");
        let func = tu
            .items
            .iter()
            .rev()
            .find_map(|d| match d {
                ExternalDecl::FunctionDef(f) => Some(f),
                _ => None,
            })
            .expect("function def");
        let Stmt::Block(items) = &func.body else {
            panic!("expected block");
        };
        let crate::parse::ast::BlockItem::Statement(stmt) = &items[0] else {
            panic!("expected stmt");
        };
        let Stmt::Expr(cast_expr) = stmt.as_ref() else {
            panic!("expected expr stmt");
        };
        let ExprKind::Cast { expr, .. } = &cast_expr.kind else {
            panic!("expected outer (void) cast");
        };
        ((**expr).clone(), types, strings, symbols)
    }

    #[test]
    fn reduce_to_width_handles_signed_unsigned_and_edge_widths() {
        assert_eq!(reduce_to_width(0xff, 8, false), -1);
        assert_eq!(reduce_to_width(-1, 8, true), 255);
        assert_eq!(reduce_to_width(5, 3, false), -3);
        assert_eq!(reduce_to_width(-1, 3, true), 7);
        assert_eq!(reduce_to_width(1, 1, false), -1);
        assert_eq!(reduce_to_width(-1, 1, true), 1);
        assert_eq!(reduce_to_width(1_i128 << 39, 40, false), -(1_i128 << 39));
        assert_eq!(reduce_to_width(-1, 40, true), (1_i128 << 40) - 1);
        assert_eq!(reduce_to_width(-42, 0, true), -42);
        assert_eq!(reduce_to_width(-42, 128, true), -42);
    }

    #[test]
    fn bool_and_unsigned_normalization_follow_c17() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        for (expr_src, want) in [
            ("(_Bool)2", 1),
            ("(_Bool)0", 0),
            ("(_Bool)(-5)", 1),
            ("-1u / 3u", 1431655765),
            ("(unsigned)-1 % 7u", 3),
            ("(unsigned char)-1", 255),
            ("(signed char)255", -1),
        ] {
            let (expr, types, _, _) = parse_stmt_expr_on(&target, "", expr_src);
            let env = TestEnv::new(&types);
            assert_eq!(
                eval(&env, ConstScope::Standard, &expr),
                Some(want),
                "{expr_src}"
            );
        }
    }

    #[test]
    fn signed_overflow_is_flagged_in_standard_and_rejected_in_array_bound() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        for expr_src in [
            "2147483647 + 1",
            "(-2147483647 - 1) - 1",
            "(-2147483647 - 1) / -1",
            "(-2147483647 - 1) % -1",
            "1073741824 * 2",
        ] {
            let (expr, types, _, _) = parse_stmt_expr_on(&target, "", expr_src);
            let env = TestEnv::new(&types);
            let std_res = eval_noting_overflow(&env, ConstScope::Standard, &expr);
            assert!(
                matches!(std_res, Some((_, true))),
                "{expr_src}: Standard should wrap and mark overflow, got {std_res:?}"
            );
            assert_eq!(
                eval(&env, ConstScope::ArrayBound, &expr),
                None,
                "{expr_src}: ArrayBound must refuse signed overflow"
            );
        }
    }

    #[test]
    fn untaken_short_circuit_and_ternary_arms_do_not_overflow_or_fail() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        for (expr_src, want) in [
            ("0 && (1 / 0)", 0),
            ("1 || (1 / 0)", 1),
            ("1 ? 42 : (2147483647 + 1)", 42),
            ("0 ? (1 / 0) : 99", 99),
        ] {
            let (expr, types, _, _) = parse_stmt_expr_on(&target, "", expr_src);
            let env = TestEnv::new(&types);
            assert_eq!(
                eval_noting_overflow(&env, ConstScope::ArrayBound, &expr),
                Some((want, false)),
                "{expr_src}"
            );
        }
    }

    #[test]
    fn division_and_modulo_by_zero_return_none() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        for expr_src in ["1 / 0", "1 % 0", "1u / 0u", "1u % 0u"] {
            let (expr, types, _, _) = parse_stmt_expr_on(&target, "", expr_src);
            let env = TestEnv::new(&types);
            assert_eq!(eval(&env, ConstScope::Standard, &expr), None, "{expr_src}");
        }
    }

    #[test]
    fn fenv_runtime_bypasses_translation_cache() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let (expr, types, _, _) = parse_stmt_expr_on(&target, "", "(int)(0.1 * 30)");
        let env = TestEnv::new(&types);
        assert_eq!(eval(&env, ConstScope::Standard, &expr), Some(3));
        assert_eq!(eval(&env, ConstScope::Dynamic, &expr), None);
        assert_eq!(eval(&env, ConstScope::Observed, &expr), None);
        let (expr, types, _, _) = parse_stmt_expr_on(&target, "", "1.0 / 0.0 > 0");
        let env = TestEnv::new(&types);
        assert_eq!(eval(&env, ConstScope::Dynamic, &expr), Some(1));
        assert_eq!(eval(&env, ConstScope::Observed, &expr), None);
    }

    #[test]
    fn float_to_int_overflow_rejected_in_array_bound_only() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let (expr, types, _, _) = parse_stmt_expr_on(&target, "", "(int)1e300");
        let env = TestEnv::new(&types);
        assert_eq!(eval(&env, ConstScope::ArrayBound, &expr), None);
        assert_eq!(
            eval(&env, ConstScope::Standard, &expr),
            Some(i32::MAX as i128)
        );

        let (ok_expr, ok_types, _, _) = parse_stmt_expr_on(&target, "", "(int)42.75");
        let ok_env = TestEnv::new(&ok_types);
        assert_eq!(eval(&ok_env, ConstScope::ArrayBound, &ok_expr), Some(42));
    }

    #[test]
    fn const_scope_controls_const_object_visibility() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let (expr, types, strings, symbols) =
            parse_stmt_expr_on(&target, "enum { E = 10 }; const int C = 5;", "E + C");
        let e_sym = symbols
            .lookup_id(
                strings.lookup("E").unwrap(),
                crate::symbol::Namespace::Ordinary,
            )
            .unwrap();
        let c_sym = symbols
            .lookup_id(
                strings.lookup("C").unwrap(),
                crate::symbol::Namespace::Ordinary,
            )
            .unwrap();
        let mut env = TestEnv::new(&types);
        env.enums.insert(e_sym, 10);
        env.consts.insert(c_sym, 5);

        assert_eq!(eval(&env, ConstScope::Standard, &expr), None);
        assert_eq!(eval(&env, ConstScope::ArrayBound, &expr), None);
        assert_eq!(eval(&env, ConstScope::StaticInitializer, &expr), Some(15));

        let (f_expr, f_types, f_strings, f_symbols) =
            parse_stmt_expr_on(&target, "const double D = 2.5;", "D + 1.25");
        let d_sym = f_symbols
            .lookup_id(
                f_strings.lookup("D").unwrap(),
                crate::symbol::Namespace::Ordinary,
            )
            .unwrap();
        let mut f_env = TestEnv::new(&f_types);
        f_env.const_floats.insert(d_sym, FloatVal::from_f64(2.5));
        assert_eq!(eval_float(&f_env, ConstScope::Standard, &f_expr), None);
        let fv = eval_float(&f_env, ConstScope::StaticInitializer, &f_expr).unwrap();
        assert!((fv.to_f64() - 3.75).abs() < 1e-12);
    }

    #[test]
    fn sizeof_alignof_and_offsetof_swept_across_all_supported_targets() {
        for target in Target::all_supported() {
            let want_ld = if target.arch == Arch::Aarch64 && target.os == Os::MacOS {
                8
            } else {
                16
            };
            let (sz, types, _, _) = parse_stmt_expr_on(&target, "", "sizeof(long double)");
            let env = TestEnv::new(&types);
            assert_eq!(
                eval(&env, ConstScope::Standard, &sz),
                Some(want_ld),
                "{target:?}"
            );

            let (off, types2, _, _) = parse_stmt_expr_on(
                &target,
                "struct S { char a; long b; };",
                "__builtin_offsetof(struct S, b)",
            );
            let env2 = TestEnv::new(&types2);
            assert_eq!(eval(&env2, ConstScope::Standard, &off), Some(8));

            let (al, types3, _, _) = parse_stmt_expr_on(&target, "", "_Alignof(long)");
            let env3 = TestEnv::new(&types3);
            assert_eq!(eval(&env3, ConstScope::Standard, &al), Some(8));
        }
    }

    #[test]
    fn eval_for_cache_leaves_deferred_builtin_unknown_and_caches_pure_constants() {
        let target = Target::new(Arch::X86_64, Os::Linux);
        let (pure, types, _, _) = parse_stmt_expr_on(&target, "", "6 * 7");
        let env = TestEnv::new(&types);
        assert_eq!(eval_for_cache(&env, &pure), ConstCache::Int(42));

        let (deferred, types2, _, _) =
            parse_stmt_expr_on(&target, "int x;", "__builtin_constant_p(x)");
        let mut env2 = TestEnv::new(&types2);
        assert_eq!(eval_for_cache(&env2, &deferred), ConstCache::Unknown);
        assert_eq!(eval(&env2, ConstScope::Standard, &deferred), Some(0));
        env2.settle_deferred = false;
        assert_eq!(eval(&env2, ConstScope::Standard, &deferred), None);

        let (non_const, types3, _, _) = parse_stmt_expr_on(&target, "int x;", "x + 1");
        let env3 = TestEnv::new(&types3);
        assert_eq!(eval_for_cache(&env3, &non_const), ConstCache::NonConst);
    }

    #[test]
    fn eval_float_complex_truth_and_pointer_constants() {
        let target = Target::new(Arch::X86_64, Os::Linux);

        let (f_expr, f_types, _, _) = parse_stmt_expr_on(&target, "", "1.5 + 2.25");
        let f_env = TestEnv::new(&f_types);
        let fv = eval_float(&f_env, ConstScope::Standard, &f_expr).expect("float const");
        assert!((fv.to_f64() - 3.75).abs() < 1e-12);

        let (c_expr, c_types, _, _) =
            parse_stmt_expr_on(&target, "", "(1.0 + 2.0i) + (3.0 + 4.0i)");
        let c_env = TestEnv::new(&c_types);
        let cv = eval_complex(&c_env, ConstScope::Standard, &c_expr).expect("complex const");
        assert!((cv.0.to_f64() - 4.0).abs() < 1e-12);
        assert!((cv.1.to_f64() - 6.0).abs() < 1e-12);

        let (t_true, tt_types, _, _) = parse_stmt_expr_on(&target, "", "0.5");
        let (t_false, tf_types, _, _) = parse_stmt_expr_on(&target, "", "0.0");
        assert_eq!(
            eval_truth(&TestEnv::new(&tt_types), ConstScope::Standard, &t_true),
            Some(true)
        );
        assert_eq!(
            eval_truth(&TestEnv::new(&tf_types), ConstScope::Standard, &t_false),
            Some(false)
        );

        let (p_expr, p_types, _, _) = parse_stmt_expr_on(
            &target,
            "struct P { int a; int b; };",
            "&((struct P *)0)->b",
        );
        let p_env = TestEnv::new(&p_types);
        assert_eq!(eval_pointer(&p_env, ConstScope::Standard, &p_expr), Some(4));
    }
}
