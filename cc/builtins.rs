//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Builtin policy and target availability. Spellings live in kw.rs.

use std::cell::{Cell, RefCell};

// Like every switch here, per thread: the driver sets them on the compiler
// thread, and an in-process test compiles on a thread with switches of its
// own.
thread_local! {
    /// `-fno-builtin` and `-fno-builtin-NAME`.
    ///
    /// gcc's rule, which this follows exactly: the flag disables recognition of
    /// builtins **whose name does not begin with `__builtin_`**. The reserved
    /// spellings keep working, and `__has_builtin` keeps answering 1 for them --
    /// verified against gcc, which compiles `__builtin_strcpy` under
    /// `-fno-builtin` and fails to link a bare `alloca`.
    ///
    /// So this affects exactly the bare names c17 answers to: `alloca`,
    /// `offsetof`, `alignof`, `setjmp`, `longjmp`. Those are also the only ones a
    /// user declaration may displace, which is the same boundary for the same
    /// reason -- they are not reserved to the implementation.
    static NO_BUILTIN: Cell<bool> = const { Cell::new(false) };

    /// `-ffreestanding`.
    static FREESTANDING: Cell<bool> = const { Cell::new(false) };

    /// Names disabled individually by `-fno-builtin-NAME`.
    static NO_BUILTIN_FUNCS: RefCell<std::collections::HashSet<String>> =
        RefCell::new(std::collections::HashSet::new());

    /// `-fgnu89-inline`: every `inline` function takes GNU89 semantics.
    ///
    /// The two rules are opposites on the `extern` question. C99 says a
    /// plain `inline` with no `extern` declaration provides *no* external
    /// definition; GNU89 says it is `extern inline` that provides none, and a
    /// plain `inline` emits an out-of-line body like any other function.
    ///
    /// The per-function `__attribute__((__gnu_inline__))` already selects the
    /// GNU rule, and this makes it the default for the whole translation unit.
    static GNU89_INLINE: Cell<bool> = const { Cell::new(false) };
}

/// Replace all builtin policy for this invocation.
pub fn configure(freestanding: bool, disabled: bool, names: &[String], gnu89: bool) {
    FREESTANDING.set(freestanding);
    NO_BUILTIN.set(disabled || freestanding);
    NO_BUILTIN_FUNCS.replace(names.iter().cloned().collect());
    GNU89_INLINE.set(gnu89);
}

/// Does an `inline` function without the attribute take the GNU89 rule?
pub fn gnu89_inline() -> bool {
    GNU89_INLINE.get()
}

/// Whether the unit is compiled for a freestanding environment.
pub fn freestanding() -> bool {
    FREESTANDING.get()
}

/// Is the bare spelling `name` disabled?
///
/// Answers only about bare spellings; a `__builtin_*` caller never asks,
/// because the flag does not reach them.
pub fn bare_builtin_disabled(name: &str) -> bool {
    NO_BUILTIN.get() || NO_BUILTIN_FUNCS.with_borrow(|set| set.contains(name))
}

/// Check if a name is a supported builtin function.
/// Used by __has_builtin() in the preprocessor when only a string is available.
pub fn is_builtin(name: &str) -> bool {
    crate::kw::spelling_tags(name) & crate::kw::BUILTIN != 0
}

/// Whether `target` has the builtin `name`, which is assumed to be one: all
/// of them, except that the `_Float128` constants (`__builtin_inff128` and
/// its siblings) need that type, which macOS does not have, and the
/// Microsoft `va_list` builtins exist only on x86-64.
pub fn available_on(name: &str, target: &crate::target::Target) -> bool {
    (crate::arch::has_float128(target) || !needs_float128(name))
        && (crate::arch::has_float64x(target) || !name.ends_with("f64x"))
        && (target.os == crate::target::Os::MacOS || name != "__builtin___memccpy_chk")
        && crate::kw::spelling_exists_on(name, target.arch)
}

/// Whether builtin `name` computes in `_Float128`: its `f128` forms, and
/// gcc's `q` forms for `__float128`.
fn needs_float128(name: &str) -> bool {
    name.ends_with("f128")
        || matches!(
            name,
            "__builtin_infq"
                | "__builtin_huge_valq"
                | "__builtin_nanq"
                | "__builtin_nansq"
                | "__builtin_fabsq"
                | "__builtin_copysignq"
        )
}

/// Check if a StringId is a supported builtin function (O(1) via tag lookup).
pub fn is_builtin_id(id: crate::strings::StringId) -> bool {
    crate::kw::has_tag(id, crate::kw::BUILTIN)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::strings::StringTable;

    #[test]
    fn test_is_builtin() {
        assert!(is_builtin("__builtin_va_start"));
        assert!(is_builtin("__builtin_memcpy"));
        assert!(is_builtin("__c11_atomic_load"));
        assert!(!is_builtin("__builtin_nonexistent"));
        assert!(!is_builtin("printf"));
    }

    /// The `_Float128` constants are builtins only where the type exists.
    #[test]
    fn test_float128_builtins_need_the_type() {
        use crate::target::{Arch, Os, Target};
        let linux = Target::new(Arch::Aarch64, Os::Linux);
        let macos = Target::new(Arch::Aarch64, Os::MacOS);
        for name in [
            "__builtin_inff128",
            "__builtin_nansf128",
            "__builtin_huge_valf128",
            "__builtin_fabsf128",
            "__builtin_nanq",
            "__builtin_copysignq",
        ] {
            assert!(is_builtin(name), "{name}");
            assert!(available_on(name, &linux), "{name}");
            assert!(!available_on(name, &macos), "{name}");
        }
        assert!(available_on("__builtin_nanf16", &macos));
    }

    /// `_Float64x` needs a format wider than `double`, which Apple's aarch64
    /// lacks; `_Float32x` is `double`'s and exists everywhere.
    #[test]
    fn test_float64x_builtins_need_the_type() {
        use crate::target::{Arch, Os, Target};
        let linux = Target::new(Arch::Aarch64, Os::Linux);
        let macos = Target::new(Arch::Aarch64, Os::MacOS);
        for name in [
            "__builtin_inff64x",
            "__builtin_nansf64x",
            "__builtin_fabsf64x",
            "__builtin_copysignf64x",
        ] {
            assert!(is_builtin(name), "{name}");
            assert!(available_on(name, &linux), "{name}");
            assert!(!available_on(name, &macos), "{name}");
        }
        assert!(available_on("__builtin_huge_valf32x", &macos));
    }

    #[test]
    fn builtin_queries_agree_for_all_keywords() {
        let table = StringTable::new();
        for name in crate::kw::KEYWORD_STRINGS {
            assert_eq!(
                is_builtin(name),
                is_builtin_id(table.lookup(name).unwrap()),
                "{name}"
            );
        }
    }
}
