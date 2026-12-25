//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Parse module - AST and parser
//

mod aggregate;
mod asm;
mod assume_aligned;
pub mod ast;
mod attribute;
mod attribute_decl;
mod bind;
mod bit_builtin;
mod builtin_args;
mod builtin_expr;
mod cpu_builtin;
mod declaration;
mod declarator;
pub(crate) mod expr_check;
mod expression;
mod generic_builtin;
mod has_attribute;
mod library_builtin;
mod linkage;
mod lowering_builtin;
mod machine_builtin;
mod operand_rule;
pub mod parser;
mod statement;
pub(crate) mod stmt_check;
mod target_attr;
mod target_types;
mod tgmath_builtin;
mod toplevel;
mod typename;
mod vector_builtin;
mod vector_check;

#[cfg(test)]
mod test_asm_operand_names;
#[cfg(test)]
mod test_constant_p;
#[cfg(test)]
mod test_declarations;
#[cfg(test)]
mod test_designator_ranges;
#[cfg(test)]
mod test_expr_constraints;
#[cfg(test)]
mod test_file_scope_asm;
#[cfg(test)]
mod test_float_n;
#[cfg(test)]
mod test_gnu_attributes;
#[cfg(test)]
mod test_gnu_builtins;
#[cfg(test)]
mod test_incomplete;
#[cfg(test)]
mod test_labeled_declaration;
#[cfg(test)]
mod test_local_labels;
#[cfg(test)]
mod test_member_list;
#[cfg(test)]
mod test_object_size;
#[cfg(test)]
mod test_offsetof;
#[cfg(test)]
mod test_overflow_p_constant;
#[cfg(test)]
mod test_parser;
#[cfg(test)]
mod test_parser_builtins;
#[cfg(test)]
mod test_parser_checks;
#[cfg(test)]
mod test_parser_semantics;
#[cfg(test)]
mod test_parser_stmts;
#[cfg(test)]
mod test_parser_types;
#[cfg(test)]
mod test_specifiers;
#[cfg(test)]
mod test_storage_order;
#[cfg(test)]
mod test_vectors;
#[cfg(test)]
mod test_visibility_pragma;

// Re-export parser used by main.rs
pub(crate) use cpu_builtin::cpu_feature_location;
pub use library_builtin::LibraryCallPolicy;
pub use parser::Parser;

/// Check if a StringId is a C11 nullability qualifier.
/// Single source of truth — used by all qualifier-parsing paths.
pub(crate) fn is_nullability_qualifier(id: crate::strings::StringId) -> bool {
    crate::kw::has_tag(id, crate::kw::NULLABILITY)
}

/// The type qualifier this identifier spells, in *any* of its spellings, or
/// `None` if it is not one.
///
/// C17 6.7.3's `const`, `volatile` and `restrict`, each of which GNU also
/// spells `__const__`/`__const` and so on -- spellings glibc's headers use
/// throughout. `_Atomic` is deliberately absent: it is a qualifier *and* a
/// type specifier (`_Atomic(T)`), so each site has to tell those apart for
/// itself. The
/// same match was written out at five places and four of them listed only the
/// standard spelling -- so `__const` was an unknown identifier inside a
/// declarator, and glibc's `memcpy` prototype -- which spells both
/// `__restrict` and `__const` -- failed to parse. One answer, so the five
/// cannot drift again.
pub(crate) fn cv_qualifier_modifier(
    id: crate::strings::StringId,
) -> Option<crate::types::TypeModifiers> {
    use crate::types::TypeModifiers as M;
    match id {
        crate::kw::CONST | crate::kw::GNU_CONST | crate::kw::GNU_CONST2 => Some(M::CONST),
        crate::kw::VOLATILE | crate::kw::GNU_VOLATILE | crate::kw::GNU_VOLATILE2 => {
            Some(M::VOLATILE)
        }
        crate::kw::RESTRICT | crate::kw::GNU_RESTRICT | crate::kw::GNU_RESTRICT2 => {
            Some(M::RESTRICT)
        }
        _ => None,
    }
}

/// The type qualifier this identifier spells on a target of architecture
/// `arch`: a [`cv_qualifier_modifier`], or one of x86-64's named address
/// spaces, which no other target has.
pub(crate) fn type_qualifier_modifier(
    id: crate::strings::StringId,
    arch: crate::target::Arch,
) -> Option<crate::types::TypeModifiers> {
    use crate::types::TypeModifiers as M;
    match id {
        crate::kw::SEG_FS | crate::kw::SEG_GS if !crate::kw::exists_on(id, arch) => None,
        crate::kw::SEG_FS => Some(M::SEG_FS),
        crate::kw::SEG_GS => Some(M::SEG_GS),
        _ => cv_qualifier_modifier(id),
    }
}
