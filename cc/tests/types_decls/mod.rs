//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod aarch64_builtin_types;
mod aarch64_builtin_types_diag;
mod alignment;
mod attribute_misuse_diag;
mod auto_type;
mod bitfield_layout;
mod bitfields_and_packed;
mod c11_core;
mod c11_diag;
mod c89_diag;
mod c99_diag;
mod conformance_cases;
mod constraint_sweep_diag;
mod constraint_sweep_driver_diag;
mod constraints_core_diag;
mod constraints_driver_diag;
mod datatypes;
mod declarations;
mod declarations_diag;
mod declarations_driver_diag;
mod declarators_and_shifts_diag;
mod empty_declarations_diag;
mod enumerator_attributes;
mod extern_definitions;
mod function_compatibility_diag;
mod function_compatibility_driver_diag;
mod function_pointers_diag;
mod globals;
mod gnu_attributes_diag;
mod gnu_inline_linkage;
mod gnu_keywords;
mod incomplete_types_diag;
mod inline_static_reference_diag;
mod int128;
mod member_lists;
mod member_lists_asm;
mod misc_diag;
mod mode_attribute_diag;
mod mode_attribute_driver_diag;
mod objects_and_constants_diag;
mod parse_error_location_diag;
mod plain_char;
mod specifiers_diag;
mod storage;
mod storage_order;
mod storage_order_diag;
mod type_macros;
mod types;
mod types_asm;
mod types_keywords;
