//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod c99_features;
mod c99_features_asm;
mod c99_features_gaps;
mod cast_to_union;
mod cast_to_union_diag;
mod cast_to_union_driver_diag;
mod compiletime_folds;
mod conditional_operands_diag;
mod conformance_cases;
mod conversion_overflow_diag;
mod deep_nesting;
mod expressions;
mod expressions_asm;
mod expressions_diag;
mod expressions_driver_diag;
mod generic;
mod integer_overflow_diag;
mod integer_overflow_driver_diag;
mod operators;
mod pointer_sign_diag;
mod promotion;
mod promotion_asm;
mod return_conversion_diag;
mod stmt_expr;
mod types_exprs;
mod types_exprs_asm;
mod unreachable_arms;
