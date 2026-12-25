//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod binary128;
mod binary128_asm;
mod complex;
mod complex_asm;
mod complex_conversion;
mod complex_fold;
mod complex_fold_asm;
mod complex_specifiers_diag;
mod float_n;
mod float_to_int_saturation;
pub(crate) mod floating;
mod floating_asm;
mod fp_compare_asm;
mod fp_compare_traps;
mod fp_untaken_arms;
mod long_double_select;
mod rounding_math;
mod simd_headers;
mod tgmath;
#[cfg(target_os = "linux")]
mod tgmath_table;
mod trapping_folds;
mod trapping_folds_asm;
mod vector_native;
mod vector_native_asm;
mod vectors;
