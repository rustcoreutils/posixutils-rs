//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod argument_checks;
mod bit_ops;
mod bit_ops_asm;
mod builtins_diag;
mod call_semantics;
mod call_semantics_asm;
mod constant_p;
mod copy_fold;
mod copy_fold_asm;
mod dynamic_object_size;
mod float_n_math;
mod fortify;
mod fortify_asm;
mod frame_address;
mod gcc_lowering;
mod gnu_batch;
mod gnu_batch_asm;
mod has_feature;
mod intrinsics;
mod intrinsics_asm;
mod issignaling;
mod libm;
mod libm_asm;
mod machine;
mod math;
mod math_asm;
mod mem_expand;
mod mem_expand_asm;
mod mem_moves;
mod mem_moves_asm;
mod mem_rep;
mod memory;
mod overflow_p_constant;
mod stdio_fold;
mod stdio_fold_asm;
mod string_fold;
mod string_fold_asm;
mod tgmath;
mod unwind_init;
mod va_arg_pack;
mod va_arg_pack_asm;
mod va_arg_pack_diag;
