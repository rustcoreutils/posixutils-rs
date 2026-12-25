//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod aarch64_offsets;
mod aarch64_runtime;
mod aggregate_abi;
mod aggregate_abi_asm;
mod call_args;
mod call_attributes;
mod call_attributes_diag;
mod complex_abi;
mod cross_abi;
mod cross_abi_asm;
mod cross_abi_types;
mod cross_abi_types_asm;
mod cross_abi_varargs;
mod cross_abi_varargs_asm;
mod far_frames;
mod format_attributes_diag;
mod frame_larger_than_diag;
mod frame_slots;
mod frame_slots_asm;
mod functions;
mod ms_abi;
mod ms_abi_asm;
mod returns_twice_asm;
mod stack_clash;
mod stack_clash_asm;
mod stack_protector;
mod stack_protector_asm;
mod stack_protector_layout_asm;
mod stack_usage_diag;
mod stacked_args;
mod stacked_args_asm;
mod varargs;
mod varargs_asm;
mod vector_abi;
mod vector_abi_asm;
mod vector_pcs;
mod vector_pcs_asm;
