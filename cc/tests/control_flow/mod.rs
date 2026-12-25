//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod cleanup_attr;
mod constant_branch;
mod constant_branch_asm;
#[cfg(target_os = "linux")]
mod exceptions;
mod exceptions_asm;
mod jumps_and_characters_diag;
mod label_diff;
mod label_diff_asm;
mod labeled_declaration;
mod local_label;
mod no_current_block;
mod setjmp;
mod setjmp_asm;
mod statement_attributes;
mod statement_attributes_asm;
mod statements;
mod unwind;
mod unwind_asm;
