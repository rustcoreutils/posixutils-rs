//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod block_moves;
mod block_moves_asm;
mod codegen_diag;
mod devirt;
mod inlining;
mod inlining_asm;
mod memopt;
mod memopt_asm;
mod memopt_blockops;
mod memopt_blockops_asm;
mod optimize_attr;
mod optimizer;
mod optimizer_asm;
mod regalloc;
mod regalloc_asm;
mod regalloc_fp;
mod scaling;
