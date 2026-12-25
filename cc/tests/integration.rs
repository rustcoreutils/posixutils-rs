//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Unified integration & compile-only test binary for `c17` and C tools.
//
// Organized by 14 feature/subsystem domains (compile-only asm probes,
// compile-only diagnostics, and link-and-run tests co-located per domain)
// inside one binary so `cargo test` maximizes parallel thread execution
// with minimal link overhead.
//

mod common;

mod abi_calls;
mod atomics;
mod builtins;
mod control_flow;
mod differential;
mod driver;
mod exprs_ops;
mod init;
mod inline_asm;
mod lex_pp;
mod opt;
mod simd_fp;
mod tools;
mod types_decls;
