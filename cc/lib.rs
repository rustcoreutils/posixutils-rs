//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Library interface for posixutils-cc
//
// This module exports the C parser, tokenizer, and related infrastructure
// for use by other crates (cflow, ctags, cxref).
//

#![recursion_limit = "512"]

pub mod abi;
pub mod arch;
pub mod aux_info;
pub mod builtin_headers;
pub mod builtins;
pub mod constexpr;
pub mod diag;
pub mod driver;
pub mod f_options;
pub mod float;
pub mod ir;
pub mod kw;
pub mod linkargs;
pub mod machine;
pub mod opt;
pub mod os;
pub mod param_options;
pub mod parse;
pub mod pipeline;
pub mod ppargs;
pub mod prefix_map;
pub mod respfile;
pub mod rtlib;
pub mod strings;
pub mod symbol;
pub mod target;
pub mod target_attr;
#[cfg(test)]
mod test_asm;
#[doc(hidden)]
pub mod test_compile;
#[cfg(test)]
mod test_diagnostics;
pub mod token;
pub mod tools;
pub mod types;
pub mod units;
pub mod warn_options;
