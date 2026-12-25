//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Shared driver option parsing and compilation-session configuration.
//
// Both the `c17` CLI binary (`cc/main.rs`) and the in-process test compiler
// (`cc/test_compile.rs`) build their `Target`, `PreprocessConfig`,
// `CodegenOptions`, and thread-local diagnostic/builtin switches through this
// module, so in-process tests exercise the exact same option handling as `c17`.
//

pub mod args;
pub mod config;

pub use args::{
    debug_flag_level, escape_for_make, is_known_ignorable_g_flag, is_preprocessed_file,
    is_source_file, lang_by_suffix, parse_error_text, preprocess_args_from, source_language,
    split_g_short_cluster, takes_separate_value, try_parse, validate_dump_ir_stage, Args, Lang,
    DUMP_IR_STAGES, GCC_ONE_DASH_LONG,
};
pub use config::{
    apply_thread_switches, codegen_options, position_independence, preprocess_config,
    producing_shared, resolve_branch_protection, resolve_target, resolve_x86_options,
    system_search, validate_instrumentation, validate_machine_flags, ResolvedTarget,
};
