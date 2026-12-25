//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

mod asm_dependencies;
mod asm_input;
mod asm_probe_asm;
mod aux_info;
mod backend_labels;
mod branch_protection;
mod branch_protection_asm;
#[cfg(unix)]
mod branch_protection_run;
#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
mod cf_protection;
mod cf_protection_asm;
mod code_options;
mod cpython_flags;
mod debug_info;
mod debug_info_asm;
mod default_pedwarns_diag;
mod determinism;
mod diagnostic_pragmas_diag;
mod driver_core;
mod f_options;
mod gcc_flags;
mod ifunc;
mod ifunc_diag;
mod isa_flags;
mod kernel;
mod kernel_asm;
mod kernel_flags;
mod link_options;
mod linker_input;
mod macho_labels;
mod macho_labels_asm;
#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
mod named_address_spaces;
mod named_address_spaces_asm;
mod named_address_spaces_diag;
mod named_sections;
mod named_sections_asm;
mod notes_diag;
mod object_layout;
mod object_layout_asm;
mod option_tags_diag;
mod permissive_diag;
mod pic;
mod prefix_map;
#[cfg(target_os = "linux")]
mod profiling;
mod profiling_asm;
mod sections;
mod sections_asm;
mod stack_usage;
mod subprogram_options;
pub(crate) mod symbols;
mod symbols_asm;
mod target_attr_asm;
mod target_attr_diag;
mod tls_models;
mod tls_models_asm;
mod warn_options;
mod werror;
mod werror_diag;

use std::path::{Path, PathBuf};
use std::process::Command;

/// A scratch directory that removes itself.
pub(super) struct WorkDir(plib::tmp::TempDir);

impl WorkDir {
    pub(super) fn new(name: &str) -> Self {
        WorkDir(
            plib::tmp::Builder::new()
                .prefix(&format!("c17_driver_{}_", name))
                .tempdir()
                .expect("failed to create work dir"),
        )
    }

    pub(super) fn path(&self) -> &Path {
        self.0.path()
    }

    /// Write `content` to `name` inside the work dir and return its path.
    pub(super) fn write(&self, name: &str, content: &str) -> PathBuf {
        let p = self.path().join(name);
        std::fs::write(&p, content).expect("failed to write source");
        p
    }

    pub(super) fn join(&self, name: &str) -> PathBuf {
        self.path().join(name)
    }
}

pub(super) fn s(p: &Path) -> String {
    p.to_string_lossy().into_owned()
}

/// Run a built executable and return its exit code.
pub(super) fn run_exe(p: &Path) -> i32 {
    Command::new(p)
        .output()
        .expect("failed to run built executable")
        .status
        .code()
        .unwrap_or(-1)
}
