//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Co-located C conformance & DejaGnu-style diagnostic tests for init.
//

use crate::common::{diag_check::check_diag_file, run_named_c_suite};
use std::path::Path;

#[test]
fn init_conformance_suite() {
    run_named_c_suite("init_conformance", include_str!("cases/init_conformance.c"));
}

#[test]
fn init_inline_diag_constraints() {
    let base = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/init/cases");
    check_diag_file(&base.join("init_diag.c"), &[]);
    check_diag_file(&base.join("init_static_diag.c"), &[]);
}
