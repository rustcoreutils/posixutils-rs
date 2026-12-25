//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Co-located C conformance & DejaGnu-style diagnostic tests for types_decls.
//

use crate::common::{diag_check::check_diag_file, run_named_c_suite};
use std::path::Path;

#[test]
fn types_decls_conformance_suite() {
    run_named_c_suite(
        "types_conformance",
        include_str!("cases/types_conformance.c"),
    );
}

#[test]
fn types_decls_inline_diag_constraints() {
    check_diag_file(Path::new("tests/types_decls/cases/diag_constraints.c"), &[]);
    check_diag_file(
        Path::new("tests/types_decls/cases/diag_bitfield_neg.c"),
        &[],
    );
    check_diag_file(
        Path::new("tests/types_decls/cases/diag_bitfield_wide.c"),
        &[],
    );
    check_diag_file(Path::new("tests/types_decls/cases/diag_incomplete.c"), &[]);
}
