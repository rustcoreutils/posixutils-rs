//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Co-located C conformance suite for atomics.
//

use crate::common::run_named_c_suite;

#[test]
fn atomics_conformance_suite() {
    run_named_c_suite(
        "atomics_conformance",
        include_str!("cases/atomics_conformance.c"),
    );
}
