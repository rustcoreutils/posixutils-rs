//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// Frame slots, seen through `-fstack-usage`: how big a frame the allocator
// builds, which a program's exit status cannot show.
//

use crate::common::asm_probe::{stack_use, AARCH64_LINUX, X86_64_LINUX};

/// A `switch` of `n` cases, each with a floating-point value defined at the
/// case's head and used across an `if` in its body -- so the value lives in
/// a frame slot.
fn switch_of(n: usize) -> String {
    let mut src = String::from("long sw(long k, double x) {\n  switch (k) {\n");
    for i in 0..n {
        src.push_str(&format!(
            "  case {i}: {{ double v = x * {i}.5; if (v > {i}) v = v * x; \
             return (long)(v + {i}); }}\n"
        ));
    }
    src.push_str("  }\n  return 0;\n}\n");
    src
}

/// Only one case runs, so the cases' spilled values are never live
/// together, and one case's slot serves every case: the frame does not grow
/// with the number of cases.
///
/// Block order scatters a case's blocks among the others', so the hull of a
/// value's positions spans cases it is dead in. Slots shared only between
/// values whose hulls were disjoint gave each case its own, and the frame of
/// an N-case switch grew by sixteen bytes a case. Slots are shared by exact
/// liveness instead.
#[test]
fn a_switch_frame_does_not_grow_with_its_cases() {
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let small = stack_use("switch_frame_4", triple, &switch_of(4), &["-O2"]);
        let large = stack_use("switch_frame_16", triple, &switch_of(16), &["-O2"]);
        assert_eq!(
            small["sw"], large["sw"],
            "{triple}: 4 cases use {} bytes, 16 cases {}",
            small["sw"], large["sw"]
        );
    }
}

/// A `switch` whose cases each declare a block-scoped buffer and exit via
/// `break` must emit `LifetimeEnd` on the `break` path and share slots by
/// exact `LocalRegions` conflicts (RA-5), so 50 cases use the same frame size
/// as 4 cases rather than 50 * 64 = 3,200+ bytes.
#[test]
fn switch_cases_with_break_share_local_buffer_slots() {
    let mk = |n: usize| {
        let mut s = String::from("void use(char *);\nvoid swbuf(int k) {\n  switch (k) {\n");
        for i in 0..n {
            s.push_str(&format!(
                "  case {i}: {{ char buf[64]; buf[0] = {i}; use(buf); break; }}\n"
            ));
        }
        s.push_str("  }\n}\n");
        s
    };
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let small = stack_use("swbuf_4", triple, &mk(4), &["-O2"]);
        let large = stack_use("swbuf_50", triple, &mk(50), &["-O2"]);
        assert_eq!(
            small["swbuf"], large["swbuf"],
            "{triple}: 4 cases use {} bytes, 50 cases {}",
            small["swbuf"], large["swbuf"]
        );
        assert!(
            large["swbuf"] <= 128,
            "{triple}: expected <= 128 bytes for shared 64-byte buffer, got {}",
            large["swbuf"]
        );
    }
}

/// Disjoint block scopes declaring differently-sized buffers must share one
/// slot sized to the largest buffer (RA-5) rather than allocating separate
/// exact-size pools.
#[test]
fn disjoint_scopes_of_varying_sizes_share_one_local_slot() {
    let src = "\
void use(char *);
void varied(void) {
    { char a[16]; a[0] = 1; use(a); }
    { char b[24]; b[0] = 2; use(b); }
    { char c[32]; c[0] = 3; use(c); }
    { char d[40]; d[0] = 4; use(d); }
    { char e[48]; e[0] = 5; use(e); }
    { char f[56]; f[0] = 6; use(f); }
    { char g[64]; g[0] = 7; use(g); }
}
";
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        let used = stack_use("varied_sizes", triple, src, &["-O2"]);
        assert!(
            used["varied"] <= 128,
            "{triple}: expected <= 128 bytes for 7 disjoint buffers up to 64B, got {}",
            used["varied"]
        );
    }
}

/// Cyclic CFGs where a block's first predecessor is a back-edge (backward
/// `goto` loops and irreducible two-entry cycles) must still record exact
/// local interference so live-together locals never share a stack slot.
#[test]
fn cyclic_goto_and_irreducible_locals_do_not_alias() {
    let src = "\
void use(int *);
void backedge_loop(int c) {
    int a[4], b[4];
    if (c) goto start;
    return;
L:
    if (c == 2) return;
    use(b);
    goto L;
start:
    use(a);
    goto L;
}
void irreducible(int c) {
    int a[4], b[4];
    if (c) goto B;
A:
    use(a);
    if (c == 1) return;
    goto B;
B:
    use(b);
    if (c == 2) return;
    goto A;
}
";
    for triple in [X86_64_LINUX, AARCH64_LINUX] {
        for opt in ["-O0", "-O2"] {
            let used = stack_use("cyclic_locals", triple, src, &[opt]);
            // Both `a` and `b` are 16 bytes and simultaneously live in the cycle.
            assert!(
                used["backedge_loop"] >= 32,
                "{triple} {opt}: backedge_loop frame too small ({})",
                used["backedge_loop"]
            );
            assert!(
                used["irreducible"] >= 32,
                "{triple} {opt}: irreducible frame too small ({})",
                used["irreducible"]
            );
        }
    }
}
