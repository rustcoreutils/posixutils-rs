//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Commands over large buffers stay linear.
//!
//! Each case was quadratic once: `:m`/`:t` undo copied every line between
//! source and destination (`g/^/m0` on 20 000 lines ran out of 8 GB), and
//! `:g` renumbered every line it had still to visit after each edit
//! (`g/^/d` on 200 000 lines took 25 s).  The bounds are generous -- an
//! unoptimized build on a loaded machine must pass -- and far below what
//! the quadratic versions take at these sizes.

use super::addresses::ok;
use std::time::{Duration, Instant};

fn numbered(n: usize) -> String {
    (0..n).map(|i| format!("line {i}\n")).collect()
}

fn timed(content: &str, script: &str) -> String {
    let start = Instant::now();
    let out = ok(content, script);
    let took = start.elapsed();
    assert!(
        took < Duration::from_secs(30),
        "{script:?} took {took:?}: quadratic again?"
    );
    out
}

#[test]
fn test_global_move_to_top_reverses_a_large_file() {
    let text = numbered(50_000);
    assert_eq!(timed(&text, "g/^/m0\n1p\n$p\nq!\n"), "line 49999\nline 0\n");
    // One command for `u`, and it puts every line back in order.
    assert_eq!(
        timed(&text, "g/^/m0\nu\n1p\n$p\n$=\nq!\n"),
        "line 0\nline 49999\n50000\n"
    );
}

#[test]
fn test_global_copy_to_top_of_a_large_file() {
    assert_eq!(
        timed(&numbered(20_000), "1,$g/^/t0\n$=\n1p\nq!\n"),
        "40000\nline 19999\n"
    );
}

#[test]
fn test_global_delete_over_a_large_file() {
    // Every line containing a 1: the global removes lines all the way down.
    let text = numbered(200_000);
    let kept = (0..200_000)
        .filter(|i| !i.to_string().contains('1'))
        .count();
    assert_eq!(timed(&text, "g/1/d\n$=\nq!\n"), format!("{kept}\n"));
}
