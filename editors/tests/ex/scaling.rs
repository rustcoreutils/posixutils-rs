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
//! Each case guards a quadratic trap: `:m`/`:t` undo copying every line
//! between source and destination (`g/^/m0` exhausts memory), and `:g`
//! renumbering every line it has still to visit after each edit
//! (`g/^/d`), and `s///g` searching a long line afresh for each match.  The bounds are generous -- an unoptimized build on a loaded
//! machine must pass -- and far below what a quadratic version takes at
//! these sizes.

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
        "{script:?} took {took:?}: quadratic?"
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

/// `s///g` over one long line with a match every other byte: each match
/// searched for is a search of what is left, not a copy of the line.
#[test]
fn test_substitute_all_on_a_long_line() {
    let line = "a ".repeat(500_000);
    let out = timed(&format!("{line}\n"), "s/a/b/g\ns/b/&/gp\nq!\n");
    assert_eq!(out, format!("{}\n", "b ".repeat(500_000)));
}
