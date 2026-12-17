//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Resource bounds: a count too large to carry out is an error, not an
//! abort or a hang, and a count's cost grows with the text it changes,
//! not with the count times the line.

use std::time::{Duration, Instant};
use vi_rs::Editor;

fn editor(text: &str) -> Editor {
    let mut e = Editor::new_headless();
    e.set_buffer_text(text);
    e
}

/// Run `keys`, which must take well under `limit` -- far less than a cost
/// of the count times the line would.
fn timed(e: &mut Editor, keys: &str, limit: Duration) {
    let start = Instant::now();
    e.execute_keys(keys);
    let took = start.elapsed();
    let shown: String = keys.chars().take(40).collect();
    assert!(took < limit, "{shown:?} took {took:?}");
}

#[test]
fn test_huge_count_insert_is_an_error() {
    let mut e = editor("Z\n");
    e.execute_keys("2000000000ifoo\x1b");
    assert!(e.is_error_message());
    assert_eq!(e.get_buffer_text(), "fooZ\n");
}

#[test]
fn test_huge_count_put_is_an_error() {
    let mut e = editor("abc\n");
    e.execute_keys("yy99999999p");
    assert!(e.is_error_message());
    assert_eq!(e.get_buffer_text(), "abc\n");

    let mut e = editor("abc\n");
    e.execute_keys("yl2000000000p");
    assert!(e.is_error_message());
    assert_eq!(e.get_buffer_text(), "abc\n");
}

#[test]
fn test_counted_char_commands_on_a_long_line() {
    const N: usize = 1_000_000;
    let long = format!("{}\n", "a".repeat(N));
    let limit = Duration::from_secs(5);

    let mut e = editor(&long);
    timed(&mut e, &format!("{N}x"), limit);
    assert_eq!(e.get_buffer_text(), "\n");

    let mut e = editor(&long);
    timed(&mut e, &format!("${}X", N - 1), limit);
    assert_eq!(e.get_buffer_text(), "a\n");

    let mut e = editor(&long);
    timed(&mut e, &format!("{N}~"), limit);
    assert_eq!(e.get_buffer_text(), format!("{}\n", "A".repeat(N)));

    let mut e = editor(&long);
    timed(&mut e, &format!("{N}rb"), limit);
    assert_eq!(e.get_buffer_text(), format!("{}\n", "b".repeat(N)));
}

/// A counted `)` costs no more than one look through the sentences.
#[test]
fn test_counted_sentence_motion_over_many_sentences() {
    const N: usize = 50_000;
    let text = "A b.  ".repeat(N) + "\n";
    let mut e = editor(&text);
    timed(&mut e, &format!("{})", N - 1), Duration::from_secs(5));
    assert_eq!(e.get_cursor().column, (N - 1) * 6);
}

/// `)` and `(` look only as far as the next boundary, not through the
/// whole buffer at each press.
#[test]
fn test_sentence_motion_in_a_large_buffer() {
    const N: usize = 1_000_000;
    let mut e = editor(&"A b.\n".repeat(N));
    timed(&mut e, &")".repeat(2_000), Duration::from_secs(10));
    assert_eq!(e.get_cursor().line, 2_001);
    timed(&mut e, &"(".repeat(1_000), Duration::from_secs(10));
    assert_eq!(e.get_cursor().line, 1_001);
}

/// A mark whose line is gone is known to be gone: using it costs nothing,
/// however large the buffer.
#[test]
fn test_a_deleted_lines_mark_is_found_gone_at_once() {
    let text = "x\n".repeat(1_000_000);
    let mut e = editor(&text);
    e.execute_keys("500000Gmadd");
    timed(&mut e, &"'a".repeat(2_000), Duration::from_secs(5));
    // Undo brings the line back, and its mark with it.
    e.execute_keys("u1G'a");
    assert_eq!(e.get_cursor().line, 500_000);
}

/// A motion costs the distance it moves, not the length of the line: deep
/// in a long line, keys that move a character or a word are instant.
#[test]
fn test_motions_deep_in_a_long_line_cost_the_distance() {
    let mut e = editor(&format!("{}\n", "ab ".repeat(700_000)));
    e.execute_keys("1000000l");
    let start = Instant::now();
    for _ in 0..200 {
        e.execute_keys("lhwbeWBEfaFa");
    }
    assert_eq!(e.get_cursor().column, 999_999);
    assert!(
        start.elapsed() < Duration::from_secs(2),
        "took {:?}",
        start.elapsed()
    );
}

/// A count of `J` joins in one pass: the time is the text, not the count
/// times the growing line.
#[test]
fn test_a_large_join_count_is_one_pass() {
    let mut e = editor(&"word\n".repeat(100_000));
    let start = Instant::now();
    e.execute_keys("100000J");
    assert_eq!(e.get_buffer_text().len(), 5 * 100_000);
    assert!(
        start.elapsed() < Duration::from_secs(2),
        "took {:?}",
        start.elapsed()
    );
}

/// Text typed or pasted into a long line costs the text, not the line for
/// every character: input does not lay the line out again each key.
#[test]
fn test_input_into_a_long_line_does_not_lay_it_out_each_key() {
    let mut e = editor(&format!("{}\n", "x".repeat(200_000)));
    let text = "y".repeat(20_000);
    let start = Instant::now();
    e.execute_keys(&format!("A{text}\x1b"));
    assert_eq!(e.get_buffer_text().len(), 220_001);
    assert!(
        start.elapsed() < Duration::from_secs(2),
        "took {:?}",
        start.elapsed()
    );
}
