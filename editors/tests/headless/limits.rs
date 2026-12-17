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

use vi_rs::Editor;

fn editor(text: &str) -> Editor {
    let mut e = Editor::new_headless();
    e.set_buffer_text(text);
    e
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
