//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// ctags Mega-Test
//
// Consolidates: ALL ctags tests
//

use plib::tmp::TempDir;
use std::fs;
use std::process::Command;

fn run_ctags(args: &[&str]) -> (String, String, bool) {
    let output = Command::new(env!("CARGO_BIN_EXE_ctags"))
        .args(args)
        .output()
        .expect("Failed to execute ctags");

    let stdout = String::from_utf8_lossy(&output.stdout).to_string();
    let stderr = String::from_utf8_lossy(&output.stderr).to_string();
    (stdout, stderr, output.status.success())
}

// ============================================================================
// Mega-test: ctags
// ============================================================================

#[test]
fn tools_ctags_mega() {
    // ========== BASIC CTAGS ==========
    {
        let temp_dir = TempDir::new().unwrap();
        let tags_file = temp_dir.path().join("tags");

        let (_, stderr, success) = run_ctags(&[
            "-f",
            tags_file.to_str().unwrap(),
            "tests/tools/cases/ctags_test.c",
        ]);

        assert!(success, "ctags failed: {}", stderr);
        assert!(tags_file.exists(), "tags file should be created");

        let tags_content = fs::read_to_string(&tags_file).unwrap();

        // Check for function tags
        assert!(
            tags_content.contains("foo\ttests/tools/cases/ctags_test.c"),
            "Should contain foo function tag"
        );
        assert!(
            tags_content.contains("bar\ttests/tools/cases/ctags_test.c"),
            "Should contain bar function tag"
        );

        // Check for macro tag
        assert!(
            tags_content.contains("MAX\ttests/tools/cases/ctags_test.c"),
            "Should contain MAX macro tag"
        );

        // Check for typedef tag
        assert!(
            tags_content.contains("myint\ttests/tools/cases/ctags_test.c"),
            "Should contain myint typedef tag"
        );

        // main should be prefixed with M<basename> (Mctags_test)
        assert!(
            tags_content.contains("Mctags_test\ttests/tools/cases/ctags_test.c"),
            "Should contain Mctags_test (main) tag"
        );
    }

    // ========== INDEX MODE ==========
    {
        let (stdout, stderr, success) = run_ctags(&["-x", "tests/tools/cases/ctags_test.c"]);

        assert!(success, "ctags -x failed: {}", stderr);

        // Check for function entries in index format
        assert!(stdout.contains("foo"), "Should contain foo in index output");
        assert!(stdout.contains("bar"), "Should contain bar in index output");
        assert!(stdout.contains("MAX"), "Should contain MAX in index output");
    }

    // ========== APPEND MODE ==========
    {
        let temp_dir = TempDir::new().unwrap();
        let tags_file = temp_dir.path().join("tags");

        // Create initial tags file with some content
        fs::write(&tags_file, "existing\tfile.c\t/^existing$/\n").unwrap();

        let (_, stderr, success) = run_ctags(&[
            "-a",
            "-f",
            tags_file.to_str().unwrap(),
            "tests/tools/cases/ctags_test.c",
        ]);

        assert!(success, "ctags -a failed: {}", stderr);

        let tags_content = fs::read_to_string(&tags_file).unwrap();

        // Should keep existing content
        assert!(
            tags_content.contains("existing\tfile.c"),
            "Should preserve existing tags"
        );

        // Should also have new tags
        assert!(
            tags_content.contains("foo\ttests/tools/cases/ctags_test.c"),
            "Should contain new foo tag"
        );
    }

    // ========== SORTED OUTPUT ==========
    {
        let temp_dir = TempDir::new().unwrap();
        let tags_file = temp_dir.path().join("tags");

        let (_, _, success) = run_ctags(&[
            "-f",
            tags_file.to_str().unwrap(),
            "tests/tools/cases/ctags_test.c",
        ]);

        assert!(success);

        let tags_content = fs::read_to_string(&tags_file).unwrap();
        let lines: Vec<&str> = tags_content.lines().collect();

        // Check that tags are sorted alphabetically
        let tag_names: Vec<&str> = lines
            .iter()
            .filter_map(|line| line.split('\t').next())
            .collect();

        let mut sorted_names = tag_names.clone();
        sorted_names.sort();

        assert_eq!(
            tag_names, sorted_names,
            "Tags should be sorted alphabetically"
        );
    }
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    plib::testing::assert_hyphen_option_argument("ctags", &["-f", "-zq", "--help"]);
}
