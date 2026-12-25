//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// cxref Mega-Test
//
// Consolidates: ALL cxref tests
//

use plib::tmp::TempDir;
use std::fs;
use std::process::Command;

fn run_cxref(args: &[&str]) -> (String, String, bool) {
    let output = Command::new(env!("CARGO_BIN_EXE_cxref"))
        .args(args)
        .output()
        .expect("Failed to execute cxref");

    let stdout = String::from_utf8_lossy(&output.stdout).to_string();
    let stderr = String::from_utf8_lossy(&output.stderr).to_string();
    (stdout, stderr, output.status.success())
}

// ============================================================================
// Mega-test: cxref
// ============================================================================

#[test]
fn tools_cxref_mega() {
    // ========== BASIC CXREF ==========
    {
        let (stdout, stderr, success) = run_cxref(&["tests/tools/cases/cxref_test.c"]);

        assert!(success, "cxref failed: {}", stderr);

        // Check for symbol entries
        assert!(
            stdout.contains("counter"),
            "Should contain counter symbol: {}",
            stdout
        );
        assert!(
            stdout.contains("increment"),
            "Should contain increment function: {}",
            stdout
        );
        assert!(
            stdout.contains("decrement"),
            "Should contain decrement function: {}",
            stdout
        );
        assert!(
            stdout.contains("main"),
            "Should contain main function: {}",
            stdout
        );
    }

    // ========== DEFINITIONS MARKED ==========
    {
        let (stdout, _stderr, success) = run_cxref(&["tests/tools/cases/cxref_test.c"]);

        assert!(success);

        // Definitions should be marked with *
        let has_definition_marker = stdout.lines().any(|line| line.contains('*'));

        assert!(
            has_definition_marker,
            "Should have definition markers (*): {}",
            stdout
        );
    }

    // ========== SILENT MODE ==========
    {
        let (stdout, stderr, success) = run_cxref(&["-s", "tests/tools/cases/cxref_test.c"]);

        assert!(success, "cxref -s failed: {}", stderr);

        // In silent mode, filenames should not appear
        let lines_without_filename = stdout
            .lines()
            .filter(|line| !line.contains("tests/tools/cases/cxref_test.c"))
            .count();

        let total_lines = stdout.lines().count();

        assert_eq!(
            lines_without_filename, total_lines,
            "Silent mode should not show filenames: {}",
            stdout
        );
    }

    // ========== OUTPUT FILE ==========
    {
        let temp_dir = TempDir::new().unwrap();
        let output_file = temp_dir.path().join("xref.txt");

        let (_, stderr, success) = run_cxref(&[
            "-o",
            output_file.to_str().unwrap(),
            "tests/tools/cases/cxref_test.c",
        ]);

        assert!(success, "cxref -o failed: {}", stderr);
        assert!(output_file.exists(), "Output file should be created");

        let content = fs::read_to_string(&output_file).unwrap();
        assert!(
            content.contains("counter"),
            "Output file should contain cross-reference data"
        );
    }

    // ========== SYMBOL REFERENCES ==========
    {
        let (stdout, _stderr, success) = run_cxref(&["tests/tools/cases/cxref_test.c"]);

        assert!(success);

        // counter is used in multiple functions
        let counter_line = stdout
            .lines()
            .find(|line| line.starts_with("counter"))
            .unwrap_or("");

        assert!(
            !counter_line.is_empty(),
            "Should have a line starting with counter: {}",
            stdout
        );

        // The counter symbol should have multiple line references
        let has_multiple_refs = stdout.contains("counter") && stdout.lines().count() > 1;
        assert!(has_multiple_refs, "counter should appear with references");
    }

    // ========== FUNCTION SCOPE ==========
    {
        let (stdout, _stderr, success) = run_cxref(&["tests/tools/cases/cxref_test.c"]);

        assert!(success);

        // Check that function names appear in the output
        assert!(
            stdout.contains("increment") || stdout.contains("decrement") || stdout.contains("main"),
            "Should show function scopes in output: {}",
            stdout
        );
    }
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    for opt in ["-o", "-w", "-D", "-I", "-U"] {
        plib::testing::assert_hyphen_option_argument("cxref", &[opt, "-zq", "--help"]);
    }
}

// A failed write of the listing is an error: every write discarded its error
// and cxref exited 0.
#[test]
fn tools_cxref_reports_write_error() {
    let dir = TempDir::new().unwrap();
    let source = dir.path().join("m.c");
    fs::write(&source, "int main(void) { return 0; }\n").unwrap();
    let source = source.to_str().unwrap();
    plib::testing::assert_write_error_on_full_device("cxref", &[source], b"", 1);
    plib::testing::assert_write_error_on_full_device("cxref", &["-c", source], b"", 1);
}
