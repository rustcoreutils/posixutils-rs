//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

#[cfg(unix)]
mod links;

use plib::testing::{run_test, run_test_with_checker, TestPlan};
use std::{
    fs::{self, remove_file, File},
    io::{Read, Write},
    path::PathBuf,
};

fn compress_test(args: &[&str], expected_output: &str, expected_error: &str) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::from(expected_output),
        expected_err: String::from(expected_error),
        expected_exit_code: 0,
    });
}

fn compress_test_with_exit(args: &[&str], expected_exit: i32) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: expected_exit,
    });
}

fn compress_stdin_test(stdin_data: &str) -> Vec<u8> {
    let str_args: Vec<String> = vec![String::from("-c")];
    let mut result = Vec::new();

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::from(stdin_data),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            result = output.stdout.clone();
            assert!(!output.stdout.is_empty(), "compress should produce output");
            // Check magic header
            assert!(
                output.stdout.len() >= 2,
                "compress output too short for magic header"
            );
            assert_eq!(output.stdout[0], 0x1F, "Wrong magic byte 0");
            assert_eq!(output.stdout[1], 0x9D, "Wrong magic byte 1");
        },
    );

    result
}

fn compress_stdin_gzip_test(stdin_data: &str) -> Vec<u8> {
    let str_args: Vec<String> = vec![String::from("-c"), String::from("-g")];
    let mut result = Vec::new();

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::from(stdin_data),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            result = output.stdout.clone();
            assert!(
                !output.stdout.is_empty(),
                "compress -g should produce output"
            );
            assert!(
                output.stdout.len() >= 2,
                "compress -g output too short for magic header"
            );
            // Check gzip magic header
            assert_eq!(output.stdout[0], 0x1F, "Wrong gzip magic byte 0");
            assert_eq!(output.stdout[1], 0x8B, "Wrong gzip magic byte 1");
        },
    );

    result
}

fn get_test_dir() -> PathBuf {
    PathBuf::from(std::env::var("CARGO_MANIFEST_DIR").unwrap())
        .join("tests")
        .join("compress")
}

fn cleanup_file(path: &PathBuf) {
    if path.exists() {
        let _ = remove_file(path);
    }
}

// =============================================================================
// Basic LZW functionality tests
// =============================================================================

#[test]
fn test_compress_magic_header() {
    const MAGIC_HEADER: [u8; 2] = [0x1F, 0x9D];

    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("magic_header_test_file.txt");
    let compressed_file = test_dir.join("magic_header_test_file.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    compress_test(&[test_file.to_str().unwrap()], "", "");

    let mut file = File::open(&compressed_file).unwrap();
    let mut buffer = vec![0; MAGIC_HEADER.len()];
    file.read_exact(&mut buffer).unwrap();

    assert_eq!(buffer, MAGIC_HEADER);

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_roundtrip() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("roundtrip_test.txt");
    let compressed_file = test_dir.join("roundtrip_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    compress_test(&[test_file.to_str().unwrap()], "", "");

    // File should be replaced by .Z version
    assert!(!test_file.exists(), "Original file should be deleted");
    assert!(compressed_file.exists(), "Compressed file should exist");

    // Decompress with -c -d to stdout
    let str_args: Vec<String> = vec![
        String::from("-c"),
        String::from("-d"),
        compressed_file.to_str().unwrap().to_string(),
    ];

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

// =============================================================================
// Gzip/DEFLATE tests
// =============================================================================

#[test]
fn test_compress_gzip_magic_header() {
    const GZIP_MAGIC: [u8; 2] = [0x1F, 0x8B];

    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("gzip_magic_test.txt");
    let compressed_file = test_dir.join("gzip_magic_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    compress_test(&["-g", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed .gz file should exist");

    let mut file = File::open(&compressed_file).unwrap();
    let mut buffer = vec![0; GZIP_MAGIC.len()];
    file.read_exact(&mut buffer).unwrap();

    assert_eq!(buffer, GZIP_MAGIC);

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_gzip_roundtrip() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("gzip_roundtrip_test.txt");
    let compressed_file = test_dir.join("gzip_roundtrip_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with gzip
    compress_test(&["-g", test_file.to_str().unwrap()], "", "");

    assert!(!test_file.exists(), "Original file should be deleted");
    assert!(compressed_file.exists(), "Compressed .gz file should exist");

    // Decompress with -c -d
    let str_args: Vec<String> = vec![
        String::from("-c"),
        String::from("-d"),
        compressed_file.to_str().unwrap().to_string(),
    ];

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_m_deflate() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("m_deflate_test.txt");
    let compressed_file = test_dir.join("m_deflate_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    // Use -m deflate
    compress_test(&["-m", "deflate", test_file.to_str().unwrap()], "", "");

    assert!(
        compressed_file.exists(),
        "-m deflate should create .gz file"
    );

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_m_gzip() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("m_gzip_test.txt");
    let compressed_file = test_dir.join("m_gzip_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    // Use -m gzip
    compress_test(&["-m", "gzip", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "-m gzip should create .gz file");

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_m_lzw() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("m_lzw_test.txt");
    let compressed_file = test_dir.join("m_lzw_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    // Explicit -m lzw
    compress_test(&["-m", "lzw", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "-m lzw should create .Z file");

    cleanup_file(&compressed_file);
}

// =============================================================================
// -d decompress option tests
// =============================================================================

#[test]
fn test_compress_d_option() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("d_option_test.txt");
    let compressed_file = test_dir.join("d_option_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress
    compress_test(&[test_file.to_str().unwrap()], "", "");
    assert!(compressed_file.exists());

    // Decompress using -d -f (file replacement)
    compress_test(&["-d", "-f", compressed_file.to_str().unwrap()], "", "");

    assert!(test_file.exists(), "Decompressed file should exist");
    assert!(!compressed_file.exists(), ".Z file should be removed");

    let mut decompressed_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut decompressed_content)
        .unwrap();

    assert_eq!(original_content, decompressed_content);

    cleanup_file(&test_file);
}

#[test]
fn test_decompress_finds_z_file() {
    // Test that decompress finds .Z file when given filename without .Z
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("find_z_test.txt");
    let compressed_file = test_dir.join("find_z_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    compress_test(&[test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed file should exist");

    // Decompress with filename without .Z - should find the .Z file
    compress_test(&["-d", "-f", test_file.to_str().unwrap()], "", "");

    assert!(test_file.exists(), "Decompressed file should exist");
    assert!(
        !compressed_file.exists(),
        "Compressed file should be removed"
    );

    cleanup_file(&test_file);
}

#[test]
fn test_decompress_finds_gz_file() {
    // Test that decompress finds .gz file when given filename without .gz
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("find_gz_test.txt");
    let compressed_file = test_dir.join("find_gz_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    // Compress with gzip
    compress_test(&["-g", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed .gz file should exist");

    // Decompress with filename without .gz - should find the .gz file
    compress_test(&["-d", "-f", test_file.to_str().unwrap()], "", "");

    assert!(test_file.exists(), "Decompressed file should exist");
    assert!(
        !compressed_file.exists(),
        "Compressed .gz file should be removed"
    );

    cleanup_file(&test_file);
}

// =============================================================================
// stdin/stdout tests
// =============================================================================

#[test]
fn test_compress_stdin_produces_output() {
    let compressed = compress_stdin_test("Hello World! This is a test of stdin compression.\n");
    assert!(
        compressed.len() >= 3,
        "Compressed output should have header"
    );
    assert_eq!(compressed[0], 0x1F);
    assert_eq!(compressed[1], 0x9D);
}

#[test]
fn test_compress_stdin_small_data() {
    // Even small data that expands should produce output when using stdin
    let compressed = compress_stdin_test("ab");
    assert!(
        !compressed.is_empty(),
        "Should produce output even for small data"
    );
}

#[test]
fn test_compress_gzip_stdin() {
    let compressed = compress_stdin_gzip_test("Hello World! This is a test of gzip compression.\n");
    assert!(compressed.len() >= 10, "Gzip output should have header");
    assert_eq!(compressed[0], 0x1F);
    assert_eq!(compressed[1], 0x8B);
}

#[test]
fn test_compress_stdout_flag() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");

    let str_args: Vec<String> = vec![
        String::from("-c"),
        source_file.to_str().unwrap().to_string(),
    ];

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args.clone(),
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            assert!(
                !output.stdout.is_empty(),
                "compress -c should produce output"
            );
        },
    );
}

// =============================================================================
// -b bits/level option tests
// =============================================================================

#[test]
fn test_compress_bits_9() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("bits9_test.txt");
    let compressed_file = test_dir.join("bits9_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    compress_test(&["-b", "9", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed file should exist");

    // Verify header has correct bits value
    let mut file = File::open(&compressed_file).unwrap();
    let mut header = [0u8; 3];
    file.read_exact(&mut header).unwrap();
    assert_eq!(header[0], 0x1F);
    assert_eq!(header[1], 0x9D);
    // bits are stored in lower 5 bits of byte 2
    let stored_bits = header[2] & 0x1F;
    assert_eq!(stored_bits, 9);

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_bits_14() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("bits14_test.txt");
    let compressed_file = test_dir.join("bits14_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    compress_test(&["-b", "14", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed file should exist");

    let mut file = File::open(&compressed_file).unwrap();
    let mut header = [0u8; 3];
    file.read_exact(&mut header).unwrap();
    let stored_bits = header[2] & 0x1F;
    assert_eq!(stored_bits, 14);

    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_gzip_level() {
    // Test -b with gzip (compression level)
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("gzip_level_test.txt");
    let compressed_file = test_dir.join("gzip_level_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    // Use -g with -b 9 (maximum compression)
    compress_test(&["-g", "-b", "9", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed .gz file should exist");

    cleanup_file(&compressed_file);
}

// =============================================================================
// Force mode tests
// =============================================================================

#[test]
fn test_compress_force_small_file() {
    let test_dir = get_test_dir();
    let test_file = test_dir.join("force_small_test.txt");
    let compressed_file = test_dir.join("force_small_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    // Create a very small file that would expand
    fs::write(&test_file, "ab").unwrap();

    // Without -f, should exit with code 2 (would expand)
    compress_test_with_exit(&[test_file.to_str().unwrap()], 2);

    // Original file should still exist
    assert!(test_file.exists(), "Original file should remain");
    assert!(!compressed_file.exists(), "No .Z file should be created");

    // With -f, should compress anyway
    compress_test(&["-f", test_file.to_str().unwrap()], "", "");
    assert!(
        compressed_file.exists(),
        "Compressed file should exist with -f"
    );

    cleanup_file(&compressed_file);
}

// =============================================================================
// Algorithm auto-detection tests
// =============================================================================

#[test]
fn test_auto_detect_lzw() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("auto_lzw_test.txt");
    let compressed_file = test_dir.join("auto_lzw_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with LZW
    compress_test(&[test_file.to_str().unwrap()], "", "");

    // Decompress - should auto-detect LZW from magic bytes
    let str_args: Vec<String> = vec![
        String::from("-c"),
        String::from("-d"),
        compressed_file.to_str().unwrap().to_string(),
    ];

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

#[test]
fn test_auto_detect_gzip() {
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("auto_gzip_test.txt");
    let compressed_file = test_dir.join("auto_gzip_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with gzip
    compress_test(&["-g", test_file.to_str().unwrap()], "", "");

    // Decompress - should auto-detect gzip from magic bytes
    let str_args: Vec<String> = vec![
        String::from("-c"),
        String::from("-d"),
        compressed_file.to_str().unwrap().to_string(),
    ];

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: str_args,
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

// =============================================================================
// Error handling tests
// =============================================================================

#[test]
fn test_compress_missing_file() {
    let str_args: Vec<String> = vec![String::from("/nonexistent/file/path.txt")];

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        |_plan, output| {
            // Should have error output
            assert!(!output.stderr.is_empty(), "Should have error message");
            assert!(output.stdout.is_empty(), "Should have no stdout");
        },
    );
}

#[test]
fn test_decompress_missing_file() {
    let str_args: Vec<String> = vec![String::from("-d"), String::from("/nonexistent/file/path.Z")];

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        |_plan, output| {
            // Should have error output
            assert!(!output.stderr.is_empty(), "Should have error message");
            assert!(output.stdout.is_empty(), "Should have no stdout");
        },
    );
}

#[test]
fn test_invalid_algorithm() {
    let str_args: Vec<String> = vec![
        String::from("-m"),
        String::from("invalid_algo"),
        String::from("/dev/null"),
    ];

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        |_plan, output| {
            assert!(
                !output.stderr.is_empty(),
                "Should have error for invalid algorithm"
            );
        },
    );
}

// =============================================================================
// Warning tests
// =============================================================================

#[test]
fn test_warn_z_suffix_on_compress() {
    let test_dir = get_test_dir();
    let test_file = test_dir.join("already_compressed.Z");
    let double_compressed = test_dir.join("already_compressed.Z.Z");

    cleanup_file(&test_file);
    cleanup_file(&double_compressed);

    // Create a fake .Z file
    fs::write(&test_file, "test data").unwrap();

    let str_args: Vec<String> = vec![String::from("-f"), test_file.to_str().unwrap().to_string()];

    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            // Should warn about .Z suffix
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(
                stderr.contains("already has") && stderr.contains("suffix"),
                "Should warn about existing .Z suffix: {}",
                stderr
            );
        },
    );

    cleanup_file(&test_file);
    cleanup_file(&double_compressed);
}

// =============================================================================
// Symlink invocation tests (zcat, uncompress)
// =============================================================================

/// `zcat` and `uncompress` are argv[0] aliases of `compress`, symlinked
/// only on Unix by `xform/build.rs`.
#[cfg(unix)]
#[test]
fn test_zcat_lzw() {
    // Test zcat symlink with LZW (.Z) format
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("zcat_lzw_test.txt");
    let compressed_file = test_dir.join("zcat_lzw_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with LZW (default)
    compress_test(&[test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed .Z file should exist");

    // Use zcat to decompress to stdout
    run_test(TestPlan {
        cmd: String::from("zcat"),
        args: vec![compressed_file.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

/// `zcat` and `uncompress` are argv[0] aliases of `compress`, symlinked
/// only on Unix by `xform/build.rs`.
#[cfg(unix)]
#[test]
fn test_zcat_gzip() {
    // Test zcat symlink with gzip (.gz) format
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("zcat_gzip_test.txt");
    let compressed_file = test_dir.join("zcat_gzip_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with gzip
    compress_test(&["-g", test_file.to_str().unwrap()], "", "");

    assert!(compressed_file.exists(), "Compressed .gz file should exist");

    // Use zcat to decompress to stdout
    run_test(TestPlan {
        cmd: String::from("zcat"),
        args: vec![compressed_file.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

/// `zcat` and `uncompress` are argv[0] aliases of `compress`, symlinked
/// only on Unix by `xform/build.rs`.
#[cfg(unix)]
#[test]
fn test_uncompress_lzw() {
    // Test uncompress symlink with LZW (.Z) format - in-place decompression
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("uncompress_lzw_test.txt");
    let compressed_file = test_dir.join("uncompress_lzw_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with LZW (default)
    compress_test(&[test_file.to_str().unwrap()], "", "");

    assert!(!test_file.exists(), "Original file should be deleted");
    assert!(compressed_file.exists(), "Compressed .Z file should exist");

    // Use uncompress to decompress in-place
    run_test(TestPlan {
        cmd: String::from("uncompress"),
        args: vec![compressed_file.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    // Verify original file is restored
    assert!(test_file.exists(), "Decompressed file should exist");
    assert!(
        !compressed_file.exists(),
        "Compressed file should be removed"
    );

    let mut decompressed_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut decompressed_content)
        .unwrap();

    assert_eq!(original_content, decompressed_content);

    cleanup_file(&test_file);
}

/// `zcat` and `uncompress` are argv[0] aliases of `compress`, symlinked
/// only on Unix by `xform/build.rs`.
#[cfg(unix)]
#[test]
fn test_uncompress_gzip() {
    // Test uncompress symlink with gzip (.gz) format - in-place decompression
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("uncompress_gzip_test.txt");
    let compressed_file = test_dir.join("uncompress_gzip_test.txt.gz");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(&source_file, &test_file).unwrap();

    let mut original_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();

    // Compress with gzip
    compress_test(&["-g", test_file.to_str().unwrap()], "", "");

    assert!(!test_file.exists(), "Original file should be deleted");
    assert!(compressed_file.exists(), "Compressed .gz file should exist");

    // Use uncompress to decompress in-place
    run_test(TestPlan {
        cmd: String::from("uncompress"),
        args: vec![compressed_file.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    // Verify original file is restored
    assert!(test_file.exists(), "Decompressed file should exist");
    assert!(
        !compressed_file.exists(),
        "Compressed file should be removed"
    );

    let mut decompressed_content = String::new();
    File::open(&test_file)
        .unwrap()
        .read_to_string(&mut decompressed_content)
        .unwrap();

    assert_eq!(original_content, decompressed_content);

    cleanup_file(&test_file);
}

// =============================================================================
// Binary data tests - regression tests for panics and corruption on binary input
// =============================================================================

/// Generate deterministic pseudo-random binary data using a simple LCG
fn generate_binary_data(size: usize) -> Vec<u8> {
    let mut data = Vec::with_capacity(size);
    let mut state: u32 = 0xDEAD_BEEF;
    for _ in 0..size {
        state = state.wrapping_mul(1103515245).wrapping_add(12345);
        data.push((state >> 16) as u8);
    }
    data
}

/// The command that decompresses a `.Z` file in place: `uncompress` on Unix,
/// and `compress -d` on Windows, where `xform/build.rs` creates no argv[0]
/// aliases.
fn decompress_command() -> (String, Vec<String>) {
    if cfg!(unix) {
        (String::from("uncompress"), vec![])
    } else {
        (String::from("compress"), vec![String::from("-d")])
    }
}

/// Helper: compress binary data via file, decompress, and verify roundtrip
fn binary_roundtrip_test(data: &[u8], label: &str) {
    let test_dir = get_test_dir();
    let test_file = test_dir.join(format!("binary_{label}.dat"));
    let compressed_file = test_dir.join(format!("binary_{label}.dat.Z"));

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    // Write binary data
    {
        let mut f = File::create(&test_file).unwrap();
        f.write_all(data).unwrap();
    }

    // Compress with -f (binary data may expand)
    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec!["-f".to_string(), test_file.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    assert!(
        compressed_file.exists(),
        "{label}: compressed file should exist"
    );
    assert!(
        !test_file.exists(),
        "{label}: original file should be removed"
    );

    // Decompress
    let (cmd, mut args) = decompress_command();
    args.push(compressed_file.to_str().unwrap().to_string());
    run_test(TestPlan {
        cmd,
        args,
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    assert!(
        test_file.exists(),
        "{label}: decompressed file should exist"
    );

    // Verify content matches
    let mut restored = Vec::new();
    File::open(&test_file)
        .unwrap()
        .read_to_end(&mut restored)
        .unwrap();
    assert_eq!(
        data,
        restored.as_slice(),
        "{label}: roundtrip data mismatch"
    );

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_binary_small() {
    // 256 bytes - all byte values, no bit-width transition
    let data: Vec<u8> = (0..=255).collect();
    binary_roundtrip_test(&data, "small_256");
}

#[test]
fn test_compress_binary_1kb() {
    // 1KB - triggers 9->10 bit transition
    let data = generate_binary_data(1024);
    binary_roundtrip_test(&data, "1kb");
}

#[test]
fn test_compress_binary_64kb() {
    // 64KB - triggers multiple bit-width transitions
    let data = generate_binary_data(65536);
    binary_roundtrip_test(&data, "64kb");
}

#[test]
fn test_compress_binary_1mb() {
    // 1MB - the original bug report size, triggers CLEAR codes
    let data = generate_binary_data(1_048_576);
    binary_roundtrip_test(&data, "1mb");
}

#[test]
fn test_compress_binary_all_zeros() {
    // Highly compressible binary data
    let data = vec![0u8; 100_000];
    binary_roundtrip_test(&data, "zeros");
}

#[test]
fn test_compress_binary_all_ff() {
    // All 0xFF bytes
    let data = vec![0xFFu8; 100_000];
    binary_roundtrip_test(&data, "all_ff");
}

#[test]
fn test_compress_binary_repeating_pattern() {
    // Repeating 256-byte pattern (compresses well, exercises dictionary)
    let pattern: Vec<u8> = (0..=255).collect();
    let data: Vec<u8> = pattern.iter().cycle().take(100_000).copied().collect();
    binary_roundtrip_test(&data, "repeating");
}

// =============================================================================
// POSIX audit regression tests (see the xform/ audit in git history)
// =============================================================================

#[test]
fn test_overwrite_nonterminal_no_force_diagnoses(/* #C1 */) {
    // When stdout output already exists, -f is absent, and stdin is NOT a
    // terminal (the test harness pipes stdin), compress must NOT prompt
    // (which would consume the input stream). It must emit a diagnostic and
    // exit non-zero, leaving the existing output untouched.
    let test_dir = get_test_dir();
    let test_file = test_dir.join("c1_src.txt");
    let compressed_file = test_dir.join("c1_src.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    fs::copy(test_dir.join("lorem_ipsum.txt"), &test_file).unwrap();
    // Pre-create the output file with sentinel content.
    fs::write(&compressed_file, b"SENTINEL").unwrap();

    let str_args: Vec<String> = vec![test_file.to_str().unwrap().to_string()];
    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        |_plan, output| {
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(
                stderr.contains("already exists") && stderr.contains("not overwritten"),
                "expected non-terminal overwrite diagnostic, got: {}",
                stderr
            );
        },
    );

    // Existing output must be untouched (not overwritten by compressed data).
    let after = fs::read(&compressed_file).unwrap();
    assert_eq!(
        after, b"SENTINEL",
        "existing output must not be overwritten"
    );
    // Input must still exist (not removed).
    assert!(test_file.exists(), "input must be preserved on refusal");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);
}

#[test]
fn test_compress_c_on_hardlinked_file(/* #C2 */) {
    // `compress -c` never removes its input, so a multiply-hard-linked input
    // must not be rejected by the hard-link guard; it must produce output.
    let test_dir = get_test_dir();
    let test_file = test_dir.join("c2_src.txt");
    let link_file = test_dir.join("c2_link.txt");

    cleanup_file(&test_file);
    cleanup_file(&link_file);

    fs::copy(test_dir.join("lorem_ipsum.txt"), &test_file).unwrap();
    fs::hard_link(&test_file, &link_file).unwrap();

    let str_args: Vec<String> = vec![String::from("-c"), test_file.to_str().unwrap().to_string()];
    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            assert!(
                output.stdout.len() >= 2 && output.stdout[0] == 0x1F && output.stdout[1] == 0x9D,
                "compress -c on a hard-linked file should emit compressed output"
            );
        },
    );

    // Both links must still exist (nothing removed under -c).
    assert!(test_file.exists() && link_file.exists());

    cleanup_file(&test_file);
    cleanup_file(&link_file);
}

#[test]
fn test_decompress_suffixless_no_data_loss(/* #C3 */) {
    // Decompressing a suffix-less existing file must not write-then-delete the
    // same path (data loss). The tool must refuse and preserve the input.
    let test_dir = get_test_dir();
    let src = test_dir.join("c3_src.txt");
    let dotz = test_dir.join("c3_src.txt.Z");
    let nosuffix = test_dir.join("c3_nosuffix");

    cleanup_file(&src);
    cleanup_file(&dotz);
    cleanup_file(&nosuffix);

    // Produce valid LZW-compressed bytes, then store them under a name with
    // no known suffix.
    fs::copy(test_dir.join("lorem_ipsum.txt"), &src).unwrap();
    compress_test(&[src.to_str().unwrap()], "", "");
    let compressed = fs::read(&dotz).unwrap();
    fs::write(&nosuffix, &compressed).unwrap();

    let str_args: Vec<String> = vec![String::from("-d"), nosuffix.to_str().unwrap().to_string()];
    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: str_args,
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 1,
        },
        |_plan, output| {
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(
                stderr.contains("unknown suffix"),
                "expected suffix-less refusal, got: {}",
                stderr
            );
        },
    );

    // The input must be intact (its compressed bytes preserved, not destroyed).
    assert!(nosuffix.exists(), "suffix-less input must be preserved");
    assert_eq!(
        fs::read(&nosuffix).unwrap(),
        compressed,
        "suffix-less input content must be unchanged"
    );

    cleanup_file(&dotz);
    cleanup_file(&nosuffix);
}

#[test]
fn test_compress_bits_16_accepted_and_roundtrips(/* #C4 */) {
    // -b 15/16 were previously rejected despite the default emitting 16-bit
    // codes; the LZW range now accepts 9-16.
    let test_dir = get_test_dir();
    let source_file = test_dir.join("lorem_ipsum.txt");
    let test_file = test_dir.join("bits16_test.txt");
    let compressed_file = test_dir.join("bits16_test.txt.Z");

    cleanup_file(&test_file);
    cleanup_file(&compressed_file);

    let mut original_content = String::new();
    File::open(&source_file)
        .unwrap()
        .read_to_string(&mut original_content)
        .unwrap();
    fs::copy(&source_file, &test_file).unwrap();

    compress_test(&["-b", "16", test_file.to_str().unwrap()], "", "");
    assert!(compressed_file.exists(), "Compressed file should exist");

    let mut file = File::open(&compressed_file).unwrap();
    let mut header = [0u8; 3];
    file.read_exact(&mut header).unwrap();
    assert_eq!(header[2] & 0x1F, 16, "header should record 16-bit codes");

    // Roundtrip back to stdout.
    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec![
            String::from("-c"),
            String::from("-d"),
            compressed_file.to_str().unwrap().to_string(),
        ],
        stdin_data: String::new(),
        expected_out: original_content,
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    cleanup_file(&compressed_file);
}

// =============================================================================
// -v verbose output, and metadata preservation
// =============================================================================

/// Create a scratch file inside a caller-owned temp directory.
///
/// Deliberately *not* under `tests/compress/`: a failing assertion panics
/// before any cleanup runs, and a scratch file left in the source tree is both
/// repo trash and a hazard for the next `git add`. The `TempDir` the caller
/// holds removes everything on unwind.
fn scratch_file(dir: &plib::tmp::TempDir, name: &str, contents: &[u8]) -> PathBuf {
    let path = dir.path().join(name);
    let mut f = File::create(&path).unwrap();
    f.write_all(contents).unwrap();
    path
}

/// `-v` reports the compression achieved on stderr. The audit had no test for
/// the *content* of that message, only that the flag was accepted.
#[test]
fn test_compress_verbose_reports_compression_percentage() {
    // Highly compressible, so the percentage is comfortably positive.
    let td = plib::tmp::tempdir().unwrap();
    let source = scratch_file(&td, "verbose.txt", &b"aaaaaaaaaaaaaaaa\n".repeat(200));
    let compressed = source.with_extension("txt.Z");

    let mut reported = String::new();
    run_test_with_checker(
        TestPlan {
            cmd: String::from("compress"),
            args: vec![String::from("-v"), source.to_str().unwrap().to_string()],
            stdin_data: String::new(),
            expected_out: String::new(),
            expected_err: String::new(),
            expected_exit_code: 0,
        },
        |_plan, output| {
            reported = String::from_utf8_lossy(&output.stderr).to_string();
        },
    );

    assert!(
        reported.contains("Compression:"),
        "-v must report the compression ratio, got {reported:?}"
    );
    assert!(
        reported.contains(source.to_str().unwrap()),
        "-v must name the file, got {reported:?}"
    );

    // The percentage must be a real number, and positive for this input.
    let pct: f64 = reported
        .rsplit(' ')
        .next()
        .unwrap()
        .trim()
        .trim_end_matches('%')
        .parse()
        .unwrap_or_else(|_| panic!("could not parse a percentage out of {reported:?}"));
    assert!(
        pct > 50.0,
        "200 copies of one line should compress well past 50%, got {pct}"
    );

    // The reported ratio must describe work actually done.
    assert!(
        compressed.exists(),
        "compress did not produce {compressed:?}"
    );
    assert!(!source.exists(), "compress must remove the original");
}

/// Without `-v` nothing is written to stderr — the counterpart assertion, so
/// the test above cannot pass just because some other message happens to match.
#[test]
fn test_compress_without_verbose_is_silent() {
    let td = plib::tmp::tempdir().unwrap();
    let source = scratch_file(&td, "quiet.txt", &b"aaaaaaaaaaaaaaaa\n".repeat(200));
    let compressed = source.with_extension("txt.Z");

    // run_test asserts stderr is empty.
    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec![source.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    // Silence must mean "did the work quietly", not "did nothing".
    assert!(
        compressed.exists(),
        "compress did not produce {compressed:?}"
    );
}

/// The compressed file keeps the original's permission bits and modification
/// time (`FileMetadata::apply_to`). Ownership is best-effort and only testable
/// as root, so it is not asserted here.
#[cfg(unix)]
#[test]
fn test_compress_preserves_mode_and_mtime() {
    use std::os::unix::fs::PermissionsExt;

    let td = plib::tmp::tempdir().unwrap();
    let source = scratch_file(
        &td,
        "preserve.txt",
        &b"some content to compress\n".repeat(50),
    );
    let compressed = source.with_extension("txt.Z");

    // A distinctive mode that will not arise by accident from the umask.
    fs::set_permissions(&source, fs::Permissions::from_mode(0o640)).unwrap();
    let before = fs::metadata(&source).unwrap();
    let want_mtime = before.modified().unwrap();

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec![source.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    let after = fs::metadata(&compressed).unwrap();
    assert_eq!(
        after.permissions().mode() & 0o777,
        0o640,
        "compress must carry the source's permission bits onto the .Z file"
    );
    assert_eq!(
        after.modified().unwrap(),
        want_mtime,
        "compress must carry the source's mtime onto the .Z file"
    );
}

/// A timestamp older than the epoch survives the round trip. `duration_since`
/// reports pre-1970 times as an error carrying the distance *before* the epoch,
/// which must be turned into a negative `tv_sec` rather than collapsed onto
/// 1970-01-01.
#[cfg(unix)]
#[test]
fn test_compress_preserves_pre_epoch_mtime() {
    let td = plib::tmp::tempdir().unwrap();
    let source = scratch_file(&td, "old.txt", &b"ancient content\n".repeat(50));
    let compressed = source.with_extension("txt.Z");

    // 1960-01-01T00:00:00.25Z: negative seconds plus a sub-second part, so the
    // borrow into tv_nsec is exercised as well.
    let times = [
        libc::timespec {
            tv_sec: -315_619_200,
            tv_nsec: 250_000_000,
        },
        libc::timespec {
            tv_sec: -315_619_200,
            tv_nsec: 250_000_000,
        },
    ];
    use std::os::unix::ffi::OsStrExt;
    let c_path = std::ffi::CString::new(source.as_os_str().as_bytes()).unwrap();
    let rc = unsafe { libc::utimensat(libc::AT_FDCWD, c_path.as_ptr(), times.as_ptr(), 0) };
    assert_eq!(rc, 0, "test setup: {}", std::io::Error::last_os_error());

    let want_mtime = fs::metadata(&source).unwrap().modified().unwrap();
    assert!(
        want_mtime < std::time::UNIX_EPOCH,
        "test setup: the filesystem did not keep a pre-epoch mtime"
    );

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec![source.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    assert_eq!(
        fs::metadata(&compressed).unwrap().modified().unwrap(),
        want_mtime,
        "a pre-epoch mtime must be preserved, not collapsed to the epoch"
    );
}

/// Decompression restores the same metadata onto the recovered file.
#[cfg(unix)]
#[test]
fn test_uncompress_preserves_mode_and_mtime() {
    use std::os::unix::fs::PermissionsExt;

    let td = plib::tmp::tempdir().unwrap();
    let source = scratch_file(&td, "restore.txt", &b"round trip content\n".repeat(50));
    let compressed = source.with_extension("txt.Z");

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec![source.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    fs::set_permissions(&compressed, fs::Permissions::from_mode(0o604)).unwrap();
    let want_mtime = fs::metadata(&compressed).unwrap().modified().unwrap();

    run_test(TestPlan {
        cmd: String::from("compress"),
        args: vec![String::from("-d"), compressed.to_str().unwrap().to_string()],
        stdin_data: String::new(),
        expected_out: String::new(),
        expected_err: String::new(),
        expected_exit_code: 0,
    });

    let after = fs::metadata(&source).unwrap();
    assert_eq!(after.permissions().mode() & 0o777, 0o604);
    assert_eq!(after.modified().unwrap(), want_mtime);
}

/// The input's times survive a umask that leaves the output without owner
/// write. Setting them needs only ownership, but a version that reopened
/// the finished output for writing to set them was refused on a 0400 file,
/// and the times were silently lost. The umask is set in a shell, not in
/// this process, so no other test sees it.
#[cfg(unix)]
#[test]
fn test_times_preserved_under_a_umask_without_owner_write() {
    use std::time::{Duration, UNIX_EPOCH};

    let dir = get_test_dir();
    let source = dir.join("umask_times.txt");
    let compressed = dir.join("umask_times.txt.Z");
    cleanup_file(&source);
    cleanup_file(&compressed);

    // 2001-01-01T00:00:00Z: unmistakably not "now".
    let past = UNIX_EPOCH + Duration::from_secs(978_307_200);
    let set_past = |path: &PathBuf| {
        File::options()
            .write(true)
            .open(path)
            .unwrap()
            .set_times(fs::FileTimes::new().set_accessed(past).set_modified(past))
            .unwrap();
    };
    let compress_under_umask = |args: &[&std::ffi::OsStr]| {
        std::process::Command::new("sh")
            .arg("-c")
            .arg("umask 0277; exec \"$@\"")
            .arg("sh")
            .arg(plib::testing::get_binary_path("compress"))
            .args(args)
            .status()
            .unwrap()
    };

    fs::write(&source, b"umask times\n".repeat(200)).unwrap();
    set_past(&source);
    let compressed_status = compress_under_umask(&["-f".as_ref(), source.as_os_str()]);
    let compressed_mtime = fs::metadata(&compressed).and_then(|m| m.modified());

    set_past(&compressed);
    let restored_status = compress_under_umask(&["-d".as_ref(), compressed.as_os_str()]);
    let restored_mtime = fs::metadata(&source).and_then(|m| m.modified());

    cleanup_file(&source);
    cleanup_file(&compressed);
    assert!(compressed_status.success(), "compress: {compressed_status}");
    assert_eq!(compressed_mtime.unwrap(), past, "compress lost the mtime");
    assert!(restored_status.success(), "compress -d: {restored_status}");
    assert_eq!(restored_mtime.unwrap(), past, "compress -d lost the mtime");
}

/// A read-only input is compressed and removed, as any other is. On
/// Windows the read-only attribute travels to the output with the rest of
/// the metadata, and a Rust standard library before 1.86 would not delete
/// a read-only file there: removing the input failed, the back-out could
/// not remove the equally read-only output either, and both were left
/// behind with a non-zero status.
#[test]
fn test_compress_read_only_input() {
    let dir = get_test_dir();
    let source = dir.join("read_only_input.txt");
    let compressed = dir.join("read_only_input.txt.Z");
    let set_read_only = |path: &PathBuf, read_only: bool| {
        if let Ok(meta) = fs::metadata(path) {
            let mut perm = meta.permissions();
            perm.set_readonly(read_only);
            fs::set_permissions(path, perm).unwrap();
        }
    };
    for path in [&source, &compressed] {
        set_read_only(path, false);
        cleanup_file(path);
    }

    fs::write(&source, b"read only input\n".repeat(200)).unwrap();
    set_read_only(&source, true);

    let output =
        plib::testing::run_test_base("compress", &[source.to_str().unwrap().to_string()], b"");
    let source_left = source.exists();
    let compressed_made = compressed.exists();

    for path in [&source, &compressed] {
        set_read_only(path, false);
        cleanup_file(path);
    }
    assert_eq!(
        output.status.code(),
        Some(0),
        "stderr={}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(!source_left, "the read-only input must be removed");
    assert!(compressed_made, "the output must be left in place");
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    for opt in ["-b", "-m"] {
        plib::testing::assert_hyphen_option_argument("compress", &[opt, "-zq", "--help"]);
    }
}

// A write error on standard output is reported: the compressed data has no
// <newline> to flush it, so it sat in the line buffer until exit, where the
// error was lost.
#[test]
fn compress_reports_write_error_to_stdout() {
    plib::testing::assert_write_error_on_full_device("compress", &["-c"], b"x", 1);
    let input = plib::testing::TempFile::new("x", "x");
    let compressed = std::process::Command::new(plib::testing::get_binary_path("compress"))
        .arg("-c")
        .arg(input.path())
        .output()
        .unwrap()
        .stdout;
    assert!(!compressed.is_empty());
    plib::testing::assert_write_error_on_full_device("uncompress", &["-c"], &compressed, 1);
}

// A program name that is not valid UTF-8 still selects zcat by its ending;
// reading it made compress panic.  The name is set as argv[0] directly,
// which is all compress reads, so no file of that name is needed.
#[cfg(unix)]
#[test]
fn zcat_invoked_by_non_utf8_name() {
    use plib::testing::{get_binary_path, os_bytes};
    use std::os::unix::process::CommandExt;
    let compressed = compress_stdin_test("hello\n");
    let mut child = std::process::Command::new(get_binary_path("compress"))
        .arg0(os_bytes(b"\xffzcat"))
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all(&compressed).unwrap();
    let output = child.wait_with_output().unwrap();
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"hello\n");
}

/// Run the binary `cmd args`, feeding it `input`; its output.
fn pipe_through(cmd: &str, args: &[&str], input: &[u8]) -> std::process::Output {
    let mut child = std::process::Command::new(plib::testing::get_binary_path(cmd))
        .args(args)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    let input = input.to_vec();
    let writer = std::thread::spawn(move || stdin.write_all(&input));
    let output = child.wait_with_output().unwrap();
    writer.join().unwrap().unwrap();
    output
}

// Empty input compresses to the header alone, as ncompress has it; it made
// compress panic.
#[test]
fn compress_empty_input_writes_the_header() {
    let output = pipe_through("compress", &["-c"], b"");
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, [0x1f, 0x9d, 0x90]);
    let back = pipe_through("compress", &["-dc"], &output.stdout);
    assert!(back.status.success(), "{back:?}");
    assert!(back.stdout.is_empty());
}

/// Bytes that fill any string table: every code width is reached, and the
/// table is full and cleared.
fn noisy_text(len: usize) -> Vec<u8> {
    let mut x: u32 = 1;
    (0..len)
        .map(|i| {
            x ^= x << 13;
            x ^= x >> 17;
            x ^= x << 5;
            if (i / 50_000) % 2 == 0 {
                b'a' + (x % 6) as u8
            } else {
                x as u8
            }
        })
        .collect()
}

// Every -b width round-trips through compress -d, with the table filled and
// cleared.
#[test]
fn compress_every_width_round_trips() {
    let data = noisy_text(300_000);
    for bits in 9..=16 {
        let b = bits.to_string();
        let z = pipe_through("compress", &["-c", "-b", &b], &data);
        assert!(z.status.success(), "-b {bits}: {z:?}");
        assert_eq!(z.stdout[2], 0x80 | bits as u8, "-b {bits} header");
        let back = pipe_through("compress", &["-dc"], &z.stdout);
        assert!(back.status.success(), "-b {bits}");
        assert!(back.stdout == data, "-b {bits} round trip");
    }
}

/// `gzip -dc` of `z`, or `None` if gzip cannot be run or fails.
fn gunzip(z: &[u8]) -> Option<Vec<u8>> {
    let mut gzip = std::process::Command::new("gzip")
        .arg("-dc")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::null())
        .spawn()
        .ok()?;
    let mut stdin = gzip.stdin.take()?;
    let z = z.to_vec();
    let writer = std::thread::spawn(move || stdin.write_all(&z));
    let back = gzip.wait_with_output().ok()?;
    let _ = writer.join();
    back.status.success().then_some(back.stdout)
}

// gzip reads .Z, so a stream it cannot read is one other systems cannot.
// At -b 9 compress once wrote 9-bit codes past the point where every
// decoder reads 10. A width gzip refuses even for one byte is one it does
// not support (FreeBSD's and macOS's gzip refuse below 12), and is
// skipped, as is the whole test where gzip is not installed.
#[test]
fn gzip_reads_compress_output_at_every_width() {
    let data = noisy_text(300_000);
    for bits in 9..=16 {
        let b = bits.to_string();
        let one = pipe_through("compress", &["-c", "-b", &b], b"x").stdout;
        if gunzip(&one).as_deref() != Some(b"x") {
            eprintln!("gzip does not read -b {bits}; skipped");
            continue;
        }
        let z = pipe_through("compress", &["-c", "-b", &b], &data).stdout;
        assert!(gunzip(&z) == Some(data.clone()), "gzip reads -b {bits}");
    }
}
