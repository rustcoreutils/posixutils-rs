//
// Copyright (c) 2024 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

#![allow(non_snake_case)]
use plib::testing::{run_test_u8, TestPlanU8};
use std::env;
use std::path::PathBuf;
use std::{fs::File, io::Read};

fn iconv_test(args: &[&str], input: Vec<u8>, expected_output: Vec<u8>, expected_error: Vec<u8>) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();
    run_test_u8(TestPlanU8 {
        cmd: String::from("iconv"),
        args: str_args,
        stdin_data: input,
        expected_out: expected_output,
        expected_err: expected_error,
        expected_exit_code: 0,
    })
}

fn iconv_test_exit(
    args: &[&str],
    input: Vec<u8>,
    expected_output: Vec<u8>,
    expected_error: Vec<u8>,
    expected_exit_code: i32,
) {
    let str_args: Vec<String> = args.iter().map(|s| String::from(*s)).collect();
    run_test_u8(TestPlanU8 {
        cmd: String::from("iconv"),
        args: str_args,
        stdin_data: input,
        expected_out: expected_output,
        expected_err: expected_error,
        expected_exit_code,
    })
}

// Invalid input bytes: 'A', a lone UTF-8 lead byte 0xC3 followed by '(' (not a
// valid continuation byte), then 'B'.
const INVALID_UTF8: &[u8] = &[b'A', 0xC3, b'(', b'B'];

// IC-1/IC-2: an unconvertible character without `-c` must yield a non-zero exit
// status (POSIX: ">0 An error occurred"), report it on stderr, and must not
// abort via a process exit from inside a codec iterator.
#[test]
fn iconv_invalid_without_c_flag_exits_nonzero() {
    iconv_test_exit(
        &["-f", "UTF-8", "-t", "ASCII"],
        INVALID_UTF8.to_vec(),
        b"A".to_vec(),
        b"Error: Invalid 2-byte UTF-8 sequence\n".to_vec(),
        1,
    );
}

// `-c` (omit) handles the invalid character, so the conversion succeeds: exit 0
// and no diagnostics. The presence of `-c` is what changes the exit status here.
#[test]
fn iconv_invalid_with_c_flag_exits_zero() {
    iconv_test_exit(
        &["-c", "-f", "UTF-8", "-t", "ASCII"],
        INVALID_UTF8.to_vec(),
        b"A(B".to_vec(),
        Vec::new(),
        0,
    );
}

// IC-4: `-s` suppresses only the stderr message; it must not affect the exit
// status nor silently truncate to a success. Without `-c` the error still
// yields a non-zero exit, but with empty stderr.
#[test]
fn iconv_invalid_with_s_flag_suppresses_message_but_exits_nonzero() {
    iconv_test_exit(
        &["-s", "-f", "UTF-8", "-t", "ASCII"],
        INVALID_UTF8.to_vec(),
        b"A".to_vec(),
        Vec::new(),
        1,
    );
}

// IC-5: codeset names are matched case-insensitively and common aliases are
// accepted (e.g. `utf8`, `US-ASCII`), so the names printed by `-l` round-trip
// through `-f`/`-t`.
#[test]
fn iconv_codeset_aliases_and_case_insensitive() {
    iconv_test(
        &["-f", "utf8", "-t", "us-ascii"],
        b"hello".to_vec(),
        b"hello".to_vec(),
        Vec::new(),
    );
}

// IC-6: the generic `UTF-16`/`UTF-32` output forms (no explicit endianness)
// must begin with a U+FEFF byte-order mark; the explicit LE/BE forms must not.
#[test]
fn iconv_generic_utf16_output_has_bom() {
    let le_bom = cfg!(target_endian = "little");
    let mut expected = if le_bom {
        vec![0xFF, 0xFE]
    } else {
        vec![0xFE, 0xFF]
    };
    expected.extend(if le_bom { [b'A', 0x00] } else { [0x00, b'A'] });
    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-16"],
        b"A".to_vec(),
        expected,
        Vec::new(),
    );
}

#[test]
fn iconv_explicit_utf16le_output_has_no_bom() {
    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-16LE"],
        b"A".to_vec(),
        vec![b'A', 0x00],
        Vec::new(),
    );
}

// IC-7: with neither -f nor -t, both codesets come from the locale -- "If this
// option is omitted, the codeset of the current locale shall be used" (POSIX
// iconv, OPTIONS, for both -f and -t) -- so the conversion is the identity and
// the input reaches stdout unchanged.
#[test]
fn iconv_no_flag_data_input() {
    let input = "Hello world".as_bytes().to_vec();
    iconv_test(&[], input.clone(), input.clone(), Vec::new());
}

#[test]
fn iconv_UTF8_to_ASCII_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf8");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf8_to_ascii_with_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-c", "-f", "UTF-8", "-t", "ASCII", "-"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-c", "-f", "UTF-8", "-t", "ASCII"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF8_to_UTF16LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf8");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf8_to_utf16le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-16LE", "-"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-16LE"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
#[allow(non_snake_case)]
fn iconv_UTF8_to_UTF16BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf8");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf8_to_utf16be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-16BE", "-"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-16BE"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
#[allow(non_snake_case)]
fn iconv_UTF8_to_UTF32BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf8");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf8_to_utf32be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-32BE", "-"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-32BE"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
#[allow(non_snake_case)]
fn iconv_UTF8_to_UTF32LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf8");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf8_to_utf32le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-32LE", "-"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-8", "-t", "UTF-32LE"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_ASCII_to_UTF8_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_ascii");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file = cargo_manifest_dir.join("tests/iconv/test_data_ascii");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-8"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-8", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_ASCII_to_UTF16LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_ascii");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_ascii_to_utf16le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-16LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-16LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_ASCII_to_UTF16BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_ascii");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_ascii_to_utf16be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-16BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-16BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_ASCII_to_UTF32LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_ascii");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_ascii_to_utf32le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-32LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-32LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_ASCII_to_UTF32BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_ascii");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_ascii_to_utf32be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-32BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "ASCII", "-t", "UTF-32BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32LE_to_UTF32BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32le_to_utf32be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-32BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-32BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32LE_to_ASCII_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32le_to_ascii_with_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-c", "-f", "UTF-32LE", "-t", "ASCII"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-c", "-f", "UTF-32LE", "-t", "ASCII", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32LE_to_UTF8_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32le_to_utf8_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-8"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-8", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32LE_to_UTF16LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32le_to_utf16le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-16LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-16LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32LE_to_UTF16BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32le_to_utf16be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-16BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32LE", "-t", "UTF-16BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32BE_to_UTF8_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32be_to_utf8_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-8"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-8", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32BE_to_UTF32LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32be_to_utf32le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-32LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-32LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32BE_to_ASCII_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32be_to_ascii_with_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-c", "-f", "UTF-32BE", "-t", "ASCII"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-c", "-f", "UTF-32BE", "-t", "ASCII", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32BE_to_UTF16LE_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32be_to_utf16le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-16LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-16LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF32BE_to_UTF16BE_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf32be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf32be_to_utf16be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-16BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-32BE", "-t", "UTF-16BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16LE_to_UTF16BE_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16le_to_utf16be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-16BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-16BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16LE_to_ASCII_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16le_to_ascii_with_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-c", "-f", "UTF-16LE", "-t", "ASCII"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-c", "-f", "UTF-16LE", "-t", "ASCII", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16LE_to_UTF32BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16le_to_utf32be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-32BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-32BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16LE_to_UTF32LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16le_to_utf32le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-32LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-32LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16LE_to_UTF8_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16le");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16le_to_utf8_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-8"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16LE", "-t", "UTF-8", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16BE_to_UTF16LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16be_to_utf16le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-16LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-16LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16BE_to_ASCII_conversion_with_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16be_to_ascii_with_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-c", "-f", "UTF-16BE", "-t", "ASCII"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-c", "-f", "UTF-16BE", "-t", "ASCII", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16BE_to_UTF32BE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16be_to_utf32be_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-32BE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-32BE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16BE_to_UTF32LE_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16be_to_utf32le_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-32LE"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-32LE", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

#[test]
fn iconv_UTF16BE_to_UTF8_conversion_without_c_flag() {
    let cargo_manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());

    let input_file = cargo_manifest_dir.join("tests/iconv/test_data_utf16be");
    let mut input: Vec<u8> = Vec::new();
    File::open(&input_file)
        .unwrap()
        .read_to_end(&mut input)
        .unwrap();

    let expected_output_file =
        cargo_manifest_dir.join("tests/iconv/test_data_utf16be_to_utf8_without_c_flag");

    let mut expected_output: Vec<u8> = Vec::new();
    File::open(&expected_output_file)
        .unwrap()
        .read_to_end(&mut expected_output)
        .unwrap();

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-8"],
        input.clone(),
        expected_output.clone(),
        Vec::new(),
    );

    iconv_test(
        &["-f", "UTF-16BE", "-t", "UTF-8", "-"],
        input,
        expected_output,
        Vec::new(),
    );
}

/// A failure must read as one `iconv: <file>: <message>` line.
///
/// `main` returned `Result<(), Box<dyn Error>>`, so Rust's `Termination` impl
/// printed the `Debug` of the boxed error -- `Error: Os { code: 2, kind:
/// NotFound, message: "..." }`. GNU iconv says
/// `iconv: cannot open input file '...': No such file or directory`.
#[test]
fn iconv_missing_input_file_names_utility_and_file() {
    let out = std::process::Command::new(plib::testing::get_binary_path("iconv"))
        .args(["-f", "UTF-8", "-t", "UTF-8", "/nonexistent_iconv_probe_zz"])
        .output()
        .expect("spawn iconv");
    let stderr = String::from_utf8_lossy(&out.stderr).to_string();

    assert!(
        !stderr.contains("Os {") && !stderr.starts_with("Error: "),
        "Rust's Debug form must not reach the user: {stderr:?}"
    );
    assert!(
        !stderr.contains("(os error"),
        "Rust's errno parenthetical must not reach the user: {stderr:?}"
    );
    assert!(
        stderr.starts_with("iconv: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert!(
        stderr.contains("/nonexistent_iconv_probe_zz"),
        "the diagnostic must name the file it could not open: {stderr:?}"
    );
    assert_ne!(out.status.code(), Some(0));
}

/// An unreadable `-f` charmap is the other way into the same `Debug` dump.
#[test]
fn iconv_missing_charmap_names_utility_and_file() {
    let out = std::process::Command::new(plib::testing::get_binary_path("iconv"))
        .args(["-f", "/nonexistent_charmap_zz", "-t", "UTF-8"])
        .output()
        .expect("spawn iconv");
    let stderr = String::from_utf8_lossy(&out.stderr).to_string();

    assert!(
        !stderr.contains("Os {") && !stderr.starts_with("Error: "),
        "Rust's Debug form must not reach the user: {stderr:?}"
    );
    assert!(
        stderr.starts_with("iconv: "),
        "every diagnostic must name the utility: {stderr:?}"
    );
    assert_ne!(out.status.code(), Some(0));
}

// XBD 12.2, Guideline 7: an option-argument may begin with '-'. Each option
// below used to have the word after it refused as an unknown option.
#[test]
fn option_argument_may_begin_with_hyphen() {
    for opt in ["-f", "-t"] {
        plib::testing::assert_hyphen_option_argument("iconv", &[opt, "-zq", "--help"]);
    }
}

// A write error is reported with status 1, not a panic.
#[test]
fn iconv_reports_write_error() {
    plib::testing::assert_write_error_on_full_device(
        "iconv",
        &["-f", "UTF-8", "-t", "UTF-8"],
        b"x",
        1,
    );
}
