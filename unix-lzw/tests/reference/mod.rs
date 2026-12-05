//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Differential tests against the reference implementations, where the
//! host has them: ncompress (`compress -V` names it) and gzip, which reads
//! .Z. Without them these tests check nothing and say so; the golden
//! values hold the encoder to ncompress everywhere.

use std::io::Write;
use std::process::{Command, Stdio};

use crate::common::corpus;

/// Run `program args`, feeding it `input`; its standard output, or `None`
/// if it could not be run or failed.
fn filter(program: &str, args: &[&str], input: &[u8]) -> Option<Vec<u8>> {
    let mut child = Command::new(program)
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .ok()?;
    let mut stdin = child.stdin.take()?;
    let input = input.to_vec();
    let writer = std::thread::spawn(move || stdin.write_all(&input));
    let out = child.wait_with_output().ok()?;
    let _ = writer.join();
    out.status.success().then_some(out.stdout)
}

/// Whether `compress` on the PATH is ncompress.
fn have_ncompress() -> bool {
    let Ok(out) = Command::new("compress").arg("-V").output() else {
        return false;
    };
    let text = [out.stdout, out.stderr].concat();
    String::from_utf8_lossy(&text).contains("(N)compress")
}

/// Whether gzip is installed and reads streams of `bits`-bit codes; the
/// gzip of FreeBSD and macOS reads none below 12.
fn gzip_reads(bits: u8) -> bool {
    let one = unix_lzw::compress_with_max_bits(b"x", bits).unwrap();
    filter("gzip", &["-dc"], &one).as_deref() == Some(b"x")
}

#[test]
fn ncompress_writes_what_the_encoder_writes_and_each_reads_the_other() {
    if !have_ncompress() {
        eprintln!("ncompress is not installed; skipped");
        return;
    }
    for (name, data) in corpus() {
        for bits in unix_lzw::MIN_BITS..=unix_lzw::MAX_BITS {
            let ours = unix_lzw::compress_with_max_bits(&data, bits).unwrap();
            let back = filter("compress", &["-dc"], &ours);
            // An empty .Z decompresses to nothing, and ncompress then
            // exits 2 to say the file did not get smaller.
            if !data.is_empty() {
                assert!(
                    back.as_ref() == Some(&data),
                    "ncompress reads ours: {name}, {bits}"
                );
            }
            if bits == 9 {
                continue; // ncompress's own 9-bit streams are unreadable
            }
            let bits_arg = bits.to_string();
            let theirs = filter("compress", &["-c", "-b", &bits_arg], &data);
            if let Some(theirs) = theirs {
                assert!(theirs == ours, "ncompress's output: {name}, {bits}");
                assert!(unix_lzw::decompress(&theirs).unwrap() == data, "{name}");
            }
        }
    }
}

#[test]
fn gzip_reads_what_the_encoder_writes() {
    for bits in unix_lzw::MIN_BITS..=unix_lzw::MAX_BITS {
        if !gzip_reads(bits) {
            eprintln!("gzip is not installed or does not read {bits} bits; skipped");
            continue;
        }
        for (name, data) in corpus().into_iter().filter(|(_, d)| !d.is_empty()) {
            let ours = unix_lzw::compress_with_max_bits(&data, bits).unwrap();
            let back = filter("gzip", &["-dc"], &ours);
            assert!(
                back.as_ref() == Some(&data),
                "gzip reads ours: {name}, {bits}"
            );
        }
    }
}
