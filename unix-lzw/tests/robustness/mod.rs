//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! What a decoder does with input no encoder wrote: truncated, corrupted
//! or random streams decode to a prefix, or fail with `InvalidData`, and
//! never panic or run away.

use std::io::{self, Read};

use unix_lzw::Decoder;

use crate::common::{words, Rng};

/// Decode `z`, with what was decoded before any error.
fn decode_lossy(z: &[u8]) -> (Vec<u8>, Option<io::Error>) {
    let mut decoder = Decoder::new(z);
    let mut out = Vec::new();
    let mut buf = [0u8; 4096];
    loop {
        match decoder.read(&mut buf) {
            Ok(0) => return (out, None),
            Ok(n) => out.extend_from_slice(&buf[..n]),
            Err(e) => return (out, Some(e)),
        }
    }
}

#[test]
fn a_truncated_stream_decodes_to_a_prefix() {
    let data = words(21, 30_000);
    for bits in [9, 12, 16] {
        let z = unix_lzw::compress_with_max_bits(&data, bits).unwrap();
        let lengths = (0..300)
            .chain((300..z.len()).step_by(97))
            .chain([z.len() - 1]);
        for len in lengths {
            let (out, err) = decode_lossy(&z[..len]);
            match len {
                1 | 2 => assert!(err.is_some(), "a {len}-byte header"),
                _ => assert!(err.is_none(), "{bits} bits cut at {len}: {err:?}"),
            }
            assert!(data.starts_with(&out), "{bits} bits cut at {len}");
        }
    }
}

#[test]
fn corrupt_streams_fail_cleanly_or_decode() {
    let data = words(22, 20_000);
    let mut rng = Rng::new(99);
    for bits in [9, 13, 16] {
        let z = unix_lzw::compress_with_max_bits(&data, bits).unwrap();
        for _ in 0..300 {
            let mut bad = z.clone();
            for _ in 0..1 + rng.below(4) {
                let at = 3 + rng.below(bad.len() as u64 - 3) as usize;
                bad[at] ^= 1 << rng.below(8);
            }
            let (out, err) = decode_lossy(&bad);
            if let Some(e) = err {
                assert_eq!(e.kind(), io::ErrorKind::InvalidData, "{e}");
            }
            // Each code adds at most one string of the table, and each
            // string is at most 2^16 bytes.
            assert!(out.len() <= bad.len() * 8 / 9 * 65_536);
        }
    }
}

#[test]
fn random_bytes_after_any_header_never_panic() {
    let mut rng = Rng::new(3);
    for flags in 0..=255u8 {
        let mut z = vec![0x1f, 0x9d, flags];
        z.extend(rng.bytes(2000));
        let (_, err) = decode_lossy(&z);
        if let Some(e) = &err {
            assert_eq!(e.kind(), io::ErrorKind::InvalidData, "{flags:#x}: {e}");
        }
        if flags & 0x1f > 16 {
            assert!(err.is_some(), "{flags:#x} names more than 16 bits");
        }
    }
}

#[test]
fn a_cleared_table_is_rebuilt_from_nothing() {
    // CLEAR right after the first code: the second code must then be a
    // byte, and decodes as one.
    // Codes, 9 bits: 'x', CLEAR, then -- in a new group -- 'y', 'z'.
    let mut z = vec![0x1f, 0x9d, 0x90];
    let first = u32::from(b'x') | (256 << 9);
    z.extend_from_slice(&[first as u8, (first >> 8) as u8, (first >> 16) as u8]);
    z.extend_from_slice(&[0; 6]); // the rest of the 9-byte group
    let second = u32::from(b'y') | (u32::from(b'z') << 9);
    z.extend_from_slice(&[second as u8, (second >> 8) as u8, (second >> 16) as u8]);
    assert_eq!(unix_lzw::decompress(&z).unwrap(), b"xyz");
}
