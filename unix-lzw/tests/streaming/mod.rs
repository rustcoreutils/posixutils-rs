//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The output does not depend on how the input arrives or the output is
//! taken: write and read sizes, short reads and writes, interruptions.

use std::io::{self, Read, Write};

use unix_lzw::{Decoder, Encoder};

use crate::common::{corpus, words, Rng};

/// `data` compressed through writes of random sizes, some empty, with
/// flushes between some of them.
fn compress_in_pieces(data: &[u8], bits: u8, seed: u64) -> Vec<u8> {
    let mut rng = Rng::new(seed);
    let mut encoder = Encoder::with_max_bits(Vec::new(), bits).unwrap();
    let mut rest = data;
    while !rest.is_empty() {
        let n = (rng.below(3000) as usize).min(rest.len());
        let taken = encoder.write(&rest[..n]).unwrap();
        rest = &rest[taken..];
        if rng.below(10) == 0 {
            encoder.flush().unwrap();
        }
    }
    encoder.finish().unwrap()
}

#[test]
fn write_sizes_and_flushes_do_not_change_the_output() {
    for (name, data) in corpus() {
        for bits in [9, 12, 16] {
            let whole = unix_lzw::compress_with_max_bits(&data, bits).unwrap();
            assert!(
                compress_in_pieces(&data, bits, 11) == whole,
                "{name} at {bits} bits"
            );
        }
    }
}

#[test]
fn flush_writes_out_what_is_complete() {
    let data = words(5, 100_000);
    let mut encoder = Encoder::new(Vec::new());
    encoder.write_all(&data).unwrap();
    encoder.flush().unwrap();
    let flushed = encoder.get_ref().len();
    let z = encoder.finish().unwrap();
    assert!(flushed > z.len() / 2, "{flushed} of {}", z.len());
    assert_eq!(z, unix_lzw::compress(&data));
}

/// A reader that hands out at most `max` bytes per read, and fails every
/// other read with an error that is to be retried.
struct Stutter<'a> {
    data: &'a [u8],
    max: usize,
    calls: u64,
    error: io::ErrorKind,
}

impl Read for Stutter<'_> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        self.calls += 1;
        if self.calls.is_multiple_of(2) {
            return Err(self.error.into());
        }
        let n = buf.len().min(self.max).min(self.data.len());
        buf[..n].copy_from_slice(&self.data[..n]);
        self.data = &self.data[n..];
        Ok(n)
    }
}

/// Read `decoder` to its end through reads of random sizes, retrying the
/// errors that ask for it.
fn read_all<R: Read>(decoder: &mut Decoder<R>, seed: u64) -> Vec<u8> {
    let mut rng = Rng::new(seed);
    let mut out = Vec::new();
    let mut buf = vec![0u8; 5000];
    loop {
        let want = 1 + rng.below(buf.len() as u64) as usize;
        match decoder.read(&mut buf[..want]) {
            Ok(0) => return out,
            Ok(n) => out.extend_from_slice(&buf[..n]),
            Err(e)
                if matches!(
                    e.kind(),
                    io::ErrorKind::Interrupted | io::ErrorKind::WouldBlock
                ) => {}
            Err(e) => panic!("{e}"),
        }
    }
}

#[test]
fn short_reads_and_retried_errors_lose_nothing() {
    for (name, data) in corpus() {
        let z = unix_lzw::compress_with_max_bits(&data, 12).unwrap();
        for (max, error) in [
            (1, io::ErrorKind::Interrupted),
            (7, io::ErrorKind::WouldBlock),
            (4096, io::ErrorKind::Interrupted),
        ] {
            let mut decoder = Decoder::new(Stutter {
                data: &z,
                max,
                calls: 0,
                error,
            });
            assert!(
                read_all(&mut decoder, 3) == data,
                "{name}, {max} bytes a read"
            );
        }
    }
}

#[test]
fn io_copy_works_both_ways() {
    let data = words(9, 250_000);
    let mut encoder = Encoder::with_max_bits(Vec::new(), 14).unwrap();
    io::copy(&mut &data[..], &mut encoder).unwrap();
    let z = encoder.finish().unwrap();
    let mut back = Vec::new();
    io::copy(&mut Decoder::new(&z[..]), &mut back).unwrap();
    assert!(back == data);
}

#[test]
fn a_decoder_gives_back_its_reader() {
    let z = unix_lzw::compress(b"abc");
    let mut decoder = Decoder::new(io::Cursor::new(z.clone()));
    assert_eq!(decoder.get_ref().get_ref(), &z);
    decoder.get_mut().set_position(0);
    let mut text = Vec::new();
    decoder.read_to_end(&mut text).unwrap();
    assert_eq!(text, b"abc");
    assert_eq!(decoder.into_inner().position(), z.len() as u64);
}

#[test]
fn an_encoder_with_no_input_writes_a_header() {
    let z = Encoder::new(Vec::new()).finish().unwrap();
    assert_eq!(z, [0x1f, 0x9d, 0x90]);
    assert_eq!(unix_lzw::decompress(&z).unwrap(), b"");
}
