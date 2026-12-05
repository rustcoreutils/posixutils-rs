//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Read and write the `.Z` format of Unix `compress(1)`: adaptive
//! Lempel–Ziv–Welch coding with codes of 9 to 16 bits.
//!
//! `.Z` is the format of `compress`, `uncompress` and `zcat` on every Unix
//! since 4.3BSD, and is still found in old archives, tape images and FTP
//! mirrors. POSIX leaves it implementation-defined, so the de facto
//! definition is what the decoders of ncompress and gzip accept. gzip reads
//! it; no other Rust crate we know of writes it. This crate does both, in
//! safe Rust with no dependencies beyond `std`.
//!
//! # Usage
//!
//! [`Encoder`] wraps a [`Write`] and [`Decoder`] a [`Read`], so either
//! streams:
//!
//! ```
//! use std::io::{Read, Write};
//! use unix_lzw::{Decoder, Encoder};
//!
//! let mut encoder = Encoder::new(Vec::new());
//! encoder.write_all(b"to be or not to be, that is the question")?;
//! let z = encoder.finish()?;
//!
//! let mut text = Vec::new();
//! Decoder::new(&z[..]).read_to_end(&mut text)?;
//! assert_eq!(text, b"to be or not to be, that is the question");
//! # Ok::<(), std::io::Error>(())
//! ```
//!
//! For data already in memory there are [`compress`],
//! [`compress_with_max_bits`] and [`decompress`]:
//!
//! ```
//! let z = unix_lzw::compress(b"abracadabra");
//! assert_eq!(unix_lzw::decompress(&z)?, b"abracadabra");
//! # Ok::<(), std::io::Error>(())
//! ```
//!
//! # Compatibility
//!
//! The encoder's output is byte for byte that of ncompress 5.0, today's
//! `compress` on Linux and the BSDs, for every code width from 10 to 16
//! bits, and the decoder reads everything ncompress and gzip read.
//!
//! The one difference is at 9 bits, where ncompress writes a stream that
//! no decoder, its own included, reads back intact. Decoders read a 9-bit
//! stream's codes at 10 bits once its string table is full; ncompress
//! keeps writing 9-bit codes, and defines one string more than a decoder
//! does. This encoder writes what decoders read: the decoders of
//! ncompress, of GNU gzip and of this crate read its 9-bit output back
//! exactly. (The gzip of FreeBSD and macOS reads no stream below 12 bits,
//! from any encoder.)
//!
//! # The format
//!
//! A stream is a three-byte header and then codes:
//!
//! | bytes | meaning |
//! |---|---|
//! | `1f 9d` | [`MAGIC`] |
//! | 1 | bits 0–4: the largest code width; bit 7: block mode; bits 5–6: unused |
//! | … | codes, packed least significant bit first |
//!
//! Codes 0–255 stand for the bytes; each later code is defined, in order,
//! as the string of the code before it plus the first byte of the code
//! after. Codes start 9 bits wide and widen by one bit each time the table
//! of strings outgrows them, up to the header's width; once the table is
//! full no more strings are defined. In block mode, which every `compress`
//! since 4.0 writes, code 256 is CLEAR: the encoder emits it when the
//! compression ratio falls, checked every 10,000 input bytes once the table
//! is full, and both sides then start a new table at 9 bits.
//!
//! Codes are written in groups of as many bytes as the width has bits --
//! eight codes -- and a change of width or a CLEAR skips to the next group
//! boundary, leaving zero bits. This quirk of the original implementation
//! is part of the format.
//!
//! The format has no length, end marker or checksum. A truncated stream
//! decodes to a prefix of its data without error, and corruption is
//! detected only when it produces an impossible code. Check integrity some
//! other way when it matters.
//!
//! # Resources
//!
//! An encoder holds about 420 KiB of tables and a decoder about 260 KiB,
//! whatever the width; both run in time linear in their input. Decoding is
//! bounded: no input makes a decoder allocate more than one string of the
//! table at a time.
//!
//! # History
//!
//! The algorithm is Terry Welch's (1984), after Lempel and Ziv; `compress`
//! is by Spencer Thomas, Jim McKie, Steve Davies, Ken Turkowski, James
//! Woods and Joe Orost. This crate began in posixutils-rs as a port of
//! FreeBSD's `zopen.c`, and was rewritten to match ncompress (public
//! domain), with its control flow checked against both.

#![forbid(unsafe_code)]
#![warn(missing_docs)]

use std::io::{self, Read, Write};

mod decode;
mod encode;

pub use decode::Decoder;
pub use encode::Encoder;

/// The first two bytes of every `.Z` stream.
pub const MAGIC: [u8; 2] = [0x1f, 0x9d];

/// The narrowest largest code width a stream can have, `compress -b 9`.
pub const MIN_BITS: u8 = 9;

/// The widest code the format has, and the default.
pub const MAX_BITS: u8 = 16;

/// The header bits that hold the largest code width.
const BIT_MASK: u8 = 0x1f;

/// The header bit for block mode: code 256 is CLEAR.
const BLOCK_MODE: u8 = 0x80;

/// The code that starts a new string table, in block mode.
const CLEAR: u32 = 256;

/// The first code defined for a string, in block mode.
const FIRST: u32 = 257;

/// The width every stream starts at.
const INIT_BITS: u32 = 9;

/// Compress `data`, with codes of up to 16 bits.
///
/// ```
/// let z = unix_lzw::compress(b"");
/// assert_eq!(z, [0x1f, 0x9d, 0x90]);
/// ```
pub fn compress(data: &[u8]) -> Vec<u8> {
    let mut encoder = Encoder::new(Vec::new());
    encoder
        .write_all(data)
        .expect("writing to a Vec cannot fail");
    encoder.finish().expect("writing to a Vec cannot fail")
}

/// Compress `data`, with codes of up to `max_bits` bits.
///
/// # Errors
///
/// [`io::ErrorKind::InvalidInput`] unless `max_bits` is in
/// [`MIN_BITS`]`..=`[`MAX_BITS`].
pub fn compress_with_max_bits(data: &[u8], max_bits: u8) -> io::Result<Vec<u8>> {
    let mut encoder = Encoder::with_max_bits(Vec::new(), max_bits)?;
    encoder.write_all(data)?;
    encoder.finish()
}

/// Decompress the `.Z` stream `data`.
///
/// # Errors
///
/// [`io::ErrorKind::InvalidData`] when `data` is not a `.Z` stream or is
/// found to be corrupt. See [`Decoder`] for what can and cannot be found.
pub fn decompress(data: &[u8]) -> io::Result<Vec<u8>> {
    let mut out = Vec::new();
    Decoder::new(data).read_to_end(&mut out)?;
    Ok(out)
}
