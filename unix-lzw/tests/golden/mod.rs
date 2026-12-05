//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The encoder's output for the corpus, pinned by length and FNV-1a hash.
//!
//! For widths 10 to 16 every value is that of ncompress 5.0's own output
//! for the same input (`compress -c -b BITS`), so these tests hold the
//! encoder to ncompress byte for byte without needing ncompress. At 9 bits
//! ncompress writes streams no decoder reads back once the table fills
//! (see the crate documentation); the 9-bit values are this encoder's,
//! checked by decoding with ncompress, gzip and this crate.

use crate::common::{corpus, fnv1a};

/// The corpus inputs themselves: a change here means the generator
/// changed, and every value below must be regenerated with ncompress.
const INPUTS: &[(&str, usize, u64)] = &[
    ("empty", 0, 0xcbf29ce484222325),
    ("one byte", 1, 0xaf63dc4c8601ec8c),
    ("kwkwk", 41, 0x78f03ca8db5a7124),
    ("tobeornot", 25, 0x1ed3360cee5db94b),
    ("every byte", 256, 0x4242dc5249c33625),
    ("zeros", 200000, 0x219fb3ca72598c25),
    ("noise", 100000, 0x7b9b25bb2fd56e55),
    ("words", 300000, 0x78e3063ade7e09d6),
    ("mixed", 550000, 0x00638ae73ad9daa8),
];

/// (input, max bits, compressed length, FNV-1a of the compressed bytes).
const OUTPUTS: &[(&str, u8, usize, u64)] = &[
    ("empty", 9, 3, 0x8d929e18d1b4b940),
    ("empty", 10, 3, 0x8d92a118d1b4be59),
    ("empty", 11, 3, 0x8d92a018d1b4bca6),
    ("empty", 12, 3, 0x8d92a318d1b4c1bf),
    ("empty", 13, 3, 0x8d92a218d1b4c00c),
    ("empty", 14, 3, 0x8d92a518d1b4c525),
    ("empty", 15, 3, 0x8d92a418d1b4c372),
    ("empty", 16, 3, 0x8d92b718d1b4e3bb),
    ("one byte", 9, 5, 0x18031d56485be949),
    ("one byte", 10, 5, 0x31f8c256570e1ef8),
    ("one byte", 11, 5, 0x2a2f935652e4b0df),
    ("one byte", 12, 5, 0x442538566196e68e),
    ("one byte", 13, 5, 0x3c5c09565d6d7875),
    ("one byte", 14, 5, 0x55782e566b66e3e4),
    ("one byte", 15, 5, 0x4b227f566513170b),
    ("one byte", 16, 5, 0xf162d456c3b6cbea),
    ("kwkwk", 9, 14, 0x05e0ec3ae98e65b4),
    ("kwkwk", 10, 14, 0x61f5136eb211a20f),
    ("kwkwk", 11, 14, 0xeebc52ff53c9880a),
    ("kwkwk", 12, 14, 0x8c32a150bafb657d),
    ("kwkwk", 13, 14, 0x13b03e6c3748a228),
    ("kwkwk", 14, 14, 0xca23446a126e5703),
    ("kwkwk", 15, 14, 0x09a0a01e7de876de),
    ("kwkwk", 16, 14, 0x0c4315341cb85231),
    ("tobeornot", 9, 23, 0x2827751e0fdfcfe9),
    ("tobeornot", 10, 23, 0x77c4ecb4709f3ce4),
    ("tobeornot", 11, 23, 0x02fc93d9d7081987),
    ("tobeornot", 12, 23, 0x825d200a6d029082),
    ("tobeornot", 13, 23, 0x1d2f014f4add8eb5),
    ("tobeornot", 14, 23, 0xbb0c45e7b26e4980),
    ("tobeornot", 15, 23, 0x0e4af397a71c37a3),
    ("tobeornot", 16, 23, 0x7309a6b7c5527d6e),
    ("every byte", 9, 291, 0x321be8c828bb5ee0),
    ("every byte", 10, 291, 0x9342e7e7db450f59),
    ("every byte", 11, 291, 0x9bf5b292cb239886),
    ("every byte", 12, 291, 0xfeaa51ef5d5d787f),
    ("every byte", 13, 291, 0x2a446d912e26822c),
    ("every byte", 14, 291, 0x8c4a8699531b8fc5),
    ("every byte", 15, 291, 0x659d84eabd21a412),
    ("every byte", 16, 291, 0x2693a3618ebda77b),
    ("zeros", 9, 1108, 0x12c233ac80419e10),
    ("zeros", 10, 761, 0xb8d386656b8df462),
    ("zeros", 11, 761, 0xfc6b4b069ecc2ea5),
    ("zeros", 12, 761, 0xe163c50806c7c64c),
    ("zeros", 13, 761, 0x9f3ada24aa147817),
    ("zeros", 14, 761, 0xa59dad3a0a3ff706),
    ("zeros", 15, 761, 0x7af5f922aa588319),
    ("zeros", 16, 761, 0x68f5b5e50e3d59e0),
    ("noise", 9, 124487, 0x7b77a73a19a124bb),
    ("noise", 10, 123491, 0x7f7656d7db29c57a),
    ("noise", 11, 133584, 0x1e1e68c42d8edd72),
    ("noise", 12, 141357, 0x2787a414ccfdc069),
    ("noise", 13, 145516, 0xc56531223008e2f6),
    ("noise", 14, 144287, 0xf5335a74a925f18e),
    ("noise", 15, 138827, 0x7788440cfe312dc5),
    ("noise", 16, 135831, 0x934ad4524db2e2d1),
    ("words", 9, 168446, 0xcb55c6fd764dc340),
    ("words", 10, 133223, 0x1c7bce01efb5321d),
    ("words", 11, 121973, 0x6cd032d805d39f90),
    ("words", 12, 108614, 0x50511b9433d5a811),
    ("words", 13, 96090, 0xcc944df3d9858329),
    ("words", 14, 95096, 0x6fe854d865817865),
    ("words", 15, 95853, 0x5c39fc36f19a659d),
    ("words", 16, 97385, 0x1566638bca6f271f),
    ("mixed", 9, 417655, 0x4cfd2b10c4fd1ba3),
    ("mixed", 10, 362568, 0x679d04bb281984e4),
    ("mixed", 11, 362928, 0x6c94804868daba67),
    ("mixed", 12, 370534, 0xdcdd276072a0e7de),
    ("mixed", 13, 400522, 0x2d1f1a1cb38ec164),
    ("mixed", 14, 351762, 0xfd3ffdf7a795981c),
    ("mixed", 15, 349132, 0x5d63db22c60cd145),
    ("mixed", 16, 351253, 0x3c913f67a15a05e8),
];

#[test]
fn the_corpus_is_what_the_values_were_made_from() {
    let corpus = corpus();
    assert_eq!(corpus.len(), INPUTS.len());
    for ((name, data), &(want_name, len, hash)) in corpus.iter().zip(INPUTS) {
        assert_eq!(*name, want_name);
        assert_eq!((data.len(), fnv1a(data)), (len, hash), "{name}");
    }
}

#[test]
fn the_encoder_writes_what_ncompress_writes() {
    let corpus = corpus();
    for &(name, bits, len, hash) in OUTPUTS {
        let data = &corpus.iter().find(|(n, _)| *n == name).unwrap().1;
        let z = unix_lzw::compress_with_max_bits(data, bits).unwrap();
        assert_eq!((z.len(), fnv1a(&z)), (len, hash), "{name} at {bits} bits");
    }
}

#[test]
fn every_width_and_input_decodes_back() {
    for (name, data) in corpus() {
        for bits in unix_lzw::MIN_BITS..=unix_lzw::MAX_BITS {
            let z = unix_lzw::compress_with_max_bits(&data, bits).unwrap();
            assert!(
                unix_lzw::decompress(&z).unwrap() == data,
                "{name} at {bits} bits"
            );
        }
    }
}
