//
// Copyright (c) 2024-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! Deterministic inputs for the integration tests, the same on every
//! platform and toolchain, so that ncompress's output for them can be
//! pinned.

/// xorshift64*: small, fast and fixed forever, unlike `rand`'s generators.
pub struct Rng(u64);

impl Rng {
    pub fn new(seed: u64) -> Self {
        Self(seed.max(1))
    }

    pub fn next_u64(&mut self) -> u64 {
        self.0 ^= self.0 >> 12;
        self.0 ^= self.0 << 25;
        self.0 ^= self.0 >> 27;
        self.0.wrapping_mul(0x2545_f491_4f6c_dd1d)
    }

    pub fn below(&mut self, n: u64) -> u64 {
        self.next_u64() % n
    }

    pub fn bytes(&mut self, n: usize) -> Vec<u8> {
        (0..n).map(|_| (self.next_u64() >> 56) as u8).collect()
    }
}

/// Text-like data: words of a small alphabet, compressible about 3:1.
pub fn words(seed: u64, n: usize) -> Vec<u8> {
    let mut rng = Rng::new(seed);
    let vocabulary: Vec<Vec<u8>> = (0..300)
        .map(|_| {
            let len = 1 + rng.below(7) as usize;
            (0..len).map(|_| b'a' + rng.below(8) as u8).collect()
        })
        .collect();
    let mut out = Vec::with_capacity(n + 8);
    while out.len() < n {
        out.extend_from_slice(&vocabulary[rng.below(300) as usize]);
        out.push(if rng.below(12) == 0 { b'\n' } else { b' ' });
    }
    out.truncate(n);
    out
}

/// The inputs the tests run, by name: each exercises a part of the format.
pub fn corpus() -> Vec<(&'static str, Vec<u8>)> {
    let mut rng = Rng::new(0x5eed);
    let mut mixed = words(1, 200_000);
    // Text fills the table slowly and compresses well; noise then fills it
    // and the ratio falls, so a CLEAR follows, and the table starts again.
    mixed.extend(rng.bytes(150_000));
    mixed.extend(words(2, 200_000));
    vec![
        ("empty", Vec::new()),
        ("one byte", b"a".to_vec()),
        (
            "kwkwk",
            b"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa".to_vec(),
        ),
        ("tobeornot", b"TOBEORNOTTOBEORTOBEORNOT#".to_vec()),
        ("every byte", (0..=255u8).collect()),
        ("zeros", vec![0; 200_000]),
        ("noise", Rng::new(7).bytes(100_000)),
        ("words", words(3, 300_000)),
        ("mixed", mixed),
    ]
}

/// FNV-1a, 64 bits: pins a long output in a test without storing it.
pub fn fnv1a(data: &[u8]) -> u64 {
    data.iter().fold(0xcbf2_9ce4_8422_2325, |h, &b| {
        (h ^ u64::from(b)).wrapping_mul(0x0000_0100_0000_01b3)
    })
}
