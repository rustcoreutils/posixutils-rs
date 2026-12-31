//
// Copyright (c) 2025-2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//
// String interning for c17 C17 compiler
//
// This module provides a global StringTable for interning strings across all
// compiler passes. Each unique string is stored once and referenced by a
// compact StringId (u32), providing:
// - Memory efficiency: each unique string stored once
// - O(1) equality comparison by ID
// - Reduced allocations throughout the compiler
//
// Design follows the pattern from:
// - TypeTable in types.rs (interned type references)
// - IdentTable in token/lexer.rs (lexer-local identifier interning)
// - https://matklad.github.io/2020/03/22/fast-simple-rust-interner.html
//

use std::fmt;
use std::sync::atomic::{AtomicU64, Ordering};

/// Monotonic unique ID generator for `StringTable` instances so caches keyed
/// on `StringId` values can detect if a different table is supplied.
static NEXT_TABLE_ID: AtomicU64 = AtomicU64::new(1);

// StringId - Unique identifier for interned strings

/// A unique identifier for an interned string
/// Similar to TypeId for types, this provides O(1) equality comparisons
/// and compact storage (4 bytes vs 16+ bytes for String on 64-bit)
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
pub struct StringId(pub u32);

impl StringId {
    /// Empty string ID (always ID 0, pre-interned)
    pub const EMPTY: StringId = StringId(0);
}

impl fmt::Display for StringId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "S{}", self.0)
    }
}

// StringTable - Arena-backed interned string storage

/// Initial string slot reservation; grows dynamically by doubling.
const DEFAULT_STRING_TABLE_CAPACITY: usize = 1024;
/// Average bytes reserved per expected string in the contiguous byte arena.
const AVG_STRING_BYTES: usize = 12;
/// Minimum power-of-two bucket table size (enough for pre-interned keywords).
const MIN_BUCKETS: usize = 256;
/// Sentinel marking an unoccupied hash bucket.
const EMPTY_BUCKET: u32 = u32::MAX;

/// Byte range of one interned string inside `StringTable::data`.
#[derive(Debug, Clone, Copy)]
struct Span {
    start: u32,
    len: u32,
}

/// Fast non-cryptographic 64-bit hash for trusted identifier/keyword bytes.
///
/// Identifiers in C are predominantly <= 8 bytes, so the short path packs the
/// bytes into one word and mixes once. Longer strings fold 8-byte words via
/// FxHash-style multiply-add before an avalanche finalizer so low bits spread
/// cleanly across power-of-two bucket masks.
#[inline]
fn hash_bytes(bytes: &[u8]) -> u64 {
    const K: u64 = 0x517c_c1b7_2722_0a95;
    let len = bytes.len();
    let mut h = len as u64;

    if len <= 8 {
        let mut word = 0u64;
        for (i, &b) in bytes.iter().enumerate() {
            word |= (b as u64) << (i * 8);
        }
        h = (h.rotate_left(5) ^ word).wrapping_mul(K);
    } else {
        let (chunks, rem) = bytes.as_chunks::<8>();
        for &chunk in chunks {
            let word = u64::from_le_bytes(chunk);
            h = (h.rotate_left(5) ^ word).wrapping_mul(K);
        }
        if !rem.is_empty() {
            let mut tail = 0u64;
            for (i, &b) in rem.iter().enumerate() {
                tail |= (b as u64) << (i * 8);
            }
            h = (h.rotate_left(5) ^ tail).wrapping_mul(K);
        }
    }

    // SplitMix64 / Murmur3 finalizer for strong low-bit mixing.
    h ^= h >> 33;
    h = h.wrapping_mul(0xff51_afd7_ed55_8ccd);
    h ^= h >> 33;
    h
}

/// Bucket count needed for `capacity` entries at <= 70% load factor.
fn bucket_count_for(capacity: usize) -> usize {
    let needed = capacity.saturating_mul(10).div_ceil(7).max(MIN_BUCKETS);
    needed.next_power_of_two()
}

/// Arena-backed string interner with open-addressed hash lookup.
///
/// Stores all interned text contiguously in a single UTF-8 buffer (`data`)
/// indexed by compact `(start, len)` spans, with a flat `u32` open-addressed
/// hash table (`buckets`) for O(1) deduplication and zero per-string heap
/// allocations.
pub struct StringTable {
    /// Unique instance ID used by token caches to verify `StringId` compatibility.
    id: u64,
    /// Whether ordinary C17 identifiers are protected from extension keywords.
    pub(crate) strict: bool,
    /// Contiguous UTF-8 storage for all interned strings.
    data: String,
    /// Byte spans indexed by `StringId.0`.
    spans: Vec<Span>,
    /// Open-addressed hash table holding `StringId.0` or `EMPTY_BUCKET`.
    buckets: Vec<u32>,
    /// Number of occupied slots in `buckets` (may be less than `spans.len()`
    /// when `strict` reserves unused extension keyword slots).
    entries: usize,
}

impl StringTable {
    /// Create a new string table with default capacity and empty string pre-interned
    pub fn new() -> Self {
        Self::with_capacity(DEFAULT_STRING_TABLE_CAPACITY)
    }

    /// Create a new string table with specified capacity and empty string pre-interned
    pub fn with_capacity(capacity: usize) -> Self {
        Self::create(capacity, false)
    }

    /// Create a string table configured for C17 mode (`strict` protects
    /// ordinary identifiers from GNU extension keywords).
    pub fn for_c(strict: bool) -> Self {
        Self::create(DEFAULT_STRING_TABLE_CAPACITY, strict)
    }

    fn create(capacity: usize, strict: bool) -> Self {
        let min_slots = capacity.max(crate::kw::KEYWORD_STRINGS.len() + 1);
        let num_buckets = bucket_count_for(min_slots);
        let mut table = Self {
            id: NEXT_TABLE_ID.fetch_add(1, Ordering::Relaxed),
            strict,
            data: String::with_capacity(min_slots.saturating_mul(AVG_STRING_BYTES)),
            spans: Vec::with_capacity(min_slots),
            buckets: vec![EMPTY_BUCKET; num_buckets],
            entries: 0,
        };
        // Pre-intern empty string as ID 0
        let empty_id = table.intern_internal("", hash_bytes(b""));
        assert_eq!(empty_id, StringId::EMPTY);

        // Pre-intern all keywords at deterministic slots 1..=KEYWORD_COUNT
        for (i, &s) in crate::kw::KEYWORD_STRINGS.iter().enumerate() {
            // Leave extension slots unused so every parser lookup sees
            // an ordinary identifier, including names produced by ##.
            if strict
                && matches!(
                    s,
                    "asm" | "typeof" | "static_assert" | "alignof" | "offsetof" | "alloca"
                )
            {
                table.spans.push(Span { start: 0, len: 0 });
                continue;
            }
            let id = table.intern_internal(s, hash_bytes(s.as_bytes()));
            assert_eq!(id.0, (i + 1) as u32, "keyword '{}' got wrong ID", s);
        }

        table
    }

    #[inline]
    fn span_str(&self, span: Span) -> &str {
        let start = span.start as usize;
        let end = start + span.len as usize;
        &self.data[start..end]
    }

    /// Grow the hash bucket table by 2x and re-insert all existing entries.
    fn grow_buckets(&mut self) {
        let new_len = self
            .buckets
            .len()
            .checked_mul(2)
            .expect("string table bucket capacity overflow");
        let mask = new_len - 1;
        let mut new_buckets = vec![EMPTY_BUCKET; new_len];

        for &raw_id in &self.buckets {
            if raw_id == EMPTY_BUCKET {
                continue;
            }
            let span = self.spans[raw_id as usize];
            let s = self.span_str(span);
            let mut slot = hash_bytes(s.as_bytes()) as usize & mask;
            while new_buckets[slot] != EMPTY_BUCKET {
                slot = (slot + 1) & mask;
            }
            new_buckets[slot] = raw_id;
        }
        self.buckets = new_buckets;
    }

    /// Append a new unique string and insert its ID into the hash table.
    fn intern_internal(&mut self, s: &str, hash: u64) -> StringId {
        if (self.entries + 1) * 10 >= self.buckets.len() * 7 {
            self.grow_buckets();
        }
        let id_raw = u32::try_from(self.spans.len()).expect("string table ID overflow");
        assert!(id_raw != EMPTY_BUCKET, "string table ID reached sentinel");

        let start = u32::try_from(self.data.len()).expect("string table exceeds 4 GiB");
        let len = u32::try_from(s.len()).expect("interned string exceeds 4 GiB");
        self.data.push_str(s);
        self.spans.push(Span { start, len });

        let mask = self.buckets.len() - 1;
        let mut slot = hash as usize & mask;
        while self.buckets[slot] != EMPTY_BUCKET {
            slot = (slot + 1) & mask;
        }
        self.buckets[slot] = id_raw;
        self.entries += 1;
        StringId(id_raw)
    }

    /// Intern a string, returning its unique ID.
    ///
    /// If the string has been interned before, returns the existing ID.
    /// Otherwise, appends it to the arena and returns a new ID.
    pub fn intern(&mut self, s: &str) -> StringId {
        let hash = hash_bytes(s.as_bytes());
        let mask = self.buckets.len() - 1;
        let mut slot = hash as usize & mask;
        loop {
            let raw_id = self.buckets[slot];
            if raw_id == EMPTY_BUCKET {
                break;
            }
            let span = self.spans[raw_id as usize];
            if span.len as usize == s.len() && self.span_str(span) == s {
                return StringId(raw_id);
            }
            slot = (slot + 1) & mask;
        }
        self.intern_internal(s, hash)
    }

    /// Look up a string without interning it.
    /// Returns `Some(id)` if the string was previously interned, `None` otherwise.
    pub fn lookup(&self, s: &str) -> Option<StringId> {
        let hash = hash_bytes(s.as_bytes());
        let mask = self.buckets.len() - 1;
        let mut slot = hash as usize & mask;
        loop {
            let raw_id = self.buckets[slot];
            if raw_id == EMPTY_BUCKET {
                return None;
            }
            let span = self.spans[raw_id as usize];
            if span.len as usize == s.len() && self.span_str(span) == s {
                return Some(StringId(raw_id));
            }
            slot = (slot + 1) & mask;
        }
    }

    /// Get the string for an ID.
    ///
    /// # Panics
    /// Panics if the ID is invalid.
    #[inline]
    pub fn get(&self, id: StringId) -> &str {
        self.span_str(self.spans[id.0 as usize])
    }

    /// Get the string for an ID, returning None for invalid IDs.
    #[inline]
    pub fn get_opt(&self, id: StringId) -> Option<&str> {
        self.spans
            .get(id.0 as usize)
            .map(|&span| self.span_str(span))
    }

    /// Get the number of interned strings.
    #[allow(clippy::len_without_is_empty)]
    pub fn len(&self) -> usize {
        self.spans.len()
    }

    /// Unique ID of this string table instance.
    pub(crate) fn table_id(&self) -> u64 {
        self.id
    }
}

impl Default for StringTable {
    fn default() -> Self {
        Self::new()
    }
}

impl fmt::Debug for StringTable {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("StringTable")
            .field("len", &self.spans.len())
            .finish()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn strict_names_leave_reserved_keyword_ids_stable() {
        let mut t = StringTable::for_c(true);
        for word in [
            "asm",
            "typeof",
            "alignof",
            "static_assert",
            "alloca",
            "offsetof",
        ] {
            let id = t.intern(word);
            assert_eq!(t.get(id), word);
            assert_eq!(t.lookup(word), Some(id));
            assert!(id.0 as usize > crate::kw::KEYWORD_STRINGS.len());
        }
        assert_eq!(t.intern("__asm__"), crate::kw::GNU_ASM);
        assert_eq!(t.intern("return"), crate::kw::RETURN);
    }

    #[test]
    fn test_empty_string_is_zero() {
        let table = StringTable::new();
        assert_eq!(table.get(StringId::EMPTY), "");
    }

    #[test]
    fn test_intern_returns_same_id() {
        let mut table = StringTable::new();
        let id1 = table.intern("foo");
        let id2 = table.intern("foo");
        assert_eq!(id1, id2);
    }

    #[test]
    fn test_different_strings_different_ids() {
        let mut table = StringTable::new();
        let id1 = table.intern("foo");
        let id2 = table.intern("bar");
        assert_ne!(id1, id2);
    }

    #[test]
    fn test_get_returns_string() {
        let mut table = StringTable::new();
        let id = table.intern("hello");
        assert_eq!(table.get(id), "hello");
    }

    #[test]
    fn test_string_id_display() {
        let id = StringId(42);
        assert_eq!(format!("{}", id), "S42");
    }

    #[test]
    fn test_string_id_empty_constant() {
        assert_eq!(StringId::EMPTY.0, 0);
    }

    #[test]
    fn test_many_strings() {
        let mut table = StringTable::new();
        for i in 0..1000 {
            let s = format!("string_{}", i);
            let id = table.intern(&s);
            assert_eq!(table.get(id), s);
        }
    }

    #[test]
    fn test_rehash_stability_and_edge_cases() {
        let mut table = StringTable::with_capacity(0);
        assert_eq!(table.lookup(""), Some(StringId::EMPTY));
        assert_eq!(table.get_opt(StringId(999_999)), None);

        let mut expected = Vec::with_capacity(10_000);
        for i in 0..10_000 {
            let s = match i % 5 {
                0 => format!("a{i}"),
                1 => format!("id_{i:04}"),
                2 => format!("medium_identifier_{i}"),
                3 => format!("very_long_c_identifier_name_crossing_word_bounds_{i}"),
                _ => format!("x_{i}_y"),
            };
            let id = table.intern(&s);
            expected.push((s, id));
        }

        for (s, id) in &expected {
            assert_eq!(table.lookup(s), Some(*id), "lookup mismatch for {s}");
            assert_eq!(table.intern(s), *id, "re-intern mismatch for {s}");
            assert_eq!(table.get(*id), s.as_str(), "get mismatch for {s}");
        }
        assert_eq!(table.lookup("never_interned_xyz"), None);
    }

    #[test]
    fn test_strict_survives_rehash() {
        let mut table = StringTable::for_c(true);
        for i in 0..2000 {
            table.intern(&format!("sym_{i}"));
        }
        assert_eq!(table.lookup("asm"), None);
        let asm_id = table.intern("asm");
        assert!(asm_id.0 as usize > crate::kw::KEYWORD_STRINGS.len());
        assert_eq!(table.get(asm_id), "asm");
        assert_eq!(table.lookup("return"), Some(crate::kw::RETURN));
    }
}
