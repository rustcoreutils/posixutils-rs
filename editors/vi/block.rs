//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! The line store both `ed` and `vi` keep their text in.
//!
//! A sequence held as a list of blocks of about [`BLOCK`] elements, with
//! the index of each block's first element kept alongside so finding an
//! element is a binary search.  A splice anywhere costs the size of a block
//! plus the number of blocks -- about the square root of the length --
//! wherever it lands.
//!
//! Editors splice anywhere.  A plain `Vec` made every edit near the front
//! move every line after it (`g/re/d` over a large file was quadratic); a
//! gap buffer fixed edits that cluster, but not an edit that alternates
//! between two places, which is what `g/^/m0` does: reversing 200 000 lines
//! moved the gap the length of the buffer twice per line, 10 s.

/// The size blocks are cut to.  A block is kept between a quarter of this
/// and twice it, except a lone block, which may be shorter.
const BLOCK: usize = 1024;

/// A sequence of `T` held as a list of blocks.  Indices count from 0.
#[derive(Debug, Clone)]
pub struct BlockVec<T> {
    /// The elements, in order.  Never empty: an empty store is one empty
    /// block, so every index up to `len` has a block to land in.
    blocks: Vec<Vec<T>>,
    /// `starts[b]`: the index of block `b`'s first element.
    starts: Vec<usize>,
    len: usize,
}

impl<T> Default for BlockVec<T> {
    fn default() -> Self {
        BlockVec {
            blocks: vec![Vec::new()],
            starts: vec![0],
            len: 0,
        }
    }
}

impl<T> FromIterator<T> for BlockVec<T> {
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        BlockVec::from_vec(iter.into_iter().collect())
    }
}

/// `items` cut into blocks of `BLOCK`.
fn chunks<T>(items: Vec<T>) -> Vec<Vec<T>> {
    let mut out = Vec::with_capacity(items.len() / BLOCK + 1);
    let mut items = items.into_iter();
    loop {
        let chunk: Vec<T> = items.by_ref().take(BLOCK).collect();
        if chunk.is_empty() {
            return out;
        }
        out.push(chunk);
    }
}

impl<T> BlockVec<T> {
    /// A store holding `items`, in order.
    pub fn from_vec(items: Vec<T>) -> Self {
        let mut s = BlockVec::default();
        s.splice(0, 0, items);
        s
    }

    /// The number of elements.
    pub fn len(&self) -> usize {
        self.len
    }

    /// Whether there are no elements.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The block holding index `i` and the offset in it.  `i == len` is the
    /// end of the last block.
    fn locate(&self, i: usize) -> (usize, usize) {
        let b = self.starts.partition_point(|&s| s <= i) - 1;
        (b, i - self.starts[b])
    }

    /// Element `i`.
    pub fn get(&self, i: usize) -> Option<&T> {
        if i >= self.len {
            return None;
        }
        let (b, o) = self.locate(i);
        self.blocks[b].get(o)
    }

    /// Element `i`, to change in place.
    pub fn get_mut(&mut self, i: usize) -> Option<&mut T> {
        if i >= self.len {
            return None;
        }
        let (b, o) = self.locate(i);
        self.blocks[b].get_mut(o)
    }

    /// Elements `start..end` (clamped to the store), in order.
    pub fn range(&self, start: usize, end: usize) -> impl DoubleEndedIterator<Item = &T> {
        let end = end.min(self.len);
        let start = start.min(end);
        let (b0, o0) = self.locate(start);
        let (b1, o1) = self.locate(end);
        self.blocks[b0..=b1]
            .iter()
            .enumerate()
            .flat_map(move |(k, block)| {
                let lo = if k == 0 { o0 } else { 0 };
                let hi = if b0 + k == b1 { o1 } else { block.len() };
                block[lo..hi.max(lo)].iter()
            })
    }

    /// Every element, in order.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = &T> {
        self.range(0, self.len)
    }

    /// Replace elements `start..end` (clamped to the store) with `new`,
    /// returning the elements removed, in order.
    pub fn splice(&mut self, start: usize, end: usize, new: Vec<T>) -> Vec<T> {
        let start = start.min(self.len);
        let end = end.clamp(start, self.len);
        let (first, offset) = self.locate(start);

        // Take the removed run out, block by block.
        let mut removed = Vec::with_capacity(end - start);
        let (mut last, mut o) = (first, offset);
        while removed.len() < end - start {
            let take = (self.blocks[last].len() - o).min(end - start - removed.len());
            removed.extend(self.blocks[last].drain(o..o + take));
            if removed.len() < end - start {
                last += 1;
                o = 0;
            }
        }

        self.len = self.len - removed.len() + new.len();
        self.blocks[first].splice(offset..offset, new);
        self.rebalance(first, last);
        removed
    }

    /// Restore the block invariants over blocks `first..=last`, the ones an
    /// edit touched, and renumber from there.
    fn rebalance(&mut self, first: usize, last: usize) {
        // Blocks the removal emptied go, but there is always one block.
        for b in (first..=last).rev() {
            if self.blocks[b].is_empty() && self.blocks.len() > 1 {
                self.blocks.remove(b);
            }
        }
        let mut at = first.min(self.blocks.len() - 1);
        // The block an insertion went into is cut back to size.
        if self.blocks[at].len() > 2 * BLOCK {
            let big = std::mem::take(&mut self.blocks[at]);
            let cut = chunks(big);
            let n = cut.len();
            self.blocks.splice(at..=at, cut);
            at += n - 1;
        }
        // A block left small joins a neighbour: this one and the next, and
        // the one before and this one.
        self.merge_if_small(at);
        if let Some(prev) = at.checked_sub(1) {
            self.merge_if_small(prev);
        }
        let from = first.saturating_sub(1).min(self.blocks.len() - 1);
        self.renumber(from);
    }

    /// Merge blocks `b` and `b + 1` if either is under a quarter of a block
    /// and together they fit in two.
    fn merge_if_small(&mut self, b: usize) {
        if b + 1 >= self.blocks.len() {
            return;
        }
        let (x, y) = (self.blocks[b].len(), self.blocks[b + 1].len());
        if (x < BLOCK / 4 || y < BLOCK / 4) && x + y <= 2 * BLOCK {
            let next = self.blocks.remove(b + 1);
            self.blocks[b].extend(next);
        }
    }

    /// Recompute `starts` from block `from` on.
    fn renumber(&mut self, from: usize) {
        self.starts.truncate(from);
        let mut at = match from.checked_sub(1) {
            Some(prev) => self.starts[prev] + self.blocks[prev].len(),
            None => 0,
        };
        for block in &self.blocks[from..] {
            self.starts.push(at);
            at += block.len();
        }
    }

    /// Insert `item` before element `at`.
    pub fn insert(&mut self, at: usize, item: T) {
        self.splice(at, at, vec![item]);
    }

    /// Remove element `at`, if there is one.
    pub fn remove(&mut self, at: usize) -> Option<T> {
        self.splice(at, at + 1, Vec::new()).pop()
    }

    /// Append `item`.
    pub fn push(&mut self, item: T) {
        self.insert(self.len, item);
    }

    /// The index of the element nearest `hint` for which `pred` holds,
    /// looking outward from `hint` in both directions, so the cost is the
    /// distance from the hint rather than the size of the store.
    pub fn position_near(&self, hint: usize, pred: impl Fn(&T) -> bool) -> Option<usize> {
        let hint = hint.min(self.len);
        let mut up = self.range(hint, self.len).enumerate();
        let mut down = self.range(0, hint).rev().enumerate();
        loop {
            let u = up.next();
            if let Some((k, x)) = u {
                if pred(x) {
                    return Some(hint + k);
                }
            }
            let d = down.next();
            if let Some((k, x)) = d {
                if pred(x) {
                    return Some(hint - 1 - k);
                }
            }
            if u.is_none() && d.is_none() {
                return None;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn items(s: &BlockVec<u32>) -> Vec<u32> {
        s.iter().copied().collect()
    }

    /// The invariants: `starts` numbers the blocks, the lengths add up, and
    /// no block is empty unless it is the only one, or over twice the size.
    fn check<T>(s: &BlockVec<T>) {
        assert_eq!(s.starts.len(), s.blocks.len());
        let mut at = 0;
        for (b, block) in s.blocks.iter().enumerate() {
            assert_eq!(s.starts[b], at);
            assert!(block.len() <= 2 * BLOCK);
            assert!(!block.is_empty() || s.blocks.len() == 1);
            at += block.len();
        }
        assert_eq!(at, s.len());
    }

    #[test]
    fn test_splice_anywhere() {
        let mut s = BlockVec::from_vec(vec![0, 1, 2, 3, 4]);
        assert_eq!(s.splice(1, 3, Vec::new()), [1, 2]);
        assert_eq!(items(&s), [0, 3, 4]);
        s.splice(0, 0, vec![9]);
        assert_eq!(items(&s), [9, 0, 3, 4]);
        s.splice(4, 4, vec![7, 8]);
        assert_eq!(items(&s), [9, 0, 3, 4, 7, 8]);
        s.splice(2, 6, Vec::new());
        assert_eq!(items(&s), [9, 0]);
        assert_eq!(s.get(1), Some(&0));
        assert!(s.get(2).is_none());
        check(&s);
    }

    #[test]
    fn test_range_across_blocks() {
        let s: BlockVec<u32> = (0..5000).collect();
        check(&s);
        assert!(s.blocks.len() > 2);
        let r: Vec<u32> = s.range(1000, 3100).copied().collect();
        assert_eq!(r, (1000..3100).collect::<Vec<_>>());
        assert_eq!(s.range(4998, 99).count(), 0);
        assert_eq!(
            s.range(4998, 9999).copied().collect::<Vec<_>>(),
            [4998, 4999]
        );
        let back: Vec<u32> = s.range(1020, 1030).rev().copied().collect();
        assert_eq!(back, (1020..1030).rev().collect::<Vec<_>>());
    }

    #[test]
    fn test_get_mut_insert_remove_push() {
        let mut s = BlockVec::default();
        s.push(1);
        s.push(3);
        s.insert(1, 2);
        *s.get_mut(0).unwrap() = 10;
        assert_eq!(items(&s), [10, 2, 3]);
        assert_eq!(s.remove(1), Some(2));
        assert_eq!(s.remove(9), None);
        assert_eq!(items(&s), [10, 3]);
        assert!(s.get_mut(2).is_none());
        check(&s);
    }

    #[test]
    fn test_position_near_looks_both_ways() {
        let s: BlockVec<u32> = (0..3000).collect();
        assert_eq!(s.position_near(2500, |&x| x == 6), Some(6));
        assert_eq!(s.position_near(0, |&x| x == 2999), Some(2999));
        assert_eq!(s.position_near(99_999, |&x| x == 5), Some(5));
        assert_eq!(s.position_near(1, |&x| x == 9999), None);
        assert_eq!(BlockVec::<u32>::default().position_near(0, |_| true), None);
    }

    #[test]
    fn test_shrinking_to_nothing_and_back() {
        let mut s: BlockVec<u32> = (0..10_000).collect();
        s.splice(0, 9_990, Vec::new());
        check(&s);
        assert_eq!(items(&s), (9_990..10_000).collect::<Vec<_>>());
        s.splice(0, 10, Vec::new());
        check(&s);
        assert!(s.is_empty());
        s.splice(0, 0, (0..5000).collect());
        check(&s);
        assert_eq!(s.len(), 5000);
    }

    /// Random splices against a `Vec`: same contents, invariants hold.
    #[test]
    fn test_matches_a_vec_under_random_splices() {
        let mut seed: u64 = 0x9e37_79b9_7f4a_7c15;
        let mut rand = move |n: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % (n as u64 + 1)) as usize
        };
        let mut model: Vec<u32> = Vec::new();
        let mut s = BlockVec::default();
        let mut next = 0u32;
        for round in 0..4000 {
            let start = rand(model.len());
            let end =
                start + rand((model.len() - start).min(if round % 50 == 0 { 3000 } else { 40 }));
            let count = if round % 97 == 0 {
                rand(5000)
            } else {
                rand(30)
            };
            let new: Vec<u32> = (next..next + count as u32).collect();
            next += count as u32;
            let want: Vec<u32> = model.splice(start..end, new.clone()).collect();
            assert_eq!(s.splice(start, end, new), want);
            check(&s);
            if round % 100 == 0 {
                assert_eq!(items(&s), model);
            }
        }
        assert_eq!(items(&s), model);
    }

    #[test]
    fn test_moving_to_the_front_is_not_quadratic() {
        // `g/^/m0`: take each element from where it is and put it first.
        let n = 200_000;
        let mut s: BlockVec<u32> = (0..n).collect();
        let start = std::time::Instant::now();
        for i in 1..n as usize {
            let x = s.splice(i, i + 1, Vec::new());
            s.splice(0, 0, x);
        }
        assert!(start.elapsed() < std::time::Duration::from_secs(20));
        assert_eq!(s.get(0), Some(&(n - 1)));
        assert_eq!(s.get(n as usize - 1), Some(&0));
        check(&s);
    }
}
