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
//! Editors splice anywhere.  A plain `Vec` makes every edit near the front
//! move every line after it (`g/re/d` over a large file is quadratic); a
//! gap buffer handles edits that cluster, but not an edit that alternates
//! between two places, which is what `g/^/m0` does: it moves the gap the
//! length of the buffer twice per line.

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
    /// The elements go into blocks as they come, never all into one vector
    /// first.
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        let mut s = BlockVec::default();
        s.splice(0, 0, iter);
        s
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
    /// returning the elements removed, in order.  The new elements go into
    /// blocks as they come, so a long run of them is never held in one
    /// vector as well.
    pub fn splice(&mut self, start: usize, end: usize, new: impl IntoIterator<Item = T>) -> Vec<T> {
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

        // Blocks after the first that the removal emptied go.
        for b in (first + 1..=last).rev() {
            if self.blocks[b].is_empty() {
                self.blocks.remove(b);
            }
        }

        // The new elements go in at `offset` in block `first`: what follows
        // that point is set aside, the block filled up to twice a block,
        // the rest cut into blocks of their own, and what was set aside put
        // back after the last.
        let tail = self.blocks[first].split_off(offset);
        let mut new = new.into_iter();
        let mut added = 0;
        let room = (2 * BLOCK).saturating_sub(self.blocks[first].len());
        for item in new.by_ref().take(room) {
            self.blocks[first].push(item);
            added += 1;
        }
        let mut cut = Vec::new();
        loop {
            let block: Vec<T> = new.by_ref().take(BLOCK).collect();
            if block.is_empty() {
                break;
            }
            added += block.len();
            cut.push(block);
        }
        let last_new = first + cut.len();
        self.blocks.splice(first + 1..first + 1, cut);
        self.blocks[last_new].extend(tail);

        self.len = self.len - removed.len() + added;
        self.rebalance(first, last_new);
        removed
    }

    /// Restore the block invariants around blocks `first..=last`, the ones
    /// an edit touched, and renumber from there.
    fn rebalance(&mut self, first: usize, last: usize) {
        // An emptied block goes, but there is always one block.
        let mut hi = last;
        for b in (first..=last).rev() {
            if self.blocks[b].is_empty() && self.blocks.len() > 1 {
                self.blocks.remove(b);
                hi = hi.saturating_sub(1);
            }
        }
        // The touched blocks and a neighbour on each side.
        let lo = first.saturating_sub(1).min(self.blocks.len() - 1);
        let mut hi = (hi + 1).min(self.blocks.len() - 1);
        // A block grown past twice the size is cut back.
        let mut b = lo;
        while b <= hi {
            if self.blocks[b].len() > 2 * BLOCK {
                let big = std::mem::take(&mut self.blocks[b]);
                let cut = chunks(big);
                let n = cut.len();
                self.blocks.splice(b..=b, cut);
                hi += n - 1;
                b += n;
            } else {
                b += 1;
            }
        }
        // A block left small joins a neighbour.
        let mut b = lo;
        while b < hi {
            if self.merge_if_small(b) {
                hi -= 1;
            } else {
                b += 1;
            }
        }
        self.renumber(lo);
    }

    /// Merge blocks `b` and `b + 1` if either is under a quarter of a block
    /// and together they fit in two; returns whether they were.
    fn merge_if_small(&mut self, b: usize) -> bool {
        if b + 1 >= self.blocks.len() {
            return false;
        }
        let (x, y) = (self.blocks[b].len(), self.blocks[b + 1].len());
        let merge = (x < BLOCK / 4 || y < BLOCK / 4) && x + y <= 2 * BLOCK;
        if merge {
            let next = self.blocks.remove(b + 1);
            self.blocks[b].extend(next);
        }
        merge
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

    /// Splices of every size at every place keep the contents and the
    /// invariants, checked against a plain vector.
    #[test]
    fn test_splices_keep_the_invariants() {
        let mut s: BlockVec<u32> = BlockVec::default();
        let mut model: Vec<u32> = Vec::new();
        // A fixed pseudo-random sequence (xorshift), so the test repeats.
        let mut x: u32 = 2_463_534_242;
        let mut next = |n: usize| {
            x ^= x << 13;
            x ^= x >> 17;
            x ^= x << 5;
            x as usize % n.max(1)
        };
        let mut serial = 0;
        for _ in 0..400 {
            let start = next(model.len() + 1);
            let end = start + next((model.len() - start).min(3000) + 1);
            let n = [0, 1, 7, 300, 1500, 5000][next(6)];
            let new: Vec<u32> = (serial..serial + n as u32).collect();
            serial += n as u32;
            let gone: Vec<u32> = model.splice(start..end, new.iter().copied()).collect();
            assert_eq!(s.splice(start, end, new), gone);
            check(&s);
            assert_eq!(items(&s), model);
        }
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
        s.splice(0, 0, 0..5000);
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
