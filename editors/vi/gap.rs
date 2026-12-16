//
// Copyright (c) 2026 Jeff Garzik
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

//! A gap buffer: the line store both `ed` and `vi` keep their text in.
//!
//! One array with a run of empty slots (the gap) where the last edit was.
//! An edit at the gap is O(1) per element; moving the gap is one slice
//! rotation over the distance moved.  Editors' edits cluster around a
//! moving position -- a `:g` walks down the buffer, text input stays on one
//! line -- and with a plain `Vec` every edit near the front moved every
//! line after it, so `g/re/d` over a large file was quadratic.

/// A sequence of `T` held as a gap buffer.  Indices count from 0 and skip
/// the gap, so callers see an ordinary sequence.
#[derive(Debug)]
pub struct GapVec<T> {
    /// Elements, with `None` in the gap `gap_start..gap_end` and nowhere else.
    slots: Vec<Option<T>>,
    gap_start: usize,
    gap_end: usize,
}

impl<T> Default for GapVec<T> {
    fn default() -> Self {
        GapVec {
            slots: Vec::new(),
            gap_start: 0,
            gap_end: 0,
        }
    }
}

/// A copy holds the live elements alone: copying the gap too would make a
/// copy cost what the store once held.
impl<T: Clone> Clone for GapVec<T> {
    fn clone(&self) -> Self {
        GapVec::from_vec(self.iter().cloned().collect())
    }
}

impl<T> FromIterator<T> for GapVec<T> {
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        GapVec::from_vec(iter.into_iter().collect())
    }
}

impl<T> GapVec<T> {
    /// A store holding `items`, in order, with the gap at the end.
    pub fn from_vec(items: Vec<T>) -> Self {
        let len = items.len();
        GapVec {
            slots: items.into_iter().map(Some).collect(),
            gap_start: len,
            gap_end: len,
        }
    }

    fn gap_len(&self) -> usize {
        self.gap_end - self.gap_start
    }

    /// The number of elements.
    pub fn len(&self) -> usize {
        self.slots.len() - self.gap_len()
    }

    /// Whether there are no elements.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The slot holding element `i`.
    fn slot(&self, i: usize) -> usize {
        if i < self.gap_start {
            i
        } else {
            i + self.gap_len()
        }
    }

    /// Element `i`.
    pub fn get(&self, i: usize) -> Option<&T> {
        if i >= self.len() {
            return None;
        }
        self.slots[self.slot(i)].as_ref()
    }

    /// Element `i`, to change in place.
    pub fn get_mut(&mut self, i: usize) -> Option<&mut T> {
        if i >= self.len() {
            return None;
        }
        let slot = self.slot(i);
        self.slots[slot].as_mut()
    }

    /// Elements `start..end` (clamped to the store), in order: the part
    /// before the gap, then the part after it.
    pub fn range(&self, start: usize, end: usize) -> impl DoubleEndedIterator<Item = &T> {
        let end = end.min(self.len());
        let start = start.min(end);
        let split = self.gap_start.clamp(start, end);
        let after = self.slot(split)..self.slot(end).max(self.slot(split));
        self.slots[start..split]
            .iter()
            .chain(self.slots[after].iter())
            .flatten()
    }

    /// Every element, in order.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = &T> {
        self.range(0, self.len())
    }

    /// Put the gap before element `at`.
    fn move_gap(&mut self, at: usize) {
        let at = at.min(self.len());
        let gap = self.gap_len();
        if at < self.gap_start {
            // [elements at..gap_start][gap] -> [gap][elements]
            self.slots[at..self.gap_end].rotate_right(gap);
        } else if at > self.gap_start {
            // [gap][elements gap_end..] -> [elements][gap]
            self.slots[self.gap_start..at + gap].rotate_left(gap);
        }
        self.gap_start = at;
        self.gap_end = at + gap;
    }

    /// Make the gap at least `n` slots long, growing it geometrically.
    fn reserve_gap(&mut self, n: usize) {
        if self.gap_len() < n {
            let extra = n.max(self.slots.len() / 2).max(16);
            self.slots.splice(
                self.gap_end..self.gap_end,
                std::iter::repeat_with(|| None).take(extra),
            );
            self.gap_end += extra;
        }
    }

    /// Replace elements `start..end` (clamped to the store) with `new`,
    /// returning the elements removed, in order.
    pub fn splice(&mut self, start: usize, end: usize, new: Vec<T>) -> Vec<T> {
        let start = start.min(self.len());
        self.move_gap(start);
        let count = end.saturating_sub(start).min(self.len() - start);
        let removed = self.slots[self.gap_end..self.gap_end + count]
            .iter_mut()
            .filter_map(Option::take)
            .collect();
        self.gap_end += count;
        // A store that was once large and has shrunk keeps no more than a
        // gap the size of what is left.
        if self.gap_len() > 2 * self.len() + 1024 {
            self.compact();
            self.move_gap(start);
        }
        self.reserve_gap(new.len());
        for item in new {
            self.slots[self.gap_start] = Some(item);
            self.gap_start += 1;
        }
        removed
    }

    /// Drop the gap's slots.
    fn compact(&mut self) {
        self.slots.drain(self.gap_start..self.gap_end);
        self.gap_end = self.gap_start;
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
        let len = self.len();
        self.insert(len, item);
    }

    /// The index of the element nearest `hint` for which `pred` holds,
    /// looking outward from `hint` in both directions, so the cost is the
    /// distance from the hint rather than the size of the store.
    pub fn position_near(&self, hint: usize, pred: impl Fn(&T) -> bool) -> Option<usize> {
        let len = self.len();
        if len == 0 {
            return None;
        }
        let hint = hint.min(len - 1);
        let hit = |i: usize| self.get(i).is_some_and(&pred);
        for d in 0..len {
            let (up, down) = (hint.checked_add(d), hint.checked_sub(d));
            if up.is_some_and(|i| i < len && hit(i)) {
                return up;
            }
            if d > 0 && down.is_some_and(hit) {
                return down;
            }
            if up.is_none_or(|i| i >= len) && down.is_none() {
                break;
            }
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn items(s: &GapVec<u32>) -> Vec<u32> {
        s.iter().copied().collect()
    }

    #[test]
    fn test_splice_anywhere() {
        let mut s = GapVec::from_vec(vec![0, 1, 2, 3, 4]);
        assert_eq!(s.splice(1, 3, Vec::new()), [1, 2]);
        assert_eq!(items(&s), [0, 3, 4]);
        // The gap now sits at 1; edit behind it, then past the end.
        s.splice(0, 0, vec![9]);
        assert_eq!(items(&s), [9, 0, 3, 4]);
        s.splice(4, 4, vec![7, 8]);
        assert_eq!(items(&s), [9, 0, 3, 4, 7, 8]);
        s.splice(2, 6, Vec::new());
        assert_eq!(items(&s), [9, 0]);
        assert_eq!(s.get(1), Some(&0));
        assert!(s.get(2).is_none());
    }

    #[test]
    fn test_range_straddles_the_gap() {
        let mut s = GapVec::from_vec(vec![0, 1, 2, 3, 4, 5]);
        s.splice(3, 3, Vec::new()); // gap at 3
        assert_eq!(s.range(1, 5).copied().collect::<Vec<_>>(), [1, 2, 3, 4]);
        assert_eq!(s.range(4, 99).copied().collect::<Vec<_>>(), [4, 5]);
        assert_eq!(s.range(5, 2).count(), 0);
        assert_eq!(
            s.iter().rev().copied().collect::<Vec<_>>(),
            [5, 4, 3, 2, 1, 0]
        );
    }

    #[test]
    fn test_get_mut_insert_remove_push() {
        let mut s = GapVec::default();
        s.push(1);
        s.push(3);
        s.insert(1, 2);
        *s.get_mut(0).unwrap() = 10;
        assert_eq!(items(&s), [10, 2, 3]);
        assert_eq!(s.remove(1), Some(2));
        assert_eq!(s.remove(9), None);
        assert_eq!(items(&s), [10, 3]);
        assert!(s.get_mut(2).is_none());
    }

    #[test]
    fn test_position_near_looks_both_ways() {
        let mut s = GapVec::from_vec(vec![5, 6, 7, 8]);
        s.splice(2, 2, Vec::new());
        assert_eq!(s.position_near(3, |&x| x == 6), Some(1));
        assert_eq!(s.position_near(0, |&x| x == 8), Some(3));
        assert_eq!(s.position_near(99, |&x| x == 5), Some(0));
        assert_eq!(s.position_near(1, |&x| x == 9), None);
        assert_eq!(GapVec::<u32>::default().position_near(0, |_| true), None);
    }

    #[test]
    fn test_shrinking_releases_the_gap() {
        let mut s: GapVec<u32> = (0..10_000).collect();
        s.splice(0, 9_990, Vec::new());
        assert_eq!(s.len(), 10);
        assert!(s.slots.len() < 2_000);
        assert_eq!(items(&s), (9_990..10_000).collect::<Vec<_>>());
    }

    #[test]
    fn test_clone_keeps_live_elements_only() {
        let mut s: GapVec<u32> = (0..100).collect();
        s.splice(10, 90, Vec::new());
        let c = s.clone();
        assert_eq!(items(&c), items(&s));
        assert_eq!(c.slots.len(), 20);
    }
}
