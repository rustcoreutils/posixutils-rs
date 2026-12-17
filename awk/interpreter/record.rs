//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::cell::{Cell, RefCell};
use std::fmt::Write;
use std::rc::Rc;

use super::string::AwkString;
use super::value::{AwkRefType, AwkValue, AwkValueRef, AwkValueVariant};
use super::{maybe_numeric_string, GlobalEnv};
use crate::regex::Regex;

#[derive(Clone)]
pub(crate) enum FieldSeparator {
    Default,
    Char(char),
    /// Single-character FS in paragraph mode (RS == ""), where `<newline>` is
    /// always a field separator alongside the character itself (POSIX awk,
    /// Variables and Special Variables).
    CharOrNewline(char),
    Ere(Rc<Regex>),
    Null,
}

/// Build the stored value for field `index` from its text. POSIX awk, Variables
/// and Special Variables: a field created from `$0`/FS that "does not contain
/// any characters" has the uninitialized value (so e.g. an empty field compares
/// numerically equal to 0), while a non-empty field is a (possibly numeric)
/// string.
fn make_field(value: AwkString, index: u32) -> AwkValue {
    if value.is_empty() {
        AwkValue::uninitialized_scalar().into_ref(AwkRefType::Field(index))
    } else {
        AwkValue::field_ref(value, index)
    }
}

/// Splits a record into fields and calls the provided closure for each field.
/// If the record is a numeric string, fields will be numeric strings if appropriate.
pub(crate) fn split_record<S: FnMut(usize, AwkString) -> Result<(), String>>(
    record: &str,
    field_separator: &FieldSeparator,
    mut store_result: S,
) -> Result<(), String> {
    let string = |s: &str| -> AwkString { maybe_numeric_string(s) };
    match field_separator {
        // POSIX: fields are separated by sequences of <blank> and <newline>
        // characters; a carriage return or form feed is part of a field
        FieldSeparator::Default => record
            .split([' ', '\t', '\n'])
            .filter(|s| !s.is_empty())
            .enumerate()
            .try_for_each(|(i, s)| store_result(i, string(s))),
        FieldSeparator::Char(c) => record
            .split(*c)
            .enumerate()
            .try_for_each(|(i, s)| store_result(i, string(s))),
        FieldSeparator::CharOrNewline(c) => record
            .split([*c, '\n'])
            .enumerate()
            .try_for_each(|(i, s)| store_result(i, string(s))),
        FieldSeparator::Ere(re) => {
            let mut split_start = 0;
            let mut index = 0;
            // An empty match separates nothing (gawk and mawk agree).
            let separators = re.match_locations(record).filter(|m| m.start != m.end);
            for separator_range in separators {
                store_result(index, string(&record[split_start..separator_range.start]))?;
                split_start = separator_range.end;
                index += 1;
            }
            store_result(index, string(&record[split_start..]))
        }
        FieldSeparator::Null => record.chars().enumerate().try_for_each(|(i, c)| {
            let mut s = String::new();
            s.push(c);
            store_result(i, string(&s))
        }),
    }
}

impl TryFrom<AwkString> for FieldSeparator {
    type Error = String;

    fn try_from(value: AwkString) -> Result<Self, Self::Error> {
        if value.is_empty() {
            // POSIX leaves a null FS "unspecified"; like gawk we split the
            // record into individual characters (one field per character).
            Ok(FieldSeparator::Null)
        } else if value.as_str() == " " {
            Ok(FieldSeparator::Default)
        } else {
            let mut chars = value.chars();
            match (chars.next(), chars.next()) {
                (Some(c), None) => Ok(FieldSeparator::Char(c)),
                _ => {
                    let ere = Regex::new(value.try_into()?)?;
                    Ok(FieldSeparator::Ere(Rc::from(ere)))
                }
            }
        }
    }
}

pub(crate) enum FieldsState {
    RecordChanged,
    FieldChanged { changed_field: usize },
    NfChanged,
    Ok,
}

pub(crate) struct Record {
    /// Field storage, grown on demand. Each field lives in its own `Box`, so a
    /// raw pointer obtained from a cell stays valid even when the outer `Vec` is
    /// reallocated by a later growth — the operand stack holds such pointers
    /// across opcodes. Index 0 is `$0`; index `i` is `$i`. (The boxing is load
    /// bearing for pointer stability, so `clippy::vec_box` does not apply.)
    #[allow(clippy::vec_box)]
    fields: RefCell<Vec<Box<AwkValueRef>>>,
    pub(crate) last_field: RefCell<usize>,
    /// The most fields a record had when split from its text, which bounds
    /// the fields an assignment may create (see [`Self::check_growth`]).
    split_fields: Cell<usize>,
    /// Whether `fields[1..=last_field]` reflect the current `$0`. False after
    /// reading a new record or assigning `$0`, until a numbered field or `NF`
    /// is actually accessed (lazy field splitting per POSIX awk, Variables and
    /// Special Variables).
    fields_split: Cell<bool>,
    /// Snapshot of the effective `FS` at the time `$0` was read or assigned,
    /// used when lazy splitting runs later even if `FS` has since changed.
    pending_fs: RefCell<Option<FieldSeparator>>,
}

impl Record {
    /// Ceiling on the field index (that of gawk); `AwkRefType::Field`
    /// holds it in a `u32`.
    pub(crate) const MAX_FIELDS: usize = i32::MAX as usize;

    /// How far past the most fields a split record has had an assignment
    /// to a field or to NF may create fields: the record's storage holds
    /// every field up to the last, so `NF = 2e9`, or many smaller steps,
    /// would otherwise allocate billions of them.  A record split from its
    /// text may have any number, as the text's size bounds them.
    const MAX_CREATED_FIELDS: usize = 1 << 20;

    /// An error if making `index` the last field would create a field more
    /// than [`Self::MAX_CREATED_FIELDS`] past the most fields a split
    /// record has had.
    pub(crate) fn check_growth(&self, index: usize) -> Result<(), String> {
        if index > self.split_fields.get() + Self::MAX_CREATED_FIELDS {
            Err(format!("attempt to create field {index}"))
        } else {
            Ok(())
        }
    }

    fn new_field_cell(index: usize) -> Box<AwkValueRef> {
        Box::new(AwkValueRef::new(
            AwkValue::uninitialized_scalar().into_ref(AwkRefType::Field(index as u32)),
        ))
    }

    /// Split `record` into `fields` (in place, reusing existing boxes), so the
    /// record has its numbered fields plus `$0`, assigning each from the split
    /// values. Surplus fields from a previous longer record are cleared to the
    /// uninitialized value via [`Self::clear_fields_above`]; the boxed storage
    /// is retained (high-water mark), not dropped, so any stack-held raw field
    /// pointers remain valid. Returns the new last field index (NF).
    #[allow(clippy::vec_box)] // boxed for pointer stability; see `fields`
    fn fill_fields(
        fields: &mut Vec<Box<AwkValueRef>>,
        record: &str,
        field_separator: &FieldSeparator,
        previous_last_field: usize,
    ) -> Result<usize, String> {
        let mut last_field = 0;
        split_record(record, field_separator, |i, s| {
            let field_index = i + 1;
            if field_index > Record::MAX_FIELDS {
                return Err("too many fields".to_string());
            }
            while fields.len() <= field_index {
                let next = fields.len();
                fields.push(Record::new_field_cell(next));
            }
            // SAFETY: fields[field_index] is a boxed UnsafeCell; writing via
            // `.get()` preserves any raw field pointers held on the stack.
            unsafe {
                *fields[field_index].get() = make_field(s, field_index as u32);
            }
            last_field = field_index;
            Ok(())
        })?;
        Self::clear_fields_above(fields, last_field, previous_last_field);
        Ok(last_field)
    }

    /// Reset fields `new_last + 1 ..= previous_last` to the uninitialized value
    /// (the fields a now-shorter record no longer has). The boxes are kept, not
    /// dropped — a pointer to one may still be live on the operand stack (e.g.
    /// `$9 = ($0 = "a b")`), so dropping it would dangle that pointer; storage
    /// therefore grows to a high-water mark but never shrinks. Only fields up to
    /// `previous_last` are touched, since everything above it is already
    /// uninitialized.
    fn clear_fields_above(fields: &[Box<AwkValueRef>], new_last: usize, previous_last: usize) {
        let upper = previous_last.min(fields.len().saturating_sub(1));
        for (idx, cell) in fields.iter().enumerate().take(upper + 1).skip(new_last + 1) {
            // SAFETY: see `fill_fields`.
            unsafe {
                *cell.get() =
                    AwkValue::uninitialized_scalar().into_ref(AwkRefType::Field(idx as u32));
            }
        }
    }

    /// Pointer to field `index`, growing the backing storage with uninitialized
    /// fields if necessary so the slot exists (used for lvalues like `$n = …`).
    /// The returned pointer is stable across later growth (boxed cell).
    pub(crate) fn field_ref_ptr(&self, index: usize) -> *mut AwkValue {
        let mut fields = self.fields.borrow_mut();
        while fields.len() <= index {
            let next = fields.len();
            fields.push(Self::new_field_cell(next));
        }
        fields[index].get()
    }

    /// A clone of field `index` for reading. A reference to a nonexistent field
    /// (beyond the current record) yields the uninitialized value and does NOT
    /// create the field, per POSIX.
    pub(crate) fn read_field(&self, index: usize) -> AwkValue {
        let fields = self.fields.borrow();
        match fields.get(index) {
            // safe: fields are never arrays
            Some(cell) => unsafe { (*cell.get()).clone() },
            None => AwkValue::uninitialized_scalar().into_ref(AwkRefType::Field(index as u32)),
        }
    }

    /// Match `ere` against the current `$0` text without cloning `$0`.
    pub(crate) fn matches_ere(&self, ere: &Regex) -> bool {
        let fields = self.fields.borrow();
        // SAFETY: fields[0] is always initialized and holds a String or
        // UninitializedScalar; no mutable alias to fields[0] exists here.
        match unsafe { &(*fields[0].get()).value } {
            AwkValueVariant::String(s) => ere.matches(s.as_str()),
            AwkValueVariant::UninitializedScalar => ere.matches(""),
            _ => unreachable!("$0 must be a string or uninitialized scalar"),
        }
    }

    #[inline(always)]
    pub(crate) fn is_split(&self) -> bool {
        self.fields_split.get()
    }

    /// Replace `$0` with `record` and snapshot `field_separator` for lazy
    /// field splitting when a numbered field or `NF` is later accessed.
    pub(crate) fn reset(&mut self, record: String, field_separator: &FieldSeparator) {
        let record = maybe_numeric_string(record);
        *self.fields.get_mut()[0].get_mut() = AwkValue::field_ref(record, 0);
        *self.pending_fs.get_mut() = Some(field_separator.clone());
        self.fields_split.set(false);
    }

    /// Mark `$0` as modified after an assignment to `$0` (e.g. `$0 = ...`,
    /// `sub`/`gsub` on `$0`, or `getline`) and snapshot `FS` for lazy splitting.
    pub(crate) fn mark_dirty(&self, global_env: &mut GlobalEnv) -> Result<(), String> {
        {
            let fields = self.fields.borrow();
            // SAFETY: no mutable reference to fields[0] is active.
            let cell = unsafe { &mut *fields[0].get() };
            if !matches!(cell.value, AwkValueVariant::String(_)) {
                let s = cell.clone().scalar_to_string(&global_env.convfmt)?;
                cell.value = AwkValueVariant::String(s);
            }
        }
        let fs = global_env.effective_fs()?.clone();
        *self.pending_fs.borrow_mut() = Some(fs);
        self.fields_split.set(false);
        Ok(())
    }

    /// Split `$0` into numbered fields using the snapshotted `FS` if it has
    /// not yet been split. Returns `Ok(Some(nf))` when a split was performed
    /// (so the caller can sync `NF`) or `Ok(None)` if already split.
    pub(crate) fn ensure_split(&self) -> Result<Option<usize>, String> {
        if self.fields_split.get() {
            return Ok(None);
        }
        let previous_last_field = *self.last_field.borrow();
        let mut fields = self.fields.borrow_mut();
        // Move `$0`'s value out temporarily so `fill_fields` can borrow `&str`
        // while mutating `fields` without cloning `$0`.
        let record_val = unsafe {
            std::mem::replace(
                &mut (*fields[0].get()).value,
                AwkValueVariant::UninitializedScalar,
            )
        };
        let record_str = match &record_val {
            AwkValueVariant::String(s) => s.as_str(),
            AwkValueVariant::UninitializedScalar => "",
            _ => unreachable!("$0 must be a string or uninitialized scalar"),
        };
        let split_res = {
            let pending_fs = self.pending_fs.borrow();
            let fs = pending_fs
                .as_ref()
                .expect("pending_fs must be set when !fields_split");
            Self::fill_fields(&mut fields, record_str, fs, previous_last_field)
        };
        // Always restore `$0` before propagating any error.
        unsafe {
            (*fields[0].get()).value = record_val;
        }
        let last_field = split_res?;
        self.split_fields
            .set(self.split_fields.get().max(last_field));
        drop(fields);
        *self.last_field.borrow_mut() = last_field;
        *self.pending_fs.borrow_mut() = None;
        self.fields_split.set(true);
        Ok(Some(last_field))
    }

    /// # Safety
    /// The caller has to ensure that there are no active references to the fields
    pub(crate) unsafe fn recompute_record(
        &self,
        global_env: &GlobalEnv,
        last_field: usize,
        truncate_fields: bool,
    ) -> Result<(), String> {
        debug_assert!(self.fields_split.get());
        if last_field > Self::MAX_FIELDS {
            return Err("too many fields".to_string());
        }
        self.check_growth(last_field)?;
        let previous_last_field = *self.last_field.borrow();
        let last_field = if truncate_fields {
            // NF was assigned: the record now has exactly `last_field` fields.
            last_field
        } else {
            previous_last_field.max(last_field)
        };
        // Ensure the backing storage spans the (possibly grown) field range, and
        // clear any surplus fields when NF shrank the record.
        {
            let mut fields = self.fields.borrow_mut();
            while fields.len() <= last_field {
                let next = fields.len();
                fields.push(Self::new_field_cell(next));
            }
            if truncate_fields {
                Self::clear_fields_above(fields.as_slice(), last_field, previous_last_field);
            }
        }
        if last_field == 0 {
            let record_str = maybe_numeric_string(String::new());
            *self.fields.borrow()[0].get() = AwkValue::field_ref(record_str, 0);
            *self.last_field.borrow_mut() = 0;
            return Ok(());
        }
        let mut new_record = String::new();
        {
            let fields = self.fields.borrow();
            for cell in fields.iter().skip(1).take(last_field - 1) {
                let field_str = (*cell.get())
                    .clone()
                    .scalar_to_string(&global_env.convfmt)?;
                write!(new_record, "{}{}", field_str, global_env.ofs)
                    .expect("error writing to string");
            }
            let last_field_str = (*fields[last_field].get())
                .clone()
                .scalar_to_string(&global_env.convfmt)?;
            write!(new_record, "{}", last_field_str).expect("error writing to string");
        }
        // the spec doesn't specify if a recomputed record should be a numeric string.
        // Most other implementations don't really handle this case. Here we just
        // mark it as a numeric string if appropriate
        let record_str = maybe_numeric_string(new_record);
        *self.fields.borrow()[0].get() = AwkValue::field_ref(record_str, 0);
        *self.last_field.borrow_mut() = last_field;
        Ok(())
    }

    pub(crate) fn get_last_field(&self) -> usize {
        *self.last_field.borrow()
    }

    /// Test-only accessor returning a clone of field `index`.
    #[cfg(test)]
    pub(crate) fn field(&self, index: usize) -> AwkValue {
        self.read_field(index)
    }
}

impl Default for Record {
    fn default() -> Self {
        // Only `$0` is allocated up front; numbered fields grow on demand.
        let fields = vec![Record::new_field_cell(0)];
        Self {
            fields: RefCell::new(fields),
            last_field: 0.into(),
            split_fields: 0.into(),
            fields_split: Cell::new(true),
            pending_fs: RefCell::new(None),
        }
    }
}

/// The field number the value `number` of a `$` expression designates,
/// truncated toward zero; a negative one, or one past the limit, is an
/// error.  (POSIX leaves anything but a non-negative integer unspecified;
/// gawk and mawk make a negative one fatal.)
pub(crate) fn record_index(number: f64) -> Result<usize, String> {
    let number = number.trunc();
    if number < 0.0 || number > Record::MAX_FIELDS as f64 {
        // a huge number in exponent form, not with all its digits
        let text = if number.abs() < 1e15 {
            format!("{number}")
        } else {
            format!("{number:e}")
        };
        Err(format!("attempt to access field {text}"))
    } else {
        // NaN converts to 0
        Ok(number as usize)
    }
}
