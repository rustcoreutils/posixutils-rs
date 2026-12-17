//
// Copyright (c) 2024-2026 Hemi Labs, Inc.
//
// This file is part of the posixutils-rs project covered under
// the MIT License.  For the full license text, please see the LICENSE
// file in the root directory of this project.
// SPDX-License-Identifier: MIT
//

use std::cell::UnsafeCell;
use std::mem::MaybeUninit;

use super::array::{Array, Key, KeyIterator, ValueIndex};
use super::value::{AwkRefType, AwkValue, AwkValueVariant};
use crate::program::{Action, Function, OpCode, SourceLocation};

#[cfg_attr(test, derive(Debug))]
#[derive(Clone, PartialEq)]
pub(crate) struct ArrayIterator {
    pub(crate) array: *mut AwkValue,
    pub(crate) iter_var: *mut AwkValue,
    pub(crate) key_iter: KeyIterator,
}

#[cfg_attr(test, derive(Debug))]
#[derive(Clone, PartialEq)]
pub(crate) struct ArrayElementRef {
    pub(crate) array: *mut AwkValue,
    /// Where the element was when the reference was taken; only a hint,
    /// since the code evaluated before the reference is used may change
    /// the array.
    pub(crate) value_index: ValueIndex,
    pub(crate) key: Key,
}

impl ArrayElementRef {
    /// The referenced element, found by its key.
    /// # Safety
    /// `array` has to be valid and dereferencable
    unsafe fn element(&self) -> *mut AwkValue {
        (*self.array)
            .as_array()
            .expect("expected array")
            .element(self.value_index, &self.key)
    }
}

pub(crate) enum StackValue {
    Value(UnsafeCell<AwkValue>),
    ValueRef(*mut AwkValue),
    ArrayElementRef(ArrayElementRef),
    UninitializedRef(*mut AwkValue),
    Iterator(ArrayIterator),
}

impl StackValue {
    /// # Safety
    /// the caller has to ensure that the value is valid and dereferencable
    #[inline(always)]
    pub(crate) unsafe fn value_ref(&mut self) -> &mut AwkValue {
        match self {
            StackValue::Value(val) => val.get_mut(),
            StackValue::ValueRef(val_ref) => &mut **val_ref,
            StackValue::UninitializedRef(val_ref) => &mut **val_ref,
            StackValue::ArrayElementRef(array_element_ref) => &mut *array_element_ref.element(),
            StackValue::Iterator(_) => unreachable!("invalid stack value"),
        }
    }

    /// # Safety
    /// if the `StackValue` is an `ArrayElementRef`, the caller has to ensure that the
    /// array is dereferencable
    #[inline(always)]
    pub(crate) unsafe fn unwrap_ptr(self) -> *mut AwkValue {
        match self {
            StackValue::ValueRef(ptr) => ptr,
            StackValue::UninitializedRef(ptr) => ptr,
            // safe by type invariance
            StackValue::ArrayElementRef(array_element_ref) => unsafe {
                array_element_ref.element()
            },
            _ => unreachable!("expected lvalue"),
        }
    }

    #[inline(always)]
    pub(crate) fn unwrap_array_iterator(self) -> ArrayIterator {
        match self {
            StackValue::Iterator(array_iterator) => array_iterator,
            _ => unreachable!("expected iterator"),
        }
    }

    /// # Safety
    /// pointers inside the `StackValue` have to be valid and dereferencable
    #[inline(always)]
    pub(crate) unsafe fn into_owned(self) -> AwkValue {
        match self {
            StackValue::Value(val) => val.into_inner(),
            StackValue::ValueRef(ref_val) => (*ref_val).clone().into_ref(AwkRefType::None),
            StackValue::UninitializedRef(_) => AwkValue::uninitialized_scalar(),
            StackValue::ArrayElementRef(array_element_ref) => (*array_element_ref.element())
                .clone()
                .into_ref(AwkRefType::None),
            StackValue::Iterator(_) => unreachable!("invalid stack value"),
        }
    }

    /// # Safety
    /// pointers inside the `StackValue` have to be valid and dereferencable
    #[inline(always)]
    pub(crate) unsafe fn ensure_value_is_scalar(&mut self) -> Result<(), String> {
        self.value_ref().ensure_value_is_scalar()
    }

    /// # Safety
    /// `value` has to be a valid pointer at least until the value preceding it
    /// on the stack is popped
    #[inline(always)]
    pub(crate) unsafe fn from_var(value: *mut AwkValue) -> Self {
        let value_ref = &mut *value;
        match &value_ref.value {
            AwkValueVariant::Array(_) => StackValue::ValueRef(value),
            AwkValueVariant::Uninitialized => StackValue::UninitializedRef(value),
            AwkValueVariant::Number(x) => StackValue::Value(UnsafeCell::new(AwkValue {
                value: AwkValueVariant::Number(*x),
                ref_type: AwkRefType::None,
            })),
            _ => StackValue::Value(UnsafeCell::new(value_ref.clone())),
        }
    }

    pub(crate) fn duplicate(&mut self) -> Self {
        match self {
            StackValue::Value(val) => val.get_mut().clone().into(),
            StackValue::ValueRef(val_ref) => StackValue::ValueRef(*val_ref),
            StackValue::UninitializedRef(uninitialized_ref) => {
                StackValue::UninitializedRef(*uninitialized_ref)
            }
            StackValue::ArrayElementRef(array_element_ref) => {
                StackValue::ArrayElementRef(array_element_ref.clone())
            }
            StackValue::Iterator(iterator) => StackValue::Iterator(iterator.clone()),
        }
    }
}

impl From<AwkValue> for StackValue {
    #[inline(always)]
    fn from(value: AwkValue) -> Self {
        StackValue::Value(UnsafeCell::new(value))
    }
}

pub(crate) struct CallFrame<'i> {
    pub(crate) function_name: &'i str,
    pub(crate) source_locations: &'i [SourceLocation],
    pub(crate) bp: usize,
    pub(crate) ip: isize,
    pub(crate) instructions: &'i [OpCode],
}

/// The backing buffer of the operand stack: room for `capacity` uninitialized
/// `StackValue` slots.  Allocated uninitialized so unused pages of a deep
/// stack cost nothing.  Every initialized slot lives in the active `Stack`'s
/// `[0, sp)` range and is dropped by `Stack::drop` before `StackMemory` can
/// be reused or dropped.
pub(crate) struct StackMemory {
    slots: Box<[UnsafeCell<MaybeUninit<StackValue>>]>,
}

impl StackMemory {
    pub(crate) fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        // SAFETY: `UnsafeCell<MaybeUninit<StackValue>>` requires no
        // initialization (every byte pattern is valid for `MaybeUninit`).
        let slots = unsafe {
            Box::<[UnsafeCell<MaybeUninit<StackValue>>]>::new_uninit_slice(capacity).assume_init()
        };
        Self { slots }
    }
}

/// # Invariants
/// - `0 <= bp <= sp <= slots.len()`
/// - slots in `[0, sp)` are initialized `StackValue`s
/// - slots in `[sp, slots.len())` are uninitialized
/// - `slots` is held as a shared slice `&'s [UnsafeCell<...>]` so pushing or
///   popping at `sp` never invalidates raw pointers to `StackValue::Value`
///   slots below `sp` under Stacked Borrows
pub(crate) struct Stack<'i, 's> {
    pub(crate) current_function_name: &'i str,
    pub(crate) ip: isize,
    pub(crate) instructions: &'i [OpCode],
    pub(crate) source_locations: &'i [SourceLocation],
    pub(crate) sp: usize,
    pub(crate) bp: usize,
    slots: &'s [UnsafeCell<MaybeUninit<StackValue>>],
    pub(crate) call_frames: Vec<CallFrame<'i>>,
}

/// Safe interface to work with the program stack.
impl<'i, 's> Stack<'i, 's> {
    /// pops the `StackValue` on top of the stack.
    /// # Returns
    /// The top stack value if there is one. `None` otherwise
    #[inline(always)]
    pub(crate) fn pop(&mut self) -> Option<StackValue> {
        if self.sp != self.bp {
            self.sp -= 1;
            // SAFETY: `slots[self.sp]` was initialized by `push` and is no
            // longer referenced by any slot above it.
            Some(unsafe { (*self.slots[self.sp].get()).assume_init_read() })
        } else {
            None
        }
    }

    /// pushes a StackValue on top of the stack
    /// # Errors
    /// returns an error in case of stack overflow
    /// # Safety
    /// `value` has to be valid at least until the value preceding it is popped
    #[inline(always)]
    pub(crate) unsafe fn push(&mut self, value: StackValue) -> Result<(), String> {
        if self.sp == self.slots.len() {
            Err("stack overflow".to_string())
        } else {
            (*self.slots[self.sp].get()).write(value);
            self.sp += 1;
            Ok(())
        }
    }

    #[inline(always)]
    pub(crate) fn pop_scalar_value(&mut self) -> Result<AwkValue, String> {
        let mut value = self.pop().expect("empty stack");
        // safe by type invariance
        unsafe {
            value.ensure_value_is_scalar()?;
            Ok(value.into_owned())
        }
    }

    /// Pop a scalar value and return its numeric (`f64`) value directly,
    /// avoiding `AwkValue` moves/clones on the common `Number` path.
    #[inline(always)]
    pub(crate) fn pop_f64(&mut self) -> Result<f64, String> {
        let mut sv = self.pop().expect("empty stack");
        if let StackValue::Value(val) = &sv {
            // SAFETY: `sv` is uniquely owned here.
            if let AwkValueVariant::Number(x) = unsafe { &*val.get() }.value {
                return Ok(x);
            }
        }
        // SAFETY: stack values on the operand stack are valid and dereferencable.
        unsafe {
            sv.ensure_value_is_scalar()?;
            Ok(sv.value_ref().scalar_as_f64())
        }
    }

    /// Pop a scalar value and return its truth value directly, avoiding
    /// `AwkValue` moves/clones on the common `Number` path.
    #[inline(always)]
    pub(crate) fn pop_bool(&mut self) -> Result<bool, String> {
        let mut sv = self.pop().expect("empty stack");
        if let StackValue::Value(val) = &sv {
            // SAFETY: `sv` is uniquely owned here.
            if let AwkValueVariant::Number(x) = unsafe { &*val.get() }.value {
                return Ok(x != 0.0);
            }
        }
        // SAFETY: stack values on the operand stack are valid and dereferencable.
        unsafe {
            sv.ensure_value_is_scalar()?;
            Ok(sv.value_ref().scalar_as_bool())
        }
    }

    #[inline(always)]
    pub(crate) fn get_mut_value_ptr(&mut self, index: usize) -> Option<*mut AwkValue> {
        if self.sp - self.bp > index {
            // SAFETY: `self.bp + index < self.sp`, so this slot is initialized.
            let value = unsafe { (*self.slots[self.bp + index].get()).assume_init_ref() };
            match value {
                StackValue::Value(val) => Some(val.get()),
                StackValue::ValueRef(val_ref) => Some(*val_ref),
                StackValue::UninitializedRef(val_ref) => Some(*val_ref),
                _ => unreachable!("invalid stack value"),
            }
        } else {
            None
        }
    }

    /// Unwind remaining frames in LIFO order, dropping all initialized stack
    /// slots and ending any active `for-in` iterators so an early `next`,
    /// `nextfile`, `exit`, or runtime error does not leak memory or
    /// `Array::iterator_count`.
    pub(crate) fn unwind_iterators(&mut self) {
        self.call_frames.clear();
        self.bp = 0;
        while let Some(sv) = self.pop() {
            if let StackValue::Iterator(iter) = sv {
                // SAFETY: values are popped in LIFO order before any local
                // array below them, and globals outlive the stack.
                if let Ok(array) = unsafe { &mut *iter.array }.as_array() {
                    array.end_iterator();
                }
            }
        }
    }

    /// Returns a pointer to local `index` for assigning it as a scalar.  A
    /// parameter that still aliases the caller's unset variable stops
    /// aliasing it here: the caller's variable becomes a scalar, as in gawk,
    /// but what is assigned to the parameter stays local.  If the caller's
    /// variable has meanwhile become an array the alias is kept, and the
    /// assignment reports an array used in scalar context.
    pub(crate) fn local_scalar_ref_ptr(&mut self, index: usize) -> Option<*mut AwkValue> {
        if self.sp - self.bp <= index {
            return None;
        }
        let slot_ptr = self.slots[self.bp + index].get();
        // Inspect through a shared reference first so we do not invalidate
        // any live raw pointer to an existing `StackValue::Value` in this slot.
        if let StackValue::UninitializedRef(caller_var) = unsafe { (*slot_ptr).assume_init_ref() } {
            // valid by stack invariance: the caller's variable outlives this frame
            let caller_var = unsafe { &mut **caller_var };
            match caller_var.value {
                AwkValueVariant::Array(_) => return Some(caller_var),
                AwkValueVariant::Uninitialized => {
                    caller_var.value = AwkValueVariant::UninitializedScalar
                }
                _ => {}
            }
            let local = AwkValue {
                value: caller_var.value.clone(),
                ref_type: AwkRefType::None,
            };
            // SAFETY: this slot held `UninitializedRef` (not `Value`), so no
            // raw pointer aliases inside it.
            unsafe {
                (*slot_ptr).write(StackValue::Value(UnsafeCell::new(local)));
            }
        }
        self.get_mut_value_ptr(index)
    }

    /// Pops the reference on top of the stack as a raw pointer, then the scalar
    /// value under it.
    pub(crate) fn pop_scalar_under_ref_ptr(&mut self) -> Result<(AwkValue, *mut AwkValue), String> {
        let reference = self.pop().expect("empty stack");
        let value = self.pop_scalar_value()?;
        // safe by type invariance: a reference points to a variable, a field
        // or an array element, never to the stack slots popped here
        Ok((value, unsafe { reference.unwrap_ptr() }))
    }

    /// Pops the variable on top of the stack that is used as an array: a
    /// pointer to it, or an error if it holds a scalar's value.
    pub(crate) fn pop_array_ptr(&mut self) -> Result<*mut AwkValue, String> {
        match self.pop().expect("empty stack") {
            StackValue::Value(_) => Err("scalar used in array context".to_string()),
            // safe by type invariance
            reference => Ok(unsafe { reference.unwrap_ptr() }),
        }
    }

    /// Pops the array on top of the stack, see `pop_array_ptr`.
    pub(crate) fn pop_array(&mut self) -> Result<&mut Array, String> {
        // safe by type invariance
        unsafe { &mut *self.pop_array_ptr()? }.as_array()
    }

    pub(crate) fn pop_ref_ptr(&mut self) -> *mut AwkValue {
        // safe by type invariance
        unsafe { self.pop().expect("empty stack").unwrap_ptr() }
    }

    #[inline(always)]
    pub(crate) fn push_value<V: Into<AwkValue>>(&mut self, value: V) -> Result<(), String> {
        // a `StackValue::Value` is always valid, so this is safe
        unsafe { self.push(StackValue::from(value.into())) }
    }

    /// pushes a reference on the stack
    /// # Safety
    /// `value_ptr` has to be safe to access at least until the value preceding it
    /// on the stack is popped.
    #[inline(always)]
    pub(crate) unsafe fn push_ref(&mut self, value_ptr: *mut AwkValue) -> Result<(), String> {
        self.push(StackValue::ValueRef(value_ptr))
    }

    #[inline(always)]
    pub(crate) fn next_instruction(&mut self) -> Option<OpCode> {
        self.instructions.get(self.ip as usize).copied()
    }

    #[inline]
    pub(crate) fn call_function(&mut self, function: &'i Function) {
        assert!(self.sp - self.bp >= function.parameters_count);
        // A parameter bound to the caller's unset variable stays an
        // `UninitializedRef` to it, so that using the parameter as an array
        // makes the caller's variable that array; `local_scalar_ref_ptr`
        // ends the alias when the parameter is assigned as a scalar.
        let new_bp = self.sp - function.parameters_count;
        let caller_frame = CallFrame {
            bp: self.bp,
            ip: self.ip,
            instructions: self.instructions,
            source_locations: self.source_locations,
            function_name: self.current_function_name,
        };
        self.current_function_name = &function.name;
        self.call_frames.push(caller_frame);
        self.bp = new_bp;
        self.ip = 0;
        self.instructions = &function.instructions;
        self.source_locations = &function.debug_info.source_locations;
    }

    #[inline]
    pub(crate) fn restore_caller(&mut self) {
        let caller_frame = self
            .call_frames
            .pop()
            .expect("tried to restore caller when there is none");
        // Pop and drop callee parameters and locals in LIFO order so `[0, sp)`
        // stays the exact initialized region.
        while self.pop().is_some() {}
        self.bp = caller_frame.bp;
        self.instructions = caller_frame.instructions;
        self.source_locations = caller_frame.source_locations;
        self.current_function_name = caller_frame.function_name;
        self.ip = caller_frame.ip;
    }

    pub(crate) fn new(main: &'i Action, memory: &'s mut StackMemory) -> Self {
        Self {
            current_function_name: "<start>",
            instructions: &main.instructions,
            source_locations: &main.debug_info.source_locations,
            ip: 0,
            bp: 0,
            sp: 0,
            slots: &memory.slots,
            call_frames: Vec::new(),
        }
    }
}

impl Drop for Stack<'_, '_> {
    fn drop(&mut self) {
        self.unwind_iterators();
    }
}

pub(crate) enum ExecutionResult {
    Expression(AwkValue),
    Next,
    NextFile,
    /// `exit [status]`; no status keeps that of an earlier `exit status`
    Exit(Option<i32>),
}

impl ExecutionResult {
    /// The truth value of a pattern's result.  A `next`, `nextfile` or
    /// `exit` executed by a function the pattern called is put in `control`,
    /// and the pattern does not match.
    pub(crate) fn pattern_matched(self, control: &mut Option<ExecutionResult>) -> bool {
        match self {
            ExecutionResult::Expression(value) => value.scalar_as_bool(),
            other => {
                *control = Some(other);
                false
            }
        }
    }

    #[cfg(test)]
    pub(crate) fn unwrap_expr(self) -> AwkValue {
        match self {
            ExecutionResult::Expression(value) => value,
            _ => panic!("execution result is not an expression"),
        }
    }
}

macro_rules! numeric_op {
    ($stack:expr, $op:tt) => {
        let rhs = $stack.pop_f64()?;
        let lhs = $stack.pop_f64()?;
        $stack.push_value(lhs $op rhs)?;
    };
}

macro_rules! compare_op {
    ($stack:expr, $convfmt:expr, $op:tt) => {
        let rhs = $stack.pop_scalar_value()?;
        let lhs = $stack.pop_scalar_value()?;
        match (&lhs.value, &rhs.value) {
            (AwkValueVariant::Number(lhs), AwkValueVariant::Number(rhs)) => {
                $stack.push_value(bool_to_f64(lhs $op rhs))?;
            }
            (AwkValueVariant::String(lhs), AwkValueVariant::String(rhs)) => {
              	if lhs.is_numeric && rhs.is_numeric {
									$stack.push_value(bool_to_f64(strtod(lhs) $op strtod(rhs)))?;
              	} else {
                	$stack.push_value(bool_to_f64(
                        crate::charset::compare_strings(lhs, rhs, !matches!(stringify!($op), "==" | "!=")) $op std::cmp::Ordering::Equal
                    ))?;
              	}
            }
            (AwkValueVariant::UninitializedScalar, AwkValueVariant::UninitializedScalar) => {
                $stack.push_value(bool_to_f64(0.0 $op 0.0))?;
            }
            // POSIX awk, Expressions in awk: an uninitialized value (including
            // a nonexistent or empty field) compared with a number is compared
            // numerically.
            (AwkValueVariant::Number(n), AwkValueVariant::UninitializedScalar) => {
                $stack.push_value(bool_to_f64(*n $op 0.0))?;
            }
            (AwkValueVariant::UninitializedScalar, AwkValueVariant::Number(n)) => {
                $stack.push_value(bool_to_f64(0.0 $op *n))?;
            }
            (AwkValueVariant::String(s), AwkValueVariant::Number(x)) if s.is_numeric => {
                $stack.push_value(bool_to_f64(lhs.scalar_as_f64() $op *x))?;
            }
            (AwkValueVariant::Number(x), AwkValueVariant::String(s)) if s.is_numeric => {
                $stack.push_value(bool_to_f64(*x $op rhs.scalar_as_f64()))?;
            }
            (_, _) => {
                let lhs = lhs.scalar_to_string($convfmt)?;
                let rhs = rhs.scalar_to_string($convfmt)?;
                $stack.push_value(bool_to_f64(
                    crate::charset::compare_strings(&lhs, &rhs, !matches!(stringify!($op), "==" | "!=")) $op std::cmp::Ordering::Equal
                ))?;
            }
        }
    };
}

pub(crate) use compare_op;
pub(crate) use numeric_op;
