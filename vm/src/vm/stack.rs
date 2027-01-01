//! The stack: the registers of all the functions that are running.
//!
//! The unchecked access to it is all in this file.  A debug build checks it: only registers up to
//! max may be used, the collector does not look above that.  So a chunk must count every register
//! it uses in input_regs and extra_regs.

use std::ops::RangeInclusive;

use crate::{VMError, VMResult, Value};

/// Size (in elements/Values) of the stack.
pub const STACK_CAP: usize = 64 * 1024;

/// The top register of a call must stay below this.
const STACK_LIMIT: usize = STACK_CAP - 16;

/// The registers that are only for the handling of an error: when the stack is full there is still
/// a place to call the handler and the defers.
const RESERVE: usize = 2048;

pub(super) struct Stack {
    /// STACK_CAP values.  A pointer (not a Box), so the arguments of a builtin can be a slice of
    /// it while the builtin uses the VM, see args.
    vals: *mut Value,
    /// Register 0 of the function that is running, always vals + top.
    registers: *mut Value,
    top: usize,
    /// The top register in use.
    max: usize,
    /// The highest max since the last collection, see check_unused.
    high: usize,
    /// STACK_LIMIT, or less by the RESERVE.
    limit: usize,
}

impl Stack {
    pub fn new() -> Self {
        let vals = vec![Value::Undefined; STACK_CAP].into_boxed_slice();
        let vals = Box::into_raw(vals) as *mut Value;
        Self {
            vals,
            registers: vals,
            top: 0,
            max: 0,
            high: 0,
            limit: STACK_LIMIT - RESERVE,
        }
    }

    #[inline]
    pub fn top(&self) -> usize {
        self.top
    }

    #[inline]
    pub fn max(&self) -> usize {
        self.max
    }

    /// Set where the registers of the function that runs start.
    #[inline]
    pub fn set_top(&mut self, top: usize) {
        self.check(top);
        self.top = top;
        // SAFETY: as in get.
        self.registers = unsafe { self.vals.add(top) };
    }

    #[inline]
    fn check(&self, idx: usize) {
        debug_assert!(
            idx <= self.max,
            "register {idx} (top {}) is not in use, the last one is {}",
            self.top,
            self.max
        );
    }

    /// The register at idx, counted from the bottom of the stack.
    #[inline]
    pub fn get(&self, idx: usize) -> Value {
        self.check(idx);
        // SAFETY: max is always on the stack (see raise_max) and check is that idx is not above it.
        unsafe { *self.vals.add(idx) }
    }

    #[inline]
    pub fn set(&mut self, idx: usize, val: Value) {
        self.check(idx);
        // SAFETY: as in get.
        unsafe { *self.vals.add(idx) = val };
    }

    /// Register idx of the function that is running.
    #[inline]
    pub fn register(&self, idx: usize) -> Value {
        self.check(self.top + idx);
        // SAFETY: as in get.
        unsafe { *self.registers.add(idx) }
    }

    #[inline]
    pub fn set_register(&mut self, idx: usize, val: Value) {
        self.check(self.top + idx);
        // SAFETY: as in get.
        unsafe { *self.registers.add(idx) = val };
    }

    /// All of the stack, also what is not in use.
    pub fn slice(&self) -> &[Value] {
        // SAFETY: vals is STACK_CAP initialized values, and writing them takes a &mut self.
        unsafe { std::slice::from_raw_parts(self.vals, STACK_CAP) }
    }

    /// Copy vals to the registers from start on, they must be in use.
    pub fn copy_in(&mut self, start: usize, vals: &[Value]) {
        assert!(start + vals.len() <= self.max + 1);
        // SAFETY: the registers are on the stack (max is).  vals may be on it too: ptr::copy allows
        // an overlap, and there is no &mut to the registers.
        unsafe { std::ptr::copy(vals.as_ptr(), self.vals.add(start), vals.len()) };
    }

    /// The len registers from start on (from the bottom of the stack), for as long as the caller
    /// likes.
    ///
    /// # Safety
    ///
    /// Nothing may write them (or drop the stack) while the slice is used.
    pub unsafe fn args<'a>(&self, start: usize, len: usize) -> &'a [Value] {
        assert!(start + len <= self.max + 1);
        // SAFETY: they are on the stack (max is), the caller takes care of the rest.
        unsafe { std::slice::from_raw_parts(self.vals.add(start), len) }
    }

    /// Clear the registers in range.
    #[inline]
    pub fn clear(&mut self, range: RangeInclusive<usize>) {
        for idx in range {
            self.set(idx, Value::Undefined);
        }
    }

    /// Lower max (if it is higher) and clear the registers above it.  What is left in one would be
    /// a stale handle when it is in use again, and a closed over variable (a Value::Value) would be
    /// written through by the next function that uses the register.  So every way to leave a
    /// function does this, and all registers above max are Undefined.
    #[inline]
    pub fn lower_max(&mut self, max: usize) {
        self.clear(max + 1..=self.max);
        self.max = self.max.min(max);
    }

    /// Count the registers up to max in, an error if there are not that many.
    #[inline]
    pub fn raise_max(&mut self, max: usize) -> VMResult<()> {
        if max > self.max {
            if max >= self.limit {
                return Err(VMError::new_vm("Stack overflow, the calls are too deep."));
            }
            self.restore_max(max);
        }
        Ok(())
    }

    /// Allow the use of the RESERVE, until free_reserve is called when it is not in use.  Returns
    /// what the limit was, for set_limit.
    pub fn use_reserve(&mut self) -> usize {
        std::mem::replace(&mut self.limit, STACK_LIMIT)
    }

    pub fn set_limit(&mut self, limit: usize) {
        self.limit = limit;
    }

    pub fn is_reserve_used(&self) -> bool {
        self.limit == STACK_LIMIT
    }

    pub fn free_reserve(&mut self) {
        if self.top < STACK_LIMIT - RESERVE {
            self.limit = STACK_LIMIT - RESERVE;
        }
    }

    /// Set max to what it was before a call.  This can be lower than the call frame, that of a
    /// defer is past the registers of the function.
    #[inline]
    pub fn restore_max(&mut self, max: usize) {
        if max < self.max {
            self.lower_max(max);
        } else {
            debug_assert!(max < STACK_LIMIT);
            self.max = max;
            self.high = self.high.max(max);
        }
    }

    /// For a collection: the registers above max are Undefined, or there is a bug.  If strict that
    /// is a panic, else clear them: no stale handle may stay behind.
    pub fn check_unused(&mut self, strict: bool) {
        for idx in self.max + 1..=self.high {
            // SAFETY: high is below STACK_LIMIT.
            let reg = unsafe { &mut *self.vals.add(idx) };
            if strict && !matches!(reg, Value::Undefined) {
                panic!("Register {idx} is not in use and still has {reg:?}!");
            }
            *reg = Value::Undefined;
        }
        self.high = self.max;
    }
}

impl Drop for Stack {
    fn drop(&mut self) {
        let vals = std::ptr::slice_from_raw_parts_mut(self.vals, STACK_CAP);
        // SAFETY: from the Box in new.
        drop(unsafe { Box::from_raw(vals) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_registers_above_max_are_undefined() {
        let mut stack = Stack::new();
        for (max, lower) in [(5, 2), (5, 5), (9, 0), (3, 1)] {
            stack.raise_max(max).unwrap();
            stack.copy_in(0, &vec![Value::True; max + 1]);
            stack.restore_max(lower);
            assert!(stack.slice()[..=lower].iter().all(|v| *v == Value::True));
            assert!(stack.slice()[lower + 1..].iter().all(|v| v.is_undef()));
            stack.check_unused(true);
        }
        stack.restore_max(4);
        assert_eq!(stack.max(), 4);
        assert!(stack.raise_max(STACK_LIMIT).is_err());
        assert_eq!(stack.max(), 4);

        let reserved = STACK_LIMIT - 1;
        assert!(stack.raise_max(reserved).is_err());
        stack.use_reserve();
        stack.raise_max(reserved).unwrap();
        stack.set_top(reserved);
        stack.free_reserve();
        stack.set_top(0);
        stack.lower_max(4);
        stack.raise_max(reserved).unwrap();
        stack.lower_max(4);
        stack.free_reserve();
        assert!(stack.raise_max(reserved).is_err());
    }

    /// A stack with something left in a register above those in use, as a bug could do.
    fn with_stale_register() -> Stack {
        let mut stack = Stack::new();
        stack.raise_max(5).unwrap();
        stack.set(5, Value::True);
        stack.max = 0;
        stack
    }

    #[test]
    fn test_a_collection_clears_a_stale_register() {
        let mut stack = with_stale_register();
        stack.check_unused(false);
        assert_eq!(stack.slice()[5], Value::Undefined);
    }

    #[test]
    #[should_panic(expected = "Register 5 is not in use")]
    fn test_strict_finds_a_stale_register() {
        with_stale_register().check_unused(true);
    }

    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "register 3 (top 1) is not in use")]
    fn test_registers_are_checked() {
        let mut stack = Stack::new();
        stack.raise_max(2).unwrap();
        stack.set_top(1);
        stack.register(2);
    }
}
