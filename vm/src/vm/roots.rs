//! The roots: all the heap values the VM itself holds, a collection starts from them.
//!
//! They are not in GVm but in a struct next to the heap, so the heap can allocate (and collect) while
//! it borrows them.  A field of GVm that can hold a heap value belongs here, and in mark.  (ENV is
//! not marked: what it holds must be Rooted.)

use std::sync::Arc;

use super::rooted::RootTable;
use super::stack::Stack;
use crate::{CallFrame, Chunk, Defer, Globals, Heap, Value};

/// A chunk execute_chunk or call_value is running, and the state of the code around it to restore after.
pub(super) struct Nested {
    /// The call to a builtin that runs it, 0 for Rust code outside of one.
    pub call_id: usize,
    /// Different for each run, a continuation brings its own back.
    pub run_id: usize,
    /// The outermost chunk running, no frame or this_fn holds it.
    pub chunk: Arc<Chunk>,
    /// The first register of the run.
    pub first: usize,
    pub stack_top: usize,
    pub stack_max: usize,
    pub ip: *const u8,
    pub current_ip: *const u8,
    pub this_fn: Option<Value>,
    pub on_error: Option<Value>,
    pub defers: Vec<Defer>,
}

/// A call to a continuation that was captured outside the builtin it is called in.
pub(super) struct Unwind {
    pub continuation: Value,
    pub arg: Value,
    /// The run (its number in nested) that makes the call.
    pub depth: usize,
}

pub(super) struct Roots {
    pub globals: Globals,
    pub stack: Stack,
    pub this_fn: Option<Value>,
    pub on_error: Option<Value>,
    pub defers: Vec<Defer>,
    pub err_frame: Option<CallFrame>,
    /// What execute_chunk and call_value are running.
    pub nested: Vec<Nested>,
    /// Set while an error with UNWIND_KEY goes up.
    pub unwind: Option<Unwind>,
    /// Values Rust code holds, see scope.rs.
    pub kept: Vec<Value>,
    /// Values rooted by GVm::root.
    pub rooted: RootTable,
}

impl Roots {
    pub fn new() -> Self {
        Self {
            globals: Globals::new(),
            stack: Stack::new(),
            this_fn: None,
            on_error: None,
            defers: Vec::new(),
            err_frame: None,
            nested: Vec::new(),
            unwind: None,
            kept: Vec::new(),
            rooted: RootTable::default(),
        }
    }

    pub fn mark(&mut self, heap: &mut Heap) {
        // No `..`: a new field has to be looked at here.
        let Self {
            globals,
            stack,
            this_fn,
            on_error,
            defers,
            err_frame,
            nested,
            unwind,
            kept,
            rooted,
        } = self;
        globals.mark(heap);
        // At rest register 0 holds the last result.
        let registers = &stack.slice()[..=stack.max()];
        for val in registers
            .iter()
            .chain(&*this_fn)
            .chain(&*on_error)
            .chain(defers.iter().map(|defer| &defer.lambda))
            .chain(&*kept)
        {
            heap.mark(*val);
        }
        stack.check_unused(heap.is_stress());
        // Only the debugger needs this one.
        if let Some(frame) = err_frame {
            heap.mark_call_frame(frame);
        }
        for Nested {
            chunk,
            this_fn,
            on_error,
            defers,
            call_id: _,
            run_id: _,
            first: _,
            stack_top: _,
            stack_max: _,
            ip: _,
            current_ip: _,
        } in nested
        {
            heap.mark_chunk(chunk);
            let defers = defers.iter().map(|defer| &defer.lambda);
            for val in this_fn.iter().chain(&*on_error).chain(defers) {
                heap.mark(*val);
            }
        }
        if let Some(unwind) = unwind {
            heap.mark(unwind.continuation);
            heap.mark(unwind.arg);
        }
        rooted.for_each(|val| heap.mark(val));
    }
}
