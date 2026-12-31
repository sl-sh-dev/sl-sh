//! Vm code to access storage, heap, stack, globals, etc.

use crate::heap::Error;
use crate::{CallFrame, Chunk, Continuation, Handle, Heap, Interned, MutState, VMResult, Value};
use std::sync::Arc;

use crate::GVm;
use crate::io::HeapIo;
use crate::vm_hashmap::VMHashMap;

/// A Value::List has its position in the vector in a u16.
const MAX_SHARED_LIST: usize = u16::MAX as usize;

pub struct CallStackIter<'vm, ENV> {
    vm: &'vm GVm<ENV>,
    current: usize,
    last_current: usize,
}

impl<'vm, ENV> CallStackIter<'vm, ENV> {
    pub fn new(vm: &'vm GVm<ENV>) -> Self {
        CallStackIter {
            vm,
            current: vm.stack_top,
            last_current: 1,
        }
    }
}

impl<'vm, ENV> Iterator for CallStackIter<'vm, ENV> {
    type Item = &'vm CallFrame;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(frame) = self.vm.call_frame_idx(self.current) {
            if self.last_current == 0 {
                None
            } else {
                self.last_current = self.current;
                self.current = frame.stack_top;
                Some(frame)
            }
        } else {
            None
        }
    }
}

/// Define the alloc_ function of each new_ one.
macro_rules! kept_allocs {
    ($($(#[$doc:meta])* $alloc:ident = $new:ident($($arg:ident: $t:ty),*);)*) => {
        $($(#[$doc])* pub fn $alloc(&mut self, $($arg: $t),*) -> Value {
            let val = self.$new($($arg),*);
            self.keep(val)
        })*
    };
}

impl<ENV> GVm<ENV> {
    pub fn clear_err_frame(&mut self) {
        self.err_frame = None;
    }

    pub fn err_frame(&self) -> &Option<CallFrame> {
        &self.err_frame
    }

    pub fn get_registers(&self, start: usize, end: usize) -> &[Value] {
        &self.stack_slice()[start..end]
    }

    pub fn get_current_registers(&self) -> &[Value] {
        let start = self.stack_top;
        let end = self.stack_max;
        &self.stack_slice()[start..=end]
    }

    pub fn get_stack(&self, idx: usize) -> Value {
        self.stack(idx)
    }

    pub fn stack_max(&self) -> usize {
        self.stack_max
    }

    pub fn get_interned(&self, i: Interned) -> &'static str {
        self.interner.get_string(i).expect("Invalid interned value")
    }

    pub fn intern_static(&mut self, string: &'static str) -> Interned {
        self.interner.intern_static(string)
    }

    pub fn intern(&mut self, string: &str) -> Interned {
        self.interner.intern(string)
    }

    pub fn get_if_interned(&self, string: &str) -> Option<Interned> {
        self.interner.get_if_interned(string)
    }

    pub fn set_global(&mut self, slot: u32, value: Value) {
        self.globals.set(slot, value);
    }

    pub fn reserve_global(&mut self) -> u32 {
        self.globals.reserve()
    }

    pub fn get_call_stack(&self) -> CallStackIter<'_, ENV> {
        CallStackIter::new(self)
    }

    pub fn sizeof_heap_object() -> usize {
        Heap::sizeof_object()
    }

    // For Rust code (builtins, the compiler): what these return stays alive until the scope they
    // are called in ends (see scope.rs), so it can wait in a local or a Vec.
    kept_allocs! {
        alloc_pair = new_pair(car: Value, cdr: Value);
        alloc_pair_ro = new_pair_ro(car: Value, cdr: Value);
        alloc_string = new_string(s: String);
        alloc_string_ro = new_string_ro(s: String);
        alloc_vector = new_vector(v: Vec<Value>);
        alloc_vector_ro = new_vector_ro(v: Vec<Value>);
        alloc_map = new_map(map: VMHashMap);
        alloc_map_ro = new_map_ro(map: VMHashMap);
        /// A list that shares one vector (Value::List), or of pairs if it is too long for that.
        alloc_list = new_list(v: Vec<Value>);
        alloc_list_ro = new_list_ro(v: Vec<Value>);
        alloc_bytes = new_bytes(v: Vec<u8>);
        alloc_lambda = new_lambda(l: Arc<Chunk>);
        alloc_closure = new_closure(l: Arc<Chunk>, v: Vec<Handle>);
        alloc_continuation = new_continuation(k: Continuation);
        /// Allocate a Value on the heap.  Moving a value to the heap is useful for captured
        /// variable for instance.
        alloc_value = new_value(val: Value);
        alloc_error = new_error(err: Error);
        /// Allocate an io (an open file) on the heap.  When it is no longer reachable the GC drops
        /// it, which closes the file.
        alloc_io = new_io(io: HeapIo);
    }

    // For the exec loop, which puts the result in a register right away: these don't keep it.
    // (An alloc_ there would hold every object the loop makes until the builtin around it
    // returns, or for good.)

    pub(crate) fn new_pair(&mut self, car: Value, cdr: Value) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_pair(car, cdr, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_pair_ro(&mut self, car: Value, cdr: Value) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_pair(car, cdr, MutState::Immutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_string(&mut self, s: String) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_string(s, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_string_ro(&mut self, s: String) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_string(s, MutState::Immutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub fn alloc_char(&mut self, ch: &str) -> Value {
        if ch.len() < 7 {
            let mut v: [u8; 6] = [0; 6];
            for (i, c) in ch.bytes().enumerate() {
                v[i] = c;
            }
            Value::CharCluster(ch.len() as u8, v)
        } else if let Value::String(handle) = self.alloc_string_ro(ch.to_string()) {
            Value::CharClusterLong(handle)
        } else {
            panic!("Invalid alloc_string!");
        }
    }

    pub(crate) fn new_vector(&mut self, v: Vec<Value>) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_vector(v, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_vector_ro(&mut self, v: Vec<Value>) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_vector(v, MutState::Immutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_map(&mut self, map: VMHashMap) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_map(map, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_map_ro(&mut self, map: VMHashMap) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_map(map, MutState::Immutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_list(&mut self, v: Vec<Value>) -> Value {
        if v.len() > MAX_SHARED_LIST {
            return self.new_long_list(v, Self::new_pair);
        }
        let vector = self.new_vector(v);
        Value::List(vector.get_handle().expect("a vector"), 0)
    }

    pub(crate) fn new_list_ro(&mut self, v: Vec<Value>) -> Value {
        if v.len() > MAX_SHARED_LIST {
            return self.new_long_list(v, Self::new_pair_ro);
        }
        let vector = self.new_vector_ro(v);
        Value::List(vector.get_handle().expect("a vector"), 0)
    }

    fn new_long_list(
        &mut self,
        v: Vec<Value>,
        new_pair: fn(&mut Self, Value, Value) -> Value,
    ) -> Value {
        let scope = self.begin_scope();
        self.keep_all(&v);
        let list = v
            .iter()
            .rev()
            .fold(Value::Nil, |cdr, car| new_pair(self, *car, cdr));
        self.end_scope(scope);
        list
    }

    pub(crate) fn new_bytes(&mut self, v: Vec<u8>) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        // alloc must not save mark_roots (it does not) since we broke heap away from self.
        let res = heap.alloc_bytes(v, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_lambda(&mut self, l: Arc<Chunk>) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        // alloc must not save mark_roots (it does not) since we broke heap away from self.
        let res = heap.alloc_lambda(l, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_closure(&mut self, l: Arc<Chunk>, v: Vec<Handle>) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        // alloc must not save mark_roots (it does not) since we broke heap away from self.
        let res = heap.alloc_closure(l, v, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_continuation(&mut self, k: Continuation) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        // alloc must not save mark_roots (it does not) since we broke heap away from self.
        let res = heap.alloc_continuation(k, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_call_frame(&mut self, frame: CallFrame) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_callframe(frame, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_value(&mut self, val: Value) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_value(val, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_error(&mut self, err: Error) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_error(err, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub(crate) fn new_io(&mut self, io: HeapIo) -> Value {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        let res = heap.alloc_io(io, MutState::Mutable, |heap| self.mark_roots(heap));
        self.heap = Some(heap);
        res
    }

    pub fn heap_immutable(&mut self, val: Value) {
        self.heap_mut().immutable(val);
    }

    /// Debug-only: collect before every allocation, not just when a storage
    /// fills (see Heap::should_collect).  SLOSH_GC_STRESS sets it at
    /// construction; this is the in-process switch for tests.
    pub fn set_gc_stress(&mut self, on: bool) {
        self.heap_mut().set_stress(on);
    }

    /// Force a full collection and report the number of live heap objects.
    /// For tests and inspection (the load-leak measurement, for one): the
    /// mark phase uses the VM's own roots, so the count is what a collect at
    /// this point would keep.
    pub fn collect_and_live_objects(&mut self) -> VMResult<usize> {
        let mut heap = self.heap.take().expect("VM must have a Heap!");
        heap.collect(|heap| self.mark_roots(heap));
        let n = heap.live_objects();
        self.heap = Some(heap);
        Ok(n)
    }

    /// The number of objects on the heap, counting the garbage the next collection will free.
    pub fn live_objects(&self) -> usize {
        self.heap().live_objects()
    }

    pub fn get_heap_property(&self, key_val: Value, prop: &str) -> Option<Value> {
        if let Some(interned) = self.get_if_interned(prop) {
            self.heap().get_property(key_val, interned)
        } else {
            None
        }
    }

    pub fn set_heap_property(&mut self, key_val: Value, prop: &str, value: Value) {
        let str_ref = self.intern(prop);
        self.heap_mut().set_property(key_val, str_ref, value)
    }

    pub fn get_heap_property_interned(&self, key_val: Value, prop: Interned) -> Option<Value> {
        self.heap().get_property(key_val, prop)
    }

    pub fn set_heap_property_interned(&mut self, key_val: Value, prop: Interned, value: Value) {
        self.heap_mut().set_property(key_val, prop, value)
    }

    pub fn get_global_property(&self, global: u32, prop: Interned) -> Option<Value> {
        self.globals.get_property(global, prop)
    }

    pub fn set_global_property(&mut self, global: u32, prop: Interned, value: Value) {
        self.globals.set_property(global, prop, value)
    }

    pub fn get_global(&self, idx: u32) -> Value {
        self.globals.get(idx)
    }

    pub fn get_string(&self, handle: Handle) -> &str {
        self.heap().get_string(handle)
    }

    pub fn get_string_mut(&mut self, handle: Handle) -> VMResult<&mut String> {
        self.heap_mut().get_string_mut(handle)
    }

    pub fn get_vector(&self, handle: Handle) -> &[Value] {
        self.heap().get_vector(handle)
    }

    pub fn get_vector_mut(&mut self, handle: Handle) -> VMResult<&mut Vec<Value>> {
        self.heap_mut().get_vector_mut(handle)
    }

    pub fn get_map(&self, handle: Handle) -> &VMHashMap {
        self.heap().get_map(handle)
    }

    pub fn get_map_mut(&mut self, handle: Handle) -> VMResult<&mut VMHashMap> {
        self.heap_mut().get_map_mut(handle)
    }

    pub fn get_bytes(&self, handle: Handle) -> &[u8] {
        self.heap().get_bytes(handle)
    }

    pub fn get_pair(&self, handle: Handle) -> (Value, Value) {
        self.heap().get_pair(handle)
    }

    pub fn get_pair_mut(&mut self, handle: Handle) -> VMResult<(&mut Value, &mut Value)> {
        self.heap_mut().get_pair_mut(handle)
    }

    pub fn get_pair_mut_override(&mut self, handle: Handle) -> (&mut Value, &mut Value) {
        self.heap_mut().get_pair_mut_override(handle)
    }

    pub fn get_lambda(&self, handle: Handle) -> Arc<Chunk> {
        self.heap().get_lambda(handle)
    }

    pub fn get_closure(&self, handle: Handle) -> (Arc<Chunk>, &[Handle]) {
        self.heap().get_closure(handle)
    }

    pub fn get_continuation(&self, handle: Handle) -> &Continuation {
        self.heap().get_continuation(handle)
    }

    pub fn get_callframe(&self, handle: Handle) -> &CallFrame {
        self.heap().get_callframe(handle)
    }

    pub fn get_value(&self, handle: Handle) -> Value {
        self.heap().get_value(handle)
    }

    pub fn get_value_mut(&mut self, handle: Handle) -> &mut Value {
        self.heap_mut().get_value_mut(handle)
    }

    pub fn get_error(&self, handle: Handle) -> Error {
        self.heap().get_error(handle)
    }

    pub fn get_io(&self, handle: Handle) -> &HeapIo {
        self.heap().get_io(handle)
    }

    pub(crate) fn new_upval(&mut self, val: Value) -> Value {
        self.new_value(val)
    }

    pub fn call_frame(&self) -> Option<&CallFrame> {
        self.call_frame_idx(self.stack_top)
    }

    /// Make an error for the exec loop (like the new_ functions, this does not keep it).
    pub(crate) fn make_err(&mut self, key: &'static str, data: Value) -> Value {
        let keyword = self.intern_static(key);
        let err = Error { keyword, data };
        self.new_error(err)
    }

    pub(super) fn call_frame_idx(&self, idx: usize) -> Option<&CallFrame> {
        match self.stack(idx) {
            Value::CallFrame(handle) => Some(self.get_callframe(handle)),
            _ => None,
        }
    }

    pub(super) fn copy_frame_defers(&mut self) {
        if let Some(frame) = self.call_frame() {
            // Need to break the call frame lifetime from self to avoid extra work (allocations).
            // This should safe because the stack and heap are not touched so the reference is
            // stable.  The unwrap() is OK because the frame can not be NULL.
            let frame: &CallFrame = unsafe { (frame as *const CallFrame).as_ref().unwrap() };
            self.defers.resize(frame.defers.len(), Value::Undefined);
            // Generally self.defers will be empty but if not don't loose them!
            self.defers.copy_from_slice(&frame.defers[..]);
        }
    }

    fn mark_roots(&mut self, heap: &mut Heap) -> VMResult<()> {
        self.globals.mark(heap);
        for val in &self.kept {
            heap.mark(*val);
        }
        self.rooted.for_each(|val| heap.mark(val));
        for state in &self.nested {
            heap.mark_chunk(&state.chunk);
            for val in state
                .this_fn
                .iter()
                .chain(&state.on_error)
                .chain(&state.defers)
            {
                heap.mark(*val);
            }
        }
        if let Some(unwind) = &self.unwind {
            heap.mark(unwind.continuation);
            heap.mark(unwind.arg);
        }
        // ENV is not marked: what it holds must be Rooted.
        // stack_max is the top register in use (at rest it holds the last result), so include it.
        for i in 0..=self.stack_max {
            heap.mark(self.stack(i));
        }
        // The registers above can still hold what a call left there, and be in use again when
        // that call is resumed (or its caller): no stale handle may stay behind.
        let unused = self.stack_max + 1..self.stack_high + 1;
        if !unused.is_empty() {
            if heap.is_stress() {
                for r in unused.clone() {
                    if let Value::Value(_) = self.stack(r) {
                        panic!("Register {r} is unused and still has a closed over variable!");
                    }
                }
            }
            self.stack_slice_mut()[unused].fill(Value::Undefined);
        }
        self.stack_high = self.stack_max;
        if let Some(this_fn) = self.this_fn {
            heap.mark(this_fn);
        }
        if let Some(on_error) = self.on_error {
            heap.mark(on_error);
        }
        // TODO: XXX do we need this?  Probably but maybe not.
        if let Some(err_frame) = &self.err_frame {
            heap.mark_call_frame(err_frame);
        }
        for defer in &self.defers {
            heap.mark(*defer);
        }
        Ok(())
    }
}
