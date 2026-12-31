use std::sync::Arc;

use crate::bits::FLAG_MUT;
use crate::{Chunk, FxHashMap, Interned, VMError, VMResult, Value, get_code};
pub mod handle;
pub use crate::handle::Handle;
use crate::heap::io::HeapIo;
use crate::heap::storage::Storage;
use crate::vm_hashmap::VMHashMap;

pub mod bits;
pub mod io;
mod storage;
pub mod vm_hashmap;

#[derive(Clone, Debug)]
pub struct CallFrame {
    pub id: usize,
    pub chunk: Arc<Chunk>,
    pub ip: *const u8,
    pub current_ip: *const u8,
    pub stack_top: usize,
    pub this_fn: Option<Value>,
    pub defers: Vec<Value>,
    pub on_error: Option<Value>,
    pub called: Value,
}

impl CallFrame {
    /// Return the line number that corresponds to the current_ip if available.
    pub fn current_line(&self) -> Option<u32> {
        let offset = unsafe { self.current_ip.offset_from(get_code!(self.chunk)) as usize };
        self.chunk.offset_to_line(offset)
    }

    /// Return the current offset (IP) for the frame using current_ip.
    pub fn current_offset(&self) -> usize {
        unsafe { self.current_ip.offset_from(get_code!(self.chunk)) as usize }
    }
}

#[derive(Clone, Debug)]
pub struct Continuation {
    pub frame: CallFrame,
    pub arg_reg: usize,
    pub stack: Vec<Value>,
}

// This is anything that can live on the heap.  Values normally live on the
// stack or as constants.
#[derive(Clone, Debug)]
enum Object {
    String(Arc<String>),
    Vector(Arc<Vec<Value>>),
    Map(Arc<VMHashMap>),
    Bytes(Arc<Vec<u8>>),

    // Everything below here is always read only.
    Lambda(Arc<Chunk>),
    Closure(Arc<(Arc<Chunk>, Vec<Handle>)>),
    // Place holder for an empty object slot.
    Empty,
}

#[derive(Clone, Copy)]
pub struct Error {
    pub keyword: Interned,
    pub data: Value,
}

pub enum MutState {
    Mutable,
    Immutable,
}

impl MutState {
    fn flag(&self) -> u8 {
        match self {
            Self::Mutable => FLAG_MUT,
            Self::Immutable => 0,
        }
    }
}

//#[derive(Debug)]
pub struct Heap {
    objects: Storage<Object>,
    callframes: Storage<CallFrame>,
    continuations: Storage<Continuation>,
    errors: Storage<Error>,
    pairs: Storage<(Value, Value)>,
    values: Storage<Value>,
    ios: Storage<HeapIo>,
    props: Option<FxHashMap<Value, Arc<FxHashMap<Interned, Value>>>>,
    greys: Vec<Value>,
    paused: u32,
    /// Debug-only: collect before every allocation (see should_collect).
    stress: bool,
}

impl Default for Heap {
    fn default() -> Self {
        Self::new()
    }
}

macro_rules! value_op {
    ($heap:expr, $val:expr, $op:ident, $default:expr) => {{
        match $val {
            $crate::Value::CharClusterLong(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::String(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::Vector(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::Map(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::Bytes(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::Pair(handle) => $heap.pairs.$op(handle.idx()),
            $crate::Value::List(handle, _) => $heap.objects.$op(handle.idx()),
            $crate::Value::Lambda(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::Closure(handle) => $heap.objects.$op(handle.idx()),
            $crate::Value::Continuation(handle) => $heap.continuations.$op(handle.idx()),
            $crate::Value::CallFrame(handle) => $heap.callframes.$op(handle.idx()),
            $crate::Value::Value(handle) => $heap.values.$op(handle.idx()),

            $crate::Value::Error(handle) => $heap.errors.$op(handle.idx()),
            $crate::Value::Io(handle) => $heap.ios.$op(handle.idx()),

            $crate::Value::Byte(_)
            | $crate::Value::Int(_)
            | $crate::Value::Float(_)
            | $crate::Value::CodePoint(_)
            | $crate::Value::CharCluster(_, _)
            | $crate::Value::Symbol(_)
            | $crate::Value::Keyword(_)
            | $crate::Value::StringConst(_)
            | $crate::Value::Special(_)
            | $crate::Value::Builtin(_)
            | $crate::Value::True
            | $crate::Value::False
            | $crate::Value::Nil
            | $crate::Value::Undefined => $default,
        }
    }};
}

macro_rules! mark {
    ($heap:expr, $val:expr) => {{
        value_op!($heap, $val, mark, ());
    }};
}

impl Heap {
    pub fn new() -> Self {
        Heap {
            objects: Storage::default(),
            callframes: Storage::default(),
            continuations: Storage::default(),
            errors: Storage::default(),
            pairs: Storage::default(),
            values: Storage::default(),
            // Small, so files Lisp never closes are collected (and closed) long before the
            // process runs out of fds (macOS allows 256 by default).
            ios: Storage::with_capacity(64),
            props: Some(FxHashMap::default()),
            greys: vec![],
            paused: 0,
            stress: std::env::var_os("SLOSH_GC_STRESS").is_some(),
        }
    }

    /// Debug-only: collect before every allocation, not just when a storage
    /// fills.  A guard for tests: the heap is swept after every step, so a
    /// window that leaves a needed object unrooted fails loudly instead of
    /// only at the next natural collect.  Pauses are respected - or stress
    /// mode would defeat the compile windows it is meant to test.
    fn should_collect(&self, live: usize, capacity: usize) -> bool {
        (self.stress || live >= capacity) && self.paused == 0
    }

    /// Turn the debug-only stress collection on or off (SLOSH_GC_STRESS sets
    /// it at construction; this is the in-process switch for tests).
    pub fn set_stress(&mut self, on: bool) {
        self.stress = on;
    }

    fn props(&self) -> &FxHashMap<Value, Arc<FxHashMap<Interned, Value>>> {
        self.props.as_ref().expect("missing heap properties")
    }

    fn props_mut(&mut self) -> &mut FxHashMap<Value, Arc<FxHashMap<Interned, Value>>> {
        self.props.as_mut().expect("missing heap properties")
    }

    pub fn sizeof_object() -> usize {
        std::mem::size_of::<Object>()
    }

    /// Pause garbage collection.
    /// Each pause_gc must have an unpause_gc before GC resumes (it is a counter that must be 0).
    pub fn pause_gc(&mut self) {
        self.paused += 1;
    }

    /// UnPause garbage collection.
    /// Each pause_gc must have an unpause_gc before GC resumes (it is a counter that must be 0).
    pub fn unpause_gc(&mut self) {
        self.paused -= 1;
    }

    pub fn set_grow_factor(&mut self, grow_factor: f64) {
        self.objects.set_grow_factor(grow_factor);
    }

    // Every alloc below also marks what the new object holds: its contents may live only in Rust.
    fn alloc<MarkFunc>(&mut self, obj: Object, flags: u8, mut mark_roots: MarkFunc) -> Handle
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(self.objects.live_objects(), self.objects.capacity()) {
            self.collect(|heap| {
                mark_roots(heap)?;
                heap.trace_object(&obj);
                Ok(())
            });
        }
        Handle::new32(self.objects.alloc(obj, flags))
    }

    pub fn alloc_pair<MarkFunc>(
        &mut self,
        car: Value,
        cdr: Value,
        mutable: MutState,
        mut mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(self.pairs.live_objects(), self.pairs.capacity()) {
            self.collect(|heap| {
                mark_roots(heap)?;
                heap.mark(car);
                heap.mark(cdr);
                Ok(())
            });
        }
        Value::Pair(self.pairs.alloc((car, cdr), mutable.flag()).into())
    }

    pub fn alloc_string<MarkFunc>(
        &mut self,
        s: String,
        mutable: MutState,
        mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        Value::String(self.alloc(Object::String(Arc::new(s)), mutable.flag(), mark_roots))
    }

    pub fn alloc_vector<MarkFunc>(
        &mut self,
        v: Vec<Value>,
        mutable: MutState,
        mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        Value::Vector(self.alloc(Object::Vector(Arc::new(v)), mutable.flag(), mark_roots))
        //Value::Vector(self.alloc(Object::Vector(v), mutable.flag(), mark_roots))
    }

    pub fn alloc_map<MarkFunc>(
        &mut self,
        map: VMHashMap,
        mutable: MutState,
        mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        Value::Map(self.alloc(Object::Map(Arc::new(map)), mutable.flag(), mark_roots))
    }

    pub fn alloc_bytes<MarkFunc>(
        &mut self,
        v: Vec<u8>,
        mutable: MutState,
        mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        Value::Bytes(self.alloc(Object::Bytes(Arc::new(v)), mutable.flag(), mark_roots))
    }

    pub fn alloc_lambda<MarkFunc>(&mut self, l: Arc<Chunk>, mark_roots: MarkFunc) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        Value::Lambda(self.alloc(Object::Lambda(l), 0, mark_roots))
    }

    pub fn alloc_closure<MarkFunc>(
        &mut self,
        l: Arc<Chunk>,
        v: Vec<Handle>,
        mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        Value::Closure(self.alloc(Object::Closure(Arc::new((l, v))), 0, mark_roots))
    }

    pub fn alloc_continuation<MarkFunc>(
        &mut self,
        k: Continuation,
        mut mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(
            self.continuations.live_objects(),
            self.continuations.capacity(),
        ) {
            self.collect(|heap| {
                mark_roots(heap)?;
                heap.mark_call_frame(&k.frame);
                for val in &k.stack {
                    heap.mark(*val);
                }
                Ok(())
            });
        }
        Value::Continuation(Handle::new32(self.continuations.alloc(k, 0)))
    }

    pub fn alloc_callframe<MarkFunc>(&mut self, frame: CallFrame, mut mark_roots: MarkFunc) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(self.callframes.live_objects(), self.callframes.capacity()) {
            self.collect(|heap| {
                mark_roots(heap)?;
                heap.mark_call_frame(&frame);
                Ok(())
            });
        }
        Value::CallFrame(Handle::new32(self.callframes.alloc(frame, 0)))
    }

    pub fn alloc_value<MarkFunc>(
        &mut self,
        val: Value,
        mutable: MutState,
        mut mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(self.values.live_objects(), self.values.capacity()) {
            self.collect(|heap| {
                mark_roots(heap)?;
                heap.mark(val);
                Ok(())
            });
        }
        Value::Value(self.values.alloc(val, mutable.flag()).into())
    }

    pub fn alloc_error<MarkFunc>(
        &mut self,
        error: Error,
        mutable: MutState,
        mut mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(self.errors.live_objects(), self.errors.capacity()) {
            self.collect(|heap| {
                mark_roots(heap)?;
                // Nothing else may hold the data: execute2 takes it from a Rust error.
                heap.mark(error.data);
                Ok(())
            });
        }
        Value::Error(self.errors.alloc(error, mutable.flag()).into())
    }

    pub fn alloc_io<MarkFunc>(
        &mut self,
        io: HeapIo,
        mutable: MutState,
        mark_roots: MarkFunc,
    ) -> Value
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        if self.should_collect(self.ios.live_objects(), self.ios.capacity()) {
            self.collect(mark_roots);
        }
        Value::Io(self.ios.alloc(io, mutable.flag()).into())
    }

    pub fn get_string(&self, handle: Handle) -> &str {
        if let Some(Object::String(ptr)) = self.objects.get(handle.idx()) {
            ptr
        } else {
            panic!("Handle {} is not a string!", handle.idx());
        }
    }

    pub fn get_string_mut(&mut self, handle: Handle) -> VMResult<&mut String> {
        if !self.objects.is_mutable(handle.idx()) {
            return Err(VMError::new_heap("String is not mutable!"));
        }
        if let Some(Object::String(ptr)) = self.objects.get_mut(handle.idx()) {
            Ok(Arc::make_mut(ptr))
        } else {
            panic!("Handle {} is not a string!", handle.idx());
        }
    }

    pub fn get_vector(&self, handle: Handle) -> &[Value] {
        if let Some(Object::Vector(v)) = self.objects.get(handle.idx()) {
            v
        } else {
            panic!("Handle {} is not a vector!", handle.idx());
        }
    }

    pub fn get_vector_mut(&mut self, handle: Handle) -> VMResult<&mut Vec<Value>> {
        if !self.objects.is_mutable(handle.idx()) {
            return Err(VMError::new_heap("Vector is not mutable!"));
        }
        if let Some(Object::Vector(v)) = self.objects.get_mut(handle.idx()) {
            Ok(Arc::make_mut(v))
        } else {
            panic!("Handle {} is not a vector!", handle.idx());
        }
    }

    pub fn get_map(&self, handle: Handle) -> &VMHashMap {
        if let Some(Object::Map(map)) = self.objects.get(handle.idx()) {
            map
        } else {
            panic!("Handle {} is not a map!", handle.idx());
        }
    }

    pub fn get_map_mut(&mut self, handle: Handle) -> VMResult<&mut VMHashMap> {
        if !self.objects.is_mutable(handle.idx()) {
            return Err(VMError::new_heap("Map is not mutable!"));
        }
        if let Some(Object::Map(map)) = self.objects.get_mut(handle.idx()) {
            Ok(Arc::make_mut(map))
        } else {
            panic!("Handle {} is not a map!", handle.idx());
        }
    }

    pub fn get_bytes(&self, handle: Handle) -> &[u8] {
        if let Some(Object::Bytes(v)) = self.objects.get(handle.idx()) {
            v
        } else {
            panic!("Handle {} is not bytes!", handle.idx());
        }
    }

    pub fn get_pair(&self, handle: Handle) -> (Value, Value) {
        if let Some(pair) = self.pairs.get(handle.idx()) {
            (pair.0, pair.1)
        } else {
            panic!("Handle {} is not a pair!", handle.idx());
        }
    }

    pub fn get_pair_mut(&mut self, handle: Handle) -> VMResult<(&mut Value, &mut Value)> {
        if !self.pairs.is_mutable(handle.idx()) {
            return Err(VMError::new_heap("Pair is not mutable!"));
        }
        if let Some(pair) = self.pairs.get_mut(handle.idx()) {
            Ok((&mut pair.0, &mut pair.1))
        } else {
            panic!("Handle {} is not a pair!", handle.idx());
        }
    }

    pub fn get_pair_mut_override(&mut self, handle: Handle) -> (&mut Value, &mut Value) {
        if let Some(pair) = self.pairs.get_mut(handle.idx()) {
            (&mut pair.0, &mut pair.1)
        } else {
            panic!("Handle {} is not a pair!", handle.idx());
        }
    }

    pub fn get_lambda(&self, handle: Handle) -> Arc<Chunk> {
        if let Some(Object::Lambda(lambda)) = self.objects.get(handle.idx()) {
            lambda.clone()
        } else {
            panic!("Handle {} is not a lambda!", handle.idx());
        }
    }

    pub fn get_closure(&self, handle: Handle) -> (Arc<Chunk>, &[Handle]) {
        if let Some(Object::Closure(clos))/*lambda, captures))*/ = self.objects.get(handle.idx()) {
            (clos.0.clone(), &clos.1)
        } else {
            panic!("Handle {} is not a closure!", handle.idx());
        }
    }

    pub fn get_closure_captures(&self, handle: Handle) -> &[Handle] {
        if let Some(Object::Closure(clos)) = self.objects.get(handle.idx()) {
            &clos.1
        } else {
            panic!("Handle {} is not a closure!", handle.idx());
        }
    }

    pub fn get_continuation(&self, handle: Handle) -> &Continuation {
        if let Some(cont) = self.continuations.get(handle.idx()) {
            cont
        } else {
            panic!("Handle {} is not a continuation!", handle.idx());
        }
    }

    pub fn get_callframe(&self, handle: Handle) -> &CallFrame {
        if let Some(call_frame) = self.callframes.get(handle.idx()) {
            call_frame
        } else {
            panic!("Handle {} is not a call frame!", handle.idx());
        }
    }

    pub fn get_value(&self, handle: Handle) -> Value {
        if let Some(value) = self.values.get(handle.idx()) {
            *value
        } else {
            panic!("Handle {} is not a value!", handle.idx());
        }
    }

    pub fn get_value_mut(&mut self, handle: Handle) -> &mut Value {
        if let Some(value) = self.values.get_mut(handle.idx()) {
            value
        } else {
            panic!("Handle {} is not a value!", handle.idx());
        }
    }

    pub fn get_error(&self, handle: Handle) -> Error {
        if let Some(error) = self.errors.get(handle.idx()) {
            *error
        } else {
            panic!("Handle {} is not an error!", handle.idx());
        }
    }

    pub fn get_io(&self, handle: Handle) -> &HeapIo {
        if let Some(io) = self.ios.get(handle.idx()) {
            io
        } else {
            panic!("Handle {} is not an io!", handle.idx());
        }
    }

    /// If val is on the heap is it still alive after GC
    /// Return true if val is not a heap object.
    pub fn is_live(&self, val: Value) -> bool {
        value_op!(self, val, is_live, true)
    }

    pub fn immutable(&mut self, val: Value) {
        value_op!(self, val, immutable, ());
    }

    pub fn sticky(&mut self, val: Value) {
        value_op!(self, val, sticky, ());
    }

    pub fn unsticky(&mut self, val: Value) {
        value_op!(self, val, unsticky, ());
    }

    /// Is the value sticky?  Non-heap values are not (false), as for is_live.
    pub fn is_sticky(&self, val: Value) -> bool {
        value_op!(self, val, is_sticky, false)
    }

    /// Root val against the GC until it is unrooted.  Unlike sticky, which
    /// exec_unrooted_chunk releases when the chunk that stuck the value
    /// finishes, a root is an independent bit that survives the chunk
    /// boundary: for long-lived holders of heap values (the completion
    /// registry's captured handlers, for one) that outlive the chunk that
    /// created them.  An inline handler registered from init.slosh or the
    /// prompt was once swept when its chunk's constants were unstickied,
    /// and TAB then killed the shell.
    ///
    /// One owner per value: the bit is not counted, so two holders sharing
    /// a value must keep their own reference count and unroot only at the
    /// last reference (as the completion registry does).
    pub fn root(&mut self, val: Value) {
        value_op!(self, val, root, ());
    }

    pub fn unroot(&mut self, val: Value) {
        value_op!(self, val, unroot, ());
    }

    /// The GC pause counter (0 = GC runs).  Every pause_gc must have an
    /// unpause_gc; an unbalanced one keeps GC off for the session.
    pub fn gc_paused(&self) -> u32 {
        self.paused
    }

    pub fn is_traced_and_set(&mut self, val: Value) -> bool {
        value_op!(self, val, is_traced_and_set, true)
    }

    pub fn mark(&mut self, value: Value) {
        mark!(self, value);
    }

    fn mark_trace(&mut self, val: Value) {
        mark!(self, val);
        self.greys.push(val);
    }

    pub(crate) fn mark_chunk(&mut self, chunk: &Chunk) {
        for constant in &chunk.constants {
            self.mark_trace(*constant);
        }
    }

    pub fn mark_call_frame(&mut self, call_frame: &CallFrame) {
        self.mark_chunk(&call_frame.chunk);
        if let Some(this_fn) = call_frame.this_fn {
            self.mark_trace(this_fn);
        }
        for defer in &call_frame.defers {
            self.mark_trace(*defer);
        }
        if let Some(on_error) = call_frame.on_error {
            self.mark_trace(on_error);
        }
        self.mark_trace(call_frame.called);
    }

    fn trace_object(&mut self, obj: &Object) {
        match obj {
            Object::String(_) => {}
            Object::Vector(vec) => {
                for v in vec.iter() {
                    self.mark_trace(*v);
                }
            }
            Object::Map(map) => {
                for (key, val) in map.iter() {
                    self.mark_trace(key);
                    self.mark_trace(val);
                }
            }
            Object::Bytes(_) => {}
            Object::Lambda(chunk) => self.mark_chunk(chunk),
            Object::Closure(clos) => {
                self.mark_chunk(&clos.0);
                for close in clos.1.iter() {
                    self.mark_trace(Value::Value(*close));
                }
            }
            Object::Empty => panic!("An empty object can not be live!"),
        }
    }

    fn trace(&mut self, val: Value) {
        let props = self.props.take().expect("missing heap props");
        if let Some(props) = props.get(&val) {
            // Make sure we don't do anything that can access self.props here since that will panic...
            // trace any properties for val.
            for val in props.values() {
                self.mark_trace(*val);
            }
        }
        self.props = Some(props);
        match val {
            Value::CharClusterLong(handle)
            | Value::String(handle)
            | Value::Vector(handle)
            | Value::Map(handle)
            | Value::Bytes(handle)
            | Value::List(handle, _)
            | Value::Lambda(handle)
            | Value::Closure(handle) => {
                let obj = self
                    .objects
                    .get(handle.idx())
                    .expect("Invalid object handle!")
                    .clone();
                self.trace_object(&obj);
            }

            Value::Pair(handle) => {
                let pair = *self.pairs.get(handle.idx()).expect("Invalid error handle!");
                self.mark_trace(pair.0);
                self.mark_trace(pair.1);
            }
            Value::Value(handle) => {
                let val = self
                    .values
                    .get(handle.idx())
                    .expect("Invalid error handle!");
                self.mark_trace(*val);
            }
            Value::Error(handle) => {
                let err = self
                    .errors
                    .get(handle.idx())
                    .expect("Invalid error handle!");
                self.mark_trace(err.data);
            }
            Value::Continuation(handle) => {
                let k = self
                    .continuations
                    .get(handle.idx())
                    .expect("Invalid continuation handle!")
                    .clone();
                self.mark_call_frame(&k.frame);
                for obj in &k.stack {
                    self.mark_trace(*obj);
                }
            }
            Value::CallFrame(handle) => {
                let call_frame = self
                    .callframes
                    .get(handle.idx())
                    .expect("Invalid error handle!")
                    .clone();
                self.mark_call_frame(&call_frame)
            }

            Value::Float(_)
            | Value::Byte(_)
            | Value::Int(_)
            | Value::CodePoint(_)
            | Value::CharCluster(_, _)
            | Value::Symbol(_)
            | Value::Keyword(_)
            | Value::StringConst(_)
            | Value::Special(_)
            | Value::Builtin(_)
            | Value::Io(_)
            | Value::True
            | Value::False
            | Value::Nil
            | Value::Undefined => {}
        }
    }

    fn initial_mark_call_frame(frame: &CallFrame, greys: &mut Vec<Value>) {
        for constant in &frame.chunk.constants {
            greys.push(*constant);
        }
        if let Some(this_fn) = frame.this_fn {
            greys.push(this_fn);
        }
        for defer in &frame.defers {
            greys.push(*defer);
        }
        if let Some(on_error) = frame.on_error {
            greys.push(on_error);
        }
        greys.push(frame.called);
    }

    /// Run one collection: clear marks, run `mark_roots` to mark the caller's
    /// roots, trace, then sweep.  The VM's alloc paths call this when the heap
    /// fills; `collect_and_live_objects` calls it on demand for tests and
    /// inspection.
    pub fn collect<MarkFunc>(&mut self, mut mark_roots: MarkFunc)
    where
        MarkFunc: FnMut(&mut Heap) -> VMResult<()>,
    {
        self.objects.clear_marks();
        self.callframes.clear_marks();
        self.continuations.clear_marks();
        self.errors.clear_marks();
        self.pairs.clear_marks();
        self.values.clear_marks();
        self.ios.clear_marks();
        mark_roots(self).expect("Failed to mark the roots!");
        let mut greys = vec![];
        self.callframes.trace_all_live(|frame| {
            Self::initial_mark_call_frame(frame, &mut greys);
        });
        self.continuations.trace_all_live(|k| {
            Self::initial_mark_call_frame(&k.frame, &mut greys);
            for obj in &k.stack {
                greys.push(*obj);
            }
        });
        self.errors.trace_all_live(|err| {
            greys.push(err.data);
        });
        self.pairs.trace_all_live(|pair| {
            greys.push(pair.0);
            greys.push(pair.1);
        });
        self.values.trace_all_live(|val| {
            greys.push(*val);
        });
        let mut objs = Vec::new();
        self.objects.trace_all_live(|obj| {
            // this cloning is not great...
            objs.push(obj.clone());
        });
        for obj in &objs {
            self.trace_object(obj);
        }
        for v in greys.drain(..) {
            self.mark_trace(v);
        }
        // trace_all_live pre-set FLAG_TRACED on every object that was live at
        // the start, so the grey loop below skips trace() for them - and
        // trace() is where properties are followed.  Queue the properties of
        // the objects marked so far here; objects that become live later are
        // reached through trace() in the loop.  Without this, a value only
        // reachable through a property (set-prop on a live object) is swept
        // while the object itself lives.
        // Repeat until nothing new is marked: a list tail is a key of its own (List(h, n)), so
        // trace(List(h, 0)) does not see its properties.
        loop {
            let before = self.live_objects() + self.ios.live_objects();
            let live_props = self.props.take().expect("missing heap props");
            for (key, vals) in &live_props {
                if self.is_live(*key) {
                    for v in vals.values() {
                        self.mark_trace(*v);
                    }
                }
            }
            self.props = Some(live_props);
            while let Some(val) = self.greys.pop() {
                if !self.is_traced_and_set(val) {
                    self.trace(val);
                }
            }
            if self.live_objects() + self.ios.live_objects() == before {
                break;
            }
        }
        // Sweep out collected properties.
        let mut props = self.props.take().expect("missing heap props");
        props.retain(|key, _val| self.is_live(*key));
        self.props = Some(props);
        self.objects.set_all_dead(Object::Empty);
        // Drop unreachable files so they are closed (flushed first if buffered): a file Lisp
        // never closes must not hold its fd for the rest of the session.
        self.ios.set_all_dead(HeapIo::closed());
        // A collection costs about as much as there are live objects, whichever storage was full:
        // let each one take that many before the next.  (Not ios, see new, nor continuations: each
        // has a copy of the stack.)
        let live = self.live_objects();
        self.objects.grow_to(live);
        self.callframes.grow_to(live);
        self.errors.grow_to(live);
        self.pairs.grow_to(live);
        self.values.grow_to(live);
    }

    pub fn live_objects(&self) -> usize {
        self.objects.live_objects()
            + self.continuations.live_objects()
            + self.callframes.live_objects()
            + self.pairs.live_objects()
            + self.values.live_objects()
            + self.errors.live_objects()
    }

    pub fn get_property(&self, value: Value, prop: Interned) -> Option<Value> {
        if let Some(map) = self.props().get(&value)
            && let Some(val) = map.get(&prop)
        {
            return Some(*val);
        }
        None
    }

    pub fn set_property(&mut self, key_value: Value, prop: Interned, value: Value) {
        if let Some(map) = self.props_mut().get_mut(&key_value) {
            let map = Arc::make_mut(map);
            map.insert(prop, value);
        } else {
            let mut map = FxHashMap::default();
            map.insert(prop, value);
            self.props_mut().insert(key_value, Arc::new(map));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::from_i56;

    fn _test_send_sync<T>(_t: T)
    where
        T: Send + Sync,
    {
    }

    //#[test]
    //fn test_obj_send_sync() {
    //    test_send_sync(Object::Value(Value::Nil));
    //}

    /// A file that writes through a buffer: the text reaches the file only when the io is
    /// flushed or dropped (closed).
    fn buffered_io(name: &str) -> (HeapIo, std::path::PathBuf) {
        let path = std::env::temp_dir().join(format!("slvm-io-gc-{}-{name}", std::process::id()));
        let io = HeapIo::from_file(std::fs::File::create(&path).expect("temp file"));
        io.to_buf_writer().expect("buf writer");
        std::io::Write::write_all(&mut io.get_io(), name.as_bytes()).expect("write");
        (io, path)
    }

    fn file_text(path: &std::path::Path) -> String {
        std::fs::read_to_string(path).expect("read temp file")
    }

    #[test]
    fn test_io_collect() {
        let mut heap = Heap::default();
        let no_roots = |_heap: &mut Heap| -> VMResult<()> { Ok(()) };
        let (io, dead_path) = buffered_io("dead");
        let dead = heap.alloc_io(io, MutState::Mutable, no_roots);
        let (io, root_path) = buffered_io("root");
        let root = heap.alloc_io(io, MutState::Mutable, no_roots);
        let (io, nested_path) = buffered_io("nested");
        let nested = heap.alloc_io(io, MutState::Mutable, no_roots);
        let vector = heap.alloc_vector(vec![nested], MutState::Mutable, no_roots);
        let (io, sticky_path) = buffered_io("sticky");
        let sticky = heap.alloc_io(io, MutState::Mutable, no_roots);
        heap.sticky(sticky);
        // A clone held by Rust code (as the reader does) keeps its file open.
        let (io, clone_path) = buffered_io("clone");
        let cloned = io.clone();
        heap.alloc_io(io, MutState::Mutable, no_roots);

        heap.collect(|heap: &mut Heap| {
            heap.mark(root);
            heap.mark(vector);
            Ok(())
        });
        // Unreachable: dropped, so flushed and closed.
        assert_eq!(file_text(&dead_path), "dead");
        let Value::Io(handle) = dead else { panic!() };
        assert!(std::io::Write::write_all(&mut heap.get_io(handle).get_io(), b"x").is_err());
        // Reachable (directly, in a vector, or sticky): still open, the text still buffered.
        for path in [&root_path, &nested_path, &sticky_path, &clone_path] {
            assert_eq!(file_text(path), "", "{}", path.display());
        }
        let Value::Io(handle) = root else { panic!() };
        assert!(std::io::Write::flush(&mut heap.get_io(handle).get_io()).is_ok());
        assert_eq!(file_text(&root_path), "root");
        // The heap no longer holds the cloned file, but the clone does.
        drop(cloned);
        assert_eq!(file_text(&clone_path), "clone");

        // Once it is not sticky it is collected too.
        heap.unsticky(sticky);
        heap.collect(no_roots);
        assert_eq!(file_text(&sticky_path), "sticky");
        assert_eq!(file_text(&nested_path), "nested");
        for path in [dead_path, root_path, nested_path, sticky_path, clone_path] {
            let _ = std::fs::remove_file(path);
        }
    }

    #[test]
    fn test_root_survives_sticky_window() {
        // A long-lived holder (the completion registry) roots its value while
        // a chunk window has it stickied as a constant of the chunk that is
        // running.  The window's unsticky at chunk end must not release the
        // root, or the value is swept and the holder's handle dies ("Handle N
        // is not a lambda!" when the handler is called).
        let mut heap = Heap::default();
        let no_roots = |_heap: &mut Heap| -> VMResult<()> { Ok(()) };
        let v = heap.alloc_string("rooted".to_string(), MutState::Immutable, no_roots);
        heap.sticky(v); // the chunk window sticks it ...
        heap.root(v); // ... the holder roots it independently ...
        heap.unsticky(v); // the window ends: only the sticky bit goes.
        heap.collect(no_roots);
        assert!(heap.is_live(v));
        // The root counts as live: dropping FLAG_ROOT from clear_marks' check
        // would leave the value itself alive (the ROOT bit still makes it
        // live) but the counter at 0 - only this assertion would catch it.
        assert_eq!(heap.live_objects(), 1);
        let Value::String(h) = v else { panic!() };
        assert_eq!(heap.get_string(h), "rooted");
        // Unrooted, it is collectible again.
        heap.unroot(v);
        heap.collect(no_roots);
        assert!(!heap.is_live(v));
        assert_eq!(heap.live_objects(), 0);
    }

    #[test]
    fn test_new_objects_keep_their_contents() {
        // Allocate each kind of object, collecting every time, with its contents held by nothing
        // but the call.
        type Alloc = fn(&mut Heap, Value) -> Value;
        fn no_roots(_heap: &mut Heap) -> VMResult<()> {
            Ok(())
        }
        fn chunk(constant: Value) -> Arc<Chunk> {
            let mut chunk = Chunk::new("no_file", 1);
            chunk.add_constant(constant);
            Arc::new(chunk)
        }
        fn frame(data: Value, set: fn(&mut CallFrame, Value)) -> CallFrame {
            let mut frame = CallFrame {
                id: 0,
                chunk: chunk(Value::Nil),
                ip: std::ptr::null(),
                current_ip: std::ptr::null(),
                stack_top: 0,
                this_fn: None,
                defers: vec![],
                on_error: None,
                called: Value::Undefined,
            };
            set(&mut frame, data);
            frame
        }
        fn continuation(heap: &mut Heap, frame: CallFrame, stack: Vec<Value>) -> Value {
            let k = Continuation {
                frame,
                arg_reg: 0,
                stack,
            };
            heap.alloc_continuation(k, no_roots)
        }
        const MUT: MutState = MutState::Mutable;
        let kinds: &[(&str, Alloc)] = &[
            ("car", |h, v| h.alloc_pair(v, Value::Nil, MUT, no_roots)),
            ("cdr", |h, v| h.alloc_pair(Value::Nil, v, MUT, no_roots)),
            ("vector", |h, v| h.alloc_vector(vec![v], MUT, no_roots)),
            ("map value", |h, v| {
                let mut map = VMHashMap::new();
                map.insert(&crate::Vm::new(), 1.into(), v);
                h.alloc_map(map, MUT, no_roots)
            }),
            ("lambda", |h, v| h.alloc_lambda(chunk(v), no_roots)),
            ("closure constant", |h, v| {
                h.alloc_closure(chunk(v), vec![], no_roots)
            }),
            ("closure capture", |h, v| {
                let Value::Value(capture) = h.alloc_value(v, MUT, no_roots) else {
                    panic!()
                };
                h.alloc_closure(chunk(Value::Nil), vec![capture], no_roots)
            }),
            ("value", |h, v| h.alloc_value(v, MUT, no_roots)),
            ("error", |h, data| {
                let keyword = crate::Interner::with_capacity(8).intern("key");
                h.alloc_error(Error { keyword, data }, MUT, no_roots)
            }),
            ("frame chunk", |h, v| {
                h.alloc_callframe(frame(v, |f, v| f.chunk = chunk(v)), no_roots)
            }),
            ("frame function", |h, v| {
                h.alloc_callframe(frame(v, |f, v| f.this_fn = Some(v)), no_roots)
            }),
            ("frame defer", |h, v| {
                h.alloc_callframe(frame(v, |f, v| f.defers.push(v)), no_roots)
            }),
            ("frame on_error", |h, v| {
                h.alloc_callframe(frame(v, |f, v| f.on_error = Some(v)), no_roots)
            }),
            ("frame called", |h, v| {
                h.alloc_callframe(frame(v, |f, v| f.called = v), no_roots)
            }),
            ("continuation frame", |h, v| {
                continuation(h, frame(v, |f, v| f.called = v), vec![])
            }),
            ("continuation stack", |h, v| {
                continuation(h, frame(v, |_, _| {}), vec![v])
            }),
        ];
        for (kind, alloc) in kinds {
            let mut heap = Heap::default();
            heap.set_stress(true);
            let data = heap.alloc_string("data".into(), MUT, no_roots);
            alloc(&mut heap, data);
            assert!(heap.is_live(data), "{kind}: its contents were swept");
        }
    }

    #[test]
    fn test_basic() -> VMResult<()> {
        let mut heap = Heap::default();
        let mark_roots = |_heap: &mut Heap| -> VMResult<()> { Ok(()) };
        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 0);
        for x in 0..512 {
            heap.alloc_pair(x.into(), Value::Nil, MutState::Mutable, mark_roots);
        }
        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 512);
        for x in 0..512 {
            if let (Value::Int(v), Value::Nil) = heap.get_pair(Handle::new(x)) {
                assert!(x == from_i56(&v) as usize);
            } else {
                panic!();
            }
        }
        heap.alloc_pair(512.into(), Value::Nil, MutState::Mutable, mark_roots);
        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 1);
        if let (Value::Int(v), Value::Nil) = heap.get_pair(Handle::new(0)) {
            assert!(512 == from_i56(&v));
        } else {
            panic!();
        }
        let mark_roots = |heap: &mut Heap| -> VMResult<()> {
            for idx in 0..512 {
                heap.mark(Value::Pair(Handle::new(idx)));
            }
            Ok(())
        };
        for x in 0..512 {
            heap.alloc_pair(x.into(), Value::Nil, MutState::Mutable, mark_roots);
        }
        assert!(heap.pairs.capacity() == 1024);
        assert!(heap.live_objects() == 513);
        for x in 0..513 {
            if let (Value::Int(v), Value::Nil) = heap.get_pair(Handle::new(x)) {
                if x == 0 {
                    assert!(512 == from_i56(&v));
                } else {
                    assert!(x - 1 == from_i56(&v) as usize);
                }
            } else {
                panic!();
            }
        }
        let mark_roots = |heap: &mut Heap| -> VMResult<()> {
            for idx in 0..513 {
                if idx % 2 == 0 {
                    heap.mark(Value::Pair(Handle::new(idx)));
                }
            }
            Ok(())
        };
        heap.collect(mark_roots);
        assert!(heap.pairs.capacity() == 1024);
        assert!(heap.live_objects() == 257);
        let mark_roots = |_heap: &mut Heap| -> VMResult<()> { Ok(()) };
        heap.collect(mark_roots);
        assert!(heap.pairs.capacity() == 1024);
        assert!(heap.live_objects() == 0);
        for x in 0..512 {
            let h = heap.alloc_pair(x.into(), Value::Nil, MutState::Mutable, mark_roots);
            heap.sticky(h);
        }
        heap.collect(mark_roots);
        assert!(heap.pairs.capacity() == 1024);
        assert!(heap.live_objects() == 512);
        for x in 512..1024 {
            let _h = heap.alloc_pair(x.into(), Value::Nil, MutState::Mutable, mark_roots);
        }
        let mark_roots = |heap: &mut Heap| -> VMResult<()> {
            for idx in 0..1024 {
                heap.mark(Value::Pair(Handle::new(idx)));
            }
            Ok(())
        };
        heap.collect(mark_roots);
        assert!(heap.pairs.capacity() == 1024);
        assert!(heap.live_objects() == 1024);
        heap.alloc_string("steve".into(), MutState::Mutable, mark_roots);
        assert!(heap.pairs.capacity() == 1024);
        assert!(heap.live_objects() == 1025);
        Ok(())
    }

    #[test]
    fn test_trace_val() -> VMResult<()> {
        let mut heap = Heap::default();

        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 0);
        let outers = std::rc::Rc::new(std::cell::RefCell::new(vec![]));
        let outers_mark = outers.clone();
        let mark_roots = |heap: &mut Heap| -> VMResult<()> {
            for h in outers_mark.borrow().iter() {
                heap.mark(*h);
            }
            Ok(())
        };
        for x in 0..256 {
            let inner = heap.alloc_pair(x.into(), Value::Nil, MutState::Mutable, mark_roots);
            outers.borrow_mut().push(heap.alloc_pair(
                inner,
                Value::Nil,
                MutState::Mutable,
                mark_roots,
            ));
        }
        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 512);
        for (i, h) in outers.borrow().iter().enumerate() {
            if let (Value::Pair(inner), Value::Nil) = heap.get_pair(h.get_handle().unwrap()) {
                if let (Value::Int(v), Value::Nil) = heap.get_pair(inner) {
                    assert!(i == from_i56(&v) as usize);
                } else {
                    panic!();
                }
            } else {
                panic!();
            }
        }
        heap.collect(mark_roots);
        assert_eq!(heap.pairs.capacity(), 512);
        assert_eq!(heap.live_objects(), 512);
        /* XXXSLS
        for h in outers.borrow().iter() {
            //let data = Box::new("bloop".to_string());
            //let d = Box::into_raw(data) as usize;
            heap.replace(h.get_handle().unwrap(), Object::String(Arc::new("bloop".into())));
        }
        heap.collect(mark_roots);
        assert!(heap.capacity() == 512);
        assert!(heap.live_objects() == 256);
        for h in outers.borrow().iter() {
            let sstr = heap.get_string(h.get_handle().unwrap());
            assert!(sstr == "bloop");
            i += 1;
        }
        */
        Ok(())
    }

    #[test]
    fn test_trace_vec() -> VMResult<()> {
        let mut heap = Heap::default();

        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 0);
        let outers = std::rc::Rc::new(std::cell::RefCell::new(vec![]));
        let outers_mark = outers.clone();
        let mark_roots = |heap: &mut Heap| -> VMResult<()> {
            for h in outers_mark.borrow().iter() {
                heap.mark(*h);
            }
            Ok(())
        };
        let mut v = vec![];
        for x in 0..256 {
            let inner = heap.alloc_pair(x.into(), Value::Nil, MutState::Mutable, mark_roots);
            v.push(inner);
        }
        outers.borrow_mut().push(Value::Vector(heap.alloc(
            Object::Vector(Arc::new(v)),
            MutState::Mutable.flag(),
            mark_roots,
        )));
        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 257);
        for h in outers.borrow().iter() {
            let v = heap.get_vector(h.get_handle().unwrap());
            for (i, hv) in v.iter().enumerate() {
                if let Value::Pair(hv) = hv {
                    if let (Value::Int(v), Value::Nil) = heap.get_pair(*hv) {
                        assert!(i == from_i56(&v) as usize);
                    } else {
                        panic!();
                    }
                } else {
                    panic!();
                }
            }
        }
        heap.collect(mark_roots);
        assert_eq!(heap.pairs.capacity(), 512);
        assert_eq!(heap.live_objects(), 257);
        for h in outers.borrow().iter() {
            let v = heap.get_vector(h.get_handle().unwrap());
            for (i, hv) in v.iter().enumerate() {
                if let Value::Pair(hv) = hv {
                    if let (Value::Int(v), Value::Nil) = heap.get_pair(*hv) {
                        assert!(i == from_i56(&v) as usize);
                    } else {
                        panic!();
                    }
                } else {
                    panic!();
                }
            }
        }
        /* XXXSLS
        for h in outers.borrow().iter() {
            //let data = Box::new("bloop".to_string());
            //let d = Box::into_raw(data) as usize;
            //heap.replace(*h, Object::StringMut(d));
            heap.replace(h.get_handle().unwrap(), Object::String(Arc::new("bloop".into())));
        }
        heap.collect(mark_roots);
        assert!(heap.capacity() == 512);
        assert!(heap.live_objects() == 1);
        for h in outers.borrow().iter() {
            let sstr = heap.get_string(h.get_handle().unwrap());
            assert!(sstr == "bloop");
        }
        */
        Ok(())
    }

    #[test]
    fn test_trace_pair() -> VMResult<()> {
        let mut heap = Heap::default();
        assert!(heap.pairs.capacity() == 512);
        assert!(heap.live_objects() == 0);
        let outers = std::rc::Rc::new(std::cell::RefCell::new(vec![]));
        let outers_mark = outers.clone();
        let mark_roots = |heap: &mut Heap| -> VMResult<()> {
            for h in outers_mark.borrow().iter() {
                heap.mark(*h);
            }
            Ok(())
        };
        outers.borrow_mut().push(heap.alloc_pair(
            1.into(),
            2.into(),
            MutState::Mutable,
            mark_roots,
        ));
        let car_h = heap.alloc_pair(3.into(), Value::Nil, MutState::Mutable, mark_roots);
        let cdr_h = heap.alloc_pair(4.into(), Value::Nil, MutState::Mutable, mark_roots);
        outers
            .borrow_mut()
            .push(heap.alloc_pair(car_h, 2.into(), MutState::Mutable, mark_roots));
        outers
            .borrow_mut()
            .push(heap.alloc_pair(1.into(), cdr_h, MutState::Mutable, mark_roots));
        outers
            .borrow_mut()
            .push(heap.alloc_pair(car_h, cdr_h, MutState::Mutable, mark_roots));
        assert_eq!(heap.pairs.capacity(), 512);
        assert_eq!(heap.live_objects(), 6);
        heap.collect(mark_roots);
        assert_eq!(heap.pairs.capacity(), 512);
        assert_eq!(heap.live_objects(), 6);
        for (i, h) in outers.borrow().iter().enumerate() {
            let (car, cdr) = heap.get_pair(h.get_handle().unwrap());
            if i == 0 {
                let (car, cdr) = if let Value::Int(car) = car {
                    if let Value::Int(cdr) = cdr {
                        (from_i56(&car), from_i56(&cdr))
                    } else {
                        (from_i56(&car), 0)
                    }
                } else {
                    (0, 0)
                };
                assert!(car == 1);
                assert!(cdr == 2);
            } else if i == 1 {
                let (car, cdr) = if let Value::Pair(car_h) = car {
                    if let (Value::Int(car), Value::Nil) = heap.get_pair(car_h) {
                        if let Value::Int(cdr) = cdr {
                            (from_i56(&car), from_i56(&cdr))
                        } else {
                            (from_i56(&car), 0)
                        }
                    } else {
                        (0, 0)
                    }
                } else {
                    (0, 0)
                };
                assert_eq!(car, 3);
                assert_eq!(cdr, 2);
            } else if i == 2 {
                let (car, cdr) = if let Value::Pair(cdr_h) = cdr {
                    if let (Value::Int(cdr), Value::Nil) = heap.get_pair(cdr_h) {
                        if let Value::Int(car) = car {
                            (from_i56(&car), from_i56(&cdr))
                        } else {
                            (0, from_i56(&cdr))
                        }
                    } else {
                        (0, 0)
                    }
                } else {
                    (0, 0)
                };
                assert!(car == 1);
                assert!(cdr == 4);
            } else if i == 3 {
                let (car, cdr) = if let Value::Pair(car_h) = car {
                    if let (Value::Int(car), Value::Nil) = heap.get_pair(car_h) {
                        if let Value::Pair(cdr_h) = cdr {
                            if let (Value::Int(cdr), Value::Nil) = heap.get_pair(cdr_h) {
                                (from_i56(&car), from_i56(&cdr))
                            } else {
                                (from_i56(&car), 0)
                            }
                        } else {
                            (0, 0)
                        }
                    } else {
                        (0, 0)
                    }
                } else {
                    (0, 0)
                };
                assert!(car == 3);
                assert!(cdr == 4);
            } else {
                panic!()
            }
        }

        Ok(())
    }
}
