use std::alloc;
use std::alloc::Layout;
use std::sync::Arc;

use crate::{
    CALL, CONST, CallFrame, CallFunc, CallFuncSig, Chunk, Globals, HALT, Handle, Heap, Interner,
    SRET, VMError, VMErrorObj, VMResult, Value, from_i56,
};

mod cons;
mod storage;
#[macro_use]
pub mod macros;
mod call;
mod call_collection;
mod exec_loop;
mod rooted;
mod scope;
pub use rooted::Rooted;
pub use scope::{Held, Scope};

/// Size (in elements/Values) of the stack.
pub const STACK_CAP: usize = 64 * 1024;

/// The top register of a call must stay below this: a few registers past it are written too (the
/// frame of a defer and the argument of call/cc).
const STACK_LIMIT: usize = STACK_CAP - 16;

/// How much of the native stack nested runs may use (see begin_nested).  A thread has 8 MB, and
/// what the last run calls needs some of that.
const NATIVE_STACK_LIMIT: usize = 6 * 1024 * 1024;

const DEAD_CODE: [u8; 3] = [HALT, HALT, HALT];

/// A chunk do_call or execute is running, and the state of the code around it to restore after.
/// These are on GVm (not in a local) so all they hold are roots.
struct Nested {
    /// The call to a builtin that runs it, 0 for Rust code outside of one.
    call_id: usize,
    /// The outermost chunk running, no frame or this_fn holds it.
    chunk: Arc<Chunk>,
    stack_top: usize,
    stack_max: usize,
    ip: *const u8,
    current_ip: *const u8,
    this_fn: Option<Value>,
    on_error: Option<Value>,
    defers: Vec<Value>,
    k_stack_top: Option<usize>,
}

/// The key of the error that takes a call to a continuation out of the builtins it leaves.
const UNWIND_KEY: &str = "unwind";

fn unwind_error() -> VMError {
    VMError {
        key: UNWIND_KEY,
        obj: VMErrorObj::Message("A continuation was called.".into()),
    }
}

/// A call to a continuation that was captured outside the builtin it is called in.
struct Unwind {
    continuation: Value,
    arg: Value,
    /// The run (its number in nested) that makes the call.
    depth: usize,
}

pub struct GVm<ENV> {
    interner: Interner,
    heap: Option<Heap>,
    //stack: [Value; STACK_CAP],
    stack: *mut Value,
    registers: *mut Value,
    globals: Globals,
    builtins: Vec<CallFunc<ENV>>,
    this_fn: Option<Value>,
    on_error: Option<Value>,

    err_frame: Option<CallFrame>,
    stack_top: usize,
    k_stack_top: Option<usize>, // Used for continuation/defer interaction.
    stack_max: usize,
    /// No register above this was written since the last collection, see mark_roots.
    stack_high: usize,
    ip_ptr: *const u8,
    current_ip_ptr: *const u8,
    callframe_id: usize,
    defers: Vec<Value>,
    /// Values Rust code holds, see scope.rs.
    kept: Vec<Value>,
    /// What do_call and execute are running.
    nested: Vec<Nested>,
    /// Where the native stack was for the first of nested.
    native_stack: usize,
    /// The builtin call that is running (one that has ended if none is), and the last id used.
    call_id: usize,
    last_call_id: usize,
    /// Set while an error with UNWIND_KEY goes up.
    unwind: Option<Unwind>,
    /// Values rooted by GVm::root.
    rooted: rooted::RootTable,
    env: ENV,
}

pub type Vm = GVm<()>;

impl Default for GVm<()> {
    fn default() -> Self {
        Self::new()
    }
}

impl GVm<()> {
    pub fn new() -> Self {
        GVm::new_with_env(())
    }
}

impl<ENV> GVm<ENV> {
    pub fn new_with_env(env: ENV) -> Self {
        let globals = Globals::new();
        let stack_layout =
            Layout::array::<Value>(STACK_CAP).expect("Failed to get memory layout for stack!");
        let stack = unsafe { alloc::alloc(stack_layout) } as *mut Value;
        if stack.is_null() {
            // Out of memory...
            panic!("Unable to allocate a stack!");
        }
        // Initialize the stack else it will contain garbage.
        for i in 0..STACK_CAP {
            let val = unsafe { stack.add(i).as_mut().expect("cant be null!") };
            *val = Value::Undefined;
        }
        Self {
            interner: Interner::with_capacity(8192),
            heap: Some(Heap::new()),
            stack, //: [Value::Undefined; STACK_CAP],
            registers: stack,
            globals,
            builtins: Vec::new(),
            this_fn: None,
            on_error: None,
            err_frame: None,
            stack_top: 0,
            k_stack_top: None,
            stack_max: 0,
            stack_high: 0,
            ip_ptr: DEAD_CODE.as_ptr(),
            current_ip_ptr: DEAD_CODE.as_ptr(),
            callframe_id: 0,
            defers: Vec::new(),
            kept: Vec::new(),
            nested: Vec::new(),
            native_stack: 0,
            call_id: 0,
            last_call_id: 0,
            unwind: None,
            rooted: Default::default(),
            env,
        }
    }

    pub fn this_fn(&self) -> Option<Value> {
        self.this_fn
    }

    pub fn stack(&self, idx: usize) -> Value {
        unsafe { *self.stack.add(idx) }
    }

    pub fn stack_mut(&mut self, idx: usize) -> &mut Value {
        unsafe { self.stack.add(idx).as_mut().expect("cant be null!") }
    }

    pub fn stack_slice(&self) -> &[Value] {
        unsafe { std::slice::from_raw_parts(self.stack, STACK_CAP) }
    }

    pub fn stack_slice_mut(&mut self) -> &mut [Value] {
        unsafe { std::slice::from_raw_parts_mut(self.stack, STACK_CAP) }
    }

    /// Return the register for idx.
    pub fn register(&self, idx: usize) -> Value {
        unsafe { *self.registers.add(idx).as_mut().expect("cant be null!") }
    }

    pub fn register_slice<'b>(&self) -> &'b [Value] {
        unsafe {
            std::slice::from_raw_parts(self.stack.add(self.stack_top), STACK_CAP - self.stack_top)
        }
    }

    /// Return the int representation of register idx or error if not an integral type.
    pub fn register_int(&self, idx: usize) -> VMResult<i64> {
        let reg = self.register(idx);
        match reg {
            Value::Byte(b) => Ok(b as i64),
            Value::Int(i) => Ok(from_i56(&i)),
            _ => Err(VMError::new_value(format!(
                "Not an integer: {}",
                reg.display_value(self)
            ))),
        }
    }

    /// Return the current register for idx, if it is stored on heap then dereference it first.
    pub fn register_unref(&self, idx: usize) -> Value {
        let reg = self.register(idx);
        match reg {
            Value::Value(handle) => self.heap().get_value(handle),
            _ => reg,
        }
    }

    pub fn register_mut<'b>(&self, idx: usize) -> &'b mut Value {
        unsafe { self.registers.add(idx).as_mut().expect("cant be null!") }
    }

    pub fn env(&self) -> &ENV {
        &self.env
    }

    pub fn env_mut(&mut self) -> &mut ENV {
        &mut self.env
    }

    fn heap(&self) -> &Heap {
        self.heap.as_ref().expect("VM must have a Heap!")
    }

    fn heap_mut(&mut self) -> &mut Heap {
        self.heap.as_mut().expect("VM must have a Heap!")
    }

    /// Set the internal registers pointer, do this when the registers start position changes.
    fn make_registers(&mut self) {
        unsafe {
            self.registers = self.stack.add(self.stack_top);
        }
    }

    fn mk_str(&mut self, reg1: u16, reg2: u16) -> VMResult<Value> {
        let mut val = String::new();
        for reg in reg1..=reg2 {
            let v = self.register_unref(reg as usize);
            val.push_str(&v.pretty_value(self));
        }
        let val = self.new_string(val);
        Ok(val)
    }

    fn is_identical(&self, reg1: u16, reg2: u16) -> VMResult<Value> {
        let mut val = Value::False;
        if reg1 == reg2 {
            val = Value::True;
        } else {
            let mut val1 = self.register_unref(reg1 as usize);
            for reg in reg1..reg2 {
                let val2 = self.register_unref(reg as usize + 1);
                if val1 == val2 {
                    val = Value::True;
                } else {
                    val = Value::False;
                    break;
                }
                val1 = val2;
            }
        };
        Ok(val)
    }

    pub fn add_builtin(&mut self, func: CallFuncSig<ENV>) -> Value {
        let result = self.builtins.len();
        self.builtins.push(CallFunc { func });
        Value::Builtin(result as u32)
    }

    /// Return the builtin function at idx.
    /// Note, will panic if idx is not a valid builtin index.
    pub fn get_builtin(&self, idx: u32) -> &CallFuncSig<ENV> {
        &self.builtins[idx as usize].func
    }

    pub fn is_equal_pair(&self, val1: Value, val2: Value) -> VMResult<Value> {
        let mut val = Value::False;
        match (val1, val2) {
            (Value::Float(f1), Value::Float(f2))
                if f1.roughly_equal_using_relative_difference(&f2) =>
            {
                val = Value::True
            }
            (_, _) if val1 == val2 => val = Value::True,
            (Value::Int(i), Value::Byte(b)) | (Value::Byte(b), Value::Int(i))
                if from_i56(&i) == i64::from(b) =>
            {
                val = Value::True
            }
            (Value::StringConst(s1), Value::CharCluster(l, c)) => {
                let s2 = format!("{}", String::from_utf8_lossy(&c[0..l as usize]));
                let s1 = self.get_interned(s1);
                if s1 == s2 {
                    val = Value::True;
                }
            }
            (Value::StringConst(s1), Value::CodePoint(c)) => {
                let s2 = format!("{c}");
                let s1 = self.get_interned(s1);
                if s1 == s2 {
                    val = Value::True;
                }
            }
            (Value::StringConst(s1), Value::String(h2) | Value::CharClusterLong(h2)) => {
                let s1 = self.get_interned(s1);
                if s1 == self.get_string(h2) {
                    val = Value::True;
                }
            }
            (Value::String(h1) | Value::CharClusterLong(h1), Value::StringConst(s2)) => {
                let s1 = self.get_string(h1);
                if s1 == self.get_interned(s2) {
                    val = Value::True;
                }
            }
            (Value::String(h1) | Value::CharClusterLong(h1), Value::CodePoint(c)) => {
                let s1 = self.get_string(h1);
                let s2 = format!("{c}");
                if s1 == s2 {
                    val = Value::True;
                }
            }
            (Value::String(h1) | Value::CharClusterLong(h1), Value::CharCluster(l, c)) => {
                let s1 = self.get_string(h1);
                let s2 = format!("{}", String::from_utf8_lossy(&c[0..l as usize]));
                if s1 == s2 {
                    val = Value::True;
                }
            }
            (
                Value::String(h1) | Value::CharClusterLong(h1),
                Value::CharClusterLong(h2) | Value::String(h2),
            ) => {
                let s1 = self.get_string(h1);
                if s1 == self.get_string(h2) {
                    val = Value::True;
                }
            }
            (Value::Vector(h1), Value::Vector(h2)) => {
                let v1 = self.heap().get_vector(h1);
                let v2 = self.heap().get_vector(h2);
                if v1.len() == v2.len() {
                    if v1.is_empty() {
                        val = Value::True;
                    } else {
                        for i in 0..v1.len() {
                            val = self.is_equal_pair(v1[i], v2[i])?;
                            if val == Value::False {
                                break;
                            }
                        }
                    }
                }
            }
            (Value::Bytes(h1), Value::Bytes(h2)) => {
                let b1 = self.heap().get_bytes(h1);
                let b2 = self.heap().get_bytes(h2);
                if b1.len() == b2.len() {
                    if b1.is_empty() {
                        val = Value::True;
                    } else {
                        for i in 0..b1.len() {
                            if b1[i] == b2[i] {
                                val = Value::True;
                            } else {
                                val = Value::False;
                                break;
                            }
                        }
                    }
                }
            }
            (Value::Pair(_) | Value::List(_, _), Value::Pair(_) | Value::List(_, _)) => {
                // A loop, or a long list overflows the (Rust) stack.
                let (mut rest1, mut rest2) = (val1, val2);
                while let (Some((car1, cdr1)), Some((car2, cdr2))) =
                    (rest1.get_pair(self), rest2.get_pair(self))
                {
                    if self.is_equal_pair(car1, car2)? == Value::False {
                        return Ok(Value::False);
                    }
                    (rest1, rest2) = (cdr1, cdr2);
                }
                val = self.is_equal_pair(rest1, rest2)?;
            }
            (Value::Map(m1), Value::Map(m2)) => {
                let m1 = self.heap().get_map(m1);
                let m2 = self.heap().get_map(m2);
                if m1.len() == m2.len() {
                    if m1.is_empty() {
                        val = Value::True;
                    } else {
                        // must set val to false in two instances because
                        // its possible a previous iteration set val to true.
                        for (k, v) in m1.iter() {
                            if let Some(v2) = m2.get(self, k) {
                                if self.is_equal_pair(v, v2)? == Value::False {
                                    val = Value::False;
                                    break;
                                } else {
                                    val = Value::True;
                                }
                            } else {
                                val = Value::False;
                                break;
                            }
                        }
                    }
                }
            }
            (Value::Value(h1), Value::Value(h2)) => {
                let v1 = self.get_value(h1);
                let v2 = self.get_value(h2);
                val = self.is_equal_pair(v1, v2)?;
            }
            (val1, Value::Value(h2)) => {
                let v2 = self.get_value(h2);
                val = self.is_equal_pair(val1, v2)?;
            }
            (Value::Value(v1), val2) => {
                let v1 = self.get_value(v1);
                val = self.is_equal_pair(v1, val2)?;
            }
            (Value::Nil, Value::True) => val = Value::False,
            (Value::Nil, Value::False) => val = Value::True,
            (Value::True, Value::Nil) => val = Value::False,
            (Value::False, Value::Nil) => val = Value::True,
            (Value::Error(e1), Value::Error(e2)) => {
                let err1 = self.get_error(e1);
                let err2 = self.get_error(e2);
                if self.get_interned(err1.keyword) == self.get_interned(err2.keyword) {
                    val = self.is_equal_pair(err1.data, err2.data)?;
                }
            }
            (Value::Undefined, _) => {
                panic!("is_equal_pair: internal error, given left hand value is Undefined.")
            }
            (_, Value::Undefined) => {
                panic!("is_equal_pair: internal error, given right hand value is Undefined.")
            }
            (_, _) => {}
        }
        Ok(val)
    }

    /// test if the operands are = (more lenient than identical)
    fn is_equal(&self, reg1: u16, reg2: u16) -> VMResult<Value> {
        let mut val = Value::False;
        if reg1 == reg2 {
            val = Value::True
        } else {
            let mut val1 = self.register_unref(reg1 as usize);
            for reg in reg1..reg2 {
                let val2 = self.register_unref(reg as usize + 1);
                val = self.is_equal_pair(val1, val2)?;
                if val == Value::False {
                    break;
                }
                val1 = val2;
            }
        }
        Ok(val)
    }

    /// Start running chunk with its registers at stack_top (above those in use): save the state in
    /// nested, for end_nested to restore.
    fn begin_nested(
        &mut self,
        chunk: Arc<Chunk>,
        stack_top: usize,
        nparams: usize,
    ) -> VMResult<()> {
        let stack_max = stack_top + chunk.input_regs + chunk.extra_regs;
        self.reserve_stack(stack_max.max(stack_top + nparams))?;
        // A builtin that calls Lisp that calls a builtin... goes down the native stack too.
        let marker = 0_u8;
        let native_stack = std::hint::black_box(&marker) as *const u8 as usize;
        if self.nested.is_empty() {
            self.call_id = 0;
            self.native_stack = native_stack;
        } else if self.native_stack.abs_diff(native_stack) > NATIVE_STACK_LIMIT {
            return Err(VMError::new_vm("Stack overflow, the calls are too deep."));
        }
        self.nested.push(Nested {
            call_id: self.call_id,
            chunk,
            stack_top: self.stack_top,
            stack_max: self.stack_max,
            ip: self.ip_ptr,
            current_ip: self.current_ip_ptr,
            this_fn: self.this_fn.take(),
            on_error: self.on_error.take(),
            defers: std::mem::take(&mut self.defers),
            k_stack_top: self.k_stack_top.take(),
        });
        self.stack_top = stack_top;
        self.stack_max = stack_max;
        self.make_registers();
        Ok(())
    }

    fn end_nested(&mut self) {
        let state = self.nested.pop().expect("begin_nested was called");
        self.stack_top = state.stack_top;
        self.lower_stack_max(state.stack_max);
        self.ip_ptr = state.ip;
        self.current_ip_ptr = state.current_ip;
        self.this_fn = state.this_fn;
        self.on_error = state.on_error;
        self.defers = state.defers;
        self.k_stack_top = state.k_stack_top;
        self.call_id = state.call_id;
        self.make_registers();
    }

    /// Lower stack_max to max and clear the registers above it.  A closed over variable (a
    /// Value::Value) left in one would be written through by the next function to use the register,
    /// so every way to leave a function does this (mark_roots checks it, see set_gc_stress).
    #[inline]
    fn lower_stack_max(&mut self, max: usize) {
        for r in max + 1..=self.stack_max {
            *self.stack_mut(r) = Value::Undefined;
        }
        self.stack_max = max;
    }

    /// Call before using registers up to stack_max (an index into the stack).
    #[inline]
    fn reserve_stack(&mut self, stack_max: usize) -> VMResult<()> {
        if stack_max > self.stack_high {
            if stack_max >= STACK_LIMIT {
                return Err(VMError::new_vm("Stack overflow, the calls are too deep."));
            }
            self.stack_high = stack_max;
        }
        Ok(())
    }

    pub fn do_call(
        &mut self,
        chunk: Arc<Chunk>,
        params: &[Value],
        caps: Option<&[Handle]>,
    ) -> VMResult<Value> {
        self.begin_nested(chunk.clone(), self.stack_max + 1, params.len())?;
        // We don't have a call frame, this will cause RET/SRET to return control back when called.
        *self.stack_mut(self.stack_top) = Value::Undefined;
        let first = self.stack_top + 1;
        self.stack_slice_mut()[first..first + params.len()].copy_from_slice(params);
        for i in first + params.len()..=self.stack_max {
            *self.stack_mut(i) = Value::Undefined;
        }
        let caps = caps.unwrap_or_default();
        let rest = if chunk.rest {
            // The captures go in after this (they may use the registers of the rest arguments).
            let scope = self.begin_scope();
            for c in caps {
                self.keep(Value::Value(*c));
            }
            let rest = self.setup_rest(&chunk, 0, params.len() as u16);
            self.end_scope(scope);
            Some(rest)
        } else {
            None
        };
        if !caps.is_empty() {
            let cap_first = (chunk.args + chunk.opt_args + 1) as usize;
            for (i, c) in caps.iter().enumerate() {
                mov_register!(self, cap_first + i, Value::Value(*c));
            }
        }
        if let Some((rest_reg, h)) = rest {
            mov_register!(self, rest_reg, h);
        }
        let res = self
            .execute2(chunk, false)
            .map(|_| self.stack(self.stack_top));
        self.end_nested();
        self.keep_held(res)
    }

    /// Call anything callable with args, as Lisp code would: this checks the number of arguments,
    /// and callable and args stay alive for the call.  Builtins that take a callback use this.
    pub fn call_value(&mut self, callable: Value, args: &[Value]) -> VMResult<Value> {
        // The code that makes the call: only its registers are used.
        let caller = Arc::new(Chunk::new("call_value", 1));
        self.begin_nested(caller.clone(), self.stack_max + 1, args.len())?;
        // We don't have a call frame, this will cause RET/SRET to return control back when called.
        *self.stack_mut(self.stack_top) = Value::Undefined;
        let first = self.stack_top + 1;
        self.stack_slice_mut()[first..first + args.len()].copy_from_slice(args);
        self.keep(callable);
        // A tail call from the bottom: a builtin leaves its result in the first register.
        let res = match self.make_call(callable, caller, 0, args.len() as u16, true) {
            Ok(chunk) if matches!(callable, Value::Continuation(_)) => self.execute2(chunk, true),
            Ok(chunk) if self.this_fn.is_some() => self.execute2(chunk, false),
            Ok(_) => Ok(()),
            Err((err, _)) => Err(err),
        }
        .map(|_| self.stack(self.stack_top));
        self.end_nested();
        self.keep_held(res)
    }

    /// Run a chunk that is not a function.  See call_value to call one.
    pub fn execute(&mut self, chunk: Arc<Chunk>) -> VMResult<Value> {
        // At the bottom of the stack there is no register to keep.
        let bottom = self.nested.is_empty() && self.stack_max == 0;
        let stack_top = if bottom { 0 } else { self.stack_max + 1 };
        self.begin_nested(chunk.clone(), stack_top, 0)?;
        if !bottom {
            // No call frame, as in do_call.
            *self.stack_mut(stack_top) = Value::Undefined;
        }
        let res = self
            .execute2(chunk, false)
            .map(|_| self.stack(self.stack_top));
        if res.is_err() && self.nested.len() == 1 {
            // Return on error without resetting the VM.
            // This is to allow debugging a live image/vm.
            self.nested.pop();
        } else {
            self.end_nested();
        }
        self.keep_held(res)
    }

    /// Forget what an error left behind (see execute).  Not for code that Lisp called.
    pub fn reset(&mut self) {
        debug_assert!(self.nested.is_empty());
        self.this_fn = None;
        self.on_error = None;
        self.err_frame = None;
        self.stack_top = 0;
        self.lower_stack_max(0);
        self.ip_ptr = DEAD_CODE.as_ptr();
        self.current_ip_ptr = DEAD_CODE.as_ptr();
        self.unwind = None;
        self.k_stack_top = None;
        // XXX TODO- should probably run any defers before the reset.
        self.defers = Vec::new();
    }

    /// Run chunk (from where a continuation left the VM if resume) until it returns to Rust.
    fn execute2(&mut self, mut chunk: Arc<Chunk>, mut resume: bool) -> VMResult<()> {
        while let Err((err, err_chunk)) = self.exec_loop(chunk, resume) {
            chunk = self.handle_error(err, err_chunk)?;
            resume = false;
        }
        self.err_frame = None;
        Ok(())
    }

    /// Return the chunk to go on with, or the error if the code around this run has to handle it.
    fn handle_error(&mut self, mut err: VMError, err_chunk: Arc<Chunk>) -> VMResult<Arc<Chunk>> {
        loop {
            let unwind = if err.key == UNWIND_KEY {
                self.unwind.take()
            } else {
                None
            };
            if let Some(unwind) = &unwind {
                if unwind.depth == self.nested.len() {
                    return self.call_instead(unwind.continuation, unwind.arg);
                }
            } else {
                let handler = self.on_error.take();
                // The frame of an error that comes from a builtin's callback is the one to show.
                if handler.is_some() || self.err_frame.is_none() {
                    self.err_frame = Some(CallFrame {
                        id: 0,
                        chunk: err_chunk.clone(),
                        stack_top: self.stack_top,
                        ip: self.ip_ptr,
                        current_ip: self.current_ip_ptr,
                        this_fn: self.this_fn,
                        defers: self.defers.clone(),
                        k_stack_top: self.k_stack_top,
                        on_error: handler,
                        called: Value::Undefined,
                    });
                }
                if let Some(handler) = handler {
                    return self.call_handler(handler, err);
                }
                if self.nested.iter().all(|run| run.on_error.is_none()) {
                    // Leave everything as it is for the debugger.
                    return Err(err);
                }
            }
            // This run ends, its defers go first.
            let scope = self.begin_scope();
            self.keep_held(&err);
            if let Some(unwind) = &unwind {
                self.keep(unwind.continuation);
                self.keep(unwind.arg);
            }
            let res = self.run_defers();
            self.end_scope(scope);
            match res {
                Ok(()) => {
                    self.unwind = unwind;
                    return Err(err);
                }
                // It replaces err, the rest of the defers run for it.
                Err(defer_err) => err = defer_err,
            }
        }
    }

    /// Call the error handler that on-raised-error set.
    fn call_handler(&mut self, handler: Value, err: VMError) -> VMResult<Arc<Chunk>> {
        let scope = self.begin_scope();
        self.keep(handler);
        let keyword = self.intern(err.key);
        let data = match err.obj {
            // Not interned: a message can be different each time.
            VMErrorObj::Message(msg) => self.alloc_string_ro(msg),
            VMErrorObj::Object(val) => val,
        };
        let err = self.alloc_error(crate::Error { keyword, data });
        // An error in one of the defers that run now goes to the same place.  Not for a handler
        // that has errors of its own, that would not end.
        if let Value::Continuation(k) = handler
            && self.can_resume(self.get_continuation(k))
        {
            self.on_error = Some(handler);
        }
        let chunk = self.call_instead(handler, err);
        self.end_scope(scope);
        chunk
    }

    /// Leave all the functions of this run and run their defers, until one has an error.
    fn run_defers(&mut self) -> VMResult<()> {
        loop {
            while let Some(defer) = self.defers.pop() {
                self.call_value(defer, &[])?;
            }
            if let Some(stack_top) = self.k_stack_top.take() {
                // A continuation was running the defers: the functions above this had theirs.
                self.stack_top = stack_top;
            }
            let frame = self.stack_top;
            if self.pop_call_frame().is_none() {
                return Ok(());
            }
            self.make_registers();
            // As a result would do.  It can be where the caller's own frame is looked for (the call
            // of a form that is executed is in its register 0).
            *self.stack_mut(frame) = Value::Undefined;
        }
    }

    /// Replace the function that is running (it had an error) by a call to callable with arg, whose
    /// result it returns.  The chunk to run is one that only makes the call, so any defers of the
    /// function run first (or last, see make_call) as they do for a call in Lisp code.
    fn call_instead(&mut self, callable: Value, arg: Value) -> VMResult<Arc<Chunk>> {
        let mut chunk = Chunk::new("on-raised-error", 1);
        let callable = chunk.add_constant(callable) as u16;
        let arg = chunk.add_constant(arg) as u16;
        chunk.encode2(CONST, 1, callable, Some(1))?;
        chunk.encode2(CONST, 3, arg, Some(1))?;
        chunk.encode3(CALL, 1, 1, 2, Some(1))?;
        chunk.encode1(SRET, 2, Some(1))?;
        chunk.input_regs = 1; // The call frame.
        chunk.extra_regs = 2;
        let chunk = Arc::new(chunk);
        self.this_fn = None;
        self.root_chunk(&chunk);
        self.lower_stack_max(self.stack_top);
        self.stack_max = self.stack_top + chunk.input_regs + chunk.extra_regs;
        self.reserve_stack(self.stack_max)?;
        Ok(chunk)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::opcodes::*;

    fn get_int(_vm: &Vm, val: &Value) -> VMResult<i64> {
        if let Value::Int(i) = val {
            Ok(from_i56(i))
        } else {
            Err(VMError::new_vm("Not an int"))
        }
    }

    fn is_nil(_vm: &Vm, val: &Value) -> VMResult<bool> {
        if let Value::Nil = val {
            Ok(true)
        } else {
            Ok(false)
        }
    }

    #[test]
    fn test_list() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        chunk.add_constant(1.into());
        chunk.add_constant(2.into());
        chunk.add_constant(3.into());
        chunk.add_constant(4.into());
        chunk.add_constant(Value::Nil);
        chunk.encode2(CONST, 0, 0, Some(line)).unwrap();
        chunk.encode2(CONST, 1, 1, Some(line)).unwrap();
        chunk.encode3(CONS, 1, 0, 1, Some(line)).unwrap();
        chunk.encode2(CDR, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut vm = Vm::new();
        chunk.add_constant(Value::Nil);
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0).get_int(&vm)?;
        assert!(result == 2);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CAR, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0).get_int(&vm)?;
        assert!(result == 1);

        // car with nil
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 4, Some(line)).unwrap();
        chunk.encode2(CAR, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(0).is_nil());

        // car with nil on heap
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 4, Some(line)).unwrap();
        chunk.encode2(CAR, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(0).is_nil());

        // cdr with nil
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CDR, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(0).is_nil());

        // cdr with nil on heap
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 4, Some(line)).unwrap();
        chunk.encode2(CDR, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(0).is_nil());

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 2, Some(line)).unwrap();
        chunk.encode2(XAR, 1, 2, Some(line)).unwrap();
        chunk.encode2(CAR, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0).get_int(&vm)?;
        assert!(result == 3);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 3, Some(line)).unwrap();
        chunk.encode2(XDR, 1, 2, Some(line)).unwrap();
        chunk.encode2(CDR, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0).get_int(&vm)?;
        assert!(result == 4);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 4, Some(line)).unwrap();
        chunk.encode2(CONST, 3, 2, Some(line)).unwrap();
        chunk.encode2(XAR, 2, 3, Some(line)).unwrap();
        chunk.encode2(CAR, 0, 2, Some(line)).unwrap();
        chunk.encode2(CDR, 3, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut chunk = Arc::new(chunk);
        assert!(
            vm.execute(chunk.clone()).is_err(),
            "XAR on Nil is an error."
        );

        // Previous error stashed a clone of chunk so make a new one.
        Arc::make_mut(&mut chunk);
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 2, 4, Some(line)).unwrap();
        chunk.encode2(CONST, 3, 3, Some(line)).unwrap();
        chunk.encode2(XDR, 2, 3, Some(line)).unwrap();
        chunk.encode2(CDR, 0, 2, Some(line)).unwrap();
        chunk.encode2(CAR, 3, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut chunk = Arc::new(chunk);
        assert!(vm.execute(chunk.clone()).is_err(), "Can not XDR Nil");

        // Previous error stashed a clone of chunk so make a new one.
        Arc::make_mut(&mut chunk);
        // Test a list with elements.
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 0, 0, Some(line)).unwrap();
        chunk.encode2(CONST, 1, 1, Some(line)).unwrap();
        chunk.encode2(CONST, 2, 2, Some(line)).unwrap();
        chunk.encode3(LIST, 0, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0);
        if let Value::Pair(h) = result {
            let (car, cdr) = vm.heap().get_pair(h);
            assert!(get_int(&vm, &car)? == 1);
            if let Value::Pair(h2) = cdr {
                let (car, cdr) = vm.heap().get_pair(h2);
                assert!(get_int(&vm, &car)? == 2);
                if let Value::Pair(h3) = cdr {
                    let (car, cdr) = vm.heap().get_pair(h3);
                    assert!(get_int(&vm, &car)? == 3);
                    assert!(is_nil(&vm, &cdr)?);
                } else {
                    panic!();
                }
            } else {
                panic!();
            }
        } else {
            panic!();
        }

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode3(LIST, 0, 1, 0, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let result = vm.stack(0);
        assert!(result.is_nil());
        Ok(())
    }

    #[test]
    fn test_store() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        for i in 0..257 {
            chunk.add_constant(i.into());
        }
        chunk.encode2(CONST, 0, 0, Some(line)).unwrap();
        chunk.encode2(CONST, 1, 255, Some(line)).unwrap();
        chunk.encode2(ADD, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;

        let mut vm = Vm::new();
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0).get_int(&vm)?;
        assert!(result == 255);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 1, 256, Some(line)).unwrap();
        chunk.encode2(ADD, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;

        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(0).get_int(&vm)?;
        assert!(result == 255 + 256);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(MOV, 1, 0, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let result = vm.stack(1).get_int(&vm)?;
        assert!(result == 256);
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        let result = vm.stack(1).get_int(&vm)?;
        assert!(result == 255 + 256);

        let mut vm = Vm::new();
        *vm.stack_mut(0) = vm.new_upval(1.into());
        *vm.stack_mut(1) = 10.into();
        *vm.stack_mut(2) = 1.into();
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(MOV, 1, 0, Some(line)).unwrap();
        chunk.encode2(ADD, 1, 2, Some(line)).unwrap();
        chunk.encode2(ADD, 1, 2, Some(line)).unwrap();
        chunk.encode2(ADD, 1, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let result = vm.stack(0).unref(&vm).get_int(&vm)?;
        assert!(result == 1);
        let result = vm.stack(1).unref(&vm).get_int(&vm)?;
        assert!(result == 4);

        Ok(())
    }

    #[test]
    fn test_global() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let mut vm = Vm::new();
        let slot = vm.globals.reserve();
        let slot2 = vm.globals.reserve();
        let const2 = chunk.add_constant(42.into()) as u16;
        vm.globals.set(slot, 11.into());
        chunk.encode_refi(1, slot, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(1).unref(&vm).get_int(&vm)? == 11);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        chunk.encode2(CONST, 1, const2, Some(line))?;
        chunk.encode_def(1, slot2, Some(line), false)?;
        chunk.encode_refi(2, slot2, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(2).unref(&vm).get_int(&vm)? == 42);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        vm.globals.set(slot, 11.into());
        let const2 = chunk.add_constant(43.into()) as u16;
        let const3 = chunk.add_constant(53.into()) as u16;
        chunk.encode2(CONST, 1, const2, Some(line))?;
        chunk.encode2(CONST, 3, const3, Some(line))?;
        chunk.encode_def(1, slot2, Some(line), false)?;
        chunk.encode_def(3, slot2, Some(line), true)?;
        chunk.encode_refi(2, slot2, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(2).unref(&vm).get_int(&vm)? == 43);

        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        vm.globals.set(slot2, 11.into());
        assert!(vm.globals.get(slot2).get_int(&vm)? == 11);
        let const2 = chunk.add_constant(43.into()) as u16;
        let const3 = chunk.add_constant(53.into()) as u16;
        chunk.encode2(CONST, 1, const2, Some(line))?;
        chunk.encode2(CONST, 3, const3, Some(line))?;
        chunk.encode_def(1, slot, Some(line), false)?;
        chunk.encode_def(3, slot, Some(line), true)?;
        chunk.encode_refi(2, slot, Some(line))?;
        chunk.encode_refi(5, slot, Some(line))?;
        chunk.encode2(SET, 5, 3, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(2).unref(&vm).get_int(&vm)? == 43);
        assert!(vm.stack(5).unref(&vm).get_int(&vm)? == 53);
        assert_eq!(vm.globals.get(slot).get_int(&vm)?, 43);

        let mut vm = Vm::new();
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        let slot = vm.globals.reserve();
        let const2 = chunk.add_constant(44.into()) as u16;
        let const3 = chunk.add_constant(53.into()) as u16;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(CONST, 3, const3, Some(line))?;
        chunk.encode_def(2, slot, Some(line), true)?;
        chunk.encode_def(3, slot, Some(line), true)?;
        chunk.encode_refi(0, slot, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(0).unref(&vm).get_int(&vm)? == 44);

        let mut vm = Vm::new();
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        let slot = vm.globals.reserve();
        let const2 = chunk.add_constant(45.into()) as u16;
        let const3 = chunk.add_constant(55.into()) as u16;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(CONST, 3, const3, Some(line))?;
        chunk.encode_def(2, slot, Some(line), true)?;
        chunk.encode_def(3, slot, Some(line), false)?;
        chunk.encode_refi(0, slot, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk.clone())?;
        assert!(vm.stack(0).unref(&vm).get_int(&vm)? == 55);

        let mut vm = Vm::new();
        let mut chunk = Arc::try_unwrap(chunk).unwrap();
        chunk.code.clear();
        let slot = vm.globals.reserve();
        let const2 = chunk.add_constant(45.into()) as u16;
        let const3 = chunk.add_constant(1.into()) as u16;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(CONST, 3, const3, Some(line))?;
        chunk.encode_def(2, slot, Some(line), true)?;
        chunk.encode_def(3, slot, Some(line), false)?;
        chunk.encode_refi(0, slot, Some(line))?;
        chunk.encode2(MOV, 5, 0, Some(line))?;
        chunk.encode2(SET, 5, 3, Some(line))?;
        chunk.encode2(ADD, 5, 3, Some(line))?;
        chunk.encode2(ADD, 5, 3, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert!(vm.stack(0).unref(&vm).get_int(&vm)? == 1);
        assert!(vm.stack(0).unref(&vm).get_int(&vm)? == 1);
        assert!(vm.stack(0).unref(&vm).get_int(&vm)? == 1);
        assert!(vm.stack(0).unref(&vm).get_int(&vm)? == 1);
        assert!(vm.stack(5).unref(&vm).get_int(&vm)? == 3);
        assert!(vm.globals.get(slot).get_int(&vm)? == 1);

        Ok(())
    }

    #[test]
    fn test_lambda() -> VMResult<()> {
        let mut vm = Vm::new();
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        chunk.encode2(ADD, 1, 2, Some(line)).unwrap();
        chunk.encode2(MOV, 3, 1, Some(line)).unwrap();
        chunk.encode1(SRET, 3, Some(line))?;
        chunk.args = 2;
        chunk.input_regs = 3;
        let add = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const1 = chunk.add_constant(10.into()) as u16;
        chunk.encode2(CONST, 2, const1, Some(line)).unwrap();
        chunk.encode2(ADD, 1, 2, Some(line)).unwrap();
        chunk.encode2(MOV, 3, 1, Some(line)).unwrap();
        chunk.encode1(SRET, 3, Some(line))?;
        chunk.args = 1;
        chunk.input_regs = 3;
        let add_ten = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        *vm.stack_mut(0) = add;
        *vm.stack_mut(1) = add_ten;
        *vm.stack_mut(3) = 5.into();
        *vm.stack_mut(4) = 2.into();
        *vm.stack_mut(6) = 2.into();
        chunk.encode3(CALL, 0, 2, 2, Some(line)).unwrap();
        chunk.encode3(CALL, 1, 1, 5, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;

        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let result = vm.stack(2).get_int(&vm)?;
        assert!(result == 7);
        let result = vm.stack(5).get_int(&vm)?;
        assert!(result == 12);
        // A register of add_ten, cleared when it returned.
        assert!(matches!(vm.stack(7), Value::Undefined));

        Ok(())
    }

    #[test]
    fn test_new_map_keeps_its_keys() {
        // The other contents are in heap.rs (hashing a key takes a VM).
        let mut vm = Vm::new();
        vm.set_gc_stress(true);
        let key = vm.new_string("key".into());
        let mut map = crate::vm_hashmap::VMHashMap::new();
        map.insert(&vm, key, Value::Nil);
        vm.alloc_map(map);
        assert!(vm.heap().is_live(key));
    }

    #[test]
    fn test_arguments_past_stack_max_are_kept() -> VMResult<()> {
        // call/cc puts its argument past the registers of the chunk: a builtin called there must
        // find it after it allocates and calls Lisp.
        fn check(vm: &mut Vm, registers: &[Value]) -> VMResult<Value> {
            vm.alloc_string("other".into());
            let mut chunk = Chunk::new("no_file", 1);
            chunk.encode3(VEC, 1, 0, 0, Some(1))?;
            chunk.encode1(SRET, 1, Some(1))?;
            chunk.extra_regs = 4;
            vm.do_call(Arc::new(chunk), &[], None)?;
            assert!(matches!(registers[0], Value::Continuation(_)));
            assert!(vm.heap().is_live(registers[0]));
            Ok(1.into())
        }
        let mut vm = Vm::new();
        vm.set_gc_stress(true);
        let check = vm.add_builtin(check);
        let mut chunk = Chunk::new("no_file", 1);
        let check = chunk.add_constant(check) as u16;
        chunk.encode2(CONST, 1, check, Some(1))?;
        chunk.encode2(CCC, 1, 2, Some(1))?;
        chunk.encode1(SRET, 2, Some(1))?;
        chunk.extra_regs = 2;
        assert_eq!(vm.execute(Arc::new(chunk))?.get_int(&vm)?, 1);
        assert_eq!(vm.stack_max, 0);
        Ok(())
    }

    #[test]
    fn test_collection_clears_unused_registers() {
        let mut vm = Vm::new();
        vm.reserve_stack(10).unwrap();
        *vm.stack_mut(10) = vm.new_string("stale".into());
        vm.collect_and_live_objects().unwrap();
        assert_eq!(vm.stack(10), Value::Undefined);
    }

    #[test]
    #[should_panic(expected = "still has a closed over variable")]
    fn test_stress_finds_a_closed_over_variable_left_behind() {
        let mut vm = Vm::new();
        vm.set_gc_stress(true);
        let var = vm.alloc_value(1.into());
        *vm.stack_mut(5) = var;
        vm.stack_high = 5;
        vm.alloc_string("collect".into());
    }

    #[test]
    fn test_stack_overflow_is_an_error() -> VMResult<()> {
        // A function that calls itself forever.
        let mut inner = Chunk::new("no_file", 1);
        inner.encode2(CALLM, 0, 2, Some(1))?;
        inner.encode1(SRET, 2, Some(1))?;
        inner.extra_regs = 2;
        let mut vm = Vm::new();
        let inner = vm.new_lambda(Arc::new(inner));
        let mut chunk = Chunk::new("no_file", 1);
        let inner = chunk.add_constant(inner) as u16;
        chunk.encode2(CONST, 1, inner, Some(1))?;
        chunk.encode3(CALL, 1, 0, 1, Some(1))?;
        chunk.encode0(RET, Some(1))?;
        chunk.extra_regs = 2;
        let err = vm.execute(Arc::new(chunk)).unwrap_err();
        assert!(err.to_string().contains("Stack overflow"), "{err}");
        Ok(())
    }

    #[test]
    fn test_do_call_clears_stale_registers() -> VMResult<()> {
        let mut vm = Vm::new();
        // What an earlier, deeper call left above the live registers.
        for i in 2..10 {
            *vm.stack_mut(i) = vm.new_string("stale".into());
        }
        vm.collect_and_live_objects()?;
        vm.set_gc_stress(true);
        let mut chunk = Chunk::new("no_file", 1);
        chunk.encode1(SRET, 1, Some(1))?;
        chunk.args = 1;
        chunk.rest = true;
        chunk.input_regs = 2;
        chunk.extra_regs = 6;
        // The rest list is allocated while the call is set up.
        let res = vm.do_call(Arc::new(chunk), &[1.into(), 2.into()], None)?;
        assert_eq!(res.iter(&vm).count(), 2);
        Ok(())
    }

    #[test]
    fn test_tcall() -> VMResult<()> {
        let mut vm = Vm::new();
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        chunk.encode2(MOV, 3, 2, Some(line)).unwrap();
        chunk.encode2(ADD, 3, 1, Some(line)).unwrap();
        chunk.encode1(SRET, 3, Some(line))?;
        chunk.args = 2;
        chunk.input_regs = 3;
        let add = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const1 = chunk.add_constant(10.into()) as u16;
        let const2 = chunk.add_constant(add) as u16;
        chunk.encode2(CONST, 2, const1, Some(line)).unwrap();
        chunk.encode2(CONST, 3, const2, Some(line)).unwrap();
        chunk.encode2(TCALL, 3, 2, Some(line)).unwrap();
        // The TCALL will keep HALT from executing.
        chunk.encode0(HALT, Some(line))?;
        chunk.args = 1;
        chunk.input_regs = 3;
        let add_ten = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        *vm.stack_mut(1) = 5.into();
        *vm.stack_mut(2) = 2.into();
        *vm.stack_mut(4) = 2.into();
        *vm.stack_mut(50) = add;
        *vm.stack_mut(60) = add_ten;
        chunk.encode3(CALL, 60, 1, 3, Some(line)).unwrap();
        // tail call at the top level does not make sense
        //chunk.encode2(TCALL, 50, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;

        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        //let result = vm.stack(0).get_int(&vm)?;
        //assert!(result == 7);
        let result = vm.stack(3).get_int(&vm)?;
        assert!(result == 12);

        Ok(())
    }

    #[test]
    fn test_builtin() -> VMResult<()> {
        fn add_b(vm: &mut Vm, registers: &[Value]) -> VMResult<Value> {
            if registers.len() != 2 {
                return Err(VMError::new_vm("test add: wrong number of args."));
            }
            Ok((registers[0].get_int(vm)? + registers[1].get_int(vm)?).into())
        }
        fn add_10(vm: &mut Vm, registers: &[Value]) -> VMResult<Value> {
            if registers.len() != 1 {
                return Err(VMError::new_vm("test add_10: wrong number of args."));
            }
            Ok((registers[0].get_int(vm)? + 10).into())
        }
        fn make_str(vm: &mut Vm, registers: &[Value]) -> VMResult<Value> {
            if !registers.is_empty() {
                return Err(VMError::new_vm("test make_str: wrong number of args."));
            }
            let s = vm.alloc_string("builtin hello".into());
            Ok(s)
        }
        let mut vm = Vm::new();
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const1 = chunk.add_constant(vm.add_builtin(add_b)) as u16;
        chunk.encode2(CONST, 10, const1, Some(line)).unwrap();
        chunk.encode2(MOV, 4, 1, Some(line)).unwrap();
        chunk.encode2(MOV, 5, 2, Some(line)).unwrap();
        chunk.encode3(CALL, 10, 2, 3, Some(line)).unwrap();
        chunk.encode1(SRET, 3, Some(line))?;
        chunk.args = 2;
        chunk.input_regs = 5;
        let add = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const1 = chunk.add_constant(vm.add_builtin(add_b)) as u16;
        chunk.encode2(CONST, 10, const1, Some(line)).unwrap();
        chunk.encode2(TCALL, 10, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        chunk.args = 2;
        chunk.input_regs = 3;
        let tadd = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const1 = chunk.add_constant(vm.add_builtin(add_10)) as u16;
        chunk.encode2(CONST, 4, const1, Some(line)).unwrap();
        chunk.encode2(MOV, 3, 1, Some(line)).unwrap();
        chunk.encode3(CALL, 4, 1, 2, Some(line)).unwrap();
        chunk.encode1(SRET, 2, Some(line))?;
        chunk.args = 1;
        chunk.input_regs = 4;
        let add_ten = vm.alloc_lambda(Arc::new(chunk));

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        *vm.stack_mut(0) = add;
        *vm.stack_mut(1) = add_ten;
        *vm.stack_mut(3) = 6.into();
        *vm.stack_mut(4) = 3.into();
        *vm.stack_mut(8) = 12.into();
        chunk.encode3(CALL, 0, 2, 2, Some(line)).unwrap();
        chunk.encode3(CALL, 1, 1, 7, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let result = vm.stack(2).get_int(&vm)?;
        assert!(result == 9);
        let result = vm.stack(7).get_int(&vm)?;
        assert!(result == 22);
        // This chunk does not declare its registers, so the call clears those below its own.
        let mut chunk = Chunk::new("no_file", 1);
        let const1 = chunk.add_constant(vm.add_builtin(make_str)) as u16;
        chunk.encode2(CONST, 15, const1, Some(line)).unwrap();
        chunk.encode3(CALL, 15, 0, 15, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        vm.execute(Arc::new(chunk))?;
        match vm.stack(15) {
            Value::String(h) => assert!(vm.heap().get_string(h) == "builtin hello"),
            _ => panic!("bad make_str call"),
        }

        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        for i in 0..100 {
            *vm.stack_mut(i) = Value::Undefined;
        }
        *vm.stack_mut(0) = tadd;
        *vm.stack_mut(1) = add_ten;
        *vm.stack_mut(3) = 6.into();
        *vm.stack_mut(4) = 3.into();
        *vm.stack_mut(6) = 12.into();
        chunk.encode3(CALL, 0, 2, 2, Some(line)).unwrap();
        chunk.encode3(CALL, 1, 1, 5, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let result = vm.stack(2).get_int(&vm)?;
        assert!(result == 9);
        let result = vm.stack(5).get_int(&vm)?;
        assert!(result == 22);
        // This chunk does not declare its registers, so the call clears those below its own.
        let mut chunk = Chunk::new("no_file", 1);
        let const1 = chunk.add_constant(vm.add_builtin(make_str)) as u16;
        chunk.encode2(CONST, 10, const1, Some(line)).unwrap();
        chunk.encode3(CALL, 10, 0, 11, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        vm.execute(Arc::new(chunk))?;
        match vm.stack(11) {
            Value::String(h) => assert!(vm.heap().get_string(h) == "builtin hello"),
            _ => panic!("bad make_str call"),
        }

        Ok(())
    }

    #[test]
    fn test_jumps() -> VMResult<()> {
        let mut vm = Vm::new();
        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(2.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        *vm.stack_mut(0) = Value::True;
        *vm.stack_mut(1) = Value::False;
        *vm.stack_mut(2) = Value::Nil;
        *vm.stack_mut(3) = 0.into();
        let line = 1;
        chunk.encode2(CONST, 4, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 5);
        chunk.encode1(JMP, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 4, const1, Some(line))?;
        chunk.encode2(CONST, 5, const1, Some(line))?;

        chunk.encode2(CONST, 6, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 5);
        chunk.encode1(JMP, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 6, const1, Some(line))?;
        chunk.encode2(CONST, 7, const1, Some(line))?;

        let jmp = chunk.add_jump(chunk.code.len() as u32 + 7);
        chunk.encode1(JMP, jmp as u16, Some(line))?;
        let jmp_back = chunk.add_jump(chunk.code.len() as u32);
        chunk.encode2(CONST, 8, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 4);
        chunk.encode1(JMP, jmp as u16, Some(line))?;
        chunk.encode1(JMP, jmp_back as u16, Some(line))?;
        chunk.encode2(CONST, 9, const1, Some(line))?;

        chunk.encode2(CONST, 10, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPT, 0, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 10, const1, Some(line))?;
        chunk.encode2(CONST, 11, const1, Some(line))?;

        chunk.encode2(CONST, 12, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPT, 3, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 12, const1, Some(line))?;
        chunk.encode2(CONST, 13, const1, Some(line))?;

        chunk.encode2(CONST, 14, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPF, 1, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 14, const1, Some(line))?;
        chunk.encode2(CONST, 15, const1, Some(line))?;

        chunk.encode2(CONST, 16, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPF, 2, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 16, const1, Some(line))?;
        chunk.encode2(CONST, 17, const1, Some(line))?;

        chunk.encode2(CONST, 18, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPT, 1, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 18, const1, Some(line))?;
        chunk.encode2(CONST, 19, const1, Some(line))?;

        chunk.encode2(CONST, 20, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPT, 2, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 20, const1, Some(line))?;
        chunk.encode2(CONST, 21, const1, Some(line))?;

        chunk.encode2(CONST, 22, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPF, 0, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 22, const1, Some(line))?;
        chunk.encode2(CONST, 23, const1, Some(line))?;

        chunk.encode2(CONST, 24, const0, Some(line))?;
        let jmp = chunk.add_jump(chunk.code.len() as u32 + 6);
        chunk.encode2(JMPF, 3, jmp as u16, Some(line))?;
        chunk.encode2(CONST, 24, const1, Some(line))?;
        chunk.encode2(CONST, 25, const1, Some(line))?;

        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert!(vm.stack(4).get_int(&vm)? == 2);
        assert!(vm.stack(5).get_int(&vm)? == 3);
        assert!(vm.stack(6).get_int(&vm)? == 2);
        assert!(vm.stack(7).get_int(&vm)? == 3);
        assert!(vm.stack(8).get_int(&vm)? == 2);
        assert!(vm.stack(9).get_int(&vm)? == 3);
        assert!(vm.stack(10).get_int(&vm)? == 2);
        assert!(vm.stack(11).get_int(&vm)? == 3);
        assert!(vm.stack(12).get_int(&vm)? == 2);
        assert!(vm.stack(13).get_int(&vm)? == 3);
        assert!(vm.stack(14).get_int(&vm)? == 2);
        assert!(vm.stack(15).get_int(&vm)? == 3);
        assert!(vm.stack(16).get_int(&vm)? == 2);
        assert!(vm.stack(17).get_int(&vm)? == 3);
        assert!(vm.stack(18).get_int(&vm)? == 3);
        assert!(vm.stack(19).get_int(&vm)? == 3);
        assert!(vm.stack(20).get_int(&vm)? == 3);
        assert!(vm.stack(21).get_int(&vm)? == 3);
        assert!(vm.stack(22).get_int(&vm)? == 3);
        assert!(vm.stack(23).get_int(&vm)? == 3);
        assert!(vm.stack(24).get_int(&vm)? == 3);
        assert!(vm.stack(25).get_int(&vm)? == 3);
        Ok(())
    }

    #[test]
    fn test_vecs() -> VMResult<()> {
        let mut vm = Vm::new();
        let mut chunk = Chunk::new("no_file", 1);
        let zero = chunk.add_constant(0.into()) as u16;
        let hundred = chunk.add_constant(100.into()) as u16;
        let one = chunk.add_constant(1.into()) as u16;
        let line = 1;
        chunk.encode2(CONST, 2, hundred, Some(line))?;
        chunk.encode2(CONST, 3, zero, Some(line))?;
        chunk.encode2(CONST, 4, one, Some(line))?;
        chunk.encode3(VECMKD, 1, 2, 3, Some(line))?;
        chunk.encode2(VECPSH, 1, 4, Some(line))?;
        chunk.encode2(VECPOP, 1, 5, Some(line))?;
        chunk.encode2(VECPOP, 1, 6, Some(line))?;
        chunk.encode2(VECPSH, 1, 4, Some(line))?;
        chunk.encode2(VECPSH, 1, 4, Some(line))?;
        chunk.encode3(GET, 7, 1, 2, Some(line))?;
        chunk.encode3(SETCOL, 3, 1, 2, Some(line))?;
        chunk.encode3(GET, 8, 1, 2, Some(line))?;
        chunk.encode2(VECMK, 10, 2, Some(line))?;
        chunk.encode2(VECPSH, 10, 4, Some(line))?;
        chunk.encode2(VECPSH, 10, 3, Some(line))?;
        chunk.encode2(VECPOP, 10, 15, Some(line))?;
        chunk.encode2(VECPOP, 10, 16, Some(line))?;
        chunk.encode2(VECPSH, 10, 4, Some(line))?;
        chunk.encode2(VECPSH, 10, 4, Some(line))?;
        chunk.encode3(GET, 17, 10, 3, Some(line))?;
        chunk.encode3(SETCOL, 3, 10, 3, Some(line))?;
        chunk.encode3(GET, 18, 10, 3, Some(line))?;
        chunk.encode2(VECMK, 20, 2, Some(line))?;
        chunk.encode2(VECELS, 20, 2, Some(line))?;
        chunk.encode3(SETCOL, 3, 20, 3, Some(line))?;
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert!(vm.stack(5).get_int(&vm)? == 1);
        assert!(vm.stack(6).get_int(&vm)? == 0);
        assert!(vm.stack(7).get_int(&vm)? == 1);
        assert!(vm.stack(8).get_int(&vm)? == 0);

        assert!(vm.stack(15).get_int(&vm)? == 0);
        assert!(vm.stack(16).get_int(&vm)? == 1);
        assert!(vm.stack(17).get_int(&vm)? == 1);
        assert!(vm.stack(18).get_int(&vm)? == 0);
        let vc = vm.stack(1);
        if let Value::Vector(h) = vc {
            let v = vm.get_vector(h);
            assert!(v.len() == 101);
            assert!(v[0].get_int(&vm)? == 0);
        }
        let vc = vm.stack(10);
        if let Value::Vector(h) = vc {
            let v = vm.get_vector(h);
            assert!(v.len() == 2);
            assert!(v[0].get_int(&vm)? == 0);
            assert!(v[1].get_int(&vm)? == 1);
        }
        let vc = vm.stack(20);
        if let Value::Vector(h) = vc {
            let v = vm.get_vector(h);
            assert!(v.len() == 100);
            assert!(v[0].get_int(&vm)? == 0);
            assert!(v[1].is_undef());
            assert!(v[99].is_undef());
        }
        Ok(())
    }

    #[test]
    fn test_add() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const0 = chunk.add_constant(2.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(1)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(ADD, 0, 1, Some(line)).unwrap();
        chunk.encode2(ADD, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut vm = Vm::new();
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert!(vm.stack(0).get_int(&vm)? == 6);

        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(2_f32.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(1)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(ADD, 0, 1, Some(line)).unwrap();
        chunk.encode2(ADD, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        assert!(!item.is_int());
        assert!(item.is_number());
        assert!(item.get_float(&vm)? == 6.0);

        let mut chunk = Chunk::new("no_file", 1);
        for i in 0..501 {
            chunk.add_constant(i.into());
        }
        chunk.encode2(CONST, 1, 1, Some(line))?;
        chunk.encode2(CONST, 2, 2, Some(line))?;
        chunk.encode2(CONST, 5, 5, Some(line))?;
        chunk.encode2(CONST, 500, 500, Some(line))?;
        chunk.encode2(MOV, 0, 1, Some(line)).unwrap();
        chunk.encode2(ADD, 0, 2, Some(line)).unwrap();
        chunk.encode2(ADD, 0, 5, Some(line)).unwrap();
        chunk.encode2(ADD, 500, 0, Some(line)).unwrap();
        chunk.encode2(MOV, 1, 500, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        let item2 = vm.stack(1);
        assert!(item.is_int());
        assert!(item.get_int(&vm)? == 8);
        assert!(item2.get_int(&vm)? == 508);
        Ok(())
    }

    #[test]
    fn test_sub() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const0 = chunk.add_constant(2.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(1)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(SUB, 0, 1, Some(line)).unwrap();
        chunk.encode2(SUB, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut vm = Vm::new();
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert_eq!(vm.stack(0).get_int(&vm)?, -2);

        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(5_f32.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(1)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(SUB, 0, 1, Some(line)).unwrap();
        chunk.encode2(SUB, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        assert!(!item.is_int(), "Item an int");
        assert!(item.is_number(), "Item not a number");
        assert_eq!(item.get_float(&vm)?, 1.0);

        let mut chunk = Chunk::new("no_file", 1);
        for i in 0..501 {
            chunk.add_constant(i.into());
        }
        chunk.encode2(CONST, 1, 1, Some(line))?;
        chunk.encode2(CONST, 2, 2, Some(line))?;
        chunk.encode2(CONST, 5, 5, Some(line))?;
        chunk.encode2(CONST, 500, 500, Some(line))?;
        chunk.encode2(SUB, 1, 2, Some(line)).unwrap();
        chunk.encode2(SUB, 5, 1, Some(line)).unwrap();
        chunk.encode2(MOV, 0, 5, Some(line)).unwrap();
        chunk.encode2(SUB, 500, 5, Some(line)).unwrap();
        chunk.encode2(MOV, 1, 500, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        let item2 = vm.stack(1);
        assert!(item.is_int(), "Item not an int");
        assert_eq!(item.get_int(&vm)?, 6);
        assert_eq!(item2.get_int(&vm)?, 494);
        Ok(())
    }

    #[test]
    fn test_mul() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const0 = chunk.add_constant(2.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(1)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(MUL, 0, 1, Some(line)).unwrap();
        chunk.encode2(MUL, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut vm = Vm::new();
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert!(vm.stack(0).get_int(&vm)? == 6);

        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(5_f32.into()) as u16;
        let const1 = chunk.add_constant(3.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(2)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(MUL, 0, 1, Some(line)).unwrap();
        chunk.encode2(MUL, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        assert!(!item.is_int());
        assert!(item.is_number());
        assert!(item.get_float(&vm)? == 30.0);

        let mut chunk = Chunk::new("no_file", 1);
        for i in 0..501 {
            chunk.add_constant(i.into());
        }
        chunk.encode2(CONST, 1, 1, Some(line))?;
        chunk.encode2(CONST, 2, 2, Some(line))?;
        chunk.encode2(CONST, 5, 5, Some(line))?;
        chunk.encode2(CONST, 500, 500, Some(line))?;
        chunk.encode2(MOV, 0, 2, Some(line)).unwrap();
        chunk.encode2(MUL, 0, 1, Some(line)).unwrap();
        chunk.encode2(MUL, 0, 5, Some(line)).unwrap();
        chunk.encode2(MUL, 500, 0, Some(line)).unwrap();
        chunk.encode2(MOV, 1, 500, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        let item2 = vm.stack(1);
        assert!(item.is_int());
        assert!(item.get_int(&vm)? == 10);
        assert!(item2.get_int(&vm)? == 5000);
        Ok(())
    }

    #[test]
    fn test_div() -> VMResult<()> {
        let mut chunk = Chunk::new("no_file", 1);
        let line = 1;
        let const0 = chunk.add_constant(18.into()) as u16;
        let const1 = chunk.add_constant(2.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(3)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(DIV, 0, 1, Some(line)).unwrap();
        chunk.encode2(DIV, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let mut vm = Vm::new();
        let val10 = 10_f32.into();
        let val0 = 0_f32.into();
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        assert!(vm.stack(0).get_int(&vm)? == 3);

        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(val10) as u16;
        let const1 = chunk.add_constant(2.into()) as u16;
        let const2 = chunk.add_constant(Value::Byte(2)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(CONST, 2, const2, Some(line))?;
        chunk.encode2(DIV, 0, 1, Some(line)).unwrap();
        chunk.encode2(DIV, 0, 2, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        assert!(!item.is_int());
        assert!(item.is_number());
        assert!(item.get_float(&vm)? == 2.5);

        let mut chunk = Chunk::new("no_file", 1);
        for i in 0..501 {
            chunk.add_constant(i.into());
        }
        chunk.encode2(CONST, 1, 1, Some(line))?;
        chunk.encode2(CONST, 2, 2, Some(line))?;
        chunk.encode2(CONST, 10, 10, Some(line))?;
        chunk.encode2(CONST, 500, 500, Some(line))?;
        chunk.encode2(MOV, 0, 2, Some(line)).unwrap();
        chunk.encode2(DIV, 0, 1, Some(line)).unwrap();
        chunk.encode2(DIV, 10, 0, Some(line)).unwrap();
        chunk.encode2(MOV, 0, 10, Some(line)).unwrap();
        chunk.encode2(DIV, 500, 0, Some(line)).unwrap();
        chunk.encode2(MOV, 1, 500, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        vm.execute(chunk)?;
        let item = vm.stack(0);
        let item2 = vm.stack(1);
        assert!(item.is_int());
        assert!(item.get_int(&vm)? == 5);
        assert!(item2.get_int(&vm)? == 100);

        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(10.into()) as u16;
        let const1 = chunk.add_constant(0.into()) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(DIV, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        let res = vm.execute(chunk);
        assert!(res.is_err());
        assert!(res.unwrap_err().to_string() == "[rt]: Divide by zero error.");

        let mut chunk = Chunk::new("no_file", 1);
        let const0 = chunk.add_constant(val10) as u16;
        let const1 = chunk.add_constant(val0) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(DIV, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        let res = vm.execute(chunk);
        assert!(res.is_err());
        assert!(res.unwrap_err().to_string() == "[rt]: Divide by zero error.");

        let mut chunk = Chunk::new("no_file", 1);
        let const1 = chunk.add_constant(Value::Byte(0)) as u16;
        chunk.encode2(CONST, 0, const0, Some(line))?;
        chunk.encode2(CONST, 1, const1, Some(line))?;
        chunk.encode2(DIV, 0, 1, Some(line)).unwrap();
        chunk.encode0(RET, Some(line))?;
        let chunk = Arc::new(chunk);
        let res = vm.execute(chunk);
        assert!(res.is_err());
        assert!(res.unwrap_err().to_string() == "[rt]: Divide by zero error.");
        Ok(())
    }

    #[test]
    fn test_equality() {
        let vm = Vm::new();

        let byte = Value::Byte(2);
        let another_byte = Value::Byte(2);
        let int = Value::Int([0, 0, 0, 0, 0, 0, 2]);
        let another_int = Value::Int([0, 0, 0, 0, 0, 0, 2]);
        let float = Value::Float(2.0.into());
        let another_float = Value::Float(2.0000000000000000000000000000000000000000001.into());

        // testing `=`
        assert!(vm.is_equal_pair(byte, int).unwrap().is_true());
        assert!(vm.is_equal_pair(byte, float).unwrap().is_false());
        assert!(vm.is_equal_pair(int, float).unwrap().is_false());

        // testing `identical?`
        assert!(byte == another_byte);
        assert!(int == another_int);
        assert!(float == another_float);
        assert!(byte != int);
        assert!(byte != float);
        assert!(int != float);
    }
}
