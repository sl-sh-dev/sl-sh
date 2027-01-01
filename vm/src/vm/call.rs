//! Vm functions to handle runtime calling of anything callable.

use std::sync::Arc;

use super::{Unwind, unwind_error};
use crate::{CallFrame, Chunk, Continuation, Defer, GVm, Handle, SRET, VMError, VMResult, Value};

impl<ENV> GVm<ENV> {
    /// Setup the rest (&) arguments for a callable.  This allocates: the caller makes sure the
    /// callable (and its captures) are kept.
    pub(crate) fn setup_rest(
        &mut self,
        chunk: &Arc<Chunk>,
        first_reg: u16,
        num_args: u16,
    ) -> (usize, Value) {
        let rest_reg = first_reg + chunk.args + chunk.opt_args;
        let v = if num_args < (chunk.args + chunk.opt_args) {
            Value::Nil
        } else {
            let rest = (rest_reg..=first_reg + num_args).map(|r| self.register(r as usize));
            self.new_list_ro(rest.collect())
        };
        (rest_reg.into(), v)
    }

    /// Rust code (a builtin) can't be resumed once it has returned, so nor can a continuation that
    /// was captured in Lisp code it called.
    pub(super) fn can_resume(&self, k: &Continuation) -> bool {
        self.roots.nested.get(k.depth - 1).map(|run| run.call_id) == Some(k.call_id)
    }

    /// If the function that runs is one the continuation goes back into: the defers it had when the
    /// continuation was captured.
    fn defers_in_continuation<'a>(&'a self, k: &'a Continuation) -> Option<&'a [Defer]> {
        let run = self.roots.nested.last()?;
        let top = self.roots.stack.top();
        let id = self.call_frame().map(|frame| frame.id);
        let frame_at = |idx: usize| match k.stack[idx] {
            Value::CallFrame(handle) => Some(handle),
            _ => None,
        };
        let mut at = k.frame.stack_top;
        let mut defers = &k.frame.defers[..];
        let mut frame = frame_at(at);
        // From the function that captured it to its callers.
        while at >= top {
            let this = frame.map(|handle| self.heap.get_callframe(handle));
            if at == top && this.map(|frame| frame.id) == id {
                // The first function of a run has no call frame.
                return (id.is_some() || k.run_id == run.run_id).then_some(defers);
            }
            let caller = this?;
            defers = &caller.defers;
            // The frame of a call can be in register 0 of the first function.
            frame = if caller.stack_top == at {
                None
            } else {
                frame_at(caller.stack_top)
            };
            at = caller.stack_top;
        }
        None
    }

    /// Leave the functions that are not part of the continuation, one by one, and run their defers
    /// first.  Then go on there.  chunk is running and makes this call.
    fn call_continuation(
        &mut self,
        handle: Handle,
        mut chunk: Arc<Chunk>,
        arg: Value,
    ) -> Result<Arc<Chunk>, (VMError, Arc<Chunk>)> {
        let mut left_caller = false;
        loop {
            let k = self.heap.get_continuation(handle);
            let stays = self.defers_in_continuation(k);
            let goes_on = stays.is_some();
            let keep = stays.map_or(0, |stays| {
                let both = stays.iter().zip(&self.roots.defers);
                both.take_while(|(a, b)| a.id == b.id).count()
            });
            if self.roots.defers.len() > keep {
                return if left_caller {
                    // Here a new chunk makes the call: to run the defers, and those of the callers.
                    self.call_instead(Value::Continuation(handle), arg)
                        .map_err(|e| (e, chunk))
                } else {
                    // Then this call is made again.
                    self.ip_ptr = self.current_ip_ptr;
                    self.call_defer(chunk)
                };
            }
            if goes_on {
                break;
            }
            let Some(caller) = self.leave_function() else {
                break;
            };
            chunk = caller;
            left_caller = true;
        }
        Ok(self.resume(handle, arg))
    }

    /// Call the last defer of the function that runs (chunk).
    pub(super) fn call_defer(
        &mut self,
        chunk: Arc<Chunk>,
    ) -> Result<Arc<Chunk>, (VMError, Arc<Chunk>)> {
        let defer = self.roots.defers.pop().expect("there is a defer");
        let first_reg = (chunk.input_regs + chunk.extra_regs + 1) as u16;
        // It must run, also if the stack is full.
        let limit = self.roots.stack.use_reserve();
        let chunk = self.make_call(defer.lambda, chunk, first_reg, 0, false);
        self.roots.stack.set_limit(limit);
        chunk
    }

    /// Go back to the caller without a result, see pop_call_frame.
    pub(super) fn leave_function(&mut self) -> Option<Arc<Chunk>> {
        let frame = self.roots.stack.top();
        let caller = self.pop_call_frame()?;
        // The frame can be where that of the caller is looked for: a form that is executed can make
        // a call in its register 0.
        self.set_result(frame, Value::Undefined);
        Some(caller)
    }

    /// Build a call frame to be placed on the stack before transferring to a new chunk.
    pub(crate) fn make_call_frame(
        &mut self,
        chunk: Arc<Chunk>,
        called: Value,
        with_defers: bool,
    ) -> CallFrame {
        let defers = if with_defers {
            std::mem::take(&mut self.roots.defers)
        } else {
            Vec::new()
        };
        let frame = CallFrame {
            id: self.callframe_id,
            chunk,
            ip: self.ip_ptr,
            current_ip: self.current_ip_ptr,
            stack_top: self.roots.stack.top(),
            this_fn: self.roots.this_fn,
            defers,
            on_error: self.roots.on_error,
            called,
        };
        self.callframe_id += 1;
        frame
    }

    /// Go back to the code that made the current call and return its chunk, or None if Rust made it.
    pub(super) fn pop_call_frame(&mut self) -> Option<Arc<Chunk>> {
        self.roots.stack.lower_max(self.roots.stack.top());
        let frame = self.call_frame()?;
        let stack_top = frame.stack_top;
        let ip_ptr = frame.ip;
        let current_ip = frame.current_ip;
        let this_fn = frame.this_fn;
        let on_error = frame.on_error;
        let chunk = frame.chunk.clone();
        self.copy_frame_defers(); // Do this BEFORE we change stack_top...
        self.roots.stack.set_top(stack_top);
        self.roots
            .stack
            .restore_max(stack_top + chunk.input_regs + chunk.extra_regs);
        self.ip_ptr = ip_ptr;
        self.current_ip_ptr = current_ip;
        self.roots.this_fn = this_fn;
        self.roots.on_error = on_error;
        self.root_chunk(&chunk);
        Some(chunk)
    }

    /// Put the result of a call where its call frame was (a place on the stack).  That of a defer
    /// goes nowhere: its frame is past the registers of the function.
    #[inline]
    pub(super) fn set_result(&mut self, frame: usize, res: Value) {
        if frame <= self.roots.stack.max() {
            self.roots.stack.set(frame, res);
        }
    }

    /// The constants of the chunk that runs must be roots.  Its lambda (this_fn) holds them, but a
    /// chunk that is not a function has none: a continuation can go back to one that was executed
    /// long ago.
    pub(super) fn root_chunk(&mut self, chunk: &Arc<Chunk>) {
        if self.roots.this_fn.is_none()
            && let Some(state) = self.roots.nested.last_mut()
        {
            state.chunk = chunk.clone();
        }
    }

    /// Replace the function that runs by one that only returns res, that runs the defers.
    fn return_after_defers(&mut self, res: Value) -> Arc<Chunk> {
        let mut chunk = Chunk::new("return", 1);
        chunk.encode1(SRET, 1, Some(1)).expect("a small chunk");
        chunk.input_regs = 1; // The call frame.
        let chunk = Arc::new(chunk);
        let top = self.roots.stack.top();
        self.roots.stack.lower_max(top);
        // This one was in use, for what was called.
        self.roots.stack.restore_max(top + 1);
        self.mov_register(1, res);
        self.roots.this_fn = None;
        self.root_chunk(&chunk);
        self.ip_ptr = get_code!(chunk);
        chunk
    }

    /// stack_max is what it was before the call was set up.
    fn finish_special_call(
        &mut self,
        chunk: Arc<Chunk>,
        tail_call: bool,
        first_reg: u16,
        stack_max: usize,
        res: Value,
    ) -> Arc<Chunk> {
        if tail_call && !self.roots.defers.is_empty() {
            // A recur can bring the defers of the pass before it to a tail call.
            return self.return_after_defers(res);
        }
        let res_reg = self.roots.stack.top() + first_reg as usize;
        // A tail call goes back to the last call frame so SRET does not mess up the return of a
        // builtin or other special call.
        let caller = if tail_call {
            self.pop_call_frame()
        } else {
            None
        };
        if caller.is_none() {
            self.roots.stack.lower_max(stack_max);
        }
        self.set_result(res_reg, res);
        caller.unwrap_or(chunk)
    }

    /// Reserve the registers for a call to l, return what stack_max will be.
    #[inline]
    fn reserve_call(&mut self, l: &Chunk, first_reg: u16, tail_call: bool) -> VMResult<usize> {
        let top = if tail_call {
            self.roots.stack.top()
        } else {
            self.roots.stack.top() + first_reg as usize
        };
        let max = top + l.input_regs + l.extra_regs;
        // Setting up the call allocates: count its registers in from the start.
        self.roots.stack.raise_max(max)?;
        Ok(max)
    }

    /// Main function to match and execute anything that is callable.
    pub(super) fn make_call(
        &mut self,
        lambda: Value,
        chunk: Arc<Chunk>,
        first_reg: u16,
        num_args: u16,
        tail_call: bool,
    ) -> Result<Arc<Chunk>, (VMError, Arc<Chunk>)> {
        // Need to deref.
        let mut lambda = lambda;
        while let Value::Value(handle) = lambda {
            lambda = self.get_value(handle);
        }
        // The arguments can be past the registers of the caller (call/cc and the error handler do
        // that): count them in, so they stay alive and nothing a builtin calls overwrites them.
        let stack_max = self.roots.stack.max();
        let first = self.roots.stack.top() + first_reg as usize;
        self.roots
            .stack
            .raise_max(first + num_args as usize)
            .map_err(|e| (e, chunk.clone()))?;
        match lambda {
            Value::Builtin(f_idx) => {
                let func = self.builtins[f_idx as usize].func;
                // SAFETY: a builtin only gets the public functions of the VM.  Those write registers
                // only to run Lisp, which has its own, above max.
                let args = unsafe { self.roots.stack.args(first + 1, num_args as usize) };
                let scope = self.begin_scope();
                self.last_call_id += 1;
                self.call_id = self.last_call_id;

                let res = func(self, args).map_err(|mut e| {
                    if self.roots.unwind.is_some() {
                        // This continues whatever the builtin made of the error.
                        e = unwind_error();
                    }
                    // The error comes from code the builtin called: put the builtin on the
                    // stack, for the debugger.  (Not for a tail call, the frame would replace that
                    // of the function that makes the call and point to itself.)
                    if self.err_frame().is_some()
                        && self.roots.on_error.is_none()
                        && self.roots.unwind.is_none()
                        && !tail_call
                    {
                        // We should be OK making the frame here only when needed.  If a builtin
                        // calls Lisp it uses call_value, which restores the state.
                        let frame = self.make_call_frame(chunk.clone(), lambda, false);
                        // Only the Rust error holds a Lisp error's object.
                        self.keep_held(&e);
                        let call_frame = self.new_call_frame(frame);
                        self.mov_register(first_reg as usize, call_frame);
                        self.roots
                            .stack
                            .set_top(self.roots.stack.top() + first_reg as usize);
                    }
                    (e, chunk.clone())
                });
                self.end_scope(scope);
                let res = res?;
                // The builtin may have dropped the error of a continuation called in its callback.
                self.roots.unwind = None;
                Ok(self.finish_special_call(chunk, tail_call, first_reg, stack_max, res))
            }
            Value::Lambda(handle) => {
                let l = self.heap.get_lambda(handle);
                check_num_args(&l, num_args).map_err(|e| (e, chunk.clone()))?;
                let max = self
                    .reserve_call(&l, first_reg, tail_call)
                    .map_err(|e| (e, chunk.clone()))?;
                if l.rest {
                    // An error handler or a defer may only be held here.
                    let scope = self.begin_scope();
                    self.keep(lambda);
                    let (rest_reg, h) = self.setup_rest(&l, first_reg, num_args);
                    self.end_scope(scope);
                    self.roots.stack.set(self.roots.stack.top() + rest_reg, h);
                }
                if !tail_call {
                    let frame = self.make_call_frame(chunk, lambda, true);
                    let aframe = self.new_call_frame(frame);
                    self.mov_register(first_reg as usize, aframe);
                    self.roots.stack.set_top(first);
                }
                // For a tail call: there are registers of the function this replaces above max.
                self.roots.stack.lower_max(max);
                self.roots.this_fn = Some(lambda);
                self.ip_ptr = get_code!(l);
                self.clear_opts(&l, num_args);
                Ok(l)
            }
            Value::Closure(handle) => {
                let (l, _) = self.heap.get_closure(handle);
                check_num_args(&l, num_args).map_err(|e| (e, chunk.clone()))?;
                let max = self
                    .reserve_call(&l, first_reg, tail_call)
                    .map_err(|e| (e, chunk.clone()))?;
                let cap_first = if l.rest {
                    let scope = self.begin_scope();
                    self.keep(lambda);
                    let (rest_reg, h) = self.setup_rest(&l, first_reg, num_args);
                    self.end_scope(scope);
                    self.roots.stack.set(self.roots.stack.top() + rest_reg, h);
                    rest_reg + 1
                } else {
                    (first_reg + l.args + l.opt_args + 1) as usize
                };

                let caps = self.heap.get_closure_captures(handle);
                let first_cap = self.roots.stack.top() + cap_first;
                for (i, c) in caps.iter().enumerate() {
                    self.roots.stack.set(first_cap + i, Value::Value(*c));
                }

                if !tail_call {
                    let frame = self.make_call_frame(chunk, lambda, true);
                    let aframe = self.new_call_frame(frame);
                    self.roots.stack.set(first, aframe);
                    self.roots.stack.set_top(first);
                } else {
                    assert_eq!(first_reg, 0);
                }
                // For a tail call: there are registers of the function this replaces above max.
                self.roots.stack.lower_max(max);
                self.roots.this_fn = Some(lambda);
                self.ip_ptr = get_code!(l);
                self.clear_opts(&l, num_args);
                Ok(l)
            }
            Value::Continuation(handle) => {
                let k = self.heap.get_continuation(handle);
                if num_args != 1 {
                    return Err((VMError::new_vm("Continuation takes one argument."), chunk));
                }
                let depth = k.depth;
                if !self.can_resume(k) {
                    return Err((
                        VMError::new_vm(
                            "The builtin this continuation was captured in has returned.",
                        ),
                        chunk,
                    ));
                }
                if depth < self.roots.nested.len() {
                    // The builtins that run this code must return first: run_chunk makes the call
                    // when this error gets to where the continuation was captured.
                    self.roots.unwind = Some(Unwind {
                        continuation: lambda,
                        arg: self.register(first_reg as usize + 1),
                        depth,
                    });
                    return Err((unwind_error(), chunk));
                }
                let arg = self.register(first_reg as usize + 1);
                self.call_continuation(handle, chunk, arg)
            }
            Value::Map(handle) => {
                let res = self
                    .call_map(handle, first_reg, num_args)
                    .map_err(|e| (e, chunk.clone()))?;
                Ok(self.finish_special_call(chunk, tail_call, first_reg, stack_max, res))
            }
            Value::Vector(handle) => {
                let res = self
                    .call_vector(handle, first_reg, num_args)
                    .map_err(|e| (e, chunk.clone()))?;
                Ok(self.finish_special_call(chunk, tail_call, first_reg, stack_max, res))
            }
            Value::Pair(_) | Value::List(_, _) => {
                let res = self
                    .call_list(lambda, first_reg, num_args)
                    .map_err(|e| (e, chunk.clone()))?;
                Ok(self.finish_special_call(chunk, tail_call, first_reg, stack_max, res))
            }
            _ => Err((
                VMError::new_vm(format!("CALL: Not a callable {lambda:?}.")),
                chunk,
            )),
        }
    }

    /// Go back to where a continuation was captured, arg is the result of the call/cc there.
    /// Returns the chunk to run.
    pub(super) fn resume(&mut self, continuation: Handle, arg: Value) -> Arc<Chunk> {
        let k = self.heap.get_continuation(continuation);
        let frame = &k.frame;
        let chunk = frame.chunk.clone();
        let depth = self.roots.nested.len();
        let run = self.roots.nested.last_mut().expect("a chunk is running");
        run.run_id = k.run_id;
        let start = if depth == 1 { 0 } else { run.first };
        let stack = &mut self.roots.stack;
        stack.use_reserve();
        stack.raise_max(k.stack.len() - 1).expect("it was in use");
        // What is below this run did not change, and a builtin that runs it has its arguments there.
        stack.copy_in(start, &k.stack[start..]);
        stack.set(k.arg_reg, arg);
        stack.set_top(frame.stack_top);
        stack.lower_max(frame.stack_top + chunk.input_regs + chunk.extra_regs);
        stack.free_reserve();
        self.roots.defers.clone_from(&frame.defers);
        self.roots.this_fn = frame.this_fn;
        self.roots.on_error = frame.on_error;
        self.roots.err_frame = None;
        self.ip_ptr = frame.ip;
        self.current_ip_ptr = frame.current_ip;
        self.root_chunk(&chunk);
        chunk
    }

    /// Clear out the unused optional regs.
    /// Will clear working set to avoid writing to globals or closures by accident.
    fn clear_opts(&mut self, l: &Chunk, num_args: u16) {
        // First clear any optional arguments.
        let end_arg = if l.rest {
            // Do not clear the rest arg.
            l.args + l.opt_args - 1
        } else {
            l.args + l.opt_args
        };
        for r in num_args..end_arg {
            self.mov_register(r as usize + 1, Value::Undefined);
        }
        // Clear extra regs so things like closures or globals don't get changed by mistake.
        for r in l.input_regs.max(1)..=l.input_regs + l.extra_regs {
            self.mov_register(r, Value::Undefined);
        }
    }
}

/// Verify the number of args provided will work with a chunk.
fn check_num_args(l: &Chunk, num_args: u16) -> VMResult<()> {
    if l.rest {
        // The rest argument is the last one: it is counted in opt_args if there are any.
        let required = if l.opt_args == 0 { l.args - 1 } else { l.args };
        if num_args < required {
            return Err(VMError::new_vm(format!(
                "Too few arguments, expected at least {required} got {num_args}."
            )));
        }
    } else {
        if num_args < l.args {
            return Err(VMError::new_vm(format!(
                "Too few arguments, expected at least {} got {}.",
                l.args, num_args
            )));
        }
        if num_args > (l.args + l.opt_args) {
            return Err(VMError::new_vm(format!(
                "Too many arguments, expected no more than {} got {}.",
                (l.args + l.opt_args),
                num_args
            )));
        }
    }
    Ok(())
}
