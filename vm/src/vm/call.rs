//! Vm functions to handle runtime calling of anything callable.

use std::sync::Arc;

use super::{Unwind, unwind_error};
use crate::{CallFrame, Chunk, Continuation, GVm, VMError, VMResult, Value};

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
            let rest_len = (num_args - (chunk.args + chunk.opt_args)) as usize + 1;
            let mut r = vec![Value::Undefined; rest_len];
            r.copy_from_slice(
                &self.register_slice()[rest_reg as usize..(rest_reg as usize + rest_len)],
            );
            self.new_list_ro(r)
        };
        (rest_reg.into(), v)
    }

    fn k_unshared_stack(&self, stack_top: usize, k: &Continuation) -> Option<(usize, &Vec<Value>)> {
        if !k.stack.is_empty() {
            if k.frame.stack_top >= stack_top {
                if let Value::CallFrame(h) = self.stack(stack_top) {
                    let frame = self.heap().get_callframe(h);
                    if let Value::CallFrame(k_h) = k.stack[stack_top] {
                        let k_frame = self.heap().get_callframe(k_h);
                        if frame.id != k_frame.id {
                            return Some((frame.next_defers(), &frame.defers));
                        }
                    } else {
                        return Some((frame.next_defers(), &frame.defers));
                    }
                }
            } else if let Value::CallFrame(h) = self.stack(stack_top) {
                let frame = self.heap().get_callframe(h);
                // If the continuation and frame have the same id then don't use the frame defers
                // (will lead to double deferring in some cases without this).
                return if k.frame.id == frame.id {
                    None
                } else {
                    Some((frame.next_defers(), &frame.defers))
                };
            }
        }
        None
    }

    /// Rust code (a builtin) can't be resumed once it has returned, so nor can a continuation that
    /// was captured in Lisp code it called.
    pub(super) fn can_resume(&self, k: &Continuation) -> bool {
        self.nested.get(k.depth - 1).map(|run| run.call_id) == Some(k.call_id)
    }

    fn k_defers(&self, k: &Continuation) -> Option<usize> {
        if !self.defers.is_empty() {
            return None;
        }
        let mut stack_top = if let Some(k_stack_top) = self.k_stack_top {
            k_stack_top
        } else {
            self.stack_top
        };
        while let Some((next_stack_top, defers)) = self.k_unshared_stack(stack_top, k) {
            if stack_top == next_stack_top {
                break;
            }
            if !defers.is_empty() {
                return Some(stack_top);
            }
            stack_top = next_stack_top;
        }
        None
    }

    /// Build a call frame to be placed on the stack before transferring to a new chunk.
    pub(crate) fn make_call_frame(
        &mut self,
        chunk: Arc<Chunk>,
        called: Value,
        with_defers: bool,
    ) -> CallFrame {
        let defers = if with_defers {
            std::mem::take(&mut self.defers)
        } else {
            Vec::new()
        };
        let k_stack_top = if with_defers {
            self.k_stack_top.take()
        } else {
            None
        };
        let frame = CallFrame {
            id: self.callframe_id,
            chunk,
            ip: self.ip_ptr,
            current_ip: self.current_ip_ptr,
            stack_top: self.stack_top,
            this_fn: self.this_fn,
            defers,
            k_stack_top,
            on_error: self.on_error,
            called,
        };
        self.callframe_id += 1;
        frame
    }

    /// Go back to the code that made the current call and return its chunk, or None if Rust made it.
    /// The caller must do make_registers.
    pub(super) fn pop_call_frame(&mut self) -> Option<Arc<Chunk>> {
        self.lower_stack_max(self.stack_top);
        let frame = self.call_frame()?;
        let stack_top = frame.stack_top;
        let ip_ptr = frame.ip;
        let current_ip = frame.current_ip;
        let this_fn = frame.this_fn;
        let on_error = frame.on_error;
        let k_stack_top = frame.k_stack_top;
        let chunk = frame.chunk.clone();
        self.copy_frame_defers(); // Do this BEFORE we change stack_top...
        self.stack_top = stack_top;
        self.stack_max = stack_top + chunk.input_regs + chunk.extra_regs;
        self.ip_ptr = ip_ptr;
        self.current_ip_ptr = current_ip;
        self.this_fn = this_fn;
        self.on_error = on_error;
        self.k_stack_top = k_stack_top;
        self.root_chunk(&chunk);
        Some(chunk)
    }

    /// The constants of the chunk that runs must be roots.  Its lambda (this_fn) holds them, but a
    /// chunk that is not a function has none: a continuation can go back to one that was executed
    /// long ago.
    pub(super) fn root_chunk(&mut self, chunk: &Arc<Chunk>) {
        if self.this_fn.is_none()
            && let Some(state) = self.nested.last_mut()
        {
            state.chunk = chunk.clone();
        }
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
        let res_reg = self.stack_top + first_reg as usize;
        // A tail call goes back to the last call frame so SRET does not mess up the return of a
        // builtin or other special call.
        let caller = if tail_call {
            self.pop_call_frame()
        } else {
            None
        };
        if caller.is_none() {
            self.lower_stack_max(stack_max);
        }
        *self.stack_mut(res_reg) = res;
        caller.unwrap_or(chunk)
    }

    /// Reserve the registers for a call to l, return what stack_max will be.
    #[inline]
    fn reserve_call(&mut self, l: &Chunk, first_reg: u16, tail_call: bool) -> VMResult<usize> {
        let top = if tail_call {
            self.stack_top
        } else {
            self.stack_top + first_reg as usize
        };
        let max = top + l.input_regs + l.extra_regs;
        self.reserve_stack(max)?;
        // Setting up the call allocates: count its registers in from the start.
        self.stack_max = self.stack_max.max(max);
        Ok(max)
    }

    /// Main function to match and execute anything that is callable.
    pub fn make_call(
        &mut self,
        lambda: Value,
        chunk: Arc<Chunk>,
        first_reg: u16,
        num_args: u16,
        tail_call: bool,
    ) -> Result<Arc<Chunk>, (VMError, Arc<Chunk>)> {
        let mut do_cont = false;
        // Need to deref.
        let mut lambda = lambda;
        while let Value::Value(handle) = lambda {
            lambda = self.get_value(handle);
        }
        // The arguments can be past the registers of the caller (call/cc and the error handler do
        // that): count them in, so they stay alive and nothing a builtin calls overwrites them.
        let stack_max = self.stack_max;
        let args_max = self.stack_top + first_reg as usize + num_args as usize;
        if args_max > stack_max {
            self.reserve_stack(args_max)
                .map_err(|e| (e, chunk.clone()))?;
            self.stack_max = args_max;
        }
        let result = match lambda {
            Value::Builtin(f_idx) => {
                let last_reg = (first_reg + num_args + 1) as usize;
                let f = &self.builtins[f_idx as usize];
                let regs = self.register_slice();
                let scope = self.begin_scope();
                self.last_call_id += 1;
                self.call_id = self.last_call_id;

                let res = (f.func)(self, &regs[(first_reg + 1) as usize..last_reg]).map_err(|e| {
                    // The error comes from code the builtin called: put the builtin on the
                    // stack, for the debugger.  (Not for a tail call, the frame would replace that
                    // of the function that makes the call and point to itself.)
                    if self.err_frame().is_some() && self.on_error.is_none() && !tail_call {
                        // We should be OK making the frame here only when needed.  If a builtin
                        // calls bytecode it should be using do_call() which will restore state.
                        let frame = self.make_call_frame(chunk.clone(), lambda, false);
                        // Only the Rust error holds a Lisp error's object.
                        self.keep_held(&e);
                        let call_frame = self.new_call_frame(frame);
                        mov_register!(self, first_reg as usize, call_frame);
                        self.stack_top += first_reg as usize;
                    }
                    (e, chunk.clone())
                });
                self.end_scope(scope);
                let res = res?;
                // The builtin may have dropped the error of a continuation called in its callback.
                self.unwind = None;
                Ok(self.finish_special_call(chunk, tail_call, first_reg, stack_max, res))
            }
            Value::Lambda(handle) => {
                let l = self.heap().get_lambda(handle);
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
                    *self.stack_mut(self.stack_top + rest_reg) = h;
                }
                if !tail_call {
                    let frame = self.make_call_frame(chunk, lambda, true);
                    let aframe = self.new_call_frame(frame);
                    mov_register!(self, first_reg as usize, aframe);
                    self.stack_top += first_reg as usize;
                }
                // For a tail call: there are registers of the function this replaces above max.
                self.lower_stack_max(max);
                self.this_fn = Some(lambda);
                self.ip_ptr = get_code!(l);
                self.clear_opts(&l, first_reg, num_args);
                Ok(l)
            }
            Value::Closure(handle) => {
                let stack_top = self.stack_top;
                let (l, _) = self.heap().get_closure(handle);
                check_num_args(&l, num_args).map_err(|e| (e, chunk.clone()))?;
                let max = self
                    .reserve_call(&l, first_reg, tail_call)
                    .map_err(|e| (e, chunk.clone()))?;
                let cap_first = if l.rest {
                    let scope = self.begin_scope();
                    self.keep(lambda);
                    let (rest_reg, h) = self.setup_rest(&l, first_reg, num_args);
                    self.end_scope(scope);
                    *self.stack_mut(self.stack_top + rest_reg) = h;
                    rest_reg + 1
                } else {
                    (first_reg + l.args + l.opt_args + 1) as usize
                };

                // Take the heap so we can mutate self.  Put it back when done or will panic on next access.
                let heap = self.heap.take().expect("VM must have a Heap!");
                let caps = heap.get_closure_captures(handle);
                for (i, c) in caps.iter().enumerate() {
                    *self.stack_mut(self.stack_top + cap_first + i) = Value::Value(*c);
                }
                // Put the heap back, if this doesn't happen will panic on next access attempt.
                self.heap = Some(heap);

                if !tail_call {
                    let frame = self.make_call_frame(chunk, lambda, true);
                    let aframe = self.new_call_frame(frame);
                    *self.stack_mut(stack_top + first_reg as usize) = aframe;
                    self.stack_top += first_reg as usize;
                } else {
                    assert_eq!(first_reg, 0);
                }
                // For a tail call: there are registers of the function this replaces above max.
                self.lower_stack_max(max);
                self.this_fn = Some(lambda);
                self.ip_ptr = get_code!(l);
                self.clear_opts(&l, first_reg, num_args);
                Ok(l)
            }
            Value::Continuation(handle) => {
                let k = self.heap().get_continuation(handle);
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
                if depth < self.nested.len() {
                    // The builtins that run this code must return first: execute2 makes the call
                    // when this error gets to where the continuation was captured.
                    self.unwind = Some(Unwind {
                        continuation: lambda,
                        arg: self.register(first_reg as usize + 1),
                        depth,
                    });
                    return Err((unwind_error(), chunk));
                }
                let k = self.heap().get_continuation(handle);
                let from = self.k_defers(k);
                if let Some(from) = from {
                    let frame = self.call_frame_idx(from).expect("Invalid frame index!");
                    // Need to break the call frame lifetime from self to avoid extra work (allocations).
                    // This should safe because the stack and heap are not touched so the reference is
                    // stable.  The unwrap() is OK because the frame can not be NULL.
                    let frame: &CallFrame =
                        unsafe { (frame as *const CallFrame).as_ref().unwrap() };
                    self.defers.resize(frame.defers.len(), Value::Undefined);
                    self.defers.copy_from_slice(&frame.defers[..]);
                    self.k_stack_top = Some(frame.next_defers());
                }
                if let Some(defer) = self.defers.pop() {
                    let first_reg = (chunk.input_regs + chunk.extra_regs + 1) as u16;
                    self.ip_ptr = self.current_ip_ptr;
                    self.make_call(defer, chunk, first_reg, 0, false)
                } else {
                    self.k_stack_top = None;
                    do_cont = true;
                    Ok(chunk)
                }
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
        };
        if do_cont {
            // Had to break this out for continuations. Handling defers makes this necessary.
            match lambda {
                Value::Continuation(h) => {
                    self.err_frame = None;
                    // Take the heap so we can mutate self.  Put it back when down or will panic on next access.
                    let heap = self.heap.take().expect("VM must have a Heap!");
                    let k = heap.get_continuation(h);
                    let arg = self.register(first_reg as usize + 1);

                    self.defers.resize(k.frame.defers.len(), Value::Undefined);
                    self.defers.copy_from_slice(&k.frame.defers[..]);

                    self.stack_high = self.stack_high.max(k.stack.len());
                    self.stack_slice_mut()[..k.stack.len()].copy_from_slice(&k.stack[..]);
                    *self.stack_mut(k.arg_reg) = arg;
                    self.stack_top = k.frame.stack_top;
                    let stack_max =
                        self.stack_top + k.frame.chunk.input_regs + k.frame.chunk.extra_regs;
                    self.stack_max = self.stack_max.max(stack_max);
                    self.lower_stack_max(stack_max);
                    self.ip_ptr = k.frame.ip;
                    self.current_ip_ptr = k.frame.current_ip;
                    self.this_fn = k.frame.this_fn;
                    self.on_error = k.frame.on_error;
                    let chunk = k.frame.chunk.clone();
                    // Put the heap back, if this doesn't happen will panic on next access attempt.
                    self.heap = Some(heap);
                    self.root_chunk(&chunk);
                    Ok(chunk)
                }
                _ => panic!("Must be a continuation!"),
            }
        } else {
            result
        }
    }

    /// Clear out the unused optional regs.
    /// Will clear working set to avoid writing to globals or closures by accident.
    fn clear_opts(&mut self, l: &Chunk, first_reg: u16, num_args: u16) {
        // First clear any optional arguments.
        let end_arg = if l.rest {
            // Do not clear the rest arg.
            l.args + l.opt_args - 1
        } else {
            l.args + l.opt_args
        };
        if num_args < end_arg {
            for r in num_args..end_arg {
                mov_register!(
                    self,
                    first_reg as usize + (r + 1) as usize,
                    Value::Undefined
                );
            }
        }
        // Clear extra regs so things like closures or globals don't get changed by mistake.
        for r in l.input_regs.max(1)..=l.input_regs + l.extra_regs {
            mov_register!(self, first_reg as usize + r, Value::Undefined);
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
                "To few arguments, expected at least {required} got {num_args}."
            )));
        }
    } else {
        if num_args < l.args {
            return Err(VMError::new_vm(format!(
                "To few arguments, expected at least {} got {}.",
                l.args, num_args
            )));
        }
        if num_args > (l.args + l.opt_args) {
            return Err(VMError::new_vm(format!(
                "To many arguments, expected no more than {} got {}.",
                (l.args + l.opt_args),
                num_args
            )));
        }
    }
    Ok(())
}
