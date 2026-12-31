//! Scopes: how heap values held by Rust code (a local, a Vec) stay alive.
//!
//! What the alloc_ functions, call_value and execute_chunk return is a root until the scope they were called
//! in ends, and every builtin runs in a scope of its own.  So, when writing a builtin:
//!
//! 1. Allocate and call Lisp freely, values can wait in locals and Vecs.
//! 2. In a loop that calls Lisp, give each pass a scope, or everything it made is held until the
//!    builtin returns.  (This only saves memory.)
//! 3. Rust code that runs outside a builtin (the prompt, completion, startup) opens a scope itself,
//!    or what it allocates is kept for good.
//! 4. A value read out of a container is only held by the container: keep it before running Lisp
//!    that could change that.
//! 5. To store a value past the current call, use GVm::root.  That goes for ENV too: the collector
//!    does not look into it.
//! 6. Call Lisp with call_value.  It checks the arguments and keeps the callable.  (execute_chunk
//!    is for compiled code that is not a function.)
//! 7. What with_scope returns is kept, what its closure puts somewhere else is not.
//!
//! A mistake shows up with SLOSH_GC_STRESS set (or set_gc_stress in a test): each allocation then
//! collects, and any use of a freed object panics.

use crate::{GVm, VMError, VMErrorObj, Value};

/// The start of a scope, see GVm::begin_scope.
#[must_use = "pass it to end_scope"]
#[derive(Clone, Copy, Debug)]
pub struct Scope(usize);

/// What a scope can give to the one around it: anything that can list the heap values it holds, so
/// they stay kept.
pub trait Held {
    fn for_each_held(&self, f: &mut dyn FnMut(Value));
}

impl Held for Value {
    fn for_each_held(&self, f: &mut dyn FnMut(Value)) {
        f(*self);
    }
}

impl Held for VMError {
    fn for_each_held(&self, f: &mut dyn FnMut(Value)) {
        match &self.obj {
            VMErrorObj::Object(val) => f(*val),
            VMErrorObj::Message(_) => {}
        }
    }
}

impl<T: Held> Held for &T {
    fn for_each_held(&self, f: &mut dyn FnMut(Value)) {
        (*self).for_each_held(f);
    }
}

impl<T: Held> Held for Option<T> {
    fn for_each_held(&self, f: &mut dyn FnMut(Value)) {
        if let Some(held) = self {
            held.for_each_held(f);
        }
    }
}

impl<T: Held, E: Held> Held for Result<T, E> {
    fn for_each_held(&self, f: &mut dyn FnMut(Value)) {
        match self {
            Ok(held) => held.for_each_held(f),
            Err(held) => held.for_each_held(f),
        }
    }
}

impl<A: Held, B: Held> Held for (A, B) {
    fn for_each_held(&self, f: &mut dyn FnMut(Value)) {
        self.0.for_each_held(f);
        self.1.for_each_held(f);
    }
}

macro_rules! holds_nothing {
    ($($t:ty),*) => {
        $(impl Held for $t {
            fn for_each_held(&self, _f: &mut dyn FnMut(Value)) {}
        })*
    };
}
holds_nothing!((), bool, String);

impl<ENV> GVm<ENV> {
    /// Keep val alive until the scope this is called in ends.
    pub fn keep(&mut self, val: Value) -> Value {
        if val.get_handle().is_some() {
            self.roots.kept.push(val);
        }
        val
    }

    /// Keep every value in vals.
    pub fn keep_all(&mut self, vals: &[Value]) {
        for val in vals {
            self.keep(*val);
        }
    }

    /// Start a scope: pass the result to end_scope.  Returning early without that is safe, the
    /// values are only kept until the scope around this one ends.
    pub fn begin_scope(&self) -> Scope {
        Scope(self.roots.kept.len())
    }

    /// End a scope: let go of everything kept since it began.
    pub fn end_scope(&mut self, scope: Scope) {
        self.roots.kept.truncate(scope.0);
    }

    /// End a scope, but keep the values in held in the scope around it.
    pub fn end_scope_with(&mut self, scope: Scope, held: &impl Held) {
        self.end_scope(scope);
        self.keep_held(held);
    }

    /// Keep the values in held.
    pub(super) fn keep_held<H: Held>(&mut self, held: H) -> H {
        held.for_each_held(&mut |val| {
            self.keep(val);
        });
        held
    }

    /// Run f in a scope of its own.  What it returns stays kept in the scope around it.
    pub fn with_scope<R: Held>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let scope = self.begin_scope();
        let res = f(self);
        self.end_scope_with(scope, &res);
        res
    }

    /// The number of values kept: 0 outside any scope, or something outside a builtin is missing
    /// one.
    pub fn kept_values(&self) -> usize {
        self.roots.kept.len()
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        CALL, CONST, Chunk, ERR, RET, SRET, VEC, VMError, VMErrorObj, VMResult, Value, Vm,
    };
    use std::sync::Arc;

    /// A string that nothing holds, in a VM that collects on every allocation.
    fn string(vm: &mut Vm) -> Value {
        vm.set_gc_stress(true);
        vm.new_string("a string".into())
    }

    /// Would val survive a collection now?
    fn survives(vm: &mut Vm, val: Value) -> bool {
        vm.collect_and_live_objects().unwrap();
        vm.heap.is_live(val)
    }

    #[test]
    fn test_scopes() {
        let mut vm = Vm::new();
        let outer = vm.begin_scope();
        let a = string(&mut vm);
        vm.keep(a);
        let inner = vm.begin_scope();
        let b = string(&mut vm);
        vm.keep(b);
        assert!(survives(&mut vm, a) && survives(&mut vm, b));
        vm.end_scope_with(inner, &b);
        assert!(survives(&mut vm, a) && survives(&mut vm, b));
        vm.end_scope(outer);
        assert_eq!(vm.kept_values(), 0);
        assert!(!survives(&mut vm, a) && !survives(&mut vm, b));
    }

    #[test]
    fn test_with_scope_keeps_its_result() {
        let mut vm = Vm::new();
        // Kept in both scopes, or dropped with the inner one.
        let kept: VMResult<Value> = vm.with_scope(|vm| {
            let val = string(vm);
            Ok(vm.keep(val))
        });
        assert!(survives(&mut vm, kept.unwrap()));
        let err: VMResult<Value> = vm.with_scope(|vm| {
            let val = string(vm);
            Err(VMError {
                key: "key",
                obj: VMErrorObj::Object(vm.keep(val)),
            })
        });
        let Err(VMError {
            obj: VMErrorObj::Object(obj),
            ..
        }) = err
        else {
            panic!()
        };
        assert!(survives(&mut vm, obj));
        assert_eq!(vm.kept_values(), 2);
        vm.with_scope(|vm| {
            let val = string(vm);
            vm.keep(val);
        });
        assert_eq!(vm.kept_values(), 2);
    }

    #[test]
    fn test_allocations_are_kept() {
        let mut vm = Vm::new();
        vm.set_gc_stress(true);
        let scope = vm.begin_scope();
        let vals: Vec<Value> = (0..10).map(|i| vm.alloc_string(i.to_string())).collect();
        for (i, val) in vals.iter().enumerate() {
            assert_eq!(val.get_string(&vm).unwrap(), i.to_string());
        }
        vm.end_scope(scope);
        assert!(!survives(&mut vm, vals[0]));
    }

    #[test]
    fn test_call_results_are_kept() -> VMResult<()> {
        // A chunk that returns a new vector, and one that raises an error with it.
        for fail in [false, true] {
            for call in [false, true] {
                let mut vm = Vm::new();
                vm.set_gc_stress(true);
                let mut chunk = Chunk::new("no_file", 1);
                let key = vm.intern("key");
                let key = chunk.add_constant(Value::Keyword(key)) as u16;
                chunk.encode3(VEC, 1, 0, 0, Some(1))?;
                if fail {
                    chunk.encode2(CONST, 2, key, Some(1))?;
                    chunk.encode2(ERR, 2, 1, Some(1))?;
                }
                chunk.encode1(SRET, 1, Some(1))?;
                chunk.extra_regs = 4;
                let chunk = Arc::new(chunk);
                let res = if call {
                    let func = vm.new_lambda(chunk);
                    vm.call_value(func, &[])
                } else {
                    vm.execute_chunk(chunk)
                };
                let val = match res {
                    Ok(val) => val,
                    Err(VMError {
                        obj: VMErrorObj::Object(val),
                        ..
                    }) => val,
                    Err(err) => panic!("{err}"),
                };
                vm.reset();
                vm.roots.stack.set(0, Value::Undefined);
                assert!(survives(&mut vm, val), "fail {fail}, call {call}");
            }
        }
        Ok(())
    }

    #[test]
    fn test_builtins_run_in_a_scope() -> VMResult<()> {
        fn hold(vm: &mut Vm, registers: &[Value]) -> VMResult<Value> {
            let a = string(vm);
            vm.keep(a);
            let b = string(vm);
            assert!(vm.heap.is_live(a));
            if registers.is_empty() {
                Ok(b)
            } else {
                Err(VMError::new_vm("test error"))
            }
        }
        let mut vm = Vm::new();
        let hold = vm.add_builtin(hold);
        for args in [0, 1] {
            let mut chunk = Chunk::new("no_file", 1);
            let hold = chunk.add_constant(hold) as u16;
            chunk.encode2(CONST, 1, hold, Some(1))?;
            chunk.encode3(CALL, 1, args, 1, Some(1))?;
            chunk.encode0(RET, Some(1))?;
            chunk.extra_regs = 4;
            assert_eq!(vm.execute_chunk(Arc::new(chunk)).is_ok(), args == 0);
            assert_eq!(vm.kept_values(), 0, "after a call with {args} arguments");
            vm.reset();
        }
        Ok(())
    }

    #[test]
    fn test_running_chunk_constants_are_roots() -> VMResult<()> {
        // The chunk is only held by Rust, and its first instructions allocate.
        for call in [false, true] {
            let mut vm = Vm::new();
            let val = string(&mut vm);
            let mut chunk = Chunk::new("no_file", 1);
            let val = chunk.add_constant(val) as u16;
            chunk.encode3(VEC, 1, 0, 0, Some(1))?;
            chunk.encode3(VEC, 1, 0, 0, Some(1))?;
            chunk.encode2(CONST, 1, val, Some(1))?;
            chunk.encode1(SRET, 1, Some(1))?;
            chunk.extra_regs = 4;
            let chunk = Arc::new(chunk);
            let res = if call {
                let func = vm.new_lambda(chunk);
                vm.call_value(func, &[])?
            } else {
                vm.execute_chunk(chunk)?
            };
            assert_eq!(res.get_string(&vm)?, "a string");
        }
        Ok(())
    }
}
