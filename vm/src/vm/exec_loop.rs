use crate::opcodes::*;
use crate::vm_hashmap::{VMHashMap, ValHash};
use crate::{
    CallFrame, Chunk, Continuation, Defer, Error, GVm, PairIter, VMError, VMErrorObj, VMResult,
    Value, from_i56,
};
use std::marker::PhantomData;
use std::num::TryFromIntError;
use std::sync::Arc;
use unicode_segmentation::UnicodeSegmentation;

/// Make room for a vector of len elements, a len from Lisp must not abort the process.
fn reserve(v: &mut Vec<Value>, len: i64) -> VMResult<()> {
    let bad_len = || VMError::new_vm(format!("Invalid vector length, {len}."));
    let len = usize::try_from(len).map_err(|_| bad_len())?;
    v.try_reserve(len.saturating_sub(v.len()))
        .map_err(|_| bad_len())
}

fn resize(v: &mut Vec<Value>, len: i64, val: Value) -> VMResult<()> {
    reserve(v, len)?;
    v.resize(len as usize, val);
    Ok(())
}

impl<ENV> GVm<ENV> {
    /// Look key up in a map or sequence that is taken apart: the item at an index, or what follows
    /// key.
    fn destructure_key(&self, src: Value, key: Value) -> VMResult<Value> {
        fn find<ENV>(
            vm: &GVm<ENV>,
            mut items: impl Iterator<Item = Value>,
            key: Value,
        ) -> VMResult<Value> {
            if key.is_int() {
                usize::try_from(key.get_int(vm)?)
                    .ok()
                    .and_then(|idx| items.nth(idx))
                    .ok_or_else(|| VMError::new_vm("seq key out of bounds"))
            } else {
                let found = items.any(|item| item == key);
                Ok(found
                    .then(|| items.next())
                    .flatten()
                    .unwrap_or(Value::Undefined))
            }
        }
        match src {
            Value::Map(handle) => Ok(self
                .get_map(handle)
                .get(self, key)
                .unwrap_or(Value::Undefined)),
            Value::Vector(handle) => find(self, self.get_vector(handle).iter().copied(), key),
            Value::List(handle, start) => {
                let items = &self.get_vector(handle)[start as usize..];
                find(self, items.iter().copied(), key)
            }
            Value::Pair(_) => find(self, PairIter::new(self, src), key),
            Value::Nil => Ok(Value::Undefined),
            _ => Err(VMError::new_vm("not a map")),
        }
    }

    /// Replace the len keys from register dest on with what they are in the map or sequence in src.
    fn map_destructure(&mut self, dest: usize, len: usize, src: usize) -> VMResult<()> {
        let src = self.register(src);
        for reg in dest..dest + len {
            let item = self.destructure_key(src, self.register(reg))?;
            self.mov_register(reg, item);
        }
        Ok(())
    }

    /// Put the first len items of the sequence src in the registers from dest on, Undefined if there
    /// are not that many.
    fn seq_destructure(&mut self, dest: usize, len: usize, src: Value) -> VMResult<()> {
        if !matches!(
            src,
            Value::Vector(_) | Value::Pair(_) | Value::List(_, _) | Value::Nil
        ) {
            return Err(VMError::new_vm("not a sequence"));
        }
        let mut rest = src;
        for i in 0..len {
            let item = match rest {
                Value::Vector(handle) => self.get_vector(handle).get(i).copied(),
                Value::Pair(_) | Value::List(_, _) => {
                    let (car, cdr) = rest.get_pair(self).expect("a pair");
                    rest = cdr;
                    Some(car)
                }
                Value::Nil => None,
                // The end of a dotted list.
                _ => Some(std::mem::replace(&mut rest, Value::Nil)),
            };
            self.mov_register(dest + i, item.unwrap_or(Value::Undefined));
        }
        Ok(())
    }

    fn get_line(&self, wide: bool, chunk: &Chunk) -> Option<u32> {
        if wide {
            unsafe { chunk.offset_to_line(self.ip_ptr.offset_from(get_code!(chunk)) as usize - 4) }
        } else {
            unsafe { chunk.offset_to_line(self.ip_ptr.offset_from(get_code!(chunk)) as usize - 2) }
        }
    }

    fn get_string_idx(&mut self, val: Value, i: u16) -> VMResult<Value> {
        let s = match val {
            Value::StringConst(it) => self.get_interned(it),
            Value::String(h) => self.get_string(h),
            _ => panic!("Invalid call to get_string_idx!"),
        };
        let idx = self.register_int(i as usize)?;
        let mut iter = UnicodeSegmentation::graphemes(s, true);
        let ch = if idx >= 0 {
            iter.nth(idx as usize)
        } else {
            iter.rev().nth(((0 - idx) - 1) as usize)
        };
        let v = if let Some(ch) = ch {
            // borrow checker won't let us use self.alloc_char(ch) here....
            let len = ch.len();
            if len <= 6 {
                let mut b = [0_u8; 6];
                b[0..len].copy_from_slice(ch.as_bytes());
                Value::CharCluster(len as u8, b)
            } else {
                let h = self.new_string(ch.to_string());
                Value::CharClusterLong(h.get_handle().expect("just allocated, missing handle!"))
            }
        } else {
            self.make_err("vm-missing", idx.into())
        };
        Ok(v)
    }

    fn get(&mut self, wide: bool) -> VMResult<()> {
        let (dest, data, i) = decode3!(self.ip_ptr, wide);
        let data = self.register(data as usize);
        let val = match data {
            Value::Vector(h) => {
                let v = self.get_vector(h);
                let idx = self.register_int(i as usize)?;
                let idx = if idx >= 0 { idx } else { v.len() as i64 + idx };
                if idx < 0 {
                    let iv = idx.into();
                    self.make_err("vm-missing", iv)
                } else if let Some(val) = v.get(idx as usize) {
                    *val
                } else {
                    let iv = idx.into();
                    self.make_err("vm-missing", iv)
                }
            }
            Value::List(h, start) => {
                let v = self.get_vector(h);
                let idx = self.register_int(i as usize)?;
                if idx < 0 {
                    let iv = idx.into();
                    self.make_err("vm-missing", iv)
                } else if let Some(val) = v.get(start as usize + idx as usize) {
                    *val
                } else {
                    let iv = idx.into();
                    self.make_err("vm-missing", iv)
                }
            }
            Value::Pair(_) => {
                let idx = self.register_int(i as usize)?;
                if idx >= 0 {
                    let idx = idx as usize;
                    if let Some((mut car_out, mut cdr)) = data.get_pair(self) {
                        for _ in 0..idx {
                            if let Some((car, cdr_in)) = cdr.get_pair(self) {
                                car_out = car;
                                cdr = cdr_in;
                            } else {
                                let iv = (idx as i64).into();
                                car_out = self.make_err("vm-missing", iv);
                                break;
                            }
                        }
                        car_out
                    } else {
                        panic!("pair not a pair!")
                    }
                } else {
                    return Err(VMError::new_vm(format!(
                        "GET: list requires a positive index (pair), {}.",
                        i,
                    )));
                }
            }
            Value::Map(h) => {
                let map = self.get_map(h);
                let key = self.register(i as usize);
                if let Some(val) = map.get(self, key) {
                    val
                } else {
                    self.make_err("vm-missing", key)
                }
            }
            Value::StringConst(_) => self.get_string_idx(data, i)?,
            Value::String(_) => self.get_string_idx(data, i)?,
            Value::Error(_) => data, // Pass the error on (for stacked GETs).
            _ => {
                return Err(VMError::new_vm("GET: Not a compound data structure."));
            }
        };
        self.set_register(dest as usize, val);
        Ok(())
    }

    fn set_data(&mut self, wide: bool) -> VMResult<()> {
        let (src, data, i) = decode3!(self.ip_ptr, wide);
        let data = self.register(data as usize);
        let src = self.register(src as usize);
        match data {
            Value::Vector(h) => {
                let idx = self.register_int(i as usize)?;
                let v = self.get_vector_mut(h)?;
                let idx = if idx >= 0 { idx } else { v.len() as i64 + idx };
                if idx < 0 {
                    return Err(VMError::new_vm(format!(
                        "index out of bounds, {}/{}.",
                        i,
                        v.len()
                    )));
                }
                if let Some(slot) = v.get_mut(idx as usize) {
                    *slot = src;
                } else {
                    resize(v, idx.saturating_add(1), Value::Nil)?;
                    if let Some(slot) = v.get_mut(idx as usize) {
                        *slot = src;
                    } else {
                        return Err(VMError::new_vm(
                            "Vector, index out of bounds (unable to grow vector).",
                        ));
                    }
                }
            }
            Value::List(h, start) => {
                let idx = self.register_int(i as usize)?;
                let v = self.get_vector_mut(h)?;
                if idx < 0 {
                    return Err(VMError::new_vm(format!(
                        "index out of bounds, {}/{}.",
                        i,
                        v.len() - start as usize,
                    )));
                }
                if let Some(slot) = v.get_mut(start as usize + idx as usize) {
                    *slot = src;
                } else {
                    return Err(VMError::new_vm("index out of bounds"));
                }
            }
            Value::Pair(_) => {
                let idx = self.register_int(i as usize)?;
                if idx >= 0 {
                    let idx = idx as usize;
                    let mut last_cdr = data;
                    for _ in 0..idx {
                        if let Some((_car, cdr_in)) = last_cdr.get_pair(self) {
                            last_cdr = cdr_in;
                        } else {
                            return Err(VMError::new_vm(format!(
                                "index out of bounds (pair), {}.",
                                i,
                            )));
                        }
                    }
                    match &last_cdr {
                        Value::Pair(handle) => {
                            let (car, _) = self.get_pair_mut(*handle)?;
                            *car = src;
                        }
                        Value::List(_, _) => return Err(VMError::new_vm("pair is read only")),
                        _ => return Err(VMError::new_vm("not a pair/conscell")),
                    }
                } else {
                    return Err(VMError::new_vm(format!(
                        "list requires a positive index (pair), {}.",
                        i,
                    )));
                }
            }
            Value::Map(h) => {
                let key = self.register(i as usize);
                let id = ValHash::from_value(self, key);
                let map = self.get_map_mut(h)?;
                map.insert_id(id, src);
            }
            _ => {
                return Err(VMError::new_vm(format!(
                    "Not a compound data structure: {}.",
                    data.display_type(self)
                )));
            }
        }
        Ok(())
    }

    /// For an instruction that can run again (after a defer): that starts at the WIDE before it.
    #[inline]
    fn keep_wide(&mut self, wide: bool) {
        if wide {
            // SAFETY: the WIDE is the byte before the opcode.
            self.current_ip_ptr = unsafe { self.current_ip_ptr.sub(1) };
        }
    }

    /// If a tail call has its result already (a builtin or a collection) and there is no call frame
    /// then exit the loop: the SRET after it would replace the result.
    fn tail_call_exit(&self, lambda: Value) -> bool {
        let lambda = lambda.unref(self);
        matches!(
            lambda,
            Value::Builtin(_)
                | Value::Map(_)
                | Value::Vector(_)
                | Value::Pair(_)
                | Value::List(_, _)
        ) && self.call_frame().is_none()
            && self.roots.defers.is_empty()
    }

    /** Implementation of the INC bytecode. */
    fn inc_val(&mut self, wide: bool) -> VMResult<()> {
        let (dest, i) = decode2!(self.ip_ptr, wide);
        match self.register(dest as usize) {
            Value::Byte(v) => {
                let i: u8 = i
                    .try_into()
                    .map_err(|e: TryFromIntError| VMError::new_vm(e.to_string()))?;
                self.mov_register(dest as usize, Value::Byte(v + i));
                Ok(())
            }
            Value::Int(v) => {
                let v = from_i56(&v);
                self.mov_register(dest as usize, (v + i as i64).into());
                Ok(())
            }
            // Handle closed over values...
            Value::Value(h) => {
                let val = self.get_value_mut(h);
                match val {
                    Value::Byte(v) => {
                        let i: u8 = i
                            .try_into()
                            .map_err(|e: TryFromIntError| VMError::new_vm(e.to_string()))?;
                        *val = Value::Byte(*v + i);
                        Ok(())
                    }
                    Value::Int(v) => {
                        let v = from_i56(v);
                        *val = (v + i as i64).into();
                        Ok(())
                    }
                    _ => Err(VMError::new_vm(format!(
                        "INC: Can only INC an integer type, got {:?}.",
                        val
                    ))),
                }
            }
            _ => Err(VMError::new_vm(format!(
                "INC: Can only INC an integer type, got {:?}.",
                self.register(dest as usize)
            ))),
        }
    }

    /** Implementation of the DEC bytecode. */
    fn dec_val(&mut self, wide: bool) -> VMResult<()> {
        let (dest, i) = decode2!(self.ip_ptr, wide);
        match self.register(dest as usize) {
            Value::Byte(v) => {
                let i: u8 = i
                    .try_into()
                    .map_err(|e: TryFromIntError| VMError::new_vm(e.to_string()))?;
                self.mov_register(dest as usize, Value::Byte(v - i));
                Ok(())
            }
            Value::Int(v) => {
                let v = from_i56(&v);
                self.mov_register(dest as usize, (v - i as i64).into());
                Ok(())
            }
            // Handle closed over values...
            Value::Value(h) => {
                let val = self.get_value_mut(h);
                match val {
                    Value::Byte(v) => {
                        let i: u8 = i
                            .try_into()
                            .map_err(|e: TryFromIntError| VMError::new_vm(e.to_string()))?;
                        *val = Value::Byte(*v - i);
                        Ok(())
                    }
                    Value::Int(v) => {
                        let v = from_i56(v);
                        *val = (v - i as i64).into();
                        Ok(())
                    }
                    _ => Err(VMError::new_vm(format!(
                        "INC: Can only INC an integer type, got {:?}.",
                        val
                    ))),
                }
            }
            _ => Err(VMError::new_vm(format!(
                "DEC: Can only DEC an integer type, got {:?}.",
                self.register(dest as usize)
            ))),
        }
    }

    // Some macro expansions trips this.
    #[allow(clippy::redundant_closure_call)]
    pub(super) fn exec_loop(
        &mut self,
        chunk: Arc<Chunk>,
        skip_init: bool,
    ) -> Result<(), (VMError, Arc<Chunk>)> {
        let _env: PhantomData<ENV>;
        let mut chunk = chunk;
        let mut wide = false;
        if !skip_init {
            self.ip_ptr = get_code!(chunk);
            // Clean up the working regs we are about to use.
            if chunk.extra_regs > 0 || chunk.input_regs > 0 {
                for r in chunk.input_regs..=chunk.input_regs + chunk.extra_regs {
                    self.mov_register(r, Value::Undefined);
                }
            }
        }
        let mut opcode = NOP;
        loop {
            if wide && opcode != WIDE {
                wide = false;
            }
            self.current_ip_ptr = self.ip_ptr;
            opcode = decode_u8!(self.ip_ptr);
            match opcode {
                NOP => {}
                HALT => {
                    return Err((VMError::new_vm("HALT: VM halted and on fire!"), chunk));
                }
                RET => {
                    if !self.roots.defers.is_empty() {
                        // Then this instruction runs again.
                        self.keep_wide(wide);
                        self.ip_ptr = self.current_ip_ptr;
                        chunk = self.call_defer(chunk)?;
                    } else {
                        if let Some(caller) = self.pop_call_frame() {
                            chunk = caller;
                        } else {
                            return Ok(());
                        }
                    }
                }
                SRET => {
                    if !self.roots.defers.is_empty() {
                        // Then this instruction runs again.
                        self.keep_wide(wide);
                        self.ip_ptr = self.current_ip_ptr;
                        chunk = self.call_defer(chunk)?;
                    } else {
                        let src = decode1!(self.ip_ptr, wide);
                        let val = self.register(src as usize);
                        let old_top = self.roots.stack.top();
                        if let Some(caller) = self.pop_call_frame() {
                            chunk = caller;
                        } else {
                            self.roots.stack.set(old_top, val);
                            return Ok(());
                        }
                        self.set_result(old_top, val);
                    }
                }
                WIDE => wide = true,
                MOV => {
                    let (dest, src) = decode2!(self.ip_ptr, wide);
                    // XXX TODO- figure out proper mov semantics...
                    let val = self.register_unref(src as usize);
                    //let val = self.register(src as usize);
                    self.mov_register(dest as usize, val);
                }
                MOVI => {
                    let (dest, src) = decode2!(self.ip_ptr, wide);
                    let val = self.register_unref(src as usize);
                    let dest = self
                        .register_int(dest as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                    self.mov_register(dest as usize, val);
                }
                MOVII => {
                    let (dest, src) = decode2!(self.ip_ptr, wide);
                    let src = self
                        .register_int(src as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                    let val = self.register_unref(src as usize);
                    self.mov_register(dest as usize, val);
                }
                GET => self.get(wide).map_err(|e| (e, chunk.clone()))?,
                SETCOL => self.set_data(wide).map_err(|e| (e, chunk.clone()))?,
                BMOV => {
                    let (dest, src, len) = decode3!(self.ip_ptr, wide);
                    for i in 0..len as usize {
                        self.mov_register(dest as usize + i, self.register(src as usize + i));
                    }
                }
                LDSC => {
                    let (dest, len, src) = decode3!(self.ip_ptr, wide);
                    let src = self.register(src as usize);
                    if len > 0 {
                        self.seq_destructure(dest as usize, len as usize, src)
                            .map_err(|e| (e, chunk.clone()))?;
                    }
                }
                LDSCR => {
                    let (dest, len, src) = decode3!(self.ip_ptr, wide);
                    let src = self.register(src as usize);
                    if len > 0 {
                        let (dest, len) = (dest as usize, len as usize - 1);
                        self.seq_destructure(dest, len, src)
                            .map_err(|e| (e, chunk.clone()))?;
                        let rest: Vec<Value> = src.iter(self).skip(len).collect();
                        let rest = if rest.is_empty() {
                            Value::Nil
                        } else {
                            self.new_list_ro(rest)
                        };
                        self.mov_register(dest + len, rest);
                    }
                }
                MDSC => {
                    let (dest, len, src) = decode3!(self.ip_ptr, wide);
                    self.map_destructure(dest as usize, len as usize, src as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                }
                COPY => {
                    let (_dest, _src) = decode2!(self.ip_ptr, wide);
                    // XXX Deep copy src to dest
                }
                FRZ => {
                    let target = decode1!(self.ip_ptr, wide);
                    let target = self.register(target as usize);
                    self.heap.immutable(target);
                }
                SET => {
                    let (dest, src) = decode2!(self.ip_ptr, wide);
                    let val = self.register_unref(src as usize);
                    self.set_register(dest as usize, val);
                }
                CONST => {
                    let (dest, src) = decode2!(self.ip_ptr, wide);
                    let val = chunk.constants[src as usize];
                    self.set_register(dest as usize, val);
                }
                DEF => {
                    let src = decode1!(self.ip_ptr, wide);
                    let idx = if wide {
                        decode_u32!(self.ip_ptr)
                    } else {
                        decode_u16!(self.ip_ptr) as u32
                    };
                    let val = self.register(src as usize);
                    self.set_global(idx, val);
                }
                DEFV => {
                    let src = decode1!(self.ip_ptr, wide);
                    let idx = if wide {
                        decode_u32!(self.ip_ptr)
                    } else {
                        decode_u16!(self.ip_ptr) as u32
                    };
                    let val = self.register(src as usize);
                    if let Value::Undefined = self.roots.globals.get(idx) {
                        self.set_global(idx, val);
                    }
                }
                REFI => {
                    let dest = decode1!(self.ip_ptr, wide);
                    let idx = if wide {
                        decode_u32!(self.ip_ptr)
                    } else {
                        decode_u16!(self.ip_ptr) as u32
                    };
                    self.mov_register(dest as usize, self.roots.globals.get(idx));
                }
                CLRREG => {
                    let dest = decode1!(self.ip_ptr, wide);
                    self.mov_register(dest as usize, Value::Undefined);
                }
                REGT => {
                    let dest = decode1!(self.ip_ptr, wide);
                    self.set_register(dest as usize, Value::True);
                }
                REGF => {
                    let dest = decode1!(self.ip_ptr, wide);
                    self.set_register(dest as usize, Value::False);
                }
                REGN => {
                    let dest = decode1!(self.ip_ptr, wide);
                    self.set_register(dest as usize, Value::Nil);
                }
                REGC => {
                    let dest = decode1!(self.ip_ptr, wide);
                    self.set_register(dest as usize, Value::Undefined);
                }
                REGB => {
                    let (dest, i) = decode2!(self.ip_ptr, wide);
                    self.set_register(dest as usize, Value::Byte(i as u8));
                }
                REGI => {
                    let (dest, i) = decode2!(self.ip_ptr, wide);
                    let i: Value = (i as i64).into();
                    self.set_register(dest as usize, i);
                }
                CLOSE => {
                    let (dest, src) = decode2!(self.ip_ptr, wide);
                    //let lambda = self.register(src as usize);
                    let lambda = self.register_unref(src as usize);
                    let (lambda, caps) = if let Value::Lambda(h) = lambda {
                        let l = self.heap.get_lambda(h);
                        let mut caps = Vec::new();
                        if let Some(captures) = &l.captures {
                            for c in captures {
                                let r = self.register(*c as usize);
                                if let Value::Value(b) = r {
                                    caps.push(b);
                                } else {
                                    let val = self.new_upval(r);
                                    self.mov_register(*c as usize, val);
                                    caps.push(val.get_handle().unwrap());
                                }
                            }
                        }
                        (l, caps)
                    } else {
                        return Err((
                            VMError::new_vm(format!("CLOSE: requires a lambda, got {lambda:?}.")),
                            chunk,
                        ));
                    };
                    let new_closure = self.new_closure(lambda, caps);
                    self.set_register(dest as usize, new_closure);
                }
                CALL => {
                    self.keep_wide(wide);
                    let (lambda, num_args, first_reg) = decode3!(self.ip_ptr, wide);
                    let lambda = self.register(lambda as usize);
                    chunk = self.make_call(lambda, chunk, first_reg, num_args, false)?;
                }
                CALLG => {
                    self.keep_wide(wide);
                    let idx = if wide {
                        decode_u32!(self.ip_ptr)
                    } else {
                        decode_u16!(self.ip_ptr) as u32
                    };
                    let (num_args, first_reg) = decode2!(self.ip_ptr, wide);
                    let lambda = self.get_global(idx);
                    chunk = self.make_call(lambda, chunk, first_reg, num_args, false)?;
                }
                TCALL => {
                    self.keep_wide(wide);
                    let (lambda, num_args) = decode2!(self.ip_ptr, wide);
                    let lambda = self.register(lambda as usize);
                    let done = self.tail_call_exit(lambda);
                    chunk = self.make_call(lambda, chunk, 0, num_args, true)?;
                    if done {
                        return Ok(());
                    }
                }
                TCALLG => {
                    self.keep_wide(wide);
                    let idx = if wide {
                        decode_u32!(self.ip_ptr)
                    } else {
                        decode_u16!(self.ip_ptr) as u32
                    };
                    let num_args = decode1!(self.ip_ptr, wide);
                    let lambda = self.get_global(idx);
                    let done = self.tail_call_exit(lambda);
                    chunk = self.make_call(lambda, chunk, 0, num_args, true)?;
                    if done {
                        return Ok(());
                    }
                }
                CALLM => {
                    let (num_args, first_reg) = decode2!(self.ip_ptr, wide);
                    if let Some(this_fn) = self.roots.this_fn {
                        chunk = self.make_call(this_fn, chunk, first_reg, num_args, false)?;
                    } else {
                        let line = self.get_line(wide, &chunk);
                        return Err((
                            VMError::new_vm(format!(
                                "CALLM: Not in an existing lambda call, line {}.",
                                line.unwrap_or(0)
                            )),
                            chunk,
                        ));
                    }
                }
                TCALLM => {
                    let num_args = decode1!(self.ip_ptr, wide);
                    if let Some(this_fn) = self.roots.this_fn {
                        chunk = self.make_call(this_fn, chunk, 0, num_args, true)?;
                    } else {
                        let line = self.get_line(wide, &chunk);
                        return Err((
                            VMError::new_vm(format!(
                                "TCALLM: Not in an existing lambda call, line {}.",
                                line.unwrap_or(0)
                            )),
                            chunk,
                        ));
                    }
                }
                JMP => {
                    let jmp = decode1!(self.ip_ptr, wide);
                    self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                }
                JMPT => {
                    let (test, jmp) = decode2!(self.ip_ptr, wide);
                    if self.register(test as usize).is_truthy() {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPF => {
                    let (test, jmp) = decode2!(self.ip_ptr, wide);
                    if self.register(test as usize).is_falsey() {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPEQ => {
                    let (op1, op2, jmp) = decode3!(self.ip_ptr, wide);
                    let op1 = self
                        .register(op1 as usize)
                        .get_int(self)
                        .map_err(|e| (e, chunk.clone()))?;
                    let op2 = self
                        .register(op2 as usize)
                        .get_int(self)
                        .map_err(|e| (e, chunk.clone()))?;
                    if op1 == op2 {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPLT => {
                    let (op1, op2, jmp) = decode3!(self.ip_ptr, wide);
                    let op1 = self
                        .register_int(op1 as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                    let op2 = self
                        .register_int(op2 as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                    if op1 < op2 {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPGT => {
                    let (op1, op2, jmp) = decode3!(self.ip_ptr, wide);
                    let op1 = self
                        .register_int(op1 as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                    let op2 = self
                        .register_int(op2 as usize)
                        .map_err(|e| (e, chunk.clone()))?;
                    if op1 > op2 {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPU => {
                    let (test, jmp) = decode2!(self.ip_ptr, wide);
                    if self.register(test as usize).is_undef() {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPNU => {
                    let (test, jmp) = decode2!(self.ip_ptr, wide);
                    if !self.register(test as usize).is_undef() {
                        self.ip_ptr = get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                    }
                }
                JMPRU => {
                    let (test, len, jmp) = decode3!(self.ip_ptr, wide);
                    if len > 0 {
                        let test = test as usize;
                        let len = len as usize;
                        for i in 0..len {
                            if self.register(test + i).is_undef() {
                                self.ip_ptr =
                                    get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                                break;
                            }
                        }
                    }
                }
                JMPRNU => {
                    let (test, len, jmp) = decode3!(self.ip_ptr, wide);
                    if len > 0 {
                        let len = len as usize;
                        let test = test as usize;
                        let mut jump = true;
                        for i in 0..len {
                            if self.register(test + i).is_undef() {
                                jump = false;
                                break;
                            }
                        }
                        if jump {
                            self.ip_ptr =
                                get_code_at!(chunk, chunk.jump_table[jmp as usize] as isize);
                        }
                    }
                }
                EQ => {
                    let (dest, reg1, reg2) = decode3!(self.ip_ptr, wide);
                    let val = self
                        .is_identical(reg1, reg2)
                        .map_err(|e| (e, chunk.clone()))?;
                    self.set_register(dest as usize, val);
                }
                EQUAL => {
                    let (dest, reg1, reg2) = decode3!(self.ip_ptr, wide);
                    let val = self.is_equal(reg1, reg2).map_err(|e| (e, chunk.clone()))?;
                    self.set_register(dest as usize, val);
                }
                ISERR => {
                    let (dest, testreg) = decode2!(self.ip_ptr, wide);
                    let test = self.register_unref(testreg as usize);
                    let val = if let Value::Error(_) = test {
                        Value::True
                    } else {
                        Value::False
                    };
                    self.set_register(dest as usize, val);
                }
                ISOK => {
                    let (dest, testreg) = decode2!(self.ip_ptr, wide);
                    let test = self.register_unref(testreg as usize);
                    let val = if let Value::Error(_) = test {
                        Value::False
                    } else {
                        Value::True
                    };
                    self.set_register(dest as usize, val);
                }
                NOT => {
                    let (dest, val) = decode2!(self.ip_ptr, wide);
                    let val = self.register(val as usize);
                    let res = if val.is_falsey() {
                        Value::True
                    } else {
                        Value::False
                    };
                    self.set_register(dest as usize, res);
                }
                ERR => {
                    let (key, val) = decode2!(self.ip_ptr, wide);
                    let key = self.register(key as usize);
                    let val = self.register(val as usize);
                    let key_str = if let Value::Keyword(i) = key {
                        self.get_interned(i)
                    } else {
                        return Err((
                            VMError::new_vm(format!("ERR: key must be a keyword, got {key:?}.")),
                            chunk,
                        ));
                    };
                    if let Value::StringConst(i) = val {
                        return Err((
                            VMError {
                                key: key_str,
                                obj: VMErrorObj::Message(self.get_interned(i).to_string()),
                            },
                            chunk,
                        ));
                    } else {
                        return Err((
                            VMError {
                                key: key_str,
                                obj: VMErrorObj::Object(val),
                            },
                            chunk,
                        ));
                    }
                }
                MKERR => {
                    let (dest, key, data) = decode3!(self.ip_ptr, wide);
                    let key = self.register(key as usize);
                    let data = self.register(data as usize);
                    let keyword = if let Value::Keyword(i) = key {
                        i
                    } else {
                        return Err((
                            VMError::new_vm(format!("MKERR: key must be a keyword, got {key:?}.")),
                            chunk,
                        ));
                    };
                    let err = Error { keyword, data };
                    let err = self.new_error(err);
                    self.set_register(dest as usize, err);
                }
                CCC => {
                    self.keep_wide(wide);
                    let (lambda, first_reg) = decode2!(self.ip_ptr, wide);
                    let lambda = self.register(lambda as usize);
                    let frame = CallFrame {
                        id: 0,
                        chunk: chunk.clone(),
                        ip: self.ip_ptr,
                        current_ip: self.current_ip_ptr,
                        stack_top: self.roots.stack.top(),
                        this_fn: self.roots.this_fn,
                        defers: self.roots.defers.clone(),
                        on_error: self.roots.on_error,
                        called: Value::Undefined,
                    };
                    let stack = self.stack_slice()[0..=self.roots.stack.max()].to_vec();
                    let k = Continuation {
                        frame,
                        depth: self.roots.nested.len(),
                        call_id: self.roots.nested.last().map_or(0, |run| run.call_id),
                        run_id: self.roots.nested.last().map_or(0, |run| run.run_id),
                        arg_reg: self.roots.stack.top() + first_reg as usize, //stack_len,
                        stack,
                    };
                    let k_obj = self.new_continuation(k);
                    self.mov_register((first_reg + 1) as usize, k_obj);
                    chunk = self.make_call(lambda, chunk, first_reg, 1, false)?;
                }
                DFR => {
                    let lambda = decode1!(self.ip_ptr, wide);
                    let lambda = self.register(lambda as usize);
                    self.last_defer_id += 1;
                    let id = self.last_defer_id;
                    self.roots.defers.push(Defer { id, lambda });
                }
                DFRPOP => {
                    if !self.roots.defers.is_empty() {
                        chunk = self.call_defer(chunk)?;
                    }
                }
                ERRDONE => self.roots.stack.free_reserve(),
                ONERR => {
                    let on_error_reg = decode1!(self.ip_ptr, wide);
                    let on_error = self.register(on_error_reg as usize);
                    if let Some(oe) = self.roots.on_error {
                        self.mov_register(on_error_reg as usize, oe);
                    } else {
                        self.mov_register(on_error_reg as usize, Value::Nil);
                    }
                    if let Value::Nil = on_error {
                        self.roots.on_error = None;
                    } else {
                        self.roots.on_error = Some(on_error);
                    }
                }
                ADD => binary_math!(self, chunk, self.ip_ptr, |a, b| a + b, wide),
                SUB => binary_math!(self, chunk, self.ip_ptr, |a, b| a - b, wide),
                MUL => binary_math!(self, chunk, self.ip_ptr, |a, b| a * b, wide),
                DIV => div_math!(self, chunk, self.ip_ptr, wide),
                NUMEQ => {
                    compare_numeric_eq!(self, chunk, self.ip_ptr, wide)
                }
                NUMLT => {
                    compare_numeric!(self, chunk, self.ip_ptr, |a, b| a < b, wide)
                }
                NUMLTE => {
                    compare_numeric!(self, chunk, self.ip_ptr, |a, b| a <= b, wide)
                }
                NUMGT => {
                    compare_numeric!(self, chunk, self.ip_ptr, |a, b| a > b, wide)
                }
                NUMGTE => {
                    compare_numeric!(self, chunk, self.ip_ptr, |a, b| a >= b, wide)
                }
                INC => self.inc_val(wide).map_err(|e| (e, chunk.clone()))?,
                DEC => self.dec_val(wide).map_err(|e| (e, chunk.clone()))?,
                CONS => {
                    let (dest, op2, op3) = decode3!(self.ip_ptr, wide);
                    let car = self.register(op2 as usize);
                    let cdr = self.register(op3 as usize);
                    let pair = self.new_pair(car, cdr);
                    self.set_register(dest as usize, pair);
                }
                CAR => {
                    let (dest, op) = decode2!(self.ip_ptr, wide);
                    let op = self.register(op as usize);
                    match op {
                        Value::Pair(_) | Value::List(_, _) => {
                            let (car, _) = op.get_pair(self).expect("Pair not a pair?");
                            self.set_register(dest as usize, car);
                        }
                        Value::Nil => self.set_register(dest as usize, Value::Nil),
                        Value::Error(h) => {
                            let err = self.get_error(h);
                            self.set_register(dest as usize, Value::Keyword(err.keyword));
                        }
                        _ => {
                            return Err((
                                VMError::new_vm(format!(
                                    "CAR: Not a pair/conscell. {}",
                                    op.display_value(self)
                                )),
                                chunk,
                            ));
                        }
                    }
                }
                CDR => {
                    let (dest, op) = decode2!(self.ip_ptr, wide);
                    let op = self.register(op as usize);
                    match op {
                        Value::Pair(_) | Value::List(_, _) => {
                            let (_, cdr) = op.get_pair(self).expect("Pair not a pair?");
                            self.set_register(dest as usize, cdr);
                        }
                        Value::Nil => self.set_register(dest as usize, Value::Nil),
                        Value::Error(h) => {
                            let err = self.get_error(h);
                            self.set_register(dest as usize, err.data);
                        }
                        _ => return Err((VMError::new_vm("CDR: Not a pair/conscell."), chunk)),
                    }
                }
                LIST => {
                    // Each pair is in the next one, and an allocation marks what it will hold.
                    self.list(wide).map_err(|e| (e, chunk.clone()))?
                }
                APND => {
                    let scope = self.begin_scope();
                    let r = self.append(wide).map_err(|e| (e, chunk.clone()));
                    self.end_scope(scope);
                    r?;
                }
                XAR => self.xar(wide).map_err(|e| (e, chunk.clone()))?,
                XDR => self.xdr(wide).map_err(|e| (e, chunk.clone()))?,
                VEC => {
                    let (dest, start, end) = decode3!(self.ip_ptr, wide);
                    if end == start {
                        let vh = self.new_vector(Vec::new());
                        self.set_register(dest as usize, vh);
                    } else {
                        let mut v = Vec::new();
                        for i in start..end {
                            v.push(self.register(i as usize));
                        }
                        let vh = self.new_vector(v);
                        self.set_register(dest as usize, vh);
                    }
                }
                MAPMK => {
                    let (dest, start, end) = decode3!(self.ip_ptr, wide);
                    let map = if end == start {
                        VMHashMap::new()
                    } else if (end - start) % 2 != 0 {
                        return Err((
                            VMError::new_vm(
                                "make-hash: Invalid arguments (must be even, [key val]*)"
                                    .to_string(),
                            ),
                            chunk.clone(),
                        ));
                    } else {
                        let mut map = VMHashMap::new();
                        for i in (start..end).step_by(2) {
                            map.insert(
                                self,
                                self.register(i as usize),
                                self.register(i as usize + 1),
                            );
                        }
                        map
                    };
                    let mh = self.new_map(map);
                    self.set_register(dest as usize, mh);
                }
                VECMK => {
                    let (dest, op) = decode2!(self.ip_ptr, wide);
                    let len = self
                        .register(op as usize)
                        .get_int(self)
                        .map_err(|e| (e, chunk.clone()))?;
                    let mut v = Vec::new();
                    reserve(&mut v, len).map_err(|e| (e, chunk.clone()))?;
                    let val = self.new_vector(v);
                    self.set_register(dest as usize, val);
                }
                VECELS => {
                    let (dest, op) = decode2!(self.ip_ptr, wide);
                    let len = self
                        .register(op as usize)
                        .get_int(self)
                        .map_err(|e| (e, chunk.clone()))?;
                    if let Value::Vector(h) = self.register(dest as usize) {
                        let v = self
                            .heap
                            .get_vector_mut(h)
                            .map_err(|e| (e, chunk.clone()))?;
                        resize(v, len, Value::Undefined).map_err(|e| (e, chunk.clone()))?;
                    }
                }
                VECPSH => {
                    let (dest, op) = decode2!(self.ip_ptr, wide);
                    let val = self.register(op as usize);
                    if let Value::Vector(h) = self.register(dest as usize) {
                        let v = self
                            .heap
                            .get_vector_mut(h)
                            .map_err(|e| (e, chunk.clone()))?;
                        v.push(val);
                    }
                }
                VECPOP => {
                    let (vc, dest) = decode2!(self.ip_ptr, wide);
                    let val = if let Value::Vector(h) = self.register(vc as usize) {
                        let v = self
                            .heap
                            .get_vector_mut(h)
                            .map_err(|e| (e, chunk.clone()))?;
                        if let Some(val) = v.pop() {
                            val
                        } else {
                            return Err((VMError::new_vm("VECPOP: Vector is empty."), chunk));
                        }
                    } else {
                        return Err((VMError::new_vm("VECPOP: Not a vector."), chunk));
                    };
                    self.set_register(dest as usize, val);
                }
                VECMKD => {
                    let (dest, len, dfn) = decode3!(self.ip_ptr, wide);
                    let len = self
                        .register(len as usize)
                        .get_int(self)
                        .map_err(|e| (e, chunk.clone()))?;
                    let dfn = self.register(dfn as usize);
                    let mut v = Vec::new();
                    resize(&mut v, len, dfn).map_err(|e| (e, chunk.clone()))?;
                    let val = self.new_vector(v);
                    self.set_register(dest as usize, val);
                }
                LEN => {
                    let (dest, v) = decode2!(self.ip_ptr, wide);
                    let len = match self.register(v as usize) {
                        Value::String(h) => {
                            let mut len: i64 = 0;
                            for _ in UnicodeSegmentation::graphemes(self.get_string(h), true) {
                                len += 1;
                            }
                            len
                        }
                        Value::StringConst(i) => {
                            let mut len: i64 = 0;
                            for _ in UnicodeSegmentation::graphemes(self.get_interned(i), true) {
                                len += 1;
                            }
                            len
                        }
                        Value::Vector(h) => self.get_vector(h).len() as i64,
                        Value::List(h, i) => self.get_vector(h).len() as i64 - i as i64,
                        Value::Pair(h) => {
                            let mut len: i64 = 1;
                            let (_, mut cdr) = self.get_pair(h);
                            while let Value::Pair(h) = cdr {
                                let (_, c) = self.get_pair(h);
                                cdr = c;
                                len += 1;
                            }
                            if let Value::List(h, i) = cdr {
                                len += self.get_vector(h).len() as i64 - i as i64;
                            }
                            len
                        }
                        Value::Map(h) => self.get_map(h).len() as i64,
                        Value::Nil | Value::False => 0,
                        _ => 1, /*Err(VMError::new_vm(format!(
                                    "len: net valid for value of type {}",
                                    val.display_type(vm)
                                ))),
                                */
                    };
                    self.set_register(dest as usize, len.into());
                }
                CLR => {
                    let v = decode1!(self.ip_ptr, wide);
                    let val = self.register(v as usize);
                    match val {
                        Value::Vector(h) => {
                            let v = self
                                .heap
                                .get_vector_mut(h)
                                .map_err(|e| (e, chunk.clone()))?;
                            v.clear();
                        }
                        Value::Map(h) => {
                            self.get_map_mut(h).map_err(|e| (e, chunk.clone()))?.clear();
                        }
                        Value::String(h) => {
                            self.get_string_mut(h)
                                .map_err(|e| (e, chunk.clone()))?
                                .clear();
                        }
                        Value::StringConst(_) => {
                            return Err((
                                VMError::new_vm("can not clear a string const".to_string()),
                                chunk.clone(),
                            ));
                        }
                        _ => {
                            return Err((
                                VMError::new_vm(format!(
                                    "clr: net valid for value of type {}",
                                    val.display_type(self)
                                )),
                                chunk.clone(),
                            ));
                        }
                    }
                }
                STR => {
                    let (dest, reg1, reg2) = decode3!(self.ip_ptr, wide);
                    let val = self.mk_str(reg1, reg2).map_err(|e| (e, chunk.clone()))?;
                    self.set_register(dest as usize, val);
                }
                TYPE => {
                    let (dest, val) = decode2!(self.ip_ptr, wide);
                    let val = self.register(val as usize);
                    let t = Value::Keyword(self.intern_static(val.display_type(self)));
                    self.set_register(dest as usize, t);
                }
                _ => {
                    return Err((VMError::new_vm(format!("Invalid opcode {opcode}")), chunk));
                }
            }
            // Don't do stuff after match, do it at the top of the loop to avoid extra JMPs.
        }
    }
}
