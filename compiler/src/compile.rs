use std::sync::Arc;

use compile_state::state::{CompileState, Namespace, SloshVm, SloshVmTrait};
use slvm::opcodes::*;
use slvm::{Handle, VMError, VMResult, Value, from_i56};

use crate::backquote;
use crate::compile::compile_call::{
    compile_call, compile_call_myself, compile_call_reg, compile_callg,
};
use crate::compile::compile_cond::{compile_and, compile_if, compile_or, compile_while};
use crate::compile::compile_fn::compile_fn;
use crate::compile::compile_let::{compile_let, compile_let_while};
use crate::compile::compile_math::compile_math;
use crate::compile::compile_seq::{compile_cons, compile_vec};
use crate::compile::compile_store::{compile_def, compile_set};
use crate::gc_guard::Guard;
use crate::load_eval::{exec_unrooted_chunk, get_load_name, load_one_expression};
use crate::pass1::pass1;

mod compile_call;
mod compile_cond;
pub mod compile_fn;
mod compile_let;
mod compile_math;
mod compile_seq;
mod compile_store;
mod destructure;
mod util;

fn is_macro(env: &SloshVm, val: Value) -> bool {
    match val {
        Value::Lambda(_) => matches!(env.get_heap_property(val, ":macro"), Some(Value::True)),
        Value::Closure(_) => matches!(env.get_heap_property(val, ":macro"), Some(Value::True)),
        _ => false,
    }
}

fn compile_special(
    env: &mut SloshVm,
    state: &mut CompileState,
    car: Value,
    cdr: &[Value],
    result: usize,
) -> VMResult<()> {
    if !(compile_math(env, state, car, cdr, result)?
        || compile_cons(env, state, car, cdr, result)?
        || compile_vec(env, state, car, cdr, result)?)
    {
        match car {
            Value::Special(i) if i == env.specials().doc_string => {
                if cdr.len() == 1 {
                    state.doc_string = Some(cdr[0]);
                    return Ok(());
                } else {
                    return Err(VMError::new_compile("Malformed doc-string form."));
                }
            }
            Value::Special(i) if i == env.specials().fn_ => {
                if cdr.len() > 1 {
                    compile_fn(env, state, cdr[0], &cdr[1..], result, false)?
                } else {
                    return Err(VMError::new_compile("Malformed fn form."));
                }
            }
            Value::Special(i) if i == env.specials().mac_ => {
                if cdr.len() > 1 {
                    compile_fn(env, state, cdr[0], &cdr[1..], result, true)?
                } else {
                    return Err(VMError::new_compile("Malformed macro form."));
                }
            }
            Value::Special(i) if i == env.specials().if_ => {
                compile_if(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().while_ => {
                let tail = state.tail;
                state.tail = false;
                compile_while(env, state, cdr, result)?;
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().do_ => {
                if !cdr.is_empty() {
                    let last_thing = cdr.len() - 1;
                    let old_tail = state.tail;
                    state.tail = false;
                    for (i, r) in cdr.iter().enumerate() {
                        if i == last_thing {
                            state.tail = old_tail;
                        }
                        compile(env, state, *r, result)?;
                    }
                }
            }
            Value::Special(i) if i == env.specials().def => {
                state.tail = false;
                compile_def(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().set => {
                state.tail = false;
                compile_set(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().quote => {
                state.tail = false;
                if cdr.len() != 1 {
                    return Err(VMError::new_compile(format!(
                        "quote takes one argument, got {}, line {}",
                        cdr.len(),
                        env.line_num()
                    )));
                }
                mkconst(env, state, cdr[0], result)?;
            }
            Value::Special(i) if i == env.specials().backquote => {
                state.tail = false;
                if cdr.len() != 1 {
                    return Err(VMError::new_compile(format!(
                        "backquote takes one argument, got {}, line {}",
                        cdr.len(),
                        env.line_num()
                    )));
                }
                backquote(env, state, cdr[0], result)?;
            }
            Value::Special(i) if i == env.specials().recur => {
                compile_call_myself(env, state, cdr, result, true)?
            }
            Value::Special(i) if i == env.specials().this_fn => {
                compile_call_myself(env, state, cdr, result, false)?
            }
            Value::Special(i) if i == env.specials().eq => {
                if cdr.len() <= 1 {
                    return Err(VMError::new_compile("Requires at least two arguments."));
                } else {
                    // Operands are evaluated into registers, never in tail
                    // position: a call among them must run as a regular call
                    // so the comparison still sees its result (str does the
                    // same).  Leaving tail set compiled an operand call as a
                    // tail call, and the form returned the call's value
                    // instead of the comparison's.
                    let tail = state.tail;
                    state.tail = false;
                    let mut max = 0;
                    for (i, v) in cdr.iter().enumerate() {
                        compile(env, state, *v, result + i + 1)?;
                        max = result + i + 1;
                    }
                    state.chunk.encode3(
                        EQ,
                        result as u16,
                        (result + 1) as u16,
                        max as u16,
                        env.own_line(),
                    )?;
                    state.tail = tail;
                }
            }
            Value::Special(i) if i == env.specials().equal => {
                if cdr.len() <= 1 {
                    return Err(VMError::new_compile("Requires at least two arguments. 2"));
                } else {
                    // Operands are not tail calls (see eq).
                    let tail = state.tail;
                    state.tail = false;
                    let mut max = 0;
                    for (i, v) in cdr.iter().enumerate() {
                        compile(env, state, *v, result + i + 1)?;
                        max = result + i + 1;
                    }
                    state.chunk.encode3(
                        EQUAL,
                        result as u16,
                        (result + 1) as u16,
                        max as u16,
                        env.own_line(),
                    )?;
                    state.tail = tail;
                }
            }
            Value::Special(i) if i == env.specials().type_ => {
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                } else {
                    // Operands are not tail calls (see eq).
                    let tail = state.tail;
                    state.tail = false;
                    compile(env, state, cdr[0], result + 1)?;
                    state.chunk.encode2(
                        TYPE,
                        result as u16,
                        (result + 1) as u16,
                        env.own_line(),
                    )?;
                    state.tail = tail;
                }
            }
            Value::Special(i) if i == env.specials().not => {
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                } else {
                    // Operands are not tail calls (see eq).
                    let tail = state.tail;
                    state.tail = false;
                    compile(env, state, cdr[0], result + 1)?;
                    state
                        .chunk
                        .encode2(NOT, result as u16, (result + 1) as u16, env.own_line())?;
                    state.tail = tail;
                }
            }
            Value::Special(i) if i == env.specials().err => {
                let len = cdr.len();
                if len != 1 && len != 2 {
                    return Err(VMError::new_compile("Requires one or two arguments."));
                } else {
                    // Operands are not tail calls (see eq).
                    let tail = state.tail;
                    state.tail = false;
                    if len == 2 {
                        compile(env, state, cdr[0], result)?;
                        compile(env, state, cdr[1], result + 1)?;
                    } else {
                        let error = env.intern("error");
                        compile(env, state, Value::Keyword(error), result)?;
                        compile(env, state, cdr[0], result + 1)?;
                    }
                    state
                        .chunk
                        .encode2(ERR, result as u16, (result + 1) as u16, env.own_line())?;
                    state.tail = tail;
                }
            }
            Value::Special(i) if i == env.specials().and => {
                compile_and(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().or => {
                compile_or(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().str_ => {
                let tail = state.tail;
                state.tail = false;
                let mut max = 0;
                for (i, v) in cdr.iter().enumerate() {
                    compile(env, state, *v, result + i + 1)?;
                    max = result + i + 1;
                }
                state.chunk.encode3(
                    STR,
                    result as u16,
                    (result + 1) as u16,
                    max as u16,
                    env.own_line(),
                )?;
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().let_ => {
                compile_let(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().let_while => {
                compile_let_while(env, state, cdr, result)?;
            }
            Value::Special(i) if i == env.specials().call_cc => {
                let tail = state.tail;
                state.tail = false;
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                }
                compile(env, state, cdr[0], result)?;
                state
                    .chunk
                    .encode2(CCC, result as u16, result as u16, env.own_line())?;
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().defer => {
                if !cdr.is_empty() {
                    compile_fn(env, state, Value::Nil, &cdr[0..], result, false)?;
                    state.chunk.encode1(DFR, result as u16, env.own_line())?;
                    state.defers += 1;
                } else {
                    return Err(VMError::new_compile(
                        "Malformed defer form, need at least one form.",
                    ));
                }
            }
            Value::Special(i) if i == env.specials().on_error => {
                let tail = state.tail;
                state.tail = false;
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                }
                compile(env, state, cdr[0], result)?;
                state.chunk.encode1(ONERR, result as u16, env.own_line())?;
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().get => {
                let tail = state.tail;
                state.tail = false;
                compile_get(env, state, cdr, result)?;
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().mk_err => {
                let tail = state.tail;
                state.tail = false;
                if cdr.is_empty() || cdr.len() > 2 {
                    return Err(VMError::new_compile(
                        "Wrong number of ars (requires one or two).",
                    ));
                } else {
                    compile(env, state, cdr[0], result + 1)?;
                    if cdr.len() == 2 {
                        compile(env, state, cdr[1], result + 2)?;
                    } else {
                        state
                            .chunk
                            .encode1(REGN, result as u16 + 2, env.own_line())?
                    }
                    state.chunk.encode3(
                        MKERR,
                        result as u16,
                        (result + 1) as u16,
                        (result + 2) as u16,
                        env.own_line(),
                    )?;
                }
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().is_err => {
                let tail = state.tail;
                state.tail = false;
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                } else {
                    compile(env, state, cdr[0], result + 1)?;
                    state.chunk.encode2(
                        ISERR,
                        result as u16,
                        (result + 1) as u16,
                        env.own_line(),
                    )?;
                }
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().is_ok => {
                let tail = state.tail;
                state.tail = false;
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                } else {
                    compile(env, state, cdr[0], result + 1)?;
                    state.chunk.encode2(
                        ISOK,
                        result as u16,
                        (result + 1) as u16,
                        env.own_line(),
                    )?;
                }
                state.tail = tail;
            }
            Value::Special(i) if i == env.specials().ret => {
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                } else {
                    compile(env, state, cdr[0], result)?;
                    state.chunk.encode1(SRET, result as u16, env.own_line())?;
                }
            }
            Value::Special(i) if i == env.specials().ns => {
                if cdr.len() != 1 {
                    return Err(VMError::new_compile("Requires one argument."));
                } else {
                    match cdr[0] {
                        Value::Keyword(i) if i == env.specials().colon => {
                            env.env_mut().set_namespace(Namespace::default());
                            env.set_named_global("*ns*", Value::Symbol(env.specials().root));
                        }
                        Value::Symbol(i) => {
                            let sym = env.get_interned(i);
                            env.env_mut()
                                .set_namespace(Namespace::new_with_name(sym.to_string()));
                            env.set_named_global("*ns*", Value::Symbol(i));
                        }
                        _ => return Err(VMError::new_compile("Requires a Symbol.")),
                    }
                }
            }
            Value::Special(i) if i == env.specials().with_ns => {
                if cdr.len() < 2 {
                    return Err(VMError::new_compile("Requires at least two arguments."));
                } else {
                    let old_ns = env.env().get_namespace().clone();
                    match cdr[0] {
                        Value::Keyword(i) if i == env.specials().colon => {
                            env.env_mut().set_namespace(Namespace::default());
                        }
                        Value::Symbol(i) => {
                            let sym = env.get_interned(i);
                            env.env_mut()
                                .set_namespace(Namespace::new_with_name(sym.to_string()));
                        }
                        _ => return Err(VMError::new_compile("Requires a Symbol.")),
                    }
                    let last_thing = cdr.len() - 1;
                    let old_tail = state.tail;
                    state.tail = false;
                    // Restore the namespace on every path: a compile error in the
                    // body would otherwise leave it set, and the namespace is VM
                    // state that outlives the aborted chunk (unlike state.tail).
                    let mut compiled = Ok(());
                    for (i, r) in cdr[1..].iter().enumerate() {
                        if i == last_thing {
                            state.tail = old_tail;
                        }
                        if let Err(e) = compile(env, state, *r, result) {
                            compiled = Err(e);
                            break;
                        }
                    }
                    env.env_mut().set_namespace(old_ns);
                    compiled?;
                }
            }
            Value::Special(i) if i == env.specials().import => {
                let mut cdr_i = cdr.iter();
                let as_i = env.intern_static("as");
                match (cdr_i.next(), cdr_i.next(), cdr_i.next(), cdr_i.next()) {
                    (Some(Value::Symbol(i)), None, None, None) => {
                        let ns = env.get_interned(*i).to_string();
                        env.env_mut().add_ns_import(ns, None);
                    }
                    (
                        Some(Value::Symbol(i)),
                        Some(Value::Keyword(k)),
                        Some(Value::Symbol(a)),
                        None,
                    ) if *k == as_i => {
                        let ns = env.get_interned(*i).to_string();
                        let alias = env.get_interned(*a).to_string();
                        env.env_mut().add_ns_import(ns, Some(alias));
                    }
                    _ => return Err(VMError::new_compile("Malformed import.")),
                }
            }
            Value::Special(i) if i == env.specials().load => {
                if cdr.len() != 1 {
                    return Err(VMError::new_compile(
                        "load: wrong number of args, expected one",
                    ));
                }
                let guard = Guard::state(env, state);
                let load = compile_load(env, state, cdr[0]);
                guard.release(env);
                let load = load?;
                let load_const = state.add_constant(load);
                state
                    .chunk
                    .encode2(CONST, result as u16 + 1, load_const as u16, env.own_line())?;
                compile_call_reg(env, state, result as u16 + 1, &[], result)?;
            }
            Value::Special(i) if i == env.specials().comp_time => {
                if cdr.is_empty() {
                    return Err(VMError::new_compile(
                        "comp-time: wrong number of args, expected at least one",
                    ));
                }
                let guard = Guard::state(env, state);
                let last = run_comp_time(env, state, cdr);
                guard.release(env);
                let last = last?;
                let guard = Guard::new(env, [last]);
                let res = compile(env, state, last, result);
                guard.release(env);
                res?;
            }
            Value::Special(i) => panic!("Unknown special {} is not special!", env.get_interned(i)),
            _ => panic!("compile_special called with something mundane!"),
        }
    }
    Ok(())
}

/// Compile the script named by exp into a lambda (the caller guards state).
fn compile_load(env: &mut SloshVm, state: &CompileState, exp: Value) -> VMResult<Value> {
    let old_name = state.chunk.file_name;
    let mut name_state = CompileState::new_state(old_name, env.line_num(), None);
    name_state.chunk.dbg_args = Some(Vec::new());
    let exp = exp.unref(env);
    load_one_expression(env, &mut name_state, 0, exp, old_name, None, true)?;
    let raw_name = exec_unrooted_chunk(env, Arc::new(name_state.chunk))?;
    let name = get_load_name(env, raw_name)?;
    let old_line_num = env.line_num();
    env.set_line_num(1);
    let mut load_state = CompileState::new_state(name, 1, None);
    load_state.chunk.dbg_args = Some(Vec::new());
    // Compile the script's forms at 1: the wrapper's R(0) is the callframe
    // slot - make_call puts the frame there and the return reads it back -
    // so the script's code must never write over it.  It did (result 0, no
    // input_regs): the wrapper's return then found no frame, and the exec
    // loop returned Ok(()) - ending the enclosing chunk and silently dropping
    // the rest of the form ((do (load q) (prn "after")) printed nothing).
    //
    // The wrapper returns like a fn body does: SRET writes the result into
    // the callframe slot, which is what lets the caller's own terminator see
    // no frame and end the chunk.  A plain RET left the frame in place and
    // the enclosing chunk's terminator read it back, looping forever.
    //
    // The fallible part runs in a closure so the line number below is restored
    // on every path: a `?` would otherwise leave it at 1 and mislabel
    // diagnostics for the rest of the session.
    let compiled = (|env: &mut SloshVm, load_state: &mut CompileState| -> VMResult<()> {
        crate::load_eval::load(env, load_state, name, 1)?;
        if load_state.chunk.code.is_empty() {
            // A script with no forms: keep the result defined.
            load_state.chunk.encode1(REGN, 1, env.own_line())?;
        }
        load_state.chunk.encode1(SRET, 1, env.own_line())
    })(env, &mut load_state);
    env.set_line_num(old_line_num);
    compiled?;
    load_state.chunk.input_regs = 1;
    load_state.chunk.extra_regs = load_state.max_regs.saturating_sub(1);
    // The allocation must not sweep the lambdas the new one is about to hold.
    env.pause_gc();
    let load = env.alloc_lambda(Arc::new(load_state.chunk));
    env.unpause_gc();
    Ok(load)
}

/// Compile and run the forms of a comp-time, returns the last result (the caller guards state).
fn run_comp_time(env: &mut SloshVm, state: &CompileState, cdr: &[Value]) -> VMResult<Value> {
    let mut last = Value::Nil;
    let mut doc_string = state.doc_string;
    for exp in cdr {
        let name = state.chunk.file_name;
        let mut inner = CompileState::new_state(name, env.line_num(), None);
        inner.chunk.dbg_args = Some(Vec::new());
        doc_string = load_one_expression(env, &mut inner, 0, *exp, name, doc_string, true)?;
        let guard = Guard::new(env, doc_string);
        let res = exec_unrooted_chunk(env, Arc::new(inner.chunk));
        guard.release(env);
        last = res?;
    }
    Ok(last)
}

pub(crate) fn compile_get(
    env: &mut SloshVm,
    state: &mut CompileState,
    cdr: &[Value],
    result: usize,
) -> VMResult<()> {
    if cdr.len() != 2 {
        return Err(VMError::new_compile(
            "Wrong number of arguments, expected two.",
        ));
    }
    compile(env, state, cdr[0], result + 1)?;
    compile(env, state, cdr[1], result + 2)?;
    state.chunk.encode3(
        GET,
        result as u16,
        (result + 1) as u16,
        (result + 2) as u16,
        env.own_line(),
    )?;
    Ok(())
}

fn compile_list(
    env: &mut SloshVm,
    state: &mut CompileState,
    car: Value,
    cdr: &[Value],
    result: usize,
) -> VMResult<()> {
    match car {
        Value::Symbol(i) | Value::Special(i) => {
            if let Some(idx) = state.get_symbol(i) {
                compile_call_reg(env, state, idx as u16, cdr, result)?
            } else if let Some(slot) = env.global_intern_slot(i) {
                // Have to at least pre-declare a global.
                let global = env.get_global(slot);
                //if let Value::Undefined = global {
                //    eprintln!("Warning: {} not defined.", env.get_interned(i));
                //}
                if let Value::Special(_) = global {
                    compile_special(env, state, global, cdr, result)?;
                } else if is_macro(env, global) {
                    let (mac, caps) = match global {
                        Value::Lambda(h) => (env.get_lambda(h), None),
                        Value::Closure(h) => {
                            let (mac, caps) = env.get_closure(h);
                            // Closures are read only so lets just break the lifetime away vs
                            // allocate the same thing again...
                            let caps = unsafe { (caps as *const [Handle]).as_ref().unwrap() };
                            (mac, Some(caps))
                        }
                        _ => panic!("Invalid macro!"),
                    };
                    // GC runs while the macro does.  (The macro itself is guarded because caps
                    // points into it.)
                    let guard = Guard::state(env, state);
                    let guard_mac = Guard::new(env, [global]);
                    let expanded = env.do_call(mac, cdr, caps);
                    guard_mac.release(env);
                    guard.release(env);
                    let exp = expanded?;
                    let guard = Guard::new(env, [exp]);
                    let res =
                        pass1(env, state, exp).and_then(|()| compile(env, state, exp, result));
                    guard.release(env);
                    res?
                } else {
                    compile_callg(env, state, slot, cdr, result)?
                }
            } else {
                let sym = env.get_interned(i);
                return Err(VMError::new_compile(format!(
                    "Symbol {sym} not defined (maybe you need to use 'def {sym}' to pre-declare it)."
                )));
            }
        }
        Value::Builtin(builtin) => compile_call(env, state, Value::Builtin(builtin), cdr, result)?,
        Value::Lambda(h) => compile_call(env, state, Value::Lambda(h), cdr, result)?,
        Value::Continuation(h) => compile_call(env, state, Value::Continuation(h), cdr, result)?,
        Value::Pair(_) | Value::List(_, _) => {
            let (ncar, ncdr) = car.get_pair(env).expect("Pair/List not a Pair or List?");
            if let Value::List(h, idx) = ncdr {
                // This unsafe should be fine (it breaks the lifetime away from env) since the
                // vector that backs a list is read only.
                // Do this to avoid a useless allocation in the common case (see the code below).
                let ncdr = unsafe {
                    (&env.get_vector(h)[idx as usize..] as *const [Value])
                        .as_ref()
                        .unwrap()
                };
                compile_list(env, state, ncar, ncdr, result)?;
            } else {
                let ncdr: Vec<Value> = ncdr.iter(env).collect();
                compile_list(env, state, ncar, &ncdr[..], result)?;
            }
            compile_call_reg(env, state, result as u16, cdr, result)?
        }
        _ => {
            println!("Boo, {}", car.display_value(env));
        }
    }
    Ok(())
}

pub fn mkconst(
    env: &mut SloshVm,
    state: &mut CompileState,
    exp: Value,
    result: usize,
) -> VMResult<()> {
    match exp {
        Value::True => state.chunk.encode1(REGT, result as u16, env.own_line())?,
        Value::False => state.chunk.encode1(REGF, result as u16, env.own_line())?,
        Value::Nil => state.chunk.encode1(REGN, result as u16, env.own_line())?,
        Value::Undefined => state.chunk.encode1(REGC, result as u16, env.own_line())?,
        Value::Byte(i) => state
            .chunk
            .encode2(REGB, result as u16, i as u16, env.own_line())?,
        Value::Int(i) => {
            let i = from_i56(&i);
            if i >= 0 && i <= u16::MAX as i64 {
                state
                    .chunk
                    .encode2(REGI, result as u16, i as u16, env.own_line())?;
            } else {
                let const_i = state.add_constant(exp);
                state
                    .chunk
                    .encode2(CONST, result as u16, const_i as u16, env.own_line())?;
            }
        }
        _ => {
            let const_i = state.add_constant(exp);
            state
                .chunk
                .encode2(CONST, result as u16, const_i as u16, env.own_line())?;
        }
    }
    Ok(())
}

pub fn compile(
    env: &mut SloshVm,
    state: &mut CompileState,
    exp: Value,
    result: usize,
) -> VMResult<()> {
    if state.max_regs < result {
        state.max_regs = result;
    }
    match exp {
        Value::Pair(_) | Value::List(_, _) => {
            let (car, cdr) = exp.get_pair(env).expect("Pair/List not a Pair or List?");
            env.set_line_val(state, exp);
            if let Value::List(h, idx) = cdr {
                // This unsafe should be fine (it breaks the lifetime away from env) since the
                // vector that backs a list is read only.
                // Do this to avoid a useless allocation in the common case (see the code below).
                let cdr = unsafe {
                    (&env.get_vector(h)[idx as usize..] as *const [Value])
                        .as_ref()
                        .unwrap()
                };
                compile_list(env, state, car, cdr, result)?;
            } else {
                let cdr: Vec<Value> = cdr.iter(env).collect();
                compile_list(env, state, car, &cdr[..], result)?;
            }
        }
        Value::Symbol(i) => {
            if let Some(idx) = state.get_symbol(i) {
                if result != idx {
                    state
                        .chunk
                        .encode2(MOV, result as u16, idx as u16, env.own_line())?;
                }
            } else if let Some(slot) = env.global_intern_slot(i) {
                state
                    .chunk
                    .encode_refi(result as u16, slot, env.own_line())?;
            } else {
                let sym = env.get_interned(i);
                return Err(VMError::new_compile(format!(
                    "Symbol {sym} not defined (maybe you need to use 'def {sym}' to pre-declare it)."
                )));
            }
        }
        Value::True => state.chunk.encode1(REGT, result as u16, env.own_line())?,
        Value::False => state.chunk.encode1(REGF, result as u16, env.own_line())?,
        Value::Nil => state.chunk.encode1(REGN, result as u16, env.own_line())?,
        Value::Undefined => state.chunk.encode1(REGC, result as u16, env.own_line())?,
        Value::Byte(i) => state
            .chunk
            .encode2(REGB, result as u16, i as u16, env.own_line())?,
        Value::Int(i) => {
            let i = from_i56(&i);
            if i >= 0 && i <= u16::MAX as i64 {
                state
                    .chunk
                    .encode2(REGI, result as u16, i as u16, env.own_line())?
            } else {
                let const_i = state.add_constant(exp);
                state
                    .chunk
                    .encode2(CONST, result as u16, const_i as u16, env.own_line())?;
            }
        }
        _ => {
            let const_i = state.add_constant(exp);
            state
                .chunk
                .encode2(CONST, result as u16, const_i as u16, env.own_line())?;
        }
    }
    state.chunk.input_regs = 0;
    state.chunk.extra_regs = state.max_regs;
    Ok(())
}

#[cfg(test)]
mod compile_tests;
