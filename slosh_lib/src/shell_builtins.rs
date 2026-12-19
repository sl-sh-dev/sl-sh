use crate::SHELL_ENV;
use bridge_adapters::add_builtin;
use bridge_macros::sl_sh_fn;
use bridge_types::{LooseInt, LooseString};
use compile_state::state::SloshVm;
use shell::platform::{FileDesc, FromFileDesc, Platform, Sys};
use slvm::io::HeapIo;
use slvm::{VMError, VMResult, Value};
use std::ffi::OsStr;
use std::fs::File;
use std::process;

fn sh(vm: &mut SloshVm, registers: &[Value]) -> VMResult<Value> {
    let mut result = Vec::new();
    // The command's ends of the Lisp pipes: closed here once the command has started.
    let mut fds_close = Vec::new();
    let status = sh_run(vm, registers, &mut result, &mut fds_close);
    for fd in fds_close {
        let _ = Sys::close_fd(fd);
    }
    // The files are sticky (kept by the GC, which can't see them in result) until they are in
    // the vector returned.
    let files = result.clone();
    let value = status.map(|status| {
        if result.is_empty() {
            status.into()
        } else {
            result.insert(0, status.into());
            vm.alloc_vector(result)
        }
    });
    for file in files {
        vm.heap_unsticky(file);
    }
    value
}

/// Build the command for sh and run it.  A keyword :< :> :N< or :N> is a pipe to fd N (0 for
/// :<, 1 for :>): Lisp gets one end (pushed on result) and the command the other.  With pipes the
/// whole command runs in the background with the pipes in place before it starts (so its own
/// redirections, such as 2>&1, apply after them), and the status is its pid.
fn sh_run(
    vm: &mut SloshVm,
    registers: &[Value],
    result: &mut Vec<Value>,
    fds_close: &mut Vec<FileDesc>,
) -> VMResult<i32> {
    let mut command = String::new();
    let mut pipes = Vec::new();
    for reg in registers {
        let text = match reg {
            Value::Keyword(i) => {
                let key = vm.get_interned(*i).to_string();
                match pipe_fd(&key) {
                    Some((fd, input)) => {
                        let (read, write) = Sys::anon_pipe()
                            .map_err(|e| VMError::new_compile(format!("sh: pipe failed {e}")))?;
                        let (theirs, ours) = if input { (read, write) } else { (write, read) };
                        fds_close.push(theirs);
                        pipes.push((fd, theirs.into()));
                        // Ours stays close-on-exec, so no command keeps it open: the command
                        // sees EOF when Lisp closes it.
                        let file = HeapIo::from_file(unsafe { File::from_file_desc(ours) });
                        if !input {
                            file.to_buf_reader().map_err(|e| {
                                VMError::new_compile(format!("sh: to buf reader failed {e:?}"))
                            })?;
                        }
                        let file = vm.alloc_io(file);
                        vm.heap_sticky(file);
                        result.push(file);
                        continue;
                    }
                    None => format!(":{key}"),
                }
            }
            Value::String(h) => vm.get_string(*h).to_string(),
            Value::StringConst(i) => vm.get_interned(*i).to_string(),
            _ => reg.display_value(vm),
        };
        command.push_str(&text);
        command.push(' ');
    }
    if command.trim().is_empty() {
        return Err(VMError::new_compile("sh: empty command"));
    }
    SHELL_ENV.with(|jobs_ref| {
        let jobs = &mut jobs_ref.borrow_mut();
        let program = {
            let jobs = &*jobs;
            // Its lines count from the line running (a Lisp form in a script).
            shell::posix::parse_at(&command, &|name| jobs.get_alias(name), shell::lineno())
        }
        .map_err(|e| VMError::new_compile(format!("sh: {e}")))?;
        if !pipes.is_empty() {
            return shell::posix::exec::run_piped(&program, &pipes, jobs)
                .map_err(|e| VMError::new_compile(format!("sh: {e}")));
        }
        let before = jobs.last_background_pid();
        let mut status = shell::posix::exec::run_program(&program, jobs);
        // An error that ends a script (POSIX 2.8.1) ends only this command here: Lisp goes on.
        jobs.take_aborted();
        // The shell gives a background job status 0 (as sh does), but this function is
        // documented to return the job's PID (if one started: not for `false && x &`).
        if program.0.last().is_some_and(|item| item.background)
            && let Some(pid) = jobs.last_background_pid()
            && Some(pid) != before
        {
            status = pid.into();
        }
        Ok(status)
    })
}

/// The fd of a pipe keyword (< > N< N>) and whether it is the command's input.
fn pipe_fd(key: &str) -> Option<(i32, bool)> {
    let (number, input) = match key.strip_suffix('<') {
        Some(number) => (number, true),
        None => (key.strip_suffix('>')?, false),
    };
    let fd = if number.is_empty() {
        i32::from(!input)
    } else {
        number.parse().ok()?
    };
    Some((fd, input))
}

/// Usage: (exit int)
///
/// Exit shell with provided exit code.
///
/// Section: core
///
/// Example:
/// #t
#[allow(unreachable_code)]
#[sl_sh_fn(fn_name = "exit")]
fn exit(val: Option<LooseInt>) -> VMResult<Value> {
    let exit_code = if let Some(val) = val {
        let val = slvm::from_i56(&val.0);
        val as i32
    } else {
        0
    };
    // The shell's EXIT trap runs, as for the shell's exit (unless shell code is running, which
    // holds the shell state: it can't call Lisp, so not expected).
    let exit_code = SHELL_ENV.with(|jobs| match jobs.try_borrow_mut() {
        Ok(mut jobs) => shell::traps::run_exit_trap(exit_code, &mut jobs),
        Err(_) => exit_code,
    });
    let _ = std::io::Write::flush(&mut std::io::stdout());
    process::exit(exit_code);
}

fn sh_str(vm: &mut SloshVm, registers: &[Value]) -> VMResult<Value> {
    let mut command = String::new();
    for exp in registers {
        match exp {
            Value::String(h) => command.push_str(vm.get_string(*h)),
            Value::StringConst(i) => command.push_str(vm.get_interned(*i)),
            _ => command.push_str(&exp.display_value(vm)),
        }
        command.push(' ');
    }
    if command.is_empty() {
        return Err(VMError::new_compile("$sh: empty command"));
    }
    let output = SHELL_ENV
        .with(|jobs_ref| shell::posix::exec::capture_text(&command, &mut jobs_ref.borrow_mut()))
        .map_err(|e| VMError::new_compile(format!("$sh: {e}")))?;
    // The lines, each trimmed, joined with spaces.
    let val: Vec<&str> = output.lines().map(str::trim).collect();
    Ok(vm.alloc_string(val.join(" ")))
}

/// Usage: (unset-env "NAME_OF_ENVIRONMENT_VARIABLE")
///
/// Takes a string, checks the environment to see if the string is a valid
/// environment variable and if it is it unsets it.
///
/// Section: core
///
/// Example:
/// #t
#[sl_sh_fn(fn_name = "unset-env")]
fn unset_env(key: LooseString) -> VMResult<()> {
    sanitize(key.as_ref(), None)?;
    shell::vars::unset_exported(key.as_ref()).map_err(|err| VMError::new("env", err))
}

/// Usage: (set-env "NAME_OF_ENVIRONMENT_VARIABLE" "Value variable should be assigned")
///
/// Takes two strings the first is the name of an environment variable, and the second is the
/// value it should bind.
///
/// Section: core
///
/// Example:
/// #t
#[sl_sh_fn(fn_name = "set-env")]
fn set_env(key: LooseString, val: LooseString) -> VMResult<()> {
    sanitize(key.as_ref(), Some(val.as_ref()))?;
    shell::vars::set_exported(key.as_ref(), val.as_ref()).map_err(|err| VMError::new("env", err))
}

fn sanitize(key: &str, val: Option<&str>) -> VMResult<()> {
    let val = val.unwrap_or_default();
    if val.contains('\0') {
        Err(VMError::new(
            "env",
            "export: Invalid val (contains NUL character ('\\0')'",
        ))
    } else if key.is_empty() || key.contains('=') || key.contains('\0') {
        Err(VMError::new(
            "env",
            "Invalid key, maye not contain '=' or '\\0'",
        ))
    } else {
        Ok(())
    }
}

/// Usage: (env "NAME_OF_ENVIRONMENT_VARIABLE")
///
/// Takes a string (tries to treat all values like strings), and checks the environment to see if
/// that string is a valid environment variable and returns the value as a string, otherwise returns
/// Nil.
///
/// Section: core
///
/// Example:
/// #t
#[sl_sh_fn(fn_name = "env")]
fn get_env(var: LooseString) -> Option<String> {
    shell::vars::get_exported(OsStr::new(var.as_ref())).and_then(|value| value.into_string().ok())
}

pub fn add_shell_builtins(env: &mut SloshVm) {
    intern_exit(env);
    add_builtin(
        env,
        "$sh",
        sh_str,
        r#"Usage: ($sh "echo 'hello world'")

Runs a shell command and returns a string of the output with newlines removed.

Section: shell

Example:
#t
"#,
    );
    add_builtin(
        env,
        "sh",
        sh,
        r#"Usage: (sh "echo 'hello world'")

Runs a shell command and returns its status.

Section: shell
Example:
#t
"#,
    );
    add_builtin(
        env,
        "sh-source",
        sh_source,
        r#"Usage: (sh-source "file" arg ...)

Runs a POSIX shell file in this shell, as the shell's . (source) does: its variables,
functions, aliases and cd stay.  The args, if any, are its positional parameters ($1 ...)
while it runs.  A file name without a / is looked for in $PATH only, as . does (not in the
current directory, which may hold a file planted there: write ./file for that).  Returns the status of its last command.

Section: shell

Example:
(def f (str (temp-dir) "/sh-source-test.sh"))
(let (out (fopen f :create :truncate))
  (fprn out "export SH_SOURCE_TEST=\"$1\"")
  (fclose out))
(test::assert-equal 0 (sh-source f "set"))
(test::assert-equal "set" (env "SH_SOURCE_TEST"))
"#,
    );
    add_builtin(
        env,
        "input-mode",
        input_mode,
        r#"Usage: (input-mode text) -> :lisp or :posix

Returns how the REPL would run text: :lisp or :posix (a shell command).  Text that starts
with ( is Lisp, unless it does not compile as Lisp but is a complete shell command (a
subshell such as (cd /tmp && ls)).  Everything else is a shell command.  Text that starts
with ( but is not finished yet is :lisp.  Used for syntax colouring.

Section: shell

Example:
(test::assert-equal :lisp (input-mode "(prn 1)"))
(test::assert-equal :posix (input-mode "ls -l"))
(test::assert-equal :posix (input-mode "(echo hi)"))
(test::assert-equal :lisp (input-mode "(prn 1"))
"#,
    );
    intern_unset_env(env);
    intern_set_env(env);
    intern_get_env(env);
}

fn sh_source(vm: &mut SloshVm, registers: &[Value]) -> VMResult<Value> {
    let mut args = registers.iter().map(|reg| match reg {
        Value::String(h) => vm.get_string(*h).to_string(),
        Value::StringConst(i) => vm.get_interned(*i).to_string(),
        _ => reg.display_value(vm),
    });
    let Some(file) = args.next() else {
        return Err(VMError::new_compile("sh-source: needs a file"));
    };
    let args = args.collect();
    let status = SHELL_ENV
        .with(|jobs| shell::posix::exec::source(file.as_ref(), args, &mut jobs.borrow_mut()));
    Ok(status.into())
}

fn input_mode(vm: &mut SloshVm, registers: &[Value]) -> VMResult<Value> {
    let text = match registers {
        [Value::String(h)] => vm.get_string(*h).to_string(),
        [Value::StringConst(i)] => vm.get_interned(*i).to_string(),
        _ => return Err(VMError::new_compile("input-mode: takes one string")),
    };
    // Only finished Lisp text is compiled (this runs for each key typed).
    let lisp = if crate::mode::starts_as_lisp(&text) && crate::mode::lisp_balanced(&text) {
        crate::mode::classify(&text, vm) == crate::mode::Mode::Lisp
    } else {
        crate::mode::starts_as_lisp(&text)
    };
    Ok(Value::Keyword(vm.intern(if lisp {
        "lisp"
    } else {
        "posix"
    })))
}
