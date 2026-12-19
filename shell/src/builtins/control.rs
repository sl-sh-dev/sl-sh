//! What changes what runs next: `.`, eval, exec, builtin, return, break, continue and exit.

use super::{builtin_error, builtin_warning, number_operand, operands};
use crate::jobs::Jobs;
use crate::platform::{Platform, Sys};
use std::ffi::OsString;

/// `. file [args]` and `source file [args]`: run a file's commands in this shell.
pub(super) fn dot(name: &str, args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut args = args.into_iter();
    if let Some(first) = args.next() {
        let file = if first == "--" {
            args.next()
        } else {
            Some(first)
        };
        if let Some(file) = file {
            // The file's name as given: it need not be UTF-8.
            let args = args.map(|arg| arg.to_string_lossy().into_owned());
            return crate::posix::exec::source_file(name, &file, args.collect(), jobs);
        }
    }
    builtin_error(name, "filename argument required");
    errln!("{name}: usage: {name} filename [arguments]");
    2
}

/// return [n]: leave the function (or `.` file) running, with status n (the last command's
/// status without n).
pub(super) fn return_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let args = operands(args);
    if jobs.function_depth() == 0 && jobs.sourcing() == 0 {
        builtin_error(
            "return",
            "can only `return' from a function or sourced script",
        );
        return 2;
    }
    let status = match args.as_slice() {
        [] => {
            let (last, depth) = (jobs.last_status(), jobs.function_depth());
            jobs.traps().exit_status(last, Some(depth))
        }
        [arg] => match number_operand(arg) {
            // As bash: the low 8 bits (return -1 is 255).
            Ok(n) => (n & 0xff) as i32,
            Err(_) => {
                builtin_error(
                    "return",
                    format!("{}: numeric argument required", arg.to_string_lossy()),
                );
                2
            }
        },
        _ => {
            // As bash: it still returns (with 2).
            builtin_warning("return", "too many arguments");
            2
        }
    };
    jobs.set_jump(Some(crate::jobs::Jump::Return(status)));
    status
}

/// break [n] and continue [n]: leave n loops (default 1, at most the loops running), or for
/// continue start the next pass of the nth.  Outside a loop they do nothing, as in sh.
pub(super) fn loop_jump(name: &str, args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let args = operands(args);
    let count = match args.as_slice() {
        [] => 1,
        [_, _, ..] => {
            // As bash: an error that leaves every loop (dash ignores the extra operands).
            builtin_warning(name, "too many arguments");
            if jobs.loop_depth() > 0 {
                jobs.set_jump(Some(crate::jobs::Jump::Break(jobs.loop_depth())));
            }
            return 2;
        }
        [arg] => match number_operand(arg) {
            Ok(n) if n <= 0 => {
                // As bash: an error, and it leaves every loop.
                builtin_warning(name, format!("{n}: loop count out of range"));
                if jobs.loop_depth() > 0 {
                    jobs.set_jump(Some(crate::jobs::Jump::Break(jobs.loop_depth())));
                }
                return 1;
            }
            Ok(n) => usize::try_from(n).unwrap_or(usize::MAX),
            Err(_) => {
                builtin_error(
                    name,
                    format!("{}: numeric argument required", arg.to_string_lossy()),
                );
                return 2;
            }
        },
    };
    let count = count.min(jobs.loop_depth());
    if count > 0 {
        jobs.set_jump(Some(if name == "break" {
            crate::jobs::Jump::Break(count)
        } else {
            crate::jobs::Jump::Continue(count)
        }));
    }
    0
}

/// exit [n]: exit the shell with status n (default the last command's status).
pub(super) fn exit(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let args = operands(args);
    if !jobs.may_leave() {
        return 1;
    }
    let status = match args.as_slice() {
        [] => {
            let last = jobs.last_status();
            jobs.traps().exit_status(last, None)
        }
        [arg] => match number_operand(arg) {
            Ok(n) => (n & 0xff) as i32,
            Err(_) => {
                builtin_error(
                    "exit",
                    format!("{}: numeric argument required", arg.to_string_lossy()),
                );
                2
            }
        },
        _ => {
            builtin_warning("exit", "too many arguments");
            return 2;
        }
    };
    crate::posix::exec::exit_shell(status, jobs);
}

/// eval args: run the arguments, joined with spaces, as commands in this shell.
pub(super) fn eval(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let words: Vec<String> = operands(args)
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    crate::posix::exec::eval_text(&words.join(" "), jobs)
}

/// exec program args, in a pipeline or a subshell.  (The shell's own exec is done before
/// built-ins run, since it needs the redirections and assignments: see
/// exec::exec_builtin.)
pub(super) fn exec(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    // Skip one leading `--`, as exec_builtin does (POSIX: the first operand ends options).
    let args: Vec<OsString> = match args.first() {
        Some(first) if first == "--" => args.into_iter().skip(1).collect(),
        _ => args,
    };
    if args.is_empty() {
        return 0;
    }
    let level = crate::startup::leave_level(jobs, false);
    let file = crate::posix::exec::program_file(&args, jobs);
    let status = crate::run::exec_in_started_group(|| {
        Sys::exec_shell(
            &args,
            file.as_deref(),
            crate::posix::exec::shell_path().as_deref(),
            &crate::vars::environment(),
        )
    });
    crate::startup::restore_level(level);
    status
}

/// builtin name args: run the built-in even if a function has its name.
pub(super) fn builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let args = operands(args);
    let Some(name) = args.first() else {
        return 0;
    };
    if name != "builtin" && super::is_builtin(&name.to_string_lossy()) {
        super::run_builtin(&args, jobs).unwrap_or(0)
    } else {
        builtin_error(
            "builtin",
            format!("{}: not a shell builtin", name.to_string_lossy()),
        );
        1
    }
}
