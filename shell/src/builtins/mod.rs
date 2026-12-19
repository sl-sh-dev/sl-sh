//! The shell's built-in commands.  BUILTINS is the one list of them: each one's name, whether
//! it is a POSIX special built-in, and the function that runs it.  The built-ins are in files
//! by what they deal with; the helpers they share are here.

use crate::jobs::Jobs;
use std::ffi::{OsStr, OsString};
use std::fmt::Display;
use std::io;
use std::os::unix::ffi::OsStrExt;

mod alias;
mod control;
mod dirs;
mod job_control;
mod lookup;
mod resources;
mod set;
mod variables;

pub(crate) use dirs::logical_pwd;
pub use dirs::{cd, compress_tilde, expand_tilde};
pub(crate) use job_control::print_signal_table;
pub use lookup::is_command;
pub(crate) use lookup::{Program, find_program, find_standard, search_path};
pub use set::print_options;
pub(crate) use variables::{
    keep_new_local, restore_var, save_var, set_exported, set_var, writable,
};

/// A built-in command.
pub(crate) struct Builtin {
    pub(crate) name: &'static str,
    /// A POSIX special built-in (2.14): a function can't replace it, the assignments before it
    /// stay in the shell, and its errors end a script.
    pub(crate) special: bool,
    /// Run it, with the name it was called by and its arguments.
    run: fn(&str, Vec<OsString>, &mut Jobs) -> i32,
}

const fn special(name: &'static str, run: fn(&str, Vec<OsString>, &mut Jobs) -> i32) -> Builtin {
    Builtin {
        name,
        special: true,
        run,
    }
}

const fn regular(name: &'static str, run: fn(&str, Vec<OsString>, &mut Jobs) -> i32) -> Builtin {
    Builtin {
        name,
        special: false,
        run,
    }
}

// TODO #247 how can we document builtins?
/// Every built-in, sorted by name (see find).
const BUILTINS: &[Builtin] = &[
    special(".", control::dot),
    special(":", |_, _, _| 0),
    regular("[", |name, args, jobs| {
        crate::test_builtin::test(name, &args, jobs.options())
    }),
    regular("alias", |_, args, jobs| alias::alias(args, jobs)),
    regular("bg", |_, args, jobs| job_control::bg(args, jobs)),
    special("break", control::loop_jump),
    regular("builtin", |_, args, jobs| control::builtin(args, jobs)),
    regular("cd", |_, args, jobs| dirs::cd_in(args, Some(jobs), false)),
    regular("command", |_, args, jobs| lookup::command(args, jobs)),
    special("continue", control::loop_jump),
    regular("echo", |_, args, _| crate::printf::echo(&args)),
    special("eval", |_, args, jobs| control::eval(args, jobs)),
    special("exec", |_, args, jobs| control::exec(args, jobs)),
    special("exit", |_, args, jobs| control::exit(args, jobs)),
    special("export", |_, args, jobs| variables::export(args, jobs)),
    regular("false", |_, _, _| 1),
    regular("fg", |_, args, jobs| job_control::fg(args, jobs)),
    regular("getopts", |_, args, jobs| variables::getopts(args, jobs)),
    regular("hash", |_, args, jobs| lookup::hash(args, jobs)),
    regular("jobs", |_, args, jobs| {
        job_control::jobs_builtin(args, jobs)
    }),
    regular("kill", |_, args, jobs| job_control::kill(args, jobs)),
    regular("local", |_, args, jobs| variables::local(args, jobs)),
    regular("printf", |_, args, _| crate::printf::printf(&args)),
    regular("pwd", |_, args, _| dirs::pwd(args)),
    regular("read", |_, args, jobs| variables::read(args, jobs)),
    special("readonly", |_, args, jobs| variables::readonly(args, jobs)),
    special("return", |_, args, jobs| {
        control::return_builtin(args, jobs)
    }),
    special("set", |_, args, jobs| set::set(args, jobs)),
    special("shift", |_, args, jobs| set::shift(args, jobs)),
    // Special in bash --posix too: it is `.` under another name.
    special("source", control::dot),
    regular("test", |name, args, jobs| {
        crate::test_builtin::test(name, &args, jobs.options())
    }),
    special("times", |_, _, _| resources::times()),
    special("trap", |_, args, jobs| crate::traps::trap(args, jobs)),
    regular("true", |_, _, _| 0),
    regular("type", |_, args, jobs| lookup::type_builtin(args, jobs)),
    regular("ulimit", |_, args, _| resources::ulimit(args)),
    regular("umask", |_, args, _| resources::umask(args)),
    regular("unalias", |_, args, jobs| alias::unalias(args, jobs)),
    special("unset", |_, args, jobs| variables::unset(args, jobs)),
    regular("wait", |_, args, jobs| job_control::wait(args, jobs)),
];

/// The built-in called name, if there is one.
pub(crate) fn find(name: &str) -> Option<&'static Builtin> {
    BUILTINS
        .binary_search_by(|builtin| builtin.name.cmp(name))
        .ok()
        .map(|i| &BUILTINS[i])
}

/// Is name a built-in?
pub(crate) fn is_builtin(name: &str) -> bool {
    find(name).is_some()
}

/// Is name a POSIX special built-in (see Builtin::special)?
pub(crate) fn is_special(name: &str) -> bool {
    find(name).is_some_and(|builtin| builtin.special)
}

/// Run argv as a built-in if argv\[0\] is one, returning its exit status.
pub(crate) fn run_builtin(argv: &[OsString], jobs: &mut Jobs) -> Option<i32> {
    let (name, args) = argv.split_first()?;
    let name = name.to_string_lossy();
    let builtin = find(&name)?;
    crate::take_write_error();
    let status = (builtin.run)(&name, args.to_vec(), jobs);
    // Its output couldn't be written (`pwd >&-`, a full disk): an error, as in sh.  Quietly
    // for a pipe with no reader (where SIGPIPE isn't the default, as in Lisp).
    Some(match crate::take_write_error() {
        Some(err) => {
            // (Nor for a write that waited and was given up on Ctrl-C.)
            if !matches!(
                err.kind(),
                io::ErrorKind::BrokenPipe | io::ErrorKind::Interrupted
            ) {
                let reason = crate::error_reason(&err);
                // (Not an error that ends a script from a special built-in, as bash.)
                builtin_warning(&name, format!("write error: {reason}"));
            }
            if status == 0 { 1 } else { status }
        }
        None => status,
    })
}

/// The arguments of a built-in that has no options, without a `--` before them (the end of
/// options, as for any utility).
fn operands(mut args: Vec<OsString>) -> Vec<OsString> {
    if args.first().is_some_and(|arg| arg == "--") {
        args.remove(0);
    }
    args
}

/// Print an error from a builtin the way bash does: "slosh: cd: /x: No such file or directory".
pub(crate) fn builtin_error(builtin: &str, msg: impl Display) {
    note_error();
    errln!("{}: {builtin}: {msg}", crate::msg_prefix());
}

/// Print an error as builtin_error does, for one that doesn't end a script even from a special
/// built-in (as bash: a count out of range, too many arguments; but not a count that isn't a
/// number).
pub(crate) fn builtin_warning(builtin: &str, msg: impl Display) {
    errln!("{}: {builtin}: {msg}", crate::msg_prefix());
}

/// A number operand (shift, return, break, exit): blanks around it are fine, as in bash and
/// dash (`shift "$(wc -l <f)"`, which macOS pads).
fn number_operand(arg: &OsStr) -> Result<i64, std::num::ParseIntError> {
    arg.to_string_lossy()
        .trim_matches([' ', '\t', '\n'])
        .parse::<i64>()
}

thread_local! {
    /// A built-in reported an error (see note_error).
    static ERROR: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// A built-in failed with an error, not just a false status: for a special built-in that ends a
/// script (see exec::run_builtin_here).
pub(crate) fn note_error() {
    ERROR.with(|error| error.set(true));
}

/// Did a built-in report an error since the last call?
pub(crate) fn take_error() -> bool {
    ERROR.with(|error| error.replace(false))
}

/// True if name is a valid sh variable name: a letter or underscore followed by letters, digits
/// and underscores.
pub(crate) fn is_var_name(name: &str) -> bool {
    let mut chars = name.chars();
    matches!(chars.next(), Some(c) if c == '_' || c.is_ascii_alphabetic())
        && chars.all(|c| c == '_' || c.is_ascii_alphanumeric())
}

/// Quote text so sh reads it back unchanged: it's -> 'it'\''s'.
pub(crate) fn sh_quote(text: &str) -> String {
    format!("'{}'", text.replace('\'', r"'\''"))
}

/// Split NAME=value at the first '='.  Works on bytes so a value that is not UTF-8 survives.
fn split_assignment(arg: &OsStr) -> Option<(&OsStr, &OsStr)> {
    let bytes = arg.as_bytes();
    let eq = bytes.iter().position(|b| *b == b'=')?;
    Some((
        OsStr::from_bytes(&bytes[..eq]),
        OsStr::from_bytes(&bytes[eq + 1..]),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn var_names() {
        assert!(is_var_name("A"));
        assert!(is_var_name("_a1"));
        assert!(!is_var_name(""));
        assert!(!is_var_name("1a"));
        assert!(!is_var_name("a-b"));
    }

    #[test]
    fn quoting() {
        assert_eq!(sh_quote("ls -d"), "'ls -d'");
        assert_eq!(sh_quote("it's"), r"'it'\''s'");
    }

    #[test]
    fn assignments() {
        let (name, value) = split_assignment(OsStr::new("A=b=c")).unwrap();
        assert_eq!(name, "A");
        assert_eq!(value, "b=c");
        assert!(split_assignment(OsStr::new("abc")).is_none());
    }

    #[test]
    fn the_table() {
        assert!(BUILTINS.windows(2).all(|pair| pair[0].name < pair[1].name));
        let special: Vec<&str> = BUILTINS
            .iter()
            .filter(|builtin| builtin.special)
            .map(|builtin| builtin.name)
            .collect();
        // POSIX 2.14, and source (`.` under another name, as in bash --posix).
        assert_eq!(
            special,
            [
                ".", ":", "break", "continue", "eval", "exec", "exit", "export", "readonly",
                "return", "set", "shift", "source", "times", "trap", "unset"
            ]
        );
        assert!(is_builtin("cd") && !is_special("cd") && is_special("set"));
        assert!(!is_builtin("ls"));
    }
}
