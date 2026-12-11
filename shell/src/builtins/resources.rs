//! ulimit, umask and times: the resources and limits of the shell's processes.

use super::builtin_error;
use crate::platform::{Platform, RLIM_INFINITY, RLimit, RLimitVals, Sys};
use nix::libc;
use std::ffi::OsString;
use std::io;

/// The resources ulimit knows, in the order `ulimit -a` prints them: option letter, the
/// description and unit `ulimit -a` shows, the unit in bytes (limits are shown and set in that
/// unit, as in bash), and the resource.
const LIMITS: &[(char, &str, &str, u64, RLimit)] = &[
    (
        'b',
        "socket buffer size",
        "bytes",
        1,
        RLimit::SocketBufferSize,
    ),
    ('c', "core file size", "blocks", 512, RLimit::CoreSize),
    ('d', "data seg size", "kbytes", 1024, RLimit::DataSize),
    ('e', "scheduling priority", "", 1, RLimit::Nice),
    ('f', "file size", "blocks", 512, RLimit::FileSize),
    ('i', "pending signals", "", 1, RLimit::SigPending),
    ('k', "max kqueues", "", 1, RLimit::KQueues),
    ('l', "max locked memory", "kbytes", 1024, RLimit::MemLock),
    ('m', "max memory size", "kbytes", 1024, RLimit::RSS),
    ('n', "open files", "", 1, RLimit::MaxFiles),
    (
        'q',
        "POSIX message queues",
        "bytes",
        1,
        RLimit::MessageQueueByte,
    ),
    ('r', "real-time priority", "", 1, RLimit::RealTimePriority),
    ('s', "stack size", "kbytes", 1024, RLimit::StackSize),
    ('t', "cpu time", "seconds", 1, RLimit::CpuTime),
    ('u', "max user processes", "", 1, RLimit::MaxProcs),
    ('v', "virtual memory", "kbytes", 1024, RLimit::MaxMemory),
    ('x', "file locks", "", 1, RLimit::MaxFileLocks),
    ('P', "max pseudoterminals", "", 1, RLimit::MaxPtty),
    (
        'R',
        "real-time non-blocking time",
        "microseconds",
        1,
        RLimit::MaxRealTime,
    ),
    ('T', "max threads", "", 1, RLimit::MaxThreads),
];

fn limit_info(opt: char) -> Option<&'static (char, &'static str, &'static str, u64, RLimit)> {
    LIMITS.iter().find(|limit| limit.0 == opt)
}

/// Print one limit.  With describe, print the description and unit first (as `ulimit -a` does).
fn print_limit(opt: char, hard: bool, describe: bool) -> io::Result<()> {
    let Some((_, desc, unit, scale, rlimit)) = limit_info(opt) else {
        return Ok(());
    };
    let vals = Sys::get_rlimit(*rlimit)?;
    let val = if hard { vals.max } else { vals.current };
    let shown = if val == RLIM_INFINITY {
        "unlimited".to_string()
    } else {
        (val / scale).to_string()
    };
    if describe {
        let unit = if unit.is_empty() {
            format!("(-{opt}) ")
        } else {
            format!("({unit}, -{opt}) ")
        };
        outln!("{desc:<20} {unit:>16}{shown}");
    } else {
        outln!("{shown}");
    }
    Ok(())
}

/// Set one limit to value (a number in the limit's unit, unlimited, hard or soft).  With
/// neither hard nor soft, set both, as bash does.
fn set_limit(opt: char, value: &str, hard: bool, soft: bool) -> Result<(), String> {
    let Some((_, desc, _, scale, rlimit)) = limit_info(opt) else {
        return Ok(());
    };
    let current = Sys::get_rlimit(*rlimit)
        .map_err(|err| format!("{desc}: cannot get limit: {}", crate::error_reason(&err)))?;
    let new = match value {
        "unlimited" => RLIM_INFINITY,
        "hard" => current.max,
        "soft" => current.current,
        _ => value
            .parse::<u64>()
            .ok()
            .and_then(|val| val.checked_mul(*scale))
            .ok_or_else(|| format!("{value}: invalid number"))?,
    };
    let (set_soft, set_hard) = if hard || soft {
        (soft, hard)
    } else {
        (true, true)
    };
    let vals = RLimitVals {
        current: if set_soft { new } else { current.current },
        max: if set_hard { new } else { current.max },
    };
    let set = Sys::set_rlimit(*rlimit, vals);
    if matches!(rlimit, RLimit::StackSize) {
        crate::stack::forget_end();
    }
    set.map_err(|err| format!("{desc}: cannot modify limit: {}", crate::error_reason(&err)))
}

/// ulimit [-SHa] [-bcdefiklmnqrstuvxPRT] [limit], as in bash.
///
/// With no resource option it works on -f (file size).  Showing a limit shows the soft limit
/// unless -H is given.
pub(super) fn ulimit(args: Vec<OsString>) -> i32 {
    const USAGE: &str = "ulimit: usage: ulimit [-SHabcdefiklmnqrstuvxPRT] [limit]";
    let mut hard = false;
    let mut soft = false;
    let mut all = false;
    let mut resources: Vec<char> = Vec::new();
    let mut value: Option<String> = None;
    let mut options_done = false;
    for arg in args {
        let arg = arg.to_string_lossy().to_string();
        match arg.strip_prefix('-') {
            Some("-") if !options_done && value.is_none() => options_done = true,
            Some(opts) if !opts.is_empty() && !options_done && value.is_none() => {
                for opt in opts.chars() {
                    match opt {
                        'H' => hard = true,
                        'S' => soft = true,
                        'a' => all = true,
                        _ if limit_info(opt).is_some() => {
                            if !resources.contains(&opt) {
                                resources.push(opt);
                            }
                        }
                        _ => {
                            builtin_error("ulimit", format!("-{opt}: invalid option"));
                            errln!("{USAGE}");
                            return 2;
                        }
                    }
                }
            }
            _ if value.is_none() => value = Some(arg),
            _ => {
                builtin_error("ulimit", "too many arguments");
                errln!("{USAGE}");
                return 2;
            }
        }
    }
    if all {
        for (opt, ..) in LIMITS {
            // Leave out the limits this platform does not have.
            if let Err(err) = print_limit(*opt, hard, true)
                && err.kind() != io::ErrorKind::Unsupported
            {
                builtin_error("ulimit", crate::error_reason(&err));
            }
        }
        return 0;
    }
    if resources.is_empty() {
        resources.push('f');
    }
    let mut status = 0;
    match value {
        None => {
            let describe = resources.len() > 1;
            for opt in resources {
                if let Err(err) = print_limit(opt, hard, describe) {
                    builtin_error("ulimit", crate::error_reason(&err));
                    status = 1;
                }
            }
        }
        Some(value) => {
            for opt in resources {
                if let Err(err) = set_limit(opt, &value, hard, soft) {
                    builtin_error("ulimit", err);
                    status = 1;
                }
            }
        }
    }
    status
}

/// times: write the user and system CPU time of the shell, then of its children (that were
/// waited for), as `0m0.012s 0m0.004s`.
pub(super) fn times() -> i32 {
    let usage = |who| {
        // SAFETY: rusage is plain C data (integers and timevals), so all-zero bytes are a
        // valid value.
        let mut usage: libc::rusage = unsafe { std::mem::zeroed() };
        // Safety: usage is a valid rusage to fill in.
        unsafe { libc::getrusage(who, &mut usage) };
        let time = |tv: libc::timeval| {
            // (time_t and suseconds_t are not i64 everywhere.)
            #[allow(clippy::unnecessary_cast)]
            let millis = tv.tv_sec as i64 * 1000 + tv.tv_usec as i64 / 1000;
            format!(
                "{}m{}.{:03}s",
                millis / 60_000,
                millis / 1000 % 60,
                millis % 1000
            )
        };
        format!("{} {}", time(usage.ru_utime), time(usage.ru_stime))
    };
    outln!("{}", usage(libc::RUSAGE_SELF));
    outln!("{}", usage(libc::RUSAGE_CHILDREN));
    0
}

/// umask [-p] [-S] [mode]: set the file mode creation mask (octal, or symbolic as chmod's), or
/// write it: in octal, symbolically with -S (`u=rwx,g=rx,o=rx`), or as a command with -p
/// (bash).
pub(super) fn umask(args: Vec<OsString>) -> i32 {
    let mut args: Vec<String> = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    let (mut symbolic, mut command) = (false, false);
    while let Some(arg) = args.first() {
        match arg.as_str() {
            "--" => {
                args.remove(0);
                break;
            }
            "-S" => symbolic = true,
            "-p" => command = true,
            "-Sp" | "-pS" => (symbolic, command) = (true, true),
            arg if arg.starts_with('-') && arg.len() > 1 => {
                builtin_error("umask", format!("{arg}: invalid option"));
                errln!("umask: usage: umask [-p] [-S] [mode]");
                return 2;
            }
            _ => break,
        }
        args.remove(0);
    }
    let current = Sys::get_and_clear_umask();
    let _ = Sys::set_umask(current);
    match args.as_slice() {
        [] => {
            let text = if symbolic {
                Sys::umask_symbolic(current)
            } else {
                format!("{current:04o}")
            };
            if command {
                let option = if symbolic { "-S " } else { "" };
                outln!("umask {option}{text}");
            } else {
                outln!("{text}");
            }
            0
        }
        [mode] => match Sys::merge_and_set_umask(current, mode) {
            Ok(_) => 0,
            Err(err) => {
                builtin_error("umask", crate::error_reason(&err));
                1
            }
        },
        _ => {
            builtin_error("umask", "too many arguments");
            2
        }
    }
}
