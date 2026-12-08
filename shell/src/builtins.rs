use crate::jobs::{JobStatus, Jobs, SavedVar};
use crate::platform::{Platform, RLIM_INFINITY, RLimit, RLimitVals, Sys};
use std::env;
use std::ffi::{OsStr, OsString};
use std::fmt::Display;
use std::io;
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::MetadataExt;
use std::path::{Component, Path, PathBuf};

/// Print an error from a builtin the way bash does: "slosh: cd: /x: No such file or directory".
fn builtin_error(builtin: &str, msg: impl Display) {
    errln!("{}: {builtin}: {msg}", crate::shell_name());
}

/// True if name is a valid sh variable name: a letter or underscore followed by letters, digits
/// and underscores.
pub fn is_var_name(name: &str) -> bool {
    let mut chars = name.chars();
    matches!(chars.next(), Some(c) if c == '_' || c.is_ascii_alphabetic())
        && chars.all(|c| c == '_' || c.is_ascii_alphanumeric())
}

/// Quote text so sh reads it back unchanged: it's -> 'it'\''s'.
pub fn sh_quote(text: &str) -> String {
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
    Sys::set_rlimit(*rlimit, vals)
        .map_err(|err| format!("{desc}: cannot modify limit: {}", crate::error_reason(&err)))
}

/// ulimit [-SHa] [-bcdefiklmnqrstuvxPRT] [limit], as in bash.
///
/// With no resource option it works on -f (file size).  Showing a limit shows the soft limit
/// unless -H is given.
fn ulimit(args: Vec<OsString>) -> i32 {
    const USAGE: &str = "ulimit: usage: ulimit [-SHabcdefiklmnqrstuvxPRT] [limit]";
    let mut hard = false;
    let mut soft = false;
    let mut all = false;
    let mut resources: Vec<char> = Vec::new();
    let mut value: Option<String> = None;
    for arg in args {
        let arg = arg.to_string_lossy().to_string();
        match arg.strip_prefix('-') {
            Some(opts) if !opts.is_empty() && value.is_none() => {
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

/// The current directory as the user sees it: $PWD if it names the current directory (it keeps
/// the symbolic links the user went through), otherwise the physical directory.  Use it to set
/// $PWD when the shell starts, as sh does.
pub fn logical_pwd() -> Option<PathBuf> {
    if let Some(pwd) = env::var_os("PWD").map(PathBuf::from)
        && pwd.is_absolute()
        && let (Ok(pwd_meta), Ok(dot_meta)) = (std::fs::metadata(&pwd), std::fs::metadata("."))
        && pwd_meta.dev() == dot_meta.dev()
        && pwd_meta.ino() == dot_meta.ino()
    {
        return Some(pwd);
    }
    env::current_dir().ok()
}

/// Remove `.` and `..` from an absolute path as text (`..` removes the name before it), the way
/// sh's `cd -L` does.
fn normalize_logical(path: &Path) -> PathBuf {
    let mut new_path = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                new_path.pop();
            }
            _ => new_path.push(component),
        }
    }
    new_path
}

/// cd [-L|-P] [dir], as in bash.
///
/// With no dir, go to $HOME.  `cd -` goes to $OLDPWD and prints it.  -L (the default) keeps
/// symbolic links in $PWD, so `cd ..` goes back up the path that was used to get here; -P uses
/// the physical directory.  `...` is a slosh extension for `../..` (each extra dot goes up one
/// more directory).
pub fn cd(args: Vec<OsString>) -> i32 {
    let mut physical = false;
    let mut options_done = false;
    let mut dir: Option<OsString> = None;
    for arg in args {
        if !options_done && dir.is_none() {
            match arg.to_str() {
                Some("-L") => {
                    physical = false;
                    continue;
                }
                Some("-P") => {
                    physical = true;
                    continue;
                }
                Some("--") => {
                    options_done = true;
                    continue;
                }
                _ => {}
            }
        }
        if dir.is_some() {
            builtin_error("cd", "too many arguments");
            return 1;
        }
        dir = Some(arg);
    }
    let print_dir = dir.as_deref() == Some(OsStr::new("-"));
    let target: PathBuf = match dir {
        None => match env::var_os("HOME") {
            Some(home) if !home.is_empty() => home.into(),
            _ => {
                builtin_error("cd", "HOME not set");
                return 1;
            }
        },
        Some(dir) if dir == "-" => match env::var_os("OLDPWD") {
            Some(old) if !old.is_empty() => old.into(),
            _ => {
                builtin_error("cd", "OLDPWD not set");
                return 1;
            }
        },
        // bash treats cd "" as staying in the current directory.
        Some(dir) if dir.is_empty() => ".".into(),
        Some(dir) => cd_expand_all_dots(dir.into()),
    };
    let old_pwd = logical_pwd();
    let mut new_pwd = None;
    let mut result = Err(io::Error::from(io::ErrorKind::NotFound));
    if !physical {
        let full = match &old_pwd {
            Some(pwd) => pwd.join(&target),
            None => target.clone(),
        };
        if full.is_absolute() {
            let logical = normalize_logical(&full);
            result = env::set_current_dir(&logical);
            if result.is_ok() {
                new_pwd = Some(logical);
            }
        }
    }
    if result.is_err() {
        // -P, or the logical path does not work (bash then tries the path as given).
        let first_err = result.err();
        result = env::set_current_dir(&target).map_err(|err| first_err.unwrap_or(err));
    }
    if let Err(err) = result {
        builtin_error(
            "cd",
            format!("{}: {}", target.display(), crate::error_reason(&err)),
        );
        return 1;
    }
    let new_pwd = new_pwd.or_else(|| env::current_dir().ok());
    unsafe {
        if let Some(old_pwd) = old_pwd {
            env::set_var("OLDPWD", old_pwd);
        }
        if let Some(new_pwd) = &new_pwd {
            env::set_var("PWD", new_pwd);
        }
    }
    if print_dir && let Some(new_pwd) = new_pwd {
        outln!("{}", new_pwd.display());
    }
    0
}

/// If path start with HOME then replace with ~.
pub fn compress_tilde(path: &str) -> Option<String> {
    if let Ok(mut home) = env::var("HOME") {
        if home.ends_with('/') {
            home.pop();
        }
        if path.starts_with(&home) {
            Some(path.replace(&home, "~"))
        } else {
            None
        }
    } else {
        None
    }
}

fn cd_expand_all_dots(cd: PathBuf) -> PathBuf {
    let mut all_dots = false;
    let cd_ref = cd.to_string_lossy();
    if cd_ref.len() > 2 {
        all_dots = true;
        for ch in cd_ref.chars() {
            if ch != '.' {
                all_dots = false;
                break;
            }
        }
    }
    if all_dots {
        let mut new_cd = OsString::new();
        let paths_up = cd_ref.len() - 2;
        new_cd.push("../");
        for _i in 0..paths_up {
            new_cd.push("../");
        }
        new_cd.into()
    } else {
        cd
    }
}

/// Print the exported variables so sh can read them back: export NAME='value'.
fn print_exports() {
    let mut vars: Vec<(String, String)> = env::vars_os()
        .map(|(name, val)| {
            (
                name.to_string_lossy().to_string(),
                val.to_string_lossy().to_string(),
            )
        })
        .filter(|(name, _)| is_var_name(name))
        .collect();
    vars.sort();
    for (name, val) in vars {
        outln!("export {name}={}", sh_quote(&val));
    }
}

/// export [-p] [NAME[=value]...], as in sh.
///
/// NAME=value sets and exports NAME.  NAME alone exports an existing shell variable.  With no
/// names (or -p) print the exported variables.
fn export(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    let mut names = 0;
    let mut options = true;
    for arg in args {
        if options && arg == "--" {
            options = false;
            continue;
        }
        if options && arg.as_bytes().starts_with(b"-") {
            if arg != "-p" {
                builtin_error(
                    "export",
                    format!("{}: invalid option", arg.to_string_lossy()),
                );
                errln!("export: usage: export [-p] [name[=value] ...]");
                return 2;
            }
            continue;
        }
        options = false;
        names += 1;
        let (name, value) = match split_assignment(&arg) {
            Some((name, value)) => (name, Some(value.to_os_string())),
            None => (arg.as_os_str(), None),
        };
        if !name.to_str().is_some_and(is_var_name) {
            builtin_error(
                "export",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
            continue;
        }
        // Once exported it lives in the environment, not with the shell variables.
        let local = jobs.remove_local_var(name);
        if let Some(value) = value.or(local) {
            if value.as_bytes().contains(&0) {
                builtin_error("export", "a value can not contain a NUL byte");
                status = 1;
                continue;
            }
            unsafe { env::set_var(name, value) }
        }
    }
    if names == 0 {
        print_exports();
    }
    status
}

/// unset [-v|-f] NAME..., as in sh.  -f (functions) is accepted, but there are no functions yet.
fn unset(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    let mut functions = false;
    let mut options_done = false;
    for arg in args {
        if !options_done {
            match arg.to_str() {
                Some("-v") => {
                    functions = false;
                    continue;
                }
                Some("-f") => {
                    functions = true;
                    continue;
                }
                Some("--") => {
                    options_done = true;
                    continue;
                }
                Some(opt) if opt.starts_with('-') => {
                    builtin_error("unset", format!("{opt}: invalid option"));
                    errln!("unset: usage: unset [-f] [-v] [name ...]");
                    return 2;
                }
                _ => options_done = true,
            }
        }
        if functions {
            jobs.remove_function(&arg.to_string_lossy());
        } else if !arg.to_str().is_some_and(is_var_name) {
            builtin_error(
                "unset",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
        } else if jobs.get_env_or_local_var(&arg).is_some() {
            jobs.remove_local_var(&arg);
            unsafe {
                env::remove_var(&arg);
            }
        } else {
            // As bash: with no variable of that name, a function goes.
            jobs.remove_function(&arg.to_string_lossy());
        }
    }
    status
}

fn umask(mask_str: Option<OsString>) -> i32 {
    let umask = Sys::get_and_clear_umask();
    if let Some(arg) = mask_str {
        match Sys::merge_and_set_umask(umask, &arg.to_string_lossy()) {
            Ok(_umask) => 0,
            Err(e) => {
                errln!("umask: {e}");
                // Set the umask back.
                if let Err(e) = Sys::set_umask(umask) {
                    errln!("umask: {e}");
                }
                1
            }
        }
    } else {
        // put umask back, no change
        if let Err(e) = Sys::set_umask(umask) {
            errln!("umask: {e}");
            1
        } else {
            match Sys::to_octal_string(umask) {
                Ok(ostr) => {
                    outln!("{ostr}");
                    0
                }
                Err(e) => {
                    errln!("umask: {e}");
                    1
                }
            }
        }
    }
}

/// A variable's value now (shell and environment), to restore later (see restore_var).
pub(crate) fn save_var(jobs: &Jobs, name: &str) -> SavedVar {
    SavedVar {
        name: name.into(),
        local: jobs
            .get_local_var(OsStr::new(name))
            .map(OsStr::to_os_string),
        env: env::var_os(name),
    }
}

/// Put a variable back as save_var found it.
pub(crate) fn restore_var(jobs: &mut Jobs, saved: SavedVar) {
    match saved.local {
        Some(value) => jobs.set_local_var(saved.name.clone(), value),
        None => {
            jobs.remove_local_var(&saved.name);
        }
    }
    match saved.env {
        Some(value) => unsafe { env::set_var(&saved.name, value) },
        None => unsafe { env::remove_var(&saved.name) },
    }
}

/// return [n]: leave the function (or `.` file) running, with status n (the last command's
/// status without n).
fn return_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if jobs.function_depth() == 0 && jobs.sourcing() == 0 {
        builtin_error(
            "return",
            "can only `return' from a function or sourced script",
        );
        return 1;
    }
    let status = match args.as_slice() {
        [] => jobs.last_status(),
        [arg] => match arg.to_string_lossy().parse::<i64>() {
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
            builtin_error("return", "too many arguments");
            return 1;
        }
    };
    jobs.set_jump(Some(crate::jobs::Jump::Return(status)));
    status
}

/// local name[=value]...: make variables local to the function running (bash's and dash's
/// `local`): their old values come back when it returns.  Without a value the variable is
/// unset in the function, as in bash.
fn local(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if jobs.function_depth() == 0 {
        builtin_error("local", "can only be used in a function");
        return 1;
    }
    let mut status = 0;
    for arg in args {
        let arg = arg.to_string_lossy();
        let (name, value) = match arg.split_once('=') {
            Some((name, value)) => (name, Some(value)),
            None => (&*arg, None),
        };
        if !is_var_name(name) {
            builtin_error("local", format!("`{arg}': not a valid identifier"));
            status = 1;
            continue;
        }
        let saved = save_var(jobs, name);
        jobs.save_local(saved);
        match value {
            Some(value) => {
                set_var(jobs, name.into(), value.into());
            }
            None => {
                jobs.remove_local_var(OsStr::new(name));
                unsafe { env::remove_var(name) };
            }
        }
    }
    status
}

/// Set a shell variable (NAME=value).  If NAME is already exported, the exported value changes.
pub(crate) fn set_var(jobs: &mut Jobs, key: OsString, val: OsString) -> i32 {
    if val.as_bytes().contains(&0) {
        errln!(
            "{}: {}: a value can not contain a NUL byte",
            crate::shell_name(),
            key.to_string_lossy()
        );
        return 1;
    }
    if env::var_os(&key).is_some() {
        unsafe {
            env::set_var(key, val);
        }
    } else {
        jobs.set_local_var(key, val);
    }
    0
}

/// alias [NAME[=value]...], as in sh.
///
/// NAME=value defines an alias (the value is everything after the first '=').  NAME alone
/// prints the alias.  With no arguments (or -p) print every alias.
fn alias(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    let mut names = 0;
    for arg in args {
        let arg = arg.to_string_lossy().to_string();
        if names == 0 && arg == "-p" {
            continue;
        }
        names += 1;
        match arg.split_once('=') {
            Some(("", _)) => {
                builtin_error("alias", format!("`{arg}': invalid alias name"));
                status = 1;
            }
            Some((name, value)) => {
                jobs.add_alias(name.to_string(), value.to_string());
            }
            None => {
                if !jobs.print_alias(&arg) {
                    builtin_error("alias", format!("{arg}: not found"));
                    status = 1;
                }
            }
        }
    }
    if names == 0 {
        jobs.print_all_alias();
    }
    status
}

/// unalias [-a] NAME..., as in sh.
fn unalias(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    for arg in args {
        let arg = arg.to_string_lossy();
        if arg == "-a" {
            jobs.clear_aliases();
        } else if jobs.remove_alias(&arg).is_none() {
            builtin_error("unalias", format!("{arg}: not found"));
            status = 1;
        }
    }
    status
}

/// Turn the arguments into strings (job specs and options are always text).
fn lossy_args(args: Vec<OsString>) -> Vec<String> {
    args.iter()
        .map(|arg| arg.to_string_lossy().to_string())
        .collect()
}

/// fg [job], as in bash: continue the job (the current one by default) in the foreground and
/// wait for it.  Returns its exit status.
fn fg(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if !jobs.interactive() {
        builtin_error("fg", "no job control");
        return 1;
    }
    let args = lossy_args(args);
    let spec = match args.as_slice() {
        [] => "%+",
        [spec] => spec.as_str(),
        _ => {
            builtin_error("fg", "too many arguments");
            return 2;
        }
    };
    jobs.update_jobs();
    let id = match jobs.find_job(spec) {
        Ok(id) => id,
        Err(err) => {
            builtin_error("fg", err);
            return 1;
        }
    };
    let Some(mut job) = jobs.take_job(id) else {
        builtin_error("fg", format!("{spec}: no such job"));
        return 1;
    };
    if job.all_finished() {
        // It ended before it could be brought back.
        return job.exit_status();
    }
    outln!("{}", job.command());
    let term_settings = jobs.term_settings().clone();
    let status = match Sys::foreground_job(&mut job, &term_settings) {
        Ok(status) => {
            if job.killed_by(nix::libc::SIGINT) {
                crate::signals::note_interrupt();
            }
            status
        }
        Err(err) => {
            builtin_error("fg", crate::error_reason(&err));
            jobs.restore_terminal();
            jobs.push_job(job);
            return 1;
        }
    };
    if job.status() == JobStatus::Stopped {
        let id = jobs.push_job(job);
        errln!();
        jobs.report_job(id);
    }
    status
}

/// bg [job...], as in bash: continue stopped jobs (the current one by default) in the
/// background.
fn bg(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if !jobs.interactive() {
        builtin_error("bg", "no job control");
        return 1;
    }
    let mut specs = lossy_args(args);
    if specs.is_empty() {
        specs.push("%+".to_string());
    }
    jobs.update_jobs();
    let mut status = 0;
    for spec in specs {
        let id = match jobs.find_job(&spec) {
            Ok(id) => id,
            Err(err) => {
                builtin_error("bg", err);
                status = 1;
                continue;
            }
        };
        let Some(job) = jobs.get_job_mut(id) else {
            continue;
        };
        if job.status() == JobStatus::Running {
            builtin_error("bg", format!("job {id} already in background"));
            continue;
        }
        if let Err(err) = Sys::background_job(job) {
            builtin_error("bg", crate::error_reason(&err));
            status = 1;
            continue;
        }
        let command = job.command();
        outln!("[{id}]+ {command} &");
    }
    status
}

/// jobs [-lp] [job...], as in bash: list the jobs.
fn jobs_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut long = false;
    let mut pids_only = false;
    let mut specs = Vec::new();
    for arg in lossy_args(args) {
        match arg.strip_prefix('-') {
            Some(opts) if !opts.is_empty() && specs.is_empty() => {
                for opt in opts.chars() {
                    match opt {
                        'l' => long = true,
                        'p' => pids_only = true,
                        _ => {
                            builtin_error("jobs", format!("-{opt}: invalid option"));
                            errln!("jobs: usage: jobs [-lp] [jobspec ...]");
                            return 2;
                        }
                    }
                }
            }
            _ => specs.push(arg),
        }
    }
    jobs.update_jobs();
    let mut status = 0;
    let ids = if specs.is_empty() {
        jobs.job_ids()
    } else {
        let mut ids = Vec::new();
        for spec in specs {
            match jobs.find_job(&spec) {
                Ok(id) => ids.push(id),
                Err(err) => {
                    builtin_error("jobs", err);
                    status = 1;
                }
            }
        }
        ids
    };
    jobs.print_jobs(&ids, long, pids_only);
    status
}

/// wait [pid|job...], as in sh: wait for the given jobs (every job by default).  Returns the
/// status of the last one waited for (0 with no arguments), 127 for an unknown pid or job, or
/// 130 if interrupted.
fn wait(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    jobs.update_jobs();
    let args = lossy_args(args);
    let mut status = 0;
    let mut targets = Vec::new();
    if args.is_empty() {
        targets = jobs.job_ids();
    }
    for arg in &args {
        let target = if arg.starts_with('%') {
            jobs.find_job(arg)
        } else {
            match arg.parse::<i32>() {
                Ok(pid) => jobs
                    .job_for_pid(Sys::pid_from_raw(pid))
                    .ok_or_else(|| format!("pid {pid} is not a child of this shell")),
                Err(_) => Err(format!("`{arg}': not a pid or valid job spec")),
            }
        };
        match target {
            Ok(id) => targets.push(id),
            Err(err) => {
                builtin_error("wait", err);
                status = 127;
            }
        }
    }
    for id in targets {
        let Some(mut job) = jobs.take_job(id) else {
            continue;
        };
        if job.all_finished() {
            status = job.exit_status();
            continue;
        }
        match Sys::wait_job_interruptible(&mut job) {
            Some(job_status) => {
                status = job_status;
                if job.status() == JobStatus::Stopped {
                    jobs.push_job(job);
                }
            }
            None => {
                // Interrupted (SIGINT); the job keeps running, and the shell stops what it
                // is running (a loop, the rest of the line).
                crate::signals::note_interrupt();
                jobs.push_job(job);
                return 130;
            }
        }
    }
    if args.is_empty() { 0 } else { status }
}

/// Print the signal names for `kill -l`, as bash does (` 1) SIGHUP` in columns).
fn print_signal_names() {
    let names = Sys::signal_names();
    for row in names.chunks(5) {
        let line: Vec<String> = row
            .iter()
            .map(|(num, name)| format!("{num:>2}) SIG{name:<10}"))
            .collect();
        outln!("{}", line.join("\t").trim_end());
    }
}

/// kill [-s SIG | -n NUM | -SIG] pid|job...  or  kill -l [status], as in bash.  A job is
/// signalled as a whole (its process group); a stopped job is also continued so it gets the
/// signal.
fn kill(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    const USAGE: &str = "kill: usage: kill [-s sigspec | -n signum | -sigspec] pid | jobspec ... or kill -l [sigspec]";
    let args = lossy_args(args);
    let mut signal = Sys::signal_number("TERM").unwrap_or(15);
    let mut rest = args.as_slice();
    match rest {
        [] => {
            errln!("{USAGE}");
            return 2;
        }
        [opt, more @ ..] if opt == "-l" || opt == "-L" => {
            if more.is_empty() {
                print_signal_names();
                return 0;
            }
            let mut status = 0;
            for spec in more {
                // A number is a signal number or an exit status (128 + signal).
                let num = spec
                    .parse::<i32>()
                    .map(|n| if n > 128 { n - 128 } else { n });
                match num {
                    Ok(num) => match Sys::signal_names().iter().find(|(n, _)| *n == num) {
                        Some((_, name)) => outln!("{name}"),
                        None => {
                            builtin_error("kill", format!("{spec}: invalid signal specification"));
                            status = 1;
                        }
                    },
                    Err(_) => match Sys::signal_number(spec) {
                        Some(num) => outln!("{num}"),
                        None => {
                            builtin_error("kill", format!("{spec}: invalid signal specification"));
                            status = 1;
                        }
                    },
                }
            }
            return status;
        }
        [opt, sig, more @ ..] if opt == "-s" || opt == "-n" => {
            match Sys::signal_number(sig) {
                Some(num) => signal = num,
                None => {
                    builtin_error("kill", format!("{sig}: invalid signal specification"));
                    return 1;
                }
            }
            rest = more;
        }
        [opt, more @ ..] if opt == "--" => rest = more,
        // -9 and -KILL are signals (a negative pid, a process group, needs -- first).
        [opt, more @ ..] if opt.len() > 1 && opt.starts_with('-') => {
            match Sys::signal_number(&opt[1..]) {
                Some(num) => signal = num,
                None => {
                    builtin_error(
                        "kill",
                        format!("{}: invalid signal specification", &opt[1..]),
                    );
                    return 1;
                }
            }
            rest = more;
        }
        _ => {}
    }
    if let [opt, more @ ..] = rest
        && opt == "--"
    {
        rest = more;
    }
    if rest.is_empty() {
        errln!("{USAGE}");
        return 2;
    }
    let cont = Sys::signal_number("CONT").unwrap_or(0);
    let mut status = 0;
    for target in rest {
        let result = if target.starts_with('%') {
            jobs.update_jobs();
            match jobs.find_job(target) {
                Ok(id) => match jobs.get_job_mut(id) {
                    Some(job) => {
                        let stopped = job.status() == JobStatus::Stopped;
                        let pids: Vec<i32> = if job.interactive() {
                            vec![-i32::from(job.pgid())]
                        } else {
                            job.pids()
                                .iter()
                                .filter(|proc| !proc.finished())
                                .map(|proc| i32::from(proc.pid()))
                                .collect()
                        };
                        let mut result = Ok(());
                        for pid in pids {
                            result = result.and(Sys::send_signal(pid, signal));
                            if stopped && signal != cont {
                                let _ = Sys::send_signal(pid, cont);
                            }
                        }
                        result.map_err(|err| format!("{target}: {}", crate::error_reason(&err)))
                    }
                    None => Err(format!("{target}: no such job")),
                },
                Err(err) => Err(err),
            }
        } else {
            match target.parse::<i32>() {
                Ok(pid) => Sys::send_signal(pid, signal)
                    .map_err(|err| format!("({pid}) - {}", crate::error_reason(&err))),
                Err(_) => Err(format!("{target}: arguments must be process or job IDs")),
            }
        };
        if let Err(err) = result {
            builtin_error("kill", err);
            status = 1;
        }
    }
    status
}

/// Run argv as a built-in if argv\[0\] is one (see BUILTIN_NAMES), returning its exit status.
pub fn run_builtin(argv: &[OsString], jobs: &mut Jobs) -> Option<i32> {
    let (name, args) = argv.split_first()?;
    let mut args = args.iter().cloned();
    // TODO #247 how can we document builtins?
    let status = match &*name.to_string_lossy() {
        ":" | "true" => 0,
        "false" => 1,
        "exit" => exit(args.collect(), jobs),
        "break" | "continue" => loop_jump(&name.to_string_lossy(), args.collect(), jobs),
        "return" => return_builtin(args.collect(), jobs),
        "local" => local(args.collect(), jobs),
        "cd" => cd(args.collect()),
        "fg" => fg(args.collect(), jobs),
        "bg" => bg(args.collect(), jobs),
        "jobs" => jobs_builtin(args.collect(), jobs),
        "wait" => wait(args.collect(), jobs),
        "kill" => kill(args.collect(), jobs),
        "export" => export(args.collect(), jobs),
        "umask" => match (args.next(), args.next()) {
            (arg, None) => umask(arg),
            _ => {
                errln!("umask: takes one optional argument");
                1
            }
        },
        "unset" => unset(args.collect(), jobs),
        "alias" => alias(args.collect(), jobs),
        "unalias" => unalias(args.collect(), jobs),
        "ulimit" => ulimit(args.collect()),
        _ => return None,
    };
    Some(status)
}

/// break [n] and continue [n]: leave n loops (default 1, at most the loops running), or for
/// continue start the next pass of the nth.  Outside a loop they do nothing, as in sh.
fn loop_jump(name: &str, args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let count = match args.as_slice() {
        [] => 1,
        [arg] => match arg.to_string_lossy().parse::<i64>() {
            Ok(n) if n <= 0 => {
                // As bash: an error, and it leaves every loop.
                builtin_error(name, format!("{n}: loop count out of range"));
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
                return 1;
            }
        },
        _ => {
            builtin_error(name, "too many arguments");
            return 1;
        }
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
fn exit(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let status = match args.as_slice() {
        [] => jobs.last_status(),
        [arg] => match arg.to_string_lossy().parse::<i64>() {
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
            builtin_error("exit", "too many arguments");
            return 1;
        }
    };
    let _ = std::io::Write::flush(&mut std::io::stdout());
    std::process::exit(status);
}

/// The names of the shell's built-in commands (the ones run_builtin runs).
pub const BUILTIN_NAMES: &[&str] = &[
    ":", "alias", "bg", "break", "cd", "continue", "exit", "export", "false", "fg", "jobs", "kill",
    "local", "return", "true", "ulimit", "umask", "unalias", "unset", "wait",
];

/// POSIX's special built-ins (2.14), which a function can't replace.
pub const POSIX_SPECIAL_BUILTINS: &[&str] = &[
    "break", ":", "continue", ".", "eval", "exec", "exit", "export", "readonly", "return", "set",
    "shift", "times", "trap", "unset",
];

/// True if name would run something as a command: a built-in, a path to an executable file,
/// or an executable file in a $PATH directory.  (Aliases are not checked.)
pub fn is_command(name: &str) -> bool {
    use std::os::unix::fs::PermissionsExt;
    let executable = |path: &std::path::Path| {
        path.metadata()
            .is_ok_and(|meta| meta.is_file() && meta.permissions().mode() & 0o111 != 0)
    };
    if name.is_empty() {
        false
    } else if BUILTIN_NAMES.contains(&name) {
        true
    } else if name.contains('/') {
        executable(std::path::Path::new(name))
    } else {
        env::var_os("PATH")
            .is_some_and(|paths| env::split_paths(&paths).any(|dir| executable(&dir.join(name))))
    }
}

/// Takes a PathBuf, if it contains ~ then replaces it with HOME and returns the new PathBuf, else
/// returns path.  If path is not utf-8 then it will not expand ~.
pub fn expand_tilde(path: PathBuf) -> PathBuf {
    if let Some(path_str) = path.to_str() {
        if path_str.contains('~') {
            let home: PathBuf = match env::var_os("HOME") {
                Some(val) => val.into(),
                None => "/".into(),
            };
            let mut new_path = OsString::new();
            let mut last_ch = ' ';
            let mut buf = [0_u8; 4];
            let mut quoted = false;
            for ch in path_str.chars() {
                if ch == '\'' && last_ch != '\\' {
                    quoted = !quoted;
                }
                if ch == '~' && !quoted && (last_ch == ' ' || last_ch == ':' || last_ch == '=') {
                    // Strip the trailing / if it exists.
                    new_path.push(home.components().as_path().as_os_str());
                } else {
                    new_path.push(ch.encode_utf8(&mut buf));
                }
                last_ch = ch;
            }
            new_path.into()
        } else {
            path
        }
    } else {
        path
    }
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
    fn logical_paths() {
        assert_eq!(
            normalize_logical(Path::new("/a/b/../c/./d/..")),
            PathBuf::from("/a/c")
        );
        assert_eq!(normalize_logical(Path::new("/../..")), PathBuf::from("/"));
    }
}
