use crate::jobs::{JobStatus, Jobs, SavedVar};
use crate::platform::{Platform, RLIM_INFINITY, RLimit, RLimitVals, Sys};
use crate::posix::ast::Command;
use nix::libc;
use std::env;
use std::ffi::{OsStr, OsString};
use std::fmt::Display;
use std::io;
use std::os::unix::ffi::{OsStrExt, OsStringExt};
use std::os::unix::fs::MetadataExt;
use std::path::{Component, Path, PathBuf};
use std::rc::Rc;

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

/// set an option.  -n is ignored by an interactive shell (as bash): it would stop its
/// subshells and $(...), which aren't interactive, from running anything.
fn set_option(jobs: &mut Jobs, opt: crate::options::Opt, on: bool) {
    if opt != crate::options::Opt::Noexec || !jobs.interactive() {
        jobs.set_option(opt, on);
    }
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
fn ulimit(args: Vec<OsString>) -> i32 {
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

/// The current directory as the user sees it: $PWD if it names the current directory (it keeps
/// the symbolic links the user went through), otherwise the physical directory.  Use it to set
/// $PWD when the shell starts, as sh does.
pub(crate) fn logical_pwd() -> Option<PathBuf> {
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

/// Make an absolute path canonical as `cd -L` does (POSIX cd, step 8): drop `.` and empty
/// components, and let `..` remove the name before it, which must be a directory (`file/..`
/// is an error, as is a missing name).  A path that starts with exactly two slashes keeps them.
fn canonical_logical(path: &Path) -> Result<PathBuf, io::Error> {
    let text = path.as_os_str().as_bytes();
    let double = text.starts_with(b"//") && !text.starts_with(b"///");
    let mut names: Vec<&OsStr> = Vec::new();
    for component in path.components() {
        match component {
            Component::RootDir | Component::CurDir | Component::Prefix(_) => {}
            Component::ParentDir => {
                if !names.is_empty() {
                    let dir: PathBuf = std::iter::once(OsStr::new("/"))
                        .chain(names.iter().copied())
                        .collect();
                    if !std::fs::metadata(&dir)?.is_dir() {
                        return Err(io::Error::from_raw_os_error(libc::ENOTDIR));
                    }
                }
                names.pop();
            }
            Component::Normal(name) => names.push(name),
        }
    }
    let mut canonical = PathBuf::from(if double { "//" } else { "/" });
    canonical.extend(names);
    Ok(canonical)
}

/// cd [-L|-P [-e]] [dir], as POSIX says (and bash --posix does).
///
/// With no dir, go to $HOME.  `cd -` goes to $OLDPWD and prints it.  A relative dir that
/// doesn't start with `.` or `..` is looked for in each directory of $CDPATH first (the new
/// directory is printed if it was found through one that isn't empty).  -L (the default) keeps
/// symbolic links in $PWD, so `cd ..` goes back up the path that was used to get here; -P uses
/// the physical directory.  -e (with -P): exit 1 if the directory changed but $PWD can't be
/// set, and more than 1 for an error.  `...` is a slosh extension for `../..` (each extra dot
/// goes up one more directory).  (The built-in: see cd_in.)
///
/// This is Lisp's `(cd dir)`: dir is always the directory (no options; `-foo` is a directory,
/// `-` is $OLDPWD), $CDPATH is not used, and `""` stays where it is.
pub fn cd(dir: Option<OsString>) -> i32 {
    match dir {
        Some(dir) if dir.is_empty() => 0,
        dir => cd_in(dir.into_iter().collect(), None, true),
    }
}

/// A variable for cd: the shell's (exported or not), or without a shell the environment's.
fn cd_var(jobs: Option<&Jobs>, name: &str) -> Option<OsString> {
    match jobs {
        Some(jobs) => jobs.get_env_or_local_var(OsStr::new(name)),
        None => env::var_os(name),
    }
    .filter(|value| !value.is_empty())
}

/// cd, checking (in the shell) that PWD and OLDPWD are not readonly.  lisp: args is just the
/// directory, and $CDPATH is not used (see cd).
fn cd_in(args: Vec<OsString>, jobs: Option<&Jobs>, lisp: bool) -> i32 {
    let mut physical = false;
    let mut check_pwd = false;
    let mut operands = Vec::new();
    let mut args = args.into_iter();
    for arg in args.by_ref() {
        let text = arg.to_string_lossy();
        if lisp {
            operands.push(arg);
            break;
        }
        if text == "--" {
            break;
        }
        if text.len() > 1 && text.starts_with('-') {
            for opt in text[1..].chars() {
                match opt {
                    'L' => physical = false,
                    'P' => physical = true,
                    'e' => check_pwd = true,
                    _ => {
                        builtin_error("cd", format!("-{opt}: invalid option"));
                        errln!("cd: usage: cd [-L|[-P [-e]]] [dir]");
                        return 2;
                    }
                }
            }
            continue;
        }
        operands.push(arg);
        break;
    }
    operands.extend(args);
    // With -P -e an error is more than 1 (1 says $PWD couldn't be set).
    let error = if physical && check_pwd { 2 } else { 1 };
    let dir = match operands.as_slice() {
        [] => None,
        [dir] => Some(dir.clone()),
        _ => {
            builtin_error("cd", "too many arguments");
            return error;
        }
    };
    let mut print_dir = false;
    let target: PathBuf = match dir {
        None => match cd_var(jobs, "HOME") {
            Some(home) => home.into(),
            None => {
                builtin_error("cd", "HOME not set");
                return error;
            }
        },
        Some(dir) if dir == "-" => match cd_var(jobs, "OLDPWD") {
            Some(old) => {
                print_dir = true;
                old.into()
            }
            None => {
                builtin_error("cd", "OLDPWD not set");
                return error;
            }
        },
        Some(dir) if dir.is_empty() => {
            builtin_error("cd", "null directory");
            return error;
        }
        Some(dir) => {
            // sl-sh's `cd ...` (up two levels, and so on): for Lisp's cd, and at the prompt
            // when there is no such directory; sh's cd in a script goes to the directory.
            let dir: PathBuf = dir.into();
            let dir = if lisp || (jobs.is_some_and(|jobs| jobs.interactive()) && !dir.exists()) {
                cd_expand_all_dots(dir)
            } else {
                dir
            };
            match cdpath_dir(&dir, jobs).filter(|_| !lisp) {
                Some((found, through_cdpath)) => {
                    print_dir |= through_cdpath;
                    found
                }
                None => dir,
            }
        }
    };
    // Where the shell is: $PWD if it names the current directory (a script can assign it), or
    // if the current directory was removed (getcwd fails): it is still the directory cd
    // leaves (OLDPWD).
    let current = env::current_dir();
    let old_pwd = cd_var(jobs, "PWD")
        .map(PathBuf::from)
        .filter(|pwd| pwd.is_absolute())
        .filter(|pwd| {
            use std::os::unix::fs::MetadataExt;
            match (std::fs::metadata("."), std::fs::metadata(pwd)) {
                (Ok(dot), Ok(named)) => dot.dev() == named.dev() && dot.ino() == named.ino(),
                _ => current.is_err(),
            }
        })
        .or_else(|| current.ok());
    // (A relative dir with no known current directory can only be gone to physically.)
    let (result, new_pwd) = if physical || (old_pwd.is_none() && target.is_relative()) {
        (env::set_current_dir(&target), None)
    } else {
        let full = match &old_pwd {
            Some(pwd) => pwd.join(&target),
            None => target.clone(),
        };
        match canonical_logical(&full) {
            Ok(logical) => (env::set_current_dir(&logical), Some(logical)),
            Err(err) => (Err(err), None),
        }
    };
    if let Err(err) = result {
        builtin_error(
            "cd",
            format!("{}: {}", target.display(), crate::error_reason(&err)),
        );
        return error;
    }
    let new_pwd = new_pwd.or_else(|| env::current_dir().ok());
    let mut status = 0;
    if new_pwd.is_none() && check_pwd {
        status = 1;
    }
    for (name, value) in [("OLDPWD", old_pwd), ("PWD", new_pwd.clone())] {
        if let Some(value) = value {
            if jobs.is_none_or(|jobs| writable(jobs, OsStr::new(name))) {
                unsafe { env::set_var(name, value) };
            } else {
                status = 1;
            }
        }
    }
    if print_dir && let Some(new_pwd) = new_pwd {
        outln!("{}", new_pwd.display());
    }
    status
}

/// The directory a relative dir names through $CDPATH (POSIX cd, step 5): the first
/// `entry/dir` that is a directory, and whether entry was not empty (an empty entry is the
/// current directory).  None for a dir that starts with /, `.` or `..`, or that no entry has.
fn cdpath_dir(dir: &Path, jobs: Option<&Jobs>) -> Option<(PathBuf, bool)> {
    if dir.is_absolute()
        || matches!(
            dir.components().next(),
            Some(Component::CurDir | Component::ParentDir)
        )
    {
        return None;
    }
    let cdpath = cd_var(jobs, "CDPATH")?;
    for entry in cdpath.as_bytes().split(|&b| b == b':') {
        let entry = OsStr::from_bytes(entry);
        let candidate = if entry.is_empty() {
            Path::new(".").join(dir)
        } else {
            Path::new(entry).join(dir)
        };
        if candidate.is_dir() {
            return Some((candidate, !entry.is_empty()));
        }
    }
    None
}

/// hash [-r] [name ...]: remember where each name's program is on $PATH (an error if it isn't
/// there; a built-in or function is skipped), forget them all (-r), or write the remembered
/// paths.
fn hash(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut args: Vec<String> = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    while let Some(arg) = args.first() {
        match arg.as_str() {
            "--" => {
                args.remove(0);
                break;
            }
            "-r" => jobs.hashed_mut().clear(),
            arg if arg.starts_with('-') && arg.len() > 1 => {
                builtin_error("hash", format!("{arg}: invalid option"));
                errln!("hash: usage: hash [-r] [name ...]");
                return 2;
            }
            _ => break,
        }
        args.remove(0);
    }
    if args.is_empty() {
        for path in jobs.hashed().values() {
            outln!("{}", path.display());
        }
        return 0;
    }
    let mut status = 0;
    for name in args {
        if name.contains('/') || BUILTIN_NAMES.contains(&&*name) || jobs.function(&name).is_some() {
            continue;
        }
        match find_files(&name, false, jobs).into_iter().next() {
            Some(path) => {
                jobs.hashed_mut().insert(name, path);
            }
            None => {
                builtin_error("hash", format!("{name}: not found"));
                status = 1;
            }
        }
    }
    status
}

/// times: write the user and system CPU time of the shell, then of its children (that were
/// waited for), as `0m0.012s 0m0.004s`.
fn times() -> i32 {
    let usage = |who| {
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

/// pwd [-L|-P]: write the current directory: $PWD if it is right (-L, the default: an absolute
/// path to this directory with no `.` or `..` in it), otherwise (or with -P) the physical path.
pub(crate) fn pwd(args: Vec<OsString>, jobs: &Jobs) -> i32 {
    let mut physical = false;
    for arg in &args {
        match arg.to_str() {
            Some("--") => break,
            Some(opt) if opt.len() > 1 && opt.starts_with('-') => {
                for ch in opt[1..].chars() {
                    match ch {
                        'L' => physical = false,
                        'P' => physical = true,
                        _ => {
                            builtin_error("pwd", format!("-{ch}: invalid option"));
                            errln!("pwd: usage: pwd [-LP]");
                            return 2;
                        }
                    }
                }
            }
            _ => {
                builtin_error("pwd", "too many arguments");
                return 1;
            }
        }
    }
    if !physical
        && let Some(pwd) = jobs
            .get_env_or_local_var(OsStr::new("PWD"))
            .map(PathBuf::from)
        && pwd.is_absolute()
        && !pwd
            .as_os_str()
            .as_bytes()
            .split(|&b| b == b'/')
            .any(|name| name == b"." || name == b"..")
        && let (Ok(pwd_meta), Ok(dot_meta)) = (std::fs::metadata(&pwd), std::fs::metadata("."))
        && pwd_meta.dev() == dot_meta.dev()
        && pwd_meta.ino() == dot_meta.ino()
    {
        outln!("{}", pwd.display());
        return 0;
    }
    match env::current_dir() {
        Ok(dir) => {
            outln!("{}", dir.display());
            0
        }
        Err(err) => {
            builtin_error("pwd", crate::error_reason(&err));
            1
        }
    }
}

/// If path is HOME or starts with HOME/, replace that with ~ (None otherwise, or with HOME unset,
/// empty or /).
pub fn compress_tilde(path: &str) -> Option<String> {
    let home = env::var("HOME").ok()?;
    let home = home.trim_end_matches('/');
    if home.is_empty() {
        return None;
    }
    let rest = path.strip_prefix(home)?;
    (rest.is_empty() || rest.starts_with('/')).then(|| format!("~{rest}"))
}

/// `...` is `../..`, `....` is `../../..` and so on (sl-sh's cd).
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
fn print_exports(jobs: &Jobs) {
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
    // Exported with no value yet.
    let mut names: Vec<_> = jobs
        .export_when_set_names()
        .filter(|name| env::var_os(name).is_none())
        .map(|name| name.to_string_lossy().into_owned())
        .collect();
    names.sort();
    for name in names {
        outln!("export {name}");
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
        if value.is_some() && !writable(jobs, name) {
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
            var_changed(jobs, name);
            unsafe { env::set_var(name, value) }
        } else if env::var_os(name).is_none() {
            // Not set: exported when it is.
            jobs.set_export_when_set(name.to_os_string(), true);
        }
    }
    if names == 0 {
        print_exports(jobs);
    }
    status
}

/// unset [-v|-f] NAME..., as in sh: -v variables, -f functions.
fn unset(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut status = 0;
    // None: neither -v nor -f (a variable, else a function, as bash).
    let mut functions = None;
    let mut options_done = false;
    for arg in args {
        if !options_done {
            match arg.to_str() {
                Some("-v") => {
                    functions = Some(false);
                    continue;
                }
                Some("-f") => {
                    functions = Some(true);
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
        let name = arg.to_string_lossy();
        let is_name = is_var_name(&name);
        if functions == Some(true) {
            jobs.remove_function(&name);
        } else if !is_name && functions.is_none() && jobs.function(&name).is_some() {
            // bash: a function named like git-clean.
            jobs.remove_function(&name);
        } else if !is_name {
            builtin_error(
                "unset",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
        } else if jobs.is_readonly(&arg) {
            builtin_error(
                "unset",
                format!("{}: cannot unset: readonly variable", arg.to_string_lossy()),
            );
            status = 1;
        } else if jobs.get_env_or_local_var(&arg).is_some() {
            jobs.remove_local_var(&arg);
            unsafe {
                env::remove_var(&arg);
            }
            var_changed(jobs, &arg);
        } else {
            // As bash: with no variable of that name (not even an unset local), a function goes.
            let declared = jobs.is_local(&arg) || jobs.export_when_set(&arg);
            var_changed(jobs, &arg);
            if functions.is_none() && !declared {
                jobs.remove_function(&name);
            }
        }
    }
    status
}

/// umask [-p] [-S] [mode]: set the file mode creation mask (octal, or symbolic as chmod's), or
/// write it: in octal, symbolically with -S (`u=rwx,g=rx,o=rx`), or as a command with -p
/// (bash).
fn umask(args: Vec<OsString>) -> i32 {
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
                builtin_error("umask", err.to_string());
                1
            }
        },
        _ => {
            builtin_error("umask", "too many arguments");
            2
        }
    }
}

/// False (after saying so) if the variable is readonly.
pub(crate) fn writable(jobs: &Jobs, name: &OsStr) -> bool {
    if jobs.is_readonly(name) {
        note_error();
        errln!(
            "{}: {}: readonly variable",
            crate::msg_prefix(),
            name.to_string_lossy()
        );
        return false;
    }
    true
}

/// readonly [-p] [name[=value]...]: make variables readonly (setting them first with a value).
/// With no names (or -p), print them so they read back.
fn readonly(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut args = args.as_slice();
    let mut print = args.is_empty();
    while let Some(opt) = args.first().map(|arg| arg.to_string_lossy()) {
        match &*opt {
            "-p" => print = true,
            "--" => {
                args = &args[1..];
                break;
            }
            _ if opt.starts_with('-') && opt.len() > 1 => {
                builtin_error("readonly", format!("{opt}: invalid option"));
                errln!("readonly: usage: readonly [-p] [name[=value] ...]");
                return 2;
            }
            _ => break,
        }
        args = &args[1..];
    }
    if print && args.is_empty() {
        for name in jobs.readonly_names() {
            match jobs.get_env_or_local_var(name) {
                Some(value) => outln!(
                    "readonly {}={}",
                    name.to_string_lossy(),
                    sh_quote(&value.to_string_lossy())
                ),
                None => outln!("readonly {}", name.to_string_lossy()),
            }
        }
        return 0;
    }
    let mut status = 0;
    for arg in args {
        let (name, value) = match split_assignment(arg) {
            Some((name, value)) => (name, Some(value.to_os_string())),
            None => (arg.as_os_str(), None),
        };
        if !name.to_str().is_some_and(is_var_name) {
            builtin_error(
                "readonly",
                format!("`{}': not a valid identifier", arg.to_string_lossy()),
            );
            status = 1;
            continue;
        }
        if let Some(value) = value
            && set_var(jobs, name.to_os_string(), value) != 0
        {
            status = 1;
            continue;
        }
        jobs.set_readonly(name.to_os_string(), true);
    }
    status
}

/// read [-r] [-p prompt] [-d delim] [-u fd] [name...]: read a line (to delim, newline without
/// -d) from fd (stdin without -u) and split it on $IFS into the names (REPLY, unsplit, if
/// none), as sh: the last name gets the rest of the line.  Without -r a backslash quotes the
/// next char and a backslash-newline joins lines.  Status 1 at end of input (the names are
/// still set from what was read), 130 if Ctrl-C interrupted it.
fn read(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut raw = false;
    let mut prompt = None;
    let mut delim = b'\n';
    let mut fd = 0;
    let mut args = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .peekable();
    while let Some(opt) = args
        .peek()
        .filter(|arg| arg.starts_with('-') && arg.len() > 1)
    {
        let opt = opt.clone();
        args.next();
        if opt == "--" {
            break;
        }
        let mut chars = opt.chars().skip(1);
        while let Some(ch) = chars.next() {
            match ch {
                'r' => raw = true,
                'p' | 'd' | 'u' => {
                    // The value is the rest of this argument or the next one.
                    let rest: String = chars.by_ref().collect();
                    let Some(value) = (if rest.is_empty() {
                        args.next()
                    } else {
                        Some(rest)
                    }) else {
                        builtin_error("read", format!("-{ch}: option requires an argument"));
                        return 2;
                    };
                    match ch {
                        'p' => prompt = Some(value),
                        'd' => delim = value.bytes().next().unwrap_or(0),
                        _ => match value.parse::<i32>() {
                            Ok(n) if n >= 0 => fd = n,
                            _ => {
                                builtin_error("read", format!("{value}: invalid file descriptor"));
                                return 1;
                            }
                        },
                    }
                }
                _ => {
                    builtin_error("read", format!("-{ch}: invalid option"));
                    errln!("read: usage: read [-r] [-d delim] [-p prompt] [-u fd] [name ...]");
                    return 2;
                }
            }
        }
    }
    let names: Vec<String> = args.collect();
    if let Some(bad) = names.iter().find(|name| !is_var_name(name)) {
        builtin_error("read", format!("`{bad}': not a valid identifier"));
        return 1;
    }
    if let Some(prompt) = prompt
        && unsafe { libc::isatty(fd) } == 1
    {
        use std::io::Write as _;
        let _ = write!(std::io::stderr(), "{prompt}");
    }
    // The line, each byte with whether a backslash quoted it.
    let mut line: Vec<(u8, bool)> = Vec::new();
    let mut status = 0;
    let mut escaped = false;
    // A signal that can end read (SIGINT, a trap) wakes it while it waits for input (see
    // wait_for): checked first, it could come before read blocks.  A file never blocks.
    let wakeable = crate::signals::read_wakeable()
        && !is_regular_file(fd)
        && crate::signals::wake_fd().is_some();
    if wakeable && crate::signals::test_clear_sigint() {
        // From before read (as in wait): the shell stops what it runs after it.
        crate::signals::note_interrupt();
    }
    loop {
        if wakeable {
            if crate::signals::test_clear_sigint() {
                crate::signals::note_interrupt();
                return 128 + libc::SIGINT;
            }
            if let Some(sig) = crate::signals::pending_trap_but(libc::SIGCHLD) {
                return 128 + sig;
            }
            if crate::signals::wait_for(Some(fd)) == crate::signals::Ready::Signal {
                continue;
            }
        }
        let mut byte = 0u8;
        let n = unsafe { libc::read(fd, (&mut byte as *mut u8).cast(), 1) };
        if n < 0 {
            let err = io::Error::last_os_error();
            if err.kind() == io::ErrorKind::Interrupted {
                if crate::signals::test_clear_sigint() {
                    crate::signals::note_interrupt();
                    return 128 + libc::SIGINT;
                }
                // A trapped signal ends read, and its trap runs (after read); not SIGCHLD (a
                // background job ending), as bash.
                if let Some(sig) = crate::signals::pending_trap_but(libc::SIGCHLD) {
                    return 128 + sig;
                }
                continue;
            }
            builtin_error("read", format!("read error: {fd}: {err}"));
            return 1;
        }
        if n == 0 {
            status = 1;
            break;
        }
        if byte == 0 && delim != 0 {
            continue;
        }
        if escaped {
            escaped = false;
            if byte != b'\n' {
                line.push((byte, true));
            }
            continue;
        }
        if byte == delim {
            break;
        }
        if byte == b'\\' && !raw {
            escaped = true;
            continue;
        }
        line.push((byte, false));
    }
    let ifs = jobs
        .get_env_or_local_var(OsStr::new("IFS"))
        .map_or_else(|| b" \t\n".to_vec(), |ifs| ifs.as_bytes().to_vec());
    let values = if names.is_empty() {
        vec![line.iter().map(|(byte, _)| *byte).collect()]
    } else {
        split_read(&line, &ifs, names.len())
    };
    let names = if names.is_empty() {
        vec!["REPLY".to_string()]
    } else {
        names
    };
    for (name, value) in names.into_iter().zip(values) {
        if set_var(jobs, name.into(), OsString::from_vec(value)) != 0 {
            status = 1;
        }
    }
    status
}

/// Split read's line into count fields on ifs (POSIX 2.6.5, with read's rule for the last
/// field: the rest of the line, less trailing IFS white space and one trailing delimiter if
/// nothing else in it would split).
fn split_read(line: &[(u8, bool)], ifs: &[u8], count: usize) -> Vec<Vec<u8>> {
    let white = |&(byte, quoted): &(u8, bool)| {
        !quoted && matches!(byte, b' ' | b'\t' | b'\n') && ifs.contains(&byte)
    };
    let delim = |&(byte, quoted): &(u8, bool)| !quoted && ifs.contains(&byte);
    let bytes = |part: &[(u8, bool)]| part.iter().map(|(byte, _)| *byte).collect::<Vec<u8>>();
    let skip_white = |mut at: usize| {
        while line.get(at).is_some_and(white) {
            at += 1;
        }
        at
    };
    let mut fields = Vec::new();
    let mut at = skip_white(0);
    for _ in 1..count {
        let start = at;
        while line.get(at).is_some_and(|c| !delim(c)) {
            at += 1;
        }
        fields.push(bytes(&line[start..at]));
        // The delimiter: white space, at most one other IFS char, white space.
        at = skip_white(at);
        if line.get(at).is_some_and(|c| delim(c) && !white(c)) {
            at = skip_white(at + 1);
        }
    }
    let mut rest = &line[at.min(line.len())..];
    while rest.last().is_some_and(white) {
        rest = &rest[..rest.len() - 1];
    }
    if let Some((last, before)) = rest.split_last()
        && delim(last)
    {
        let mut before = before;
        while before.last().is_some_and(white) {
            before = &before[..before.len() - 1];
        }
        if !before.iter().any(delim) {
            rest = before;
        }
    }
    fields.push(bytes(rest));
    fields
}

/// getopts optstring name [args]: the next option in args (the positional parameters without
/// them), as sh: name is set to it (`?` for a bad one), OPTARG to its argument, OPTIND to the
/// next argument's index.  Status 1 at the end of the options.  An optstring starting with `:`
/// reports errors in name and OPTARG instead of on stderr.
fn getopts(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    // Set when a variable can't be set (readonly): status 2, as bash and dash.
    let failed = std::cell::Cell::new(false);
    let status = getopts_inner(args, jobs, &failed);
    if failed.get() { 2 } else { status }
}

fn getopts_inner(args: Vec<OsString>, jobs: &mut Jobs, failed: &std::cell::Cell<bool>) -> i32 {
    let args: Vec<String> = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    let [optstring, name, rest @ ..] = args.as_slice() else {
        builtin_error("getopts", "usage: getopts optstring name [arg ...]");
        return 2;
    };
    if !is_var_name(name) {
        builtin_error("getopts", format!("`{name}': not a valid identifier"));
        return 1;
    }
    let words: Vec<String> = if rest.is_empty() {
        jobs.positional().to_vec()
    } else {
        rest.to_vec()
    };
    let optind = jobs
        .get_env_or_local_var(OsStr::new("OPTIND"))
        .and_then(|value| value.to_string_lossy().trim().parse::<usize>().ok())
        .filter(|n| *n >= 1)
        .unwrap_or(1);
    let (last_optind, mut char_at) = jobs.getopts_place();
    if optind != last_optind {
        char_at = 0;
    }
    let silent = optstring.starts_with(':');
    let mut optind = optind;
    let set = |jobs: &mut Jobs, var: &str, value: &str| {
        if set_var(jobs, var.into(), value.into()) != 0 {
            failed.set(true);
        }
    };
    let unset = |jobs: &mut Jobs, var: &str| {
        // A readonly OPTARG stays (bash says so, and getopts still succeeds).
        if !writable(jobs, OsStr::new(var)) {
            return;
        }
        jobs.remove_local_var(OsStr::new(var));
        unsafe { env::remove_var(var) };
    };
    let finish = |jobs: &mut Jobs, optind: usize, char_at: usize| {
        // OPTIND first: setting it starts getopts over (see var_changed).
        set(jobs, "OPTIND", &optind.to_string());
        jobs.set_getopts_place((optind, char_at));
    };
    let word: Vec<char> = words
        .get(optind - 1)
        .map(|word| word.chars().collect())
        .unwrap_or_default();
    if char_at == 0 {
        if word.len() < 2 || word[0] != '-' {
            set(jobs, name, "?");
            finish(jobs, optind, 0);
            return 1;
        }
        if word == ['-', '-'] {
            set(jobs, name, "?");
            finish(jobs, optind + 1, 0);
            return 1;
        }
        char_at = 1;
    }
    let Some(&opt) = word.get(char_at) else {
        // OPTIND was changed under us: start the next argument.
        finish(jobs, optind + 1, 0);
        return getopts_inner(args.iter().map(OsString::from).collect(), jobs, failed);
    };
    char_at += 1;
    if char_at >= word.len() {
        optind += 1;
        char_at = 0;
    }
    // (A byte offset: the optstring can have multi-byte chars.)
    let spec = optstring
        .char_indices()
        .find(|(_, ch)| *ch == opt && *ch != ':')
        .map(|(at, _)| at);
    let Some(spec) = spec else {
        if silent {
            set(jobs, "OPTARG", &opt.to_string());
        } else {
            errln!("{}: illegal option -- {opt}", jobs.arg0());
            unset(jobs, "OPTARG");
        }
        set(jobs, name, "?");
        finish(jobs, optind, char_at);
        return 0;
    };
    if optstring[spec..].chars().nth(1) == Some(':') {
        let value = if char_at > 0 {
            // The rest of this argument (-ofile).
            let value: String = word[char_at..].iter().collect();
            optind += 1;
            char_at = 0;
            Some(value)
        } else if let Some(value) = words.get(optind - 1) {
            optind += 1;
            Some(value.clone())
        } else {
            None
        };
        match value {
            Some(value) => set(jobs, "OPTARG", &value),
            None if silent => {
                set(jobs, "OPTARG", &opt.to_string());
                set(jobs, name, ":");
                finish(jobs, optind, char_at);
                return 0;
            }
            None => {
                errln!("{}: option requires an argument -- {opt}", jobs.arg0());
                unset(jobs, "OPTARG");
                set(jobs, name, "?");
                finish(jobs, optind, char_at);
                return 0;
            }
        }
    } else {
        unset(jobs, "OPTARG");
    }
    set(jobs, name, &opt.to_string());
    finish(jobs, optind, char_at);
    0
}

/// A variable's value now (shell and environment), to restore later (see restore_var).
pub(crate) fn save_var(jobs: &Jobs, name: &str) -> SavedVar {
    SavedVar {
        name: name.into(),
        local: jobs
            .get_local_var(OsStr::new(name))
            .map(OsStr::to_os_string),
        env: env::var_os(name),
        readonly: jobs.is_readonly(OsStr::new(name)),
        export_when_set: jobs.export_when_set(OsStr::new(name)),
        getopts: (name == "OPTIND").then(|| jobs.getopts_place()),
    }
}

/// After `x=1 local x=2`: the local stays as `local` left it (exported, as in bash), but it was
/// made while the assignment's x was there, so what the function's return puts back is the
/// variable from before that.
pub(crate) fn keep_new_local(jobs: &mut Jobs, before: SavedVar) {
    jobs.replace_local_saved(before);
}

/// Set a variable and export it (an assignment before a function call, so the commands the
/// function runs see it, as in sh).
pub(crate) fn set_exported(jobs: &mut Jobs, key: OsString, val: OsString) -> i32 {
    if !writable(jobs, &key) {
        return 1;
    }
    if val.as_bytes().contains(&0) {
        builtin_error(&key.to_string_lossy(), "a value can not contain a NUL byte");
        return 1;
    }
    var_changed(jobs, &key);
    jobs.remove_local_var(&key);
    unsafe { env::set_var(key, val) };
    0
}

/// A variable was set or unset: forget what depended on its old value.
fn var_changed(jobs: &mut Jobs, name: &OsStr) {
    jobs.set_export_when_set(name.to_os_string(), false);
    if name == "PATH" {
        jobs.hashed_mut().clear();
    }
    if name == "OPTIND" {
        // getopts starts over (at the start of an argument).
        jobs.set_getopts_place((0, 0));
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
    jobs.set_readonly(saved.name.clone(), saved.readonly);
    jobs.set_export_when_set(saved.name.clone(), saved.export_when_set);
    if let Some(place) = saved.getopts {
        jobs.set_getopts_place(place);
    }
}

/// set: with no arguments, print the shell variables (and environment variables) so they can
/// be read back.  `set [--] args` replaces the positional parameters.  `set -e`, `set +e`,
/// `set -o pipefail` ... turn options on and off (see crate::options).
fn set(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if args.is_empty() {
        let mut vars: Vec<(String, String)> = env::vars_os()
            .chain(jobs.local_vars().map(|(k, v)| (k.clone(), v.clone())))
            .map(|(name, val)| {
                let name = name.to_string_lossy().into_owned();
                (name, val.to_string_lossy().into_owned())
            })
            .filter(|(name, _)| is_var_name(name))
            .collect();
        vars.sort();
        for (name, val) in vars {
            outln!("{name}={}", sh_quote(&val));
        }
        return 0;
    }
    // Options (-e, +e, -o name, +o name, combined: -eu, -eo pipefail), then the positional
    // parameters if any follow (after --, -, or the first word that isn't an option).
    let mut i = 0;
    let mut params = None;
    while let Some(arg) = args.get(i) {
        let arg = arg.to_string_lossy().into_owned();
        i += 1;
        let on = match arg.chars().next() {
            Some('-') => true,
            Some('+') => false,
            _ => {
                params = Some(i - 1);
                break;
            }
        };
        match &*arg {
            "--" => {
                params = Some(i);
                break;
            }
            // set - ends the options too, and turns -x and -v off (as sh).
            "-" => {
                jobs.set_option(crate::options::Opt::Xtrace, false);
                jobs.set_option(crate::options::Opt::Verbose, false);
                if i < args.len() {
                    params = Some(i);
                }
                break;
            }
            "+" => continue,
            _ => {}
        }
        for letter in arg[1..].chars() {
            if letter == 'o' {
                // -o name; -o alone lists the options (+o as commands that set them again).
                let Some(name) = args.get(i) else {
                    print_options(jobs, on);
                    continue;
                };
                i += 1;
                let name = name.to_string_lossy();
                match crate::options::Opt::from_name(&name) {
                    Some(opt) => set_option(jobs, opt, on),
                    None => {
                        builtin_error("set", format!("{name}: invalid option name"));
                        return 2;
                    }
                }
            } else if let Some(opt) = crate::options::Opt::from_letter(letter) {
                set_option(jobs, opt, on);
            } else {
                let sign = if on { '-' } else { '+' };
                builtin_error("set", format!("{sign}{letter}: invalid option"));
                return 2;
            }
        }
    }
    if let Some(start) = params {
        let positional = args[start..]
            .iter()
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect();
        jobs.replace_positional(positional);
    }
    0
}

/// set -o (on): each option and whether it is on, as bash shows them; set +o (not on): the
/// commands that set them as they are.
pub fn print_options(jobs: &Jobs, on: bool) {
    for (name, set) in jobs.options().list() {
        if on {
            outln!("{name:<15}\t{}", if set { "on" } else { "off" });
        } else {
            outln!("set {}o {name}", if set { '-' } else { '+' });
        }
    }
}

/// shift [n]: drop the first n positional parameters (1 without n).
fn shift(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let n = match args.as_slice() {
        [] => 1,
        [arg] => match number_operand(arg) {
            Ok(n) if n < 0 => {
                builtin_warning("shift", format!("{n}: shift count out of range"));
                return 1;
            }
            Ok(n) => n as usize,
            Err(_) => {
                builtin_error(
                    "shift",
                    format!("{}: numeric argument required", arg.to_string_lossy()),
                );
                return 2;
            }
        },
        _ => {
            builtin_warning("shift", "too many arguments");
            return 2;
        }
    };
    let mut positional = jobs.replace_positional(Vec::new());
    if n > positional.len() {
        builtin_warning("shift", format!("{n}: shift count out of range"));
        jobs.replace_positional(positional);
        return 1;
    }
    positional.drain(..n);
    jobs.replace_positional(positional);
    0
}

/// `. file [args]` and `source file [args]`: run a file's commands in this shell.
fn dot(name: &str, args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut args = args
        .into_iter()
        .map(|arg| arg.to_string_lossy().into_owned());
    if let Some(first) = args.next() {
        let file = if first == "--" {
            args.next()
        } else {
            Some(first)
        };
        if let Some(file) = file {
            return crate::posix::exec::source_file(&file, args.collect(), jobs);
        }
    }
    builtin_error(name, "filename argument required");
    errln!("{name}: usage: {name} filename [arguments]");
    2
}

/// What a command name runs, in the order the shell looks (an alias first when typed).
enum Found {
    Alias(String),
    Keyword,
    Function(Rc<Command>),
    Builtin { special: bool },
    File(PathBuf),
}

/// Every way name could run, in the order the shell looks (all: not just the first).
fn find_command(name: &str, jobs: &Jobs, all: bool) -> Vec<Found> {
    let mut found = Vec::new();
    if let Some(text) = jobs.get_alias(name) {
        found.push(Found::Alias(text));
    }
    if crate::posix::parse::RESERVED.contains(&name) || name == "!" {
        found.push(Found::Keyword);
    }
    if let Some(body) = jobs.function(name) {
        found.push(Found::Function(body));
    }
    if BUILTIN_NAMES.contains(&name) {
        found.push(Found::Builtin {
            special: POSIX_SPECIAL_BUILTINS.contains(&name),
        });
    }
    if all || found.is_empty() {
        found.extend(find_files(name, all, jobs).into_iter().map(Found::File));
    }
    if !all {
        found.truncate(1);
    }
    found
}

/// The standard PATH, where every standard utility is (confstr's _CS_PATH), for command -p.
fn standard_path() -> OsString {
    let mut buf = vec![0u8; 1024];
    // Safety: buf has buf.len() bytes.
    let len = unsafe { libc::confstr(libc::_CS_PATH, buf.as_mut_ptr().cast(), buf.len()) };
    if len == 0 || len > buf.len() {
        return crate::startup::DEFAULT_PATH.into();
    }
    buf.truncate(len - 1);
    OsString::from_vec(buf)
}

/// The program name runs, found on the standard PATH (command -p).
pub(crate) fn find_standard(name: &str) -> Option<PathBuf> {
    find_files_in(name, false, Some(standard_path()))
        .into_iter()
        .next()
}

/// The executable files name runs (with a `/`, itself; else the first, or all, on the shell's
/// $PATH, exported or not).
fn find_files(name: &str, all: bool, jobs: &Jobs) -> Vec<PathBuf> {
    find_files_in(name, all, crate::posix::exec::shell_path(jobs))
}

/// find_files on path (a $PATH value).
pub(crate) fn find_files_in(name: &str, all: bool, path: Option<OsString>) -> Vec<PathBuf> {
    use std::os::unix::fs::PermissionsExt;
    let executable = |path: &Path| {
        path.metadata()
            .is_ok_and(|meta| meta.is_file() && meta.permissions().mode() & 0o111 != 0)
    };
    if name.is_empty() {
        return Vec::new();
    }
    if name.contains('/') {
        let path = PathBuf::from(name);
        return if executable(&path) {
            vec![path]
        } else {
            Vec::new()
        };
    }
    let mut files = path
        .iter()
        .flat_map(env::split_paths)
        .map(|dir| {
            // An empty $PATH entry is the current directory.
            let dir = if dir.as_os_str().is_empty() {
                PathBuf::from(".")
            } else {
                dir
            };
            dir.join(name)
        })
        .filter(|path| executable(path));
    if all {
        files.collect()
    } else {
        files.next().into_iter().collect()
    }
}

/// Print what name is, as bash's type (verbose) or command -v (short).  False (after an error
/// message) if a function is nested too deep to write out here.
fn describe(name: &str, found: &Found, verbose: bool) -> bool {
    match (found, verbose) {
        (Found::Alias(text), true) => outln!("{name} is aliased to `{text}'"),
        (Found::Alias(text), false) => outln!("alias {name}={}", sh_quote(text)),
        (Found::Keyword, true) => outln!("{name} is a shell keyword"),
        (Found::Function(body), true) => match crate::posix::ast::function_text(name, body) {
            Some(text) => outln!("{name} is a function\n{text}"),
            None => {
                builtin_error("type", format!("{name}: {}", crate::stack::TOO_DEEP));
                return false;
            }
        },
        (Found::Builtin { special: true }, true) => outln!("{name} is a special shell builtin"),
        (Found::Builtin { .. }, true) => outln!("{name} is a shell builtin"),
        (Found::File(path), true) => outln!("{name} is {}", path.display()),
        (Found::File(path), false) => outln!("{}", path.display()),
        (_, false) => outln!("{name}"),
    }
    true
}

/// command -v name... or -V name... (the shell runs `command name args` itself, skipping
/// functions): print what each name runs.  Status 1 if one isn't found.
fn command(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut verbose = None;
    let mut standard = false;
    let mut names = args.iter().map(|arg| arg.to_string_lossy()).peekable();
    while let Some(opt) = names
        .peek()
        .filter(|arg| arg.starts_with('-') && arg.len() > 1)
    {
        if opt == "--" {
            names.next();
            break;
        }
        for ch in opt.chars().skip(1) {
            match ch {
                'p' => standard = true,
                'v' => verbose = Some(false),
                'V' => verbose = Some(true),
                _ => {
                    builtin_error("command", format!("-{ch}: invalid option"));
                    errln!("command: usage: command [-pVv] command [arg ...]");
                    return 2;
                }
            }
        }
        names.next();
    }
    let Some(verbose) = verbose else {
        // `command` alone (the shell ran any command that followed).
        return 0;
    };
    let mut status = 0;
    for name in names {
        let mut found = find_command(&name, jobs, false);
        if standard && matches!(found.first(), None | Some(Found::File(_))) && !name.contains('/') {
            // -p: a program is looked for on the standard PATH.
            found = find_standard(&name).map(Found::File).into_iter().collect();
        }
        // A program is written as an absolute path (./foo, or found by a relative $PATH entry).
        if let Some(Found::File(path)) = found.first_mut()
            && path.is_relative()
            && let Ok(dir) = env::current_dir()
        {
            let rest = path
                .components()
                .filter(|part| *part != std::path::Component::CurDir);
            *path = dir.join(rest.collect::<PathBuf>());
        }
        match found.first() {
            Some(found) => {
                if !describe(&name, found, verbose) {
                    status = 1;
                }
            }
            None => {
                if verbose {
                    builtin_error("command", format!("{name}: not found"));
                }
                status = 1;
            }
        }
    }
    status
}

/// type [-afptP] name...: what each name runs (bash's type).
fn type_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let (mut all, mut kind_only, mut path_only, mut force_path) = (false, false, false, false);
    let mut names = args.iter().map(|arg| arg.to_string_lossy()).peekable();
    while let Some(opt) = names
        .peek()
        .filter(|arg| arg.starts_with('-') && arg.len() > 1)
    {
        if opt == "--" {
            names.next();
            break;
        }
        for ch in opt.chars().skip(1) {
            match ch {
                'a' => all = true,
                't' => kind_only = true,
                'p' => path_only = true,
                'P' => force_path = true,
                'f' => {}
                _ => {
                    builtin_error("type", format!("-{ch}: invalid option"));
                    errln!("type: usage: type [-afptP] name [name ...]");
                    return 2;
                }
            }
        }
        names.next();
    }
    let mut status = 0;
    for name in names {
        let found = if force_path {
            find_files(&name, all, jobs)
                .into_iter()
                .map(Found::File)
                .collect()
        } else {
            find_command(&name, jobs, all)
        };
        if found.is_empty() {
            if !kind_only && !path_only && !force_path {
                builtin_error("type", format!("{name}: not found"));
            }
            status = 1;
        }
        for found in &found {
            if kind_only {
                let kind = match found {
                    Found::Alias(_) => "alias",
                    Found::Keyword => "keyword",
                    Found::Function(_) => "function",
                    Found::Builtin { .. } => "builtin",
                    Found::File(_) => "file",
                };
                outln!("{kind}");
            } else if path_only || force_path {
                if let Found::File(path) = found {
                    outln!("{}", path.display());
                }
            } else if !describe(&name, found, true) {
                status = 1;
            }
        }
    }
    status
}

/// return [n]: leave the function (or `.` file) running, with status n (the last command's
/// status without n).
fn return_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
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

/// local name[=value]...: make variables local to the function running (bash's and dash's
/// `local`): their old values come back when it returns.  Without a value the variable is
/// unset in the function, as in bash.  `local -` does that for the options (`set -e`...).
fn local(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if jobs.function_depth() == 0 {
        builtin_error("local", "can only be used in a function");
        return 1;
    }
    let mut status = 0;
    // (No options, but `--` may end them, as in bash.)
    let skip = usize::from(args.first().is_some_and(|arg| arg == "--"));
    for arg in args.into_iter().skip(skip) {
        let arg = arg.to_string_lossy();
        if arg == "-" {
            jobs.save_local_options();
            continue;
        }
        let (name, value) = match arg.split_once('=') {
            Some((name, value)) => (name, Some(value)),
            None => (&*arg, None),
        };
        if !is_var_name(name) {
            builtin_error("local", format!("`{arg}': not a valid identifier"));
            status = 1;
            continue;
        }
        if jobs.is_readonly(OsStr::new(name)) {
            builtin_error("local", format!("{name}: readonly variable"));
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
                // An exported variable stays exported: unset now, exported when set.
                let exported =
                    env::var_os(name).is_some() || jobs.export_when_set(OsStr::new(name));
                jobs.remove_local_var(OsStr::new(name));
                unsafe { env::remove_var(name) };
                var_changed(jobs, OsStr::new(name));
                jobs.set_export_when_set(name.into(), exported);
            }
        }
    }
    status
}

/// Set a shell variable (NAME=value).  If NAME is already exported, the exported value changes.
pub(crate) fn set_var(jobs: &mut Jobs, key: OsString, val: OsString) -> i32 {
    if !writable(jobs, &key) {
        return 1;
    }
    if val.as_bytes().contains(&0) {
        errln!(
            "{}: {}: a value can not contain a NUL byte",
            crate::msg_prefix(),
            key.to_string_lossy()
        );
        return 1;
    }
    let export = jobs.export_when_set(&key) || jobs.option(crate::options::Opt::Allexport);
    var_changed(jobs, &key);
    if export || env::var_os(&key).is_some() {
        // Not also a shell variable (Lisp's set-env can leave one behind).
        jobs.remove_local_var(&key);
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
    let mut options = true;
    for arg in args {
        let arg = arg.to_string_lossy().to_string();
        if options && arg == "-p" {
            continue;
        }
        if std::mem::take(&mut options) && arg == "--" {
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
    let mut args = args.into_iter().peekable();
    // Options (-a), up to the first operand or --.
    while let Some(arg) = args.next_if(|arg| arg.len() > 1 && arg.as_bytes()[0] == b'-') {
        match arg.to_string_lossy().as_ref() {
            "--" => break,
            "-a" => jobs.clear_aliases(),
            arg => {
                builtin_error("unalias", format!("{arg}: invalid option"));
                errln!("unalias: usage: unalias [-a] name [name ...]");
                return 2;
            }
        }
    }
    let mut status = 0;
    for arg in args {
        let arg = arg.to_string_lossy();
        if jobs.remove_alias(&arg).is_none() {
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
    if !jobs.job_control() {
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
    let id = match jobs.job_table().find_own(spec) {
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
    let status = match Sys::foreground_job(&mut job) {
        Ok(status) => {
            jobs.terminal_back(&job);
            job.report_killed();
            if job.killed_by(libc::SIGINT) {
                crate::signals::note_interrupt();
                crate::run::interrupt_script(jobs);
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
    if !jobs.job_control() {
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
        let id = match jobs.job_table().find_own(&spec) {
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
            match jobs.job_table().find(&spec) {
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
    // (A job number, or the status of a pid whose job already left the list.)
    let mut targets: Vec<Result<u32, i32>> = Vec::new();
    if args.is_empty() {
        targets = jobs.job_table().own_ids().into_iter().map(Ok).collect();
    }
    for arg in &args {
        let target = if arg.starts_with('%') {
            jobs.job_table().find_own(arg).map(Ok)
        } else {
            match arg.parse::<i32>() {
                Ok(pid) => {
                    let pid = Sys::pid_from_raw(pid);
                    let table = jobs.job_table_mut();
                    match table.job_for_pid(pid) {
                        Some(id) => Ok(Ok(id)),
                        None => table
                            .take_finished_status(pid)
                            .map(Err)
                            .ok_or_else(|| format!("pid {pid} is not a child of this shell")),
                    }
                }
                Err(_) => Err(format!("`{arg}': not a pid or valid job spec")),
            }
        };
        match target {
            Ok(target) => targets.push(target),
            Err(err) => {
                builtin_error("wait", err);
                status = 127;
            }
        }
    }
    for target in targets {
        let id = match target {
            Ok(id) => id,
            Err(finished) => {
                status = finished;
                continue;
            }
        };
        let Some(mut job) = jobs.take_job(id) else {
            continue;
        };
        if job.all_finished() {
            status = job.exit_status();
            continue;
        }
        if job.status() == JobStatus::Stopped {
            // It would never end (until continued): don't wait, as bash.  (Its stop was
            // already reported, so waitpid wouldn't see it again.)
            builtin_warning("wait", format!("job {id} stopped"));
            status = 128 + job.stop_signal();
            jobs.push_job(job);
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
                jobs.push_job(job);
                // A trapped signal: wait returns 128 plus it, and its trap runs (after wait).
                if let Some(sig) = crate::signals::pending_trap()
                    && sig != libc::SIGINT
                {
                    return 128 + sig;
                }
                // Interrupted (SIGINT); the job keeps running, and the shell stops what it
                // is running (a loop, the rest of the line).
                crate::signals::note_interrupt();
                return 130;
            }
        }
    }
    if args.is_empty() { 0 } else { status }
}

/// Is fd open on a regular file (whose reads never block)?
fn is_regular_file(fd: i32) -> bool {
    let mut stat = unsafe { std::mem::zeroed::<libc::stat>() };
    let ok = unsafe { libc::fstat(fd, &mut stat) } == 0;
    ok && stat.st_mode & libc::S_IFMT == libc::S_IFREG
}

/// Print the signal names for `kill -l`, as bash does (` 1) SIGHUP` in columns).
pub(crate) fn print_signal_names() {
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
                    // 0 is the EXIT condition (as bash and yash).
                    Ok(0) => outln!("EXIT"),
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
    // A stopped job is continued after TERM or HUP (as bash), so it can act on them; not after
    // others (kill -STOP %1 on a stopped job leaves it stopped).
    let wakes = [
        Sys::signal_number("TERM").unwrap_or(0),
        Sys::signal_number("HUP").unwrap_or(0),
    ];
    let mut status = 0;
    for target in rest {
        let result = if target.starts_with('%') {
            jobs.update_jobs();
            match jobs.job_table().find_own(target) {
                Ok(id) => match jobs.get_job_mut(id) {
                    Some(job) => {
                        let stopped = job.status() == JobStatus::Stopped && wakes.contains(&signal);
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
                            if stopped {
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
                Err(_) => Err(format!("`{target}': not a pid or valid job spec")),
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
pub(crate) fn run_builtin(argv: &[OsString], jobs: &mut Jobs) -> Option<i32> {
    crate::take_write_error();
    let status = run_builtin_inner(argv, jobs)?;
    // Its output couldn't be written (`pwd >&-`, a full disk): an error, as in sh.  Quietly
    // for a pipe with no reader (where SIGPIPE isn't the default, as in Lisp).
    Some(match crate::take_write_error() {
        Some(err) => {
            if err.kind() != io::ErrorKind::BrokenPipe {
                let name = argv[0].to_string_lossy();
                let reason = crate::error_reason(&err);
                // (Not an error that ends a script from a special built-in, as bash.)
                builtin_warning(&name, format!("write error: {reason}"));
            }
            if status == 0 { 1 } else { status }
        }
        None => status,
    })
}

fn run_builtin_inner(argv: &[OsString], jobs: &mut Jobs) -> Option<i32> {
    let (name, args) = argv.split_first()?;
    let mut args = args.iter().cloned();
    // TODO #247 how can we document builtins?
    let status = match &*name.to_string_lossy() {
        ":" | "true" => 0,
        "false" => 1,
        "exit" => exit(operands(args), jobs),
        "break" | "continue" => loop_jump(&name.to_string_lossy(), operands(args), jobs),
        "return" => return_builtin(operands(args), jobs),
        "local" => local(args.collect(), jobs),
        "cd" => cd_in(args.collect(), Some(jobs), false),
        "fg" => fg(args.collect(), jobs),
        "bg" => bg(args.collect(), jobs),
        "jobs" => jobs_builtin(args.collect(), jobs),
        "wait" => wait(args.collect(), jobs),
        "kill" => kill(args.collect(), jobs),
        "export" => export(args.collect(), jobs),
        "umask" => umask(args.collect()),
        "pwd" => pwd(args.collect(), jobs),
        "times" => times(),
        "echo" => crate::printf::echo(&args.collect::<Vec<_>>()),
        "printf" => crate::printf::printf(&args.collect::<Vec<_>>()),
        "hash" => hash(args.collect(), jobs),
        "unset" => unset(args.collect(), jobs),
        "set" => set(args.collect(), jobs),
        "trap" => crate::traps::trap(args.collect(), jobs),
        "readonly" => readonly(args.collect(), jobs),
        "read" => read(args.collect(), jobs),
        "getopts" => getopts(args.collect(), jobs),
        // builtin name args: run the built-in even if a function has its name.
        "builtin" => match args
            .next()
            .filter(|arg| arg != "--")
            .or_else(|| args.next())
        {
            None => 0,
            Some(name)
                if name != "builtin" && BUILTIN_NAMES.contains(&&*name.to_string_lossy()) =>
            {
                let argv: Vec<OsString> = std::iter::once(name).chain(args).collect();
                run_builtin(&argv, jobs).unwrap_or(0)
            }
            Some(name) => {
                builtin_error(
                    "builtin",
                    format!("{}: not a shell builtin", name.to_string_lossy()),
                );
                1
            }
        },
        "test" | "[" => {
            let args: Vec<OsString> = args.collect();
            crate::test_builtin::test(&name.to_string_lossy(), &args, jobs)
        }
        "shift" => shift(operands(args), jobs),
        "eval" => {
            let words: Vec<String> = operands(args)
                .iter()
                .map(|arg| arg.to_string_lossy().into_owned())
                .collect();
            crate::posix::exec::eval_text(&words.join(" "), jobs)
        }
        "." | "source" => dot(&name.to_string_lossy(), args.collect(), jobs),
        "command" => command(args.collect(), jobs),
        "type" => type_builtin(args.collect(), jobs),
        // The shell's own exec is done before built-ins run (it needs the redirections and
        // assignments); here it is a pipeline's or subshell's.
        "exec" => {
            let args: Vec<OsString> = args.skip_while(|arg| arg == "--").collect();
            if args.is_empty() {
                0
            } else {
                Sys::exec_shell(&args, crate::posix::exec::shell_path(jobs).as_deref())
            }
        }
        "alias" => alias(args.collect(), jobs),
        "unalias" => unalias(args.collect(), jobs),
        "ulimit" => ulimit(args.collect()),
        _ => return None,
    };
    Some(status)
}

/// The arguments of a built-in that has no options, without a `--` before them (the end of
/// options, as for any utility).
fn operands(args: impl Iterator<Item = OsString>) -> Vec<OsString> {
    let mut args = args.peekable();
    if args.peek().is_some_and(|arg| arg == "--") {
        args.next();
    }
    args.collect()
}

/// break [n] and continue [n]: leave n loops (default 1, at most the loops running), or for
/// continue start the next pass of the nth.  Outside a loop they do nothing, as in sh.
fn loop_jump(name: &str, args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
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
fn exit(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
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

/// The names of the shell's built-in commands (the ones run_builtin runs).
pub(crate) const BUILTIN_NAMES: &[&str] = &[
    ".", ":", "[", "alias", "bg", "break", "builtin", "cd", "command", "continue", "echo", "eval",
    "exec", "exit", "export", "false", "fg", "getopts", "hash", "jobs", "kill", "local", "printf",
    "pwd", "read", "readonly", "return", "set", "shift", "source", "test", "times", "trap", "true",
    "type", "ulimit", "umask", "unalias", "unset", "wait",
];

/// POSIX's special built-ins (2.14), which a function can't replace.
pub(crate) const POSIX_SPECIAL_BUILTINS: &[&str] = &[
    "break", ":", "continue", ".", "eval", "exec", "exit", "export", "readonly", "return", "set",
    "shift", "times", "trap", "unset",
];

/// True if name would run something as a command: a built-in, a path to an executable file,
/// or an executable file in a directory of the shell's PATH (exported or not; jobs gives it,
/// else the environment's).  (Aliases are not checked.)
pub fn is_command(name: &str, jobs: Option<&Jobs>) -> bool {
    let path = match jobs {
        Some(jobs) => crate::posix::exec::shell_path(jobs),
        None => env::var_os("PATH"),
    };
    BUILTIN_NAMES.contains(&name) || !find_files_in(name, false, path).is_empty()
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
            canonical_logical(Path::new("/usr/./bin/../bin/..")).unwrap(),
            PathBuf::from("/usr")
        );
        assert_eq!(
            canonical_logical(Path::new("/../..")).unwrap(),
            PathBuf::from("/")
        );
        // .. after a name that isn't a directory is an error (as cd file/.. in sh).
        assert!(canonical_logical(Path::new("/no-such-dir-here/..")).is_err());
    }
}
