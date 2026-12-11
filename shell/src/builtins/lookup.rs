//! Finding commands: hash, command and type, and the $PATH search.

use super::{builtin_error, is_builtin, is_special, sh_quote};
use crate::jobs::Jobs;
use crate::posix::ast::Command;
use nix::libc;
use std::env;
use std::ffi::{OsStr, OsString};
use std::os::unix::ffi::{OsStrExt, OsStringExt};
use std::path::{Path, PathBuf};
use std::rc::Rc;

/// Write the pieces and a newline to standard output, as bytes: a path need not be UTF-8.
fn out_bytes(pieces: &[&[u8]]) {
    let mut line = pieces.concat();
    line.push(b'\n');
    crate::write_stdout(&line);
}

/// hash [-r] [name ...]: remember where each name's program is on $PATH (an error if it isn't
/// there; a built-in or function is skipped), forget them all (-r), or write the remembered
/// paths.  A name is bytes (it need not be UTF-8).
pub(super) fn hash(mut args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    while let Some(arg) = args.first() {
        match arg.as_bytes() {
            b"--" => {
                args.remove(0);
                break;
            }
            b"-r" => jobs.hashed_mut().clear(),
            [b'-', _, ..] => {
                builtin_error("hash", format!("{}: invalid option", arg.to_string_lossy()));
                errln!("hash: usage: hash [-r] [name ...]");
                return 2;
            }
            _ => break,
        }
        args.remove(0);
    }
    if args.is_empty() {
        for path in jobs.hashed().values() {
            out_bytes(&[path.as_os_str().as_bytes()]);
        }
        return 0;
    }
    let mut status = 0;
    for name in args {
        let shell_name = name
            .to_str()
            .is_some_and(|name| is_builtin(name) || jobs.function(name).is_some());
        if name.as_bytes().contains(&b'/') || shell_name {
            continue;
        }
        match find_files(&name, false).into_iter().next() {
            Some(path) => {
                jobs.hashed_mut().insert(name, path);
            }
            None => {
                builtin_error("hash", format!("{}: not found", name.to_string_lossy()));
                status = 1;
            }
        }
    }
    status
}

/// What a command name runs, in the order the shell looks (an alias first when typed).
enum Found {
    Alias(String),
    Keyword,
    Function(Rc<Command>),
    Builtin { special: bool },
    File(PathBuf),
}

/// Every way name could run, in the order the shell looks (all: not just the first).  A name
/// that isn't UTF-8 can only be a file.
fn find_command(name: &OsStr, jobs: &Jobs, all: bool) -> Vec<Found> {
    let mut found = Vec::new();
    if let Some(name) = name.to_str() {
        if let Some(text) = jobs.get_alias(name) {
            found.push(Found::Alias(text));
        }
        if crate::posix::parse::RESERVED.contains(&name) || name == "!" {
            found.push(Found::Keyword);
        }
        if let Some(body) = jobs.function(name) {
            found.push(Found::Function(body));
        }
        if is_builtin(name) {
            found.push(Found::Builtin {
                special: is_special(name),
            });
        }
    }
    if all || found.is_empty() {
        found.extend(find_files(name, all).into_iter().map(Found::File));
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
pub(crate) fn find_standard(name: &OsStr) -> Option<PathBuf> {
    find_files_in(name, false, Some(standard_path()))
        .into_iter()
        .next()
}

/// The executable files name runs (with a `/`, itself; else the first, or all, on the shell's
/// $PATH, exported or not).
fn find_files(name: &OsStr, all: bool) -> Vec<PathBuf> {
    find_files_in(name, all, crate::posix::exec::shell_path())
}

/// find_files on path (a $PATH value).
pub(crate) fn find_files_in(name: &OsStr, all: bool, path: Option<OsString>) -> Vec<PathBuf> {
    use std::os::unix::fs::PermissionsExt;
    let executable = |path: &Path| {
        path.metadata()
            .is_ok_and(|meta| meta.is_file() && meta.permissions().mode() & 0o111 != 0)
    };
    if name.is_empty() {
        return Vec::new();
    }
    if name.as_bytes().contains(&b'/') {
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
fn describe(name: &OsStr, found: &Found, verbose: bool) -> bool {
    if let Found::File(path) = found {
        // As bytes: neither need be UTF-8.
        let path = path.as_os_str().as_bytes();
        match verbose {
            true => out_bytes(&[name.as_bytes(), b" is ", path]),
            false => out_bytes(&[path]),
        }
        return true;
    }
    let name = name.to_string_lossy();
    match (found, verbose) {
        (Found::Alias(text), true) => outln!("{name} is aliased to `{text}'"),
        (Found::Alias(text), false) => outln!("alias {name}={}", sh_quote(text)),
        (Found::Keyword, true) => outln!("{name} is a shell keyword"),
        (Found::Function(body), true) => match crate::posix::ast::function_text(&name, body) {
            Some(text) => outln!("{name} is a function\n{text}"),
            None => {
                builtin_error("type", format!("{name}: {}", crate::stack::TOO_DEEP));
                return false;
            }
        },
        (Found::Builtin { special: true }, true) => outln!("{name} is a special shell builtin"),
        (Found::Builtin { .. }, true) => outln!("{name} is a shell builtin"),
        (Found::File(_), _) => {}
        (_, false) => outln!("{name}"),
    }
    true
}

/// command -v name... or -V name... (the shell runs `command name args` itself, skipping
/// functions): print what each name runs.  Status 1 if one isn't found.
pub(super) fn command(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut verbose = None;
    let mut standard = false;
    let mut names = args.iter().peekable();
    while let Some(opt) = names
        .peek()
        .map(|arg| arg.to_string_lossy())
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
        let mut found = find_command(name, jobs, false);
        if standard
            && matches!(found.first(), None | Some(Found::File(_)))
            && !name.as_bytes().contains(&b'/')
        {
            // -p: a program is looked for on the standard PATH.
            found = find_standard(name).map(Found::File).into_iter().collect();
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
                if !describe(name, found, verbose) {
                    status = 1;
                }
            }
            None => {
                if verbose {
                    let name = name.to_string_lossy();
                    builtin_error("command", format!("{name}: not found"));
                }
                status = 1;
            }
        }
    }
    status
}

/// type [-afptP] name...: what each name runs (bash's type).
pub(super) fn type_builtin(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let (mut all, mut kind_only, mut path_only, mut force_path) = (false, false, false, false);
    let mut names = args.iter().peekable();
    while let Some(opt) = names
        .peek()
        .map(|arg| arg.to_string_lossy())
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
            find_files(name, all).into_iter().map(Found::File).collect()
        } else {
            find_command(name, jobs, all)
        };
        if found.is_empty() {
            if !kind_only && !path_only && !force_path {
                let name = name.to_string_lossy();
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
                    out_bytes(&[path.as_os_str().as_bytes()]);
                }
            } else if !describe(name, found, true) {
                status = 1;
            }
        }
    }
    status
}

/// True if name would run something as a command: a built-in, a path to an executable file,
/// or an executable file in a directory of the shell's PATH (exported or not).  (Aliases and
/// functions are not checked.)
pub fn is_command(name: &str) -> bool {
    let path = crate::posix::exec::shell_path();
    is_builtin(name) || !find_files_in(OsStr::new(name), false, path).is_empty()
}
