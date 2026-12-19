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

/// Is path a file this user may run (checked with the effective ids, as bash and dash: a file
/// with an execute bit only for others isn't one)?
pub(crate) fn executable(path: &Path) -> bool {
    if !path.is_file() {
        return false;
    }
    let Ok(path) = std::ffi::CString::new(path.as_os_str().as_bytes()) else {
        return false;
    };
    // SAFETY: path is a NUL-terminated string that outlives the call, which only reads it.
    unsafe { libc::faccessat(libc::AT_FDCWD, path.as_ptr(), libc::X_OK, libc::AT_EACCESS) == 0 }
}

/// The files a $PATH value (path) has for name (no `/`), in its order: an empty entry is the
/// current directory.
fn path_files<'a>(name: &'a OsStr, path: Option<&'a OsStr>) -> impl Iterator<Item = PathBuf> + 'a {
    path.into_iter().flat_map(env::split_paths).map(move |dir| {
        if dir.as_os_str().is_empty() {
            Path::new(".").join(name)
        } else {
            dir.join(name)
        }
    })
}

/// Where the program name (no `/`) is.
pub(crate) enum Program {
    /// The first file on $PATH this user may run.
    Found(PathBuf),
    /// No such file, but a file of that name that can't be run (exec says why: 126).
    NotRunnable(PathBuf),
    NotFound,
}

/// Look for the program name (no `/`) on path (a $PATH value) as sh does: the first file this
/// user may run, else the first file (as execvp: its exec fails, Permission denied).
pub(crate) fn search_path(name: &OsStr, path: Option<&OsStr>) -> Program {
    let mut first = None;
    for file in path_files(name, path) {
        if executable(&file) {
            return Program::Found(file);
        }
        if first.is_none() && file.is_file() {
            first = Some(file);
        }
    }
    first.map_or(Program::NotFound, Program::NotRunnable)
}

/// The program name (no `/`) runs: where hash remembered it (if it is still there), else
/// looked for on the shell's $PATH and remembered, as bash and dash do (not one found through
/// a relative $PATH entry, which depends on the current directory).
pub(crate) fn find_program(name: &OsStr, jobs: &mut Jobs) -> Program {
    if let Some(path) = jobs.hashed().get(name) {
        if executable(path) {
            return Program::Found(path.clone());
        }
        jobs.hashed_mut().remove(name);
    }
    let program = search_path(name, crate::posix::exec::shell_path().as_deref());
    if let Program::Found(path) = &program
        && path.is_absolute()
    {
        jobs.hashed_mut().insert(name.to_owned(), path.clone());
    }
    program
}

/// find_files on path (a $PATH value).
pub(crate) fn find_files_in(name: &OsStr, all: bool, path: Option<OsString>) -> Vec<PathBuf> {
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
    let mut files = path_files(name, path.as_deref()).filter(|path| executable(path));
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

#[cfg(test)]
mod tests {
    use super::*;

    /// A $PATH set from outside the shell's assignments (slosh's set-env) still makes hash
    /// forget what it found: the next lookup searches the new $PATH.
    #[test]
    fn hash_forgets_on_any_path_change() {
        let dir = std::env::temp_dir().join(format!("shell-hash-test-{}", std::process::id()));
        let (d1, d2) = (dir.join("d1"), dir.join("d2"));
        for d in [&d1, &d2] {
            std::fs::create_dir_all(d).unwrap();
            let file = d.join("prog");
            std::fs::write(&file, "#!/bin/sh\n").unwrap();
            std::fs::set_permissions(&file, std::os::unix::fs::PermissionsExt::from_mode(0o755))
                .unwrap();
        }
        let mut jobs = Jobs::new(false);
        let name = OsStr::new("prog");
        crate::vars::set_exported("PATH", d1.to_str().unwrap()).unwrap();
        assert!(matches!(find_program(name, &mut jobs), Program::Found(p) if p.starts_with(&d1)));
        assert!(jobs.hashed().contains_key(name));
        crate::vars::set_exported("PATH", d2.to_str().unwrap()).unwrap();
        assert!(jobs.hashed().is_empty());
        assert!(matches!(find_program(name, &mut jobs), Program::Found(p) if p.starts_with(&d2)));
        crate::vars::unset_exported("PATH").unwrap();
        assert!(jobs.hashed().is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }
}
