//! cd and pwd, and the `~` helpers Lisp uses.

use super::builtin_error;
use super::variables::set_var;
use crate::jobs::Jobs;
use nix::libc;
use std::env;
use std::ffi::{OsStr, OsString};
use std::io;
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::MetadataExt;
use std::path::{Component, Path, PathBuf};

/// The current directory as the user sees it: $PWD if it names the current directory (it keeps
/// the symbolic links the user went through), otherwise the physical directory.  Use it to set
/// $PWD when the shell starts, as sh does.
pub(crate) fn logical_pwd() -> Option<PathBuf> {
    if let Some(pwd) = crate::vars::get(OsStr::new("PWD")).map(PathBuf::from)
        && pwd.is_absolute()
        // (One with . or .. isn't kept: POSIX, bash --posix; L30.)
        && !has_dot_names(&pwd)
        && let (Ok(pwd_meta), Ok(dot_meta)) = (std::fs::metadata(&pwd), std::fs::metadata("."))
        && pwd_meta.dev() == dot_meta.dev()
        && pwd_meta.ino() == dot_meta.ino()
    {
        return Some(pwd);
    }
    env::current_dir().ok()
}

/// Does path have a `.` or `..` name in it?
fn has_dot_names(path: &Path) -> bool {
    path.as_os_str()
        .as_bytes()
        .split(|&b| b == b'/')
        .any(|name| name == b"." || name == b"..")
}

/// Make an absolute path canonical as `cd -L` does (POSIX cd, step 8): drop `.` and empty
/// components, and let `..` remove the name before it, which must be a directory (`file/..`
/// is an error, as is a missing name; not checked without check_dirs).  A path that starts with
/// exactly two slashes keeps them.
fn canonical_logical(path: &Path, check_dirs: bool) -> Result<PathBuf, io::Error> {
    let text = path.as_os_str().as_bytes();
    let double = text.starts_with(b"//") && !text.starts_with(b"///");
    let mut names: Vec<&OsStr> = Vec::new();
    for component in path.components() {
        match component {
            Component::RootDir | Component::CurDir | Component::Prefix(_) => {}
            Component::ParentDir => {
                if check_dirs && !names.is_empty() {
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

/// A variable for cd, if it is set and not empty.
fn cd_var(name: &str) -> Option<OsString> {
    crate::vars::get(OsStr::new(name)).filter(|value| !value.is_empty())
}

/// cd, checking (in the shell) that PWD and OLDPWD are not readonly.  lisp: args is just the
/// directory, and $CDPATH is not used (see cd).
pub(super) fn cd_in(args: Vec<OsString>, mut jobs: Option<&mut Jobs>, lisp: bool) -> i32 {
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
        None => match crate::vars::get(OsStr::new("HOME")) {
            // An empty HOME: nothing to do, as bash and dash (L20).
            Some(home) if home.is_empty() => return 0,
            Some(home) => home.into(),
            None => {
                builtin_error("cd", "HOME not set");
                return error;
            }
        },
        Some(dir) if dir == "-" => match cd_var("OLDPWD") {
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
            let dir = if lisp || (jobs.as_deref().is_some_and(Jobs::interactive) && !dir.exists()) {
                cd_expand_all_dots(dir)
            } else {
                dir
            };
            match cdpath_dir(&dir).filter(|_| !lisp) {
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
    let old_pwd = cd_var("PWD")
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
        // A logical path too long for the system (PATH_MAX): the operand, relative to here, as
        // bash does (L15).  $PWD is then the physical directory, as bash (a symbolic link in the
        // operand isn't kept), or the logical path if that can't be had.
        let too_long = |err: &io::Error| err.raw_os_error() == Some(libc::ENAMETOOLONG);
        let by_operand = |err: &io::Error| too_long(err) && target.is_relative();
        let go_by_operand = |logical: Option<PathBuf>| {
            let result = env::set_current_dir(&target);
            (result, env::current_dir().ok().or(logical))
        };
        match canonical_logical(&full, true) {
            Ok(logical) => match env::set_current_dir(&logical) {
                Err(err) if by_operand(&err) => go_by_operand(Some(logical)),
                result => (result, Some(logical)),
            },
            Err(err) if by_operand(&err) => go_by_operand(canonical_logical(&full, false).ok()),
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
            // (Readonly is checked in the shell; Lisp's cd sets them anyway.)
            let set = match jobs.as_deref_mut() {
                Some(jobs) => set_var(jobs, name.into(), value.into()) == 0,
                None => crate::vars::set(OsStr::new(name), value.into(), false).is_ok(),
            };
            if !set {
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
fn cdpath_dir(dir: &Path) -> Option<(PathBuf, bool)> {
    if dir.is_absolute()
        || matches!(
            dir.components().next(),
            Some(Component::CurDir | Component::ParentDir)
        )
    {
        return None;
    }
    let cdpath = cd_var("CDPATH")?;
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

/// pwd [-L|-P]: write the current directory: $PWD if it is right (-L, the default: an absolute
/// path to this directory with no `.` or `..` in it), otherwise (or with -P) the physical path.
pub(super) fn pwd(args: Vec<OsString>) -> i32 {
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
        && let Some(pwd) = crate::vars::get(OsStr::new("PWD")).map(PathBuf::from)
        && pwd.is_absolute()
        && !has_dot_names(&pwd)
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
    let home = crate::vars::get(OsStr::new("HOME"))?;
    let home = home.to_str()?.trim_end_matches('/');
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

/// Takes a PathBuf, if it contains ~ then replaces it with HOME and returns the new PathBuf, else
/// returns path.  If path is not utf-8 then it will not expand ~.
pub fn expand_tilde(path: PathBuf) -> PathBuf {
    if let Some(path_str) = path.to_str() {
        if path_str.contains('~') {
            let home: PathBuf = match crate::vars::get(OsStr::new("HOME")) {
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
    fn logical_paths() {
        // The test makes the directories it needs: the nix build sandbox has no /usr/bin.
        let base = std::env::temp_dir().join(format!("sl-sh-logical-paths-{}", std::process::id()));
        std::fs::create_dir_all(base.join("bin")).expect("make the test's bin dir");
        std::fs::write(base.join("file"), b"").expect("make the test's file");

        // . is dropped and .. removes the name before it, which is a directory.
        assert_eq!(
            canonical_logical(&base.join("./bin/../bin/.."), true).unwrap(),
            base
        );
        assert_eq!(
            canonical_logical(Path::new("/../.."), true).unwrap(),
            PathBuf::from("/")
        );
        // .. after a name that isn't a directory is an error (as cd file/.. in sh).
        assert!(canonical_logical(&base.join("file/.."), true).is_err());
        // A missing name is an error too.
        assert!(canonical_logical(Path::new("/no-such-dir-here/.."), true).is_err());

        let _ = std::fs::remove_dir_all(&base);
    }
}
