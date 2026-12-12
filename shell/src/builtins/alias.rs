//! alias and unalias.

use super::builtin_error;
use crate::jobs::Jobs;
use std::ffi::OsString;
use std::os::unix::ffi::OsStrExt;

/// alias [NAME[=value]...], as in sh.
///
/// NAME=value defines an alias (the value is everything after the first '=').  NAME alone
/// prints the alias.  With no arguments (or -p) print every alias.
pub(super) fn alias(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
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
pub(super) fn unalias(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let mut args = args.into_iter().peekable();
    // The option (-a) or --, before the first operand.
    if let Some(arg) = args.next_if(|arg| arg.len() > 1 && arg.as_bytes()[0] == b'-') {
        match arg.to_string_lossy().as_ref() {
            "--" => {}
            // Every alias: names after it are ignored, as in bash and dash (L18).
            "-a" => {
                jobs.clear_aliases();
                return 0;
            }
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
