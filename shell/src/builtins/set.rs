//! set and shift: the options and the positional parameters.

use super::{builtin_error, builtin_warning, is_var_name, number_operand, sh_quote};
use crate::jobs::Jobs;
use std::ffi::OsString;

/// set an option.  -n is ignored by an interactive shell (as bash): it would stop its
/// subshells and $(...), which aren't interactive, from running anything.
fn set_option(jobs: &mut Jobs, opt: crate::options::Opt, on: bool) {
    if opt != crate::options::Opt::Noexec || !jobs.interactive() {
        jobs.set_option(opt, on);
    }
}

/// set: with no arguments, print the shell variables (and environment variables) so they can
/// be read back.  `set [--] args` replaces the positional parameters.  `set -e`, `set +e`,
/// `set -o pipefail` ... turn options on and off (see crate::options).
pub(super) fn set(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    if args.is_empty() {
        for (name, var) in crate::vars::sorted(|var| var.value.is_some()) {
            if let (Some(name), Some(value)) = (name.to_str(), var.value)
                && is_var_name(name)
            {
                outln!("{name}={}", sh_quote(&value.to_string_lossy()));
            }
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
pub(super) fn shift(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let args = super::operands(args);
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
