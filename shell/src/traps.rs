//! trap: commands run when the shell gets a signal or exits (POSIX 2.14 trap).
//!
//! A trapped signal's handler only records it (signals::catch_signal); its command runs at the
//! next safe point: after a pipeline (exec::run_pipeline), at the prompt, or when it interrupts
//! wait or read.  The EXIT trap runs when the shell exits (exit, set -e, the end of a script or
//! -c, Ctrl-D) or a subshell ends.

use std::collections::{BTreeMap, HashMap};
use std::ffi::OsString;

use nix::libc;

use crate::builtins::{builtin_error, builtin_warning, sh_quote};
use crate::jobs::Jobs;
use crate::platform::{Platform, Sys};
use crate::signals;

/// The shell's traps, kept in Jobs.  0 is EXIT.
#[derive(Default)]
pub(crate) struct Traps {
    /// The command for each trapped condition; "" is ignored.
    actions: BTreeMap<i32, String>,
    /// How each signal was handled before its first trap, and whether its children kept it
    /// ignored: trap - puts that back.
    saved: HashMap<i32, (libc::sigaction, bool)>,
    /// In a subshell, the traps of the shell it came from: `trap` lists them until one is
    /// changed, so `$(trap)` shows the shell's traps (as bash).
    listing: Option<BTreeMap<i32, String>>,
    /// While a trap command runs: $? from before it, and the function depth then (for exit and
    /// return without a status, see exit_status).
    context: Option<(i32, usize)>,
}

impl Traps {
    /// The actions of the traps set (the empty string for an ignored condition).
    pub(crate) fn actions(&self) -> impl Iterator<Item = &String> {
        self.actions.values()
    }

    /// Is a trap (a command, or ignoring) set for sig?
    pub(crate) fn has_trap(&self, sig: i32) -> bool {
        self.actions.contains_key(&sig)
    }

    /// In a new subshell (a forked child): the traps with a command are reset (their handlers
    /// were reset in the child), the ignored ones stay.
    pub(crate) fn enter_subshell(&mut self) {
        signals::forget_traps();
        self.context = None;
        // What trap - puts back is what a child of the shell gets (see reset_child_signals),
        // not the shell's own action (an interactive shell's SIGINT handler, its ignored
        // SIGQUIT).
        for (action, kept) in self.saved.values_mut() {
            *action = signals::default_action();
            if *kept {
                action.sa_sigaction = libc::SIG_IGN;
            }
        }
        if self.actions.values().all(String::is_empty) {
            return;
        }
        let all = self.actions.clone();
        for (sig, action) in &all {
            if !action.is_empty() {
                // Its handler is the default now: trap - puts that back, not the shell's.
                self.saved.remove(sig);
                self.actions.remove(sig);
            }
        }
        self.listing = Some(all);
    }

    /// This subshell is a background list that ignores sig (SIGINT, SIGQUIT): trap - ignores
    /// it again, whatever was saved before a trap the shell set.
    pub(crate) fn ignored_by_list(&mut self, sig: i32) {
        if let Some((action, kept)) = self.saved.get_mut(&sig) {
            action.sa_sigaction = libc::SIG_IGN;
            *kept = true;
        }
    }

    /// The status exit (return, if return) without one uses: $?, except that one that ends a
    /// trap command uses $? from before the trap ran (POSIX exit, return).
    pub(crate) fn exit_status(&self, last_status: i32, return_depth: Option<usize>) -> i32 {
        match (self.context, return_depth) {
            (Some((status, _)), None) => status,
            (Some((status, depth)), Some(now)) if depth == now => status,
            _ => last_status,
        }
    }
}

/// What trap does with a condition.
enum Action {
    Reset,
    Ignore,
    Run(String),
}

/// The condition named by spec: EXIT or 0, or a signal (INT, SIGINT, int, 2).
fn condition(spec: &str) -> Option<i32> {
    // (0, 00 ...: as bash and dash, L20.)
    if spec.eq_ignore_ascii_case("EXIT") || (!spec.is_empty() && spec.bytes().all(|b| b == b'0')) {
        return Some(0);
    }
    Sys::signal_number(spec).filter(|sig| *sig > 0)
}

/// The name trap shows for a condition: EXIT, INT, ...
fn condition_name(sig: i32) -> String {
    if sig == 0 {
        return "EXIT".into();
    }
    Sys::signal_names()
        .into_iter()
        .find(|(num, _)| *num == sig)
        .map(|(_, name)| name)
        .unwrap_or_else(|| sig.to_string())
}

/// trap [-lp] [[action] condition ...], as POSIX and bash: no operands lists the traps (as
/// commands); an action of - (or none, with conditions only) resets each condition, '' ignores
/// it, and a command runs when it happens.  -p lists (the conditions given), -l lists the
/// signals.
pub(crate) fn trap(args: Vec<OsString>, jobs: &mut Jobs) -> i32 {
    let args: Vec<String> = args
        .iter()
        .map(|arg| arg.to_string_lossy().into_owned())
        .collect();
    let mut rest = args.as_slice();
    let mut print = false;
    while let [opt, more @ ..] = rest {
        match opt.as_str() {
            "--" => {
                rest = more;
                break;
            }
            "-p" => print = true,
            "-l" => {
                crate::builtins::print_signal_table();
                return 0;
            }
            opt if opt.len() > 1 && opt.starts_with('-') => {
                builtin_error("trap", format!("{opt}: invalid option"));
                errln!("trap: usage: trap [-lp] [[action] condition ...]");
                return 2;
            }
            _ => break,
        }
        rest = more;
    }
    if print || rest.is_empty() {
        return list(rest, print, jobs);
    }
    // A first operand that is a number (or the only operand) is a condition: reset them all.
    let (action, conditions) = match rest {
        [first, ..] if !first.is_empty() && first.bytes().all(|b| b.is_ascii_digit()) => {
            (Action::Reset, rest)
        }
        [_] => (Action::Reset, rest),
        [first, conditions @ ..] => (
            match first.as_str() {
                "-" => Action::Reset,
                "" => Action::Ignore,
                command => Action::Run(command.to_string()),
            },
            conditions,
        ),
        [] => unreachable!("no operands lists the traps"),
    };
    let mut status = 0;
    for spec in conditions {
        match condition(spec) {
            Some(sig) => {
                if let Err(err) = set(sig, &action, jobs) {
                    builtin_warning("trap", format!("{spec}: {}", err.desc()));
                    status = 1;
                }
            }
            None => {
                builtin_warning("trap", format!("{spec}: invalid signal specification"));
                status = 1;
            }
        }
    }
    status
}

/// Print the traps (those of conditions, or all) as commands that set them again.  With -p
/// (all), conditions with the default action are printed too (`trap -- - INT`), so the output
/// puts every condition back as it was (POSIX 2024).
fn list(conditions: &[String], all: bool, jobs: &mut Jobs) -> i32 {
    let traps = jobs.traps();
    let actions = traps.listing.as_ref().unwrap_or(&traps.actions);
    let mut status = 0;
    let mut wanted = Vec::new();
    for spec in conditions {
        match condition(spec) {
            Some(sig) => wanted.push(sig),
            None => {
                builtin_warning("trap", format!("{spec}: invalid signal specification"));
                status = 1;
            }
        }
    }
    if all {
        if conditions.is_empty() {
            wanted = std::iter::once(0)
                .chain(Sys::signal_names().into_iter().map(|(sig, _)| sig))
                .collect();
            wanted.sort_unstable();
            wanted.dedup();
        }
        for sig in wanted {
            let action = actions
                .get(&sig)
                .map_or("-".to_string(), |action| sh_quote(action));
            outln!("trap -- {action} {}", condition_name(sig));
        }
        return status;
    }
    for (sig, action) in actions {
        if conditions.is_empty() || wanted.contains(sig) {
            outln!("trap -- {} {}", sh_quote(action), condition_name(*sig));
        }
    }
    status
}

/// Set what happens for condition sig.
fn set(sig: i32, action: &Action, jobs: &mut Jobs) -> Result<(), nix::errno::Errno> {
    let interactive = jobs.interactive();
    let traps = jobs.traps();
    traps.listing = None;
    // Nor is a signal that was ignored when a non-interactive shell started: it stays ignored
    // (POSIX), and is listed so (as bash).
    if sig != 0 && !interactive && signals::ignored_on_entry(sig) {
        if !matches!(action, Action::Reset) {
            traps.actions.insert(sig, String::new());
        }
        return Ok(());
    }
    // KILL and STOP can't be caught or ignored; as sh, that is not an error, and as bash the
    // trap is kept and listed (L20).  Like EXIT, they have no handler.
    if sig == 0 || sig == libc::SIGKILL || sig == libc::SIGSTOP {
        match action {
            Action::Reset => traps.actions.remove(&sig),
            Action::Ignore => traps.actions.insert(sig, String::new()),
            Action::Run(command) => traps.actions.insert(sig, command.clone()),
        };
        return Ok(());
    }
    traps.saved.entry(sig).or_insert_with(|| {
        let action = signals::signal_action(sig);
        // In an interactive shell and its subshells (ignored_on_entry is cleared then), trap -
        // gives the default for a signal ignored when the shell started, not the ignoring
        // (POSIX lets an interactive shell change that); except the interactive shell's own
        // (SIGINT, SIGTERM ...), which stay as it set them.
        // An asynchronous list's ignored SIGINT and SIGQUIT stay ignored after trap -, as in
        // bash and dash (the else below: they are kept ignored).
        if signals::ignored_at_startup(sig) && !signals::ignored_on_entry(sig) {
            if action.sa_sigaction == libc::SIG_IGN && !(interactive && interactive_own(sig)) {
                (signals::default_action(), false)
            } else {
                (action, false)
            }
        } else {
            (action, signals_kept_ignored(sig))
        }
    });
    match action {
        Action::Reset => {
            if let Some((old, kept)) = traps.saved.remove(&sig) {
                signals::set_signal_action(sig, &old);
                signals::set_kept_ignored(sig, kept);
            }
            traps.actions.remove(&sig);
        }
        Action::Ignore => {
            signals::ignore_signal(sig)?;
            // Ignored in what it starts too, as sh.
            signals::set_kept_ignored(sig, true);
            traps.actions.insert(sig, String::new());
        }
        Action::Run(command) => {
            signals::catch_signal(sig)?;
            // A child gets the default action (exec resets a caught signal, and so does fork's
            // child, see reset_child_signals).
            signals::set_kept_ignored(sig, false);
            traps.actions.insert(sig, command.clone());
        }
    }
    Ok(())
}

/// The signals an interactive shell sets up itself (see startup::interactive_signals and
/// run::setup_shell_tty).
fn interactive_own(sig: i32) -> bool {
    matches!(
        sig,
        libc::SIGINT
            | libc::SIGQUIT
            | libc::SIGTERM
            | libc::SIGTSTP
            | libc::SIGTTIN
            | libc::SIGTTOU
    )
}

fn signals_kept_ignored(sig: i32) -> bool {
    nix::sys::signal::Signal::try_from(sig).is_ok_and(signals::kept_ignored)
}

/// Run the commands of the trapped signals that came (those that came before this call; a
/// signal's trap doesn't run while it is running already).
pub fn run_pending(jobs: &mut Jobs) {
    for sig in signals::take_pending_traps() {
        let Some(action) = jobs.traps().actions.get(&sig).cloned() else {
            continue;
        };
        if action.is_empty() {
            continue;
        }
        signals::set_trap_running(sig, true);
        let jump = jobs.jump();
        jobs.set_jump(None);
        run_action(&action, jobs);
        if jobs.jump().is_none() {
            jobs.set_jump(jump);
        }
        signals::set_trap_running(sig, false);
        if sig == libc::SIGCHLD {
            // The trap's own commands ended (echo is a program): that is not news, and would
            // run the trap again and again.
            signals::clear_pending(sig);
        }
    }
}

/// run_pending, while the shell waits for more of its input (a pipe, a FIFO): the trap runs
/// then, before the next command comes (bash and dash run it when that command has been
/// read, still before it).  True if it had an error that ends a script (an expansion error,
/// a special built-in's): the shell is then marked aborted (see Jobs::take_aborted), with
/// `$?` the error's status, so the reader stops instead of running the next command.
pub fn run_pending_at_read(jobs: &mut Jobs) -> bool {
    run_pending(jobs);
    if jobs.jump() == Some(crate::jobs::Jump::Abort) {
        jobs.set_jump(None);
        jobs.set_aborted();
        true
    } else {
        false
    }
}

/// Run a trap's command, as eval does.  $? is the same before and after it, and exit or
/// return without a status in it use that $? (see Traps::exit_status).  set -e applies in it
/// wherever the signal came (in an if condition, say).  A break, continue or return in it (or
/// an error that ends a script) acts where the shell was; the shell exits with that error's
/// status.
fn run_action(action: &str, jobs: &mut Jobs) {
    let status = jobs.last_status();
    let depth = jobs.function_depth();
    let context = jobs.traps().context.replace((status, depth));
    let ignored = jobs.take_errexit_ignored();
    let result = crate::posix::exec::eval_text(action, jobs);
    jobs.restore_errexit_ignored(ignored);
    jobs.traps().context = context;
    let aborted = jobs.jump() == Some(crate::jobs::Jump::Abort);
    jobs.set_last_status(if aborted { result } else { status });
}

/// The shell (or a subshell) is exiting with status: run the EXIT trap (once).  Returns the
/// status to exit with (an exit in the trap exits with its own).
pub fn run_exit_trap(status: i32, jobs: &mut Jobs) -> i32 {
    let Some(action) = jobs.traps().actions.remove(&0) else {
        return status;
    };
    if !action.is_empty() {
        jobs.set_last_status(status);
        jobs.set_jump(None);
        run_action(&action, jobs);
        if jobs.jump() == Some(crate::jobs::Jump::Abort) {
            // An error that ends a script (set <nofile).
            return jobs.last_status();
        }
    }
    status
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn conditions() {
        assert_eq!(condition("EXIT"), Some(0));
        assert_eq!(condition("exit"), Some(0));
        assert_eq!(condition("0"), Some(0));
        assert_eq!(condition("INT"), Some(libc::SIGINT));
        assert_eq!(condition("SIGINT"), Some(libc::SIGINT));
        assert_eq!(condition("int"), Some(libc::SIGINT));
        assert_eq!(condition("15"), Some(libc::SIGTERM));
        assert_eq!(condition("FOO"), None);
        assert_eq!(condition(""), None);
        assert_eq!(condition("-1"), None);
        assert_eq!(condition_name(0), "EXIT");
        assert_eq!(condition_name(libc::SIGUSR1), "USR1");
    }
}
