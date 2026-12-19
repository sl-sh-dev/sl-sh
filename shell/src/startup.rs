//! Starting a POSIX shell: what slosh does in POSIX-first mode (started as `sh`, or `--posix`)
//! and what the small `shell` program does.  Startup files, the prompts, the signals of an
//! interactive shell, and the environment a shell sets up for itself.
use crate::config::Config;
use crate::jobs::Jobs;
use crate::options::Opt;
use crate::platform::{Platform, Sys};
use crate::posix::exec::expand_quietly;
use crate::signals;
use crate::vars;
use nix::libc;
use nix::sys::signal::{self, SigHandler, Signal};
use std::ffi::OsStr;
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};

/// `$PATH` for a shell started without one (as dash: the usual places).
pub(crate) const DEFAULT_PATH: &str =
    "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin";

/// $IFS when the shell starts: space, tab and newline.
pub(crate) const DEFAULT_IFS: &str = " \t\n";

/// Was the shell started setuid or setgid (real and effective ids that differ)?  See init.
static STARTED_PRIVILEGED: AtomicBool = AtomicBool::new(false);

/// Was the shell started setuid or setgid?  Then it reads no startup files (see
/// read_startup_files; slosh: no init.slosh), as bash, even after giving up its privileges.
pub fn started_privileged() -> bool {
    STARTED_PRIVILEGED.load(Ordering::Relaxed)
}

/// Set up a shell, after crate::config::get_config read its command line.  First, a shell
/// started setuid or setgid sets its effective user and group ids to the real ones, unless it
/// has -p (as bash and dash): what it runs, and the startup files and environment it trusts,
/// are its caller's.  Then its variables (see init_vars), then the options given on the command
/// line (`-o` alone lists them, as bash and dash do, then goes on).
pub fn init(config: &Config, jobs: &mut Jobs) {
    let privileged = Sys::ids_differ();
    STARTED_PRIVILEGED.store(privileged, Ordering::Relaxed);
    let keep = config
        .options
        .iter()
        .rev()
        .find(|(opt, _)| *opt == Opt::Privileged)
        .is_some_and(|(_, on)| *on);
    if privileged && !keep && !drop_privileges() {
        // Not with privileges that weren't asked for.
        std::process::exit(2);
    }
    init_vars(privileged);
    // The prompts are variables, not exported, as bash: PS4 always, PS1 and PS2 in an
    // interactive shell (a script may test PS1), so `PS1="(x) $PS1"` keeps the default (L30).
    let set_default = |name: &str, value: &str| {
        if !vars::is_set(OsStr::new(name)) {
            let _ = vars::set(OsStr::new(name), value.into(), false);
        }
    };
    set_default("PS4", "+ ");
    if config.interactive || config.interactive_on_tty() {
        set_default("PS1", default_ps1());
        set_default("PS2", "> ");
    }
    for (opt, on) in &config.options {
        // (See Jobs::defer_monitor.)
        if *opt == Opt::Privileged {
            // Only the last -p or +p counts, and it was dealt with above: `+p -p` keeps the
            // privileges (set_option's +p would drop them).
            jobs.set_option_bit(Opt::Privileged, keep);
        } else if *opt == Opt::Monitor && config.interactive_on_tty() {
            jobs.defer_monitor(*on);
        } else {
            jobs.set_option(*opt, *on);
        }
    }
    if let Some(plus) = config.list_options {
        crate::builtins::print_options(jobs, !plus);
    }
}

/// The variables a shell sets up when it starts, exported (so the commands it runs get them)
/// if they came from the environment:
/// - `$PATH` if it is unset (exported).
/// - `$PWD` (exported): an inherited one is kept if it names the current directory, since it
///   keeps symbolic links, as sh does.
/// - `$IFS`: space, tab and newline.  One from the environment is not used (as dash and bash; a
///   script shouldn't split words as its caller chose).
/// - `$OPTIND`: 1 (POSIX 2.5.3), even if the environment had another value.
/// - `$PPID`: the shell's parent (a subshell's is the same, as sh).
/// - `$PS4` from the environment is not used by a shell running as root or started setuid or
///   setgid (as bash 4.4+): `set -x` expands it, running any `$(...)` in it.  Nor is `$CDPATH`
///   in one started setuid or setgid (as bash).
fn init_vars(privileged: bool) {
    let set = |name: &str, value: std::ffi::OsString, export: bool| {
        let _ = vars::set(OsStr::new(name), value, export);
    };
    if privileged || Sys::effective_uid() == 0 {
        let _ = vars::unset(OsStr::new("PS4"));
    }
    if privileged {
        let _ = vars::unset(OsStr::new("CDPATH"));
    }
    // A PATH of the shell's own isn't exported (bash and dash): a program gets none, as it
    // would from the shell's parent.
    if !vars::is_set(OsStr::new("PATH")) {
        set("PATH", DEFAULT_PATH.into(), false);
    }
    if let Some(dir) = crate::builtins::logical_pwd() {
        set("PWD", dir.into(), true);
    }
    set("IFS", DEFAULT_IFS.into(), false);
    set("OPTIND", "1".into(), false);
    // $LINENO counts lines (as bash): an inherited value doesn't stop it (dash keeps it).
    let _ = vars::unset(OsStr::new("LINENO"));
    // SHLVL counts nested shells, as bash: one more than inherited (dash doesn't count).
    let level = shell_level(1);
    set("SHLVL", level.to_string().into(), true);
    let ppid = std::os::unix::process::parent_id().to_string();
    set("PPID", ppid.into(), false);
}

/// $SHLVL plus change, as bash: 0 if it isn't a number, never below 0, and back to 1 (with a
/// warning) at 1000 and up.
pub(crate) fn shell_level(change: i64) -> i64 {
    let old = vars::get(OsStr::new("SHLVL"))
        .and_then(|value| value.to_str()?.trim().parse::<i64>().ok())
        .unwrap_or(0);
    let level = old.saturating_add(change).max(0);
    if level >= 1000 {
        errln!(
            "{}: warning: shell level ({level}) too high, resetting to 1",
            crate::shell_name()
        );
        return 1;
    }
    level
}

/// A program is about to replace the shell: it is a level lower, as bash counts it.  `tail`:
/// the last command of the shell's text (-c, a subshell, `$(...)`), which bash counts
/// anywhere; otherwise the exec built-in, which it counts except in a `( )` subshell.  SHLVL is
/// set and exported even if it was unset (bash).  What it was, to put back with restore_level
/// if the exec fails.
pub(crate) fn leave_level(jobs: &Jobs, tail: bool) -> Option<Option<vars::Var>> {
    if !tail && jobs.in_parens() {
        return None;
    }
    let name = OsStr::new("SHLVL");
    let old = vars::var(name);
    // (A readonly SHLVL stays as it is.)
    let _ = vars::set(name, shell_level(-1).to_string().into(), true);
    Some(old)
}

/// The exec failed: $SHLVL as it was (see leave_level).
pub(crate) fn restore_level(old: Option<Option<vars::Var>>) {
    if let Some(old) = old {
        vars::put(OsStr::new("SHLVL"), old);
    }
}

/// -i without a terminal: an interactive shell, as sh -i.  Errors don't end it; SIGINT,
/// SIGTERM and SIGQUIT don't kill it; `$-` has i.  Job control only with -m.
pub fn interactive_without_terminal(jobs: &mut Jobs) {
    jobs.set_interactive(true);
    interactive_signals(jobs.option(Opt::Monitor));
}

/// The shell is done, with status: collect the jobs that finished, run the EXIT trap and write
/// what is buffered.  The status to exit with (the trap can change it).
pub fn finish(status: i32, jobs: &mut Jobs) -> i32 {
    jobs.reap_procs();
    let status = crate::traps::run_exit_trap(status, jobs);
    let _ = std::io::Write::flush(&mut std::io::stdout());
    status
}

/// Read the startup files of a POSIX shell, as sh does: a login shell runs `/etc/profile` then
/// `$HOME/.profile`; then an interactive one runs the file `$ENV` names (after parameter
/// expansion; only if the real and effective user and group are the same, as POSIX says).  A
/// file that doesn't exist is skipped.  A shell started setuid or setgid reads none (as bash).
pub fn read_startup_files(login: bool, interactive: bool, jobs: &mut Jobs) {
    if started_privileged() {
        return;
    }
    if login {
        source_if_exists(OsStr::new("/etc/profile"), jobs);
        if let Some(home) = vars::get(OsStr::new("HOME")) {
            // Joined as text, as sh: HOME="" is /.profile, not .profile here.
            let mut profile = home;
            profile.push("/.profile");
            source_if_exists(&profile, jobs);
        }
    }
    if interactive
        && !Sys::ids_differ()
        && let Some(file) = crate::posix::expand::param_value(jobs, "ENV")
    {
        let file = expand_quietly(&file, jobs);
        if !file.is_empty() {
            source_if_exists(OsStr::new(&file), jobs);
        }
    }
}

/// Set the effective user and group ids to the real ones (see init, and `set +p`), or say why
/// that failed (false).
pub(crate) fn drop_privileges() -> bool {
    match Sys::drop_privileges() {
        Ok(()) => true,
        Err(err) => {
            errln!(
                "{}: can't set the user and group ids to the real ones: {err}",
                crate::msg_prefix()
            );
            false
        }
    }
}

/// `. file` if file is there.  The name must have a '/' so `.` doesn't look in `$PATH`.
fn source_if_exists(file: &OsStr, jobs: &mut Jobs) {
    use std::os::unix::ffi::OsStrExt;
    if Path::new(file).is_file() {
        let mut path = std::ffi::OsString::new();
        if !file.as_bytes().contains(&b'/') {
            path.push("./");
        }
        path.push(file);
        crate::posix::exec::source(&path, Vec::new(), jobs);
    }
}

/// Which prompt to show.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PromptKind {
    /// `$PS1`, before a command.
    Primary,
    /// `$PS2`, before each line that continues a command.
    Continuation,
}

/// Ctrl-D at the primary prompt with `set -o ignoreeof`: say how to leave and keep reading
/// (true), as sh.  As bash, ten in a row are ignored (eofs counts them) and the next exits,
/// so input that is really gone doesn't loop forever.
pub fn ignore_eof(jobs: &Jobs, eofs: &mut u32) -> bool {
    if !jobs.option(crate::options::Opt::Ignoreeof) || *eofs >= 10 {
        return false;
    }
    *eofs += 1;
    errln!("Use \"exit\" to leave the shell.");
    true
}

/// $PS1 when it isn't set: `$ `, or `# ` for root.
fn default_ps1() -> &'static str {
    if Sys::effective_uid() == 0 {
        "# "
    } else {
        "$ "
    }
}

/// The prompt to show, as sh makes it: `$PS1` (default `$ ` , or `# ` for root) or `$PS2`
/// (default `> `), expanded (parameters, `$(...)`, `$((...))`).  In `$PS1`, `!` is the number
/// the next command will have in the history (history_number), `!!` a `!`.
pub fn prompt(kind: PromptKind, history_number: usize, jobs: &mut Jobs) -> String {
    let (name, default) = match kind {
        PromptKind::Primary => ("PS1", default_ps1()),
        PromptKind::Continuation => ("PS2", "> "),
    };
    let Some(text) = crate::posix::expand::param_value(jobs, name) else {
        return default.to_string();
    };
    let text = if kind == PromptKind::Primary {
        history_bangs(&text, history_number)
    } else {
        text
    };
    expand_quietly(&text, jobs)
}

/// `!` in `$PS1` is the history number, `!!` a `!` (POSIX).
fn history_bangs(text: &str, number: usize) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars().peekable();
    while let Some(ch) = chars.next() {
        if ch == '!' {
            if chars.peek() == Some(&'!') {
                chars.next();
                out.push('!');
            } else {
                out.push_str(&number.to_string());
            }
        } else {
            out.push(ch);
        }
    }
    out
}

/// Make the shell interactive on its terminal (stdin) with job control: its own process
/// group in the foreground, the interactive signals, `$-` with i and m.  Before the startup
/// files are read, so they run in the shell sh -i is (Ctrl-C doesn't kill it, `$-` has i).
pub fn interactive_tty(jobs: &mut Jobs) {
    let job_control = crate::run::setup_shell_tty(crate::platform::STDIN_FILENO);
    jobs.set_interactive(true);
    if job_control {
        jobs.set_job_control(true);
        jobs.set_option(crate::options::Opt::Monitor, true);
        jobs.cap_term();
    }
    if let Some(on) = jobs.take_deferred_monitor() {
        jobs.set_option(crate::options::Opt::Monitor, on);
    }
}

/// Set up the signals of an interactive shell, as sh does: SIGINT is caught (Ctrl-C stops the
/// command, not the shell), SIGTERM and SIGQUIT are ignored; with job control also the stop
/// signals (TSTP, TTIN, TTOU).  What the shell runs gets the default actions (see
/// reset_child_signals).  Not for a signal ignored when the shell started in a non-interactive
/// shell; an interactive one takes them all.
pub fn interactive_signals(job_control: bool) {
    signals::forget_entry_ignored();
    let mut ignored = vec![Signal::SIGTERM, Signal::SIGQUIT];
    if job_control {
        signals::take_stop_signals();
        ignored.extend([Signal::SIGTSTP, Signal::SIGTTIN, Signal::SIGTTOU]);
    }
    for sig in ignored {
        // Safety: setting a signal's action to ignore.
        let _ = unsafe { signal::signal(sig, SigHandler::SigIgn) };
    }
    if !signals::install_sigint_handler() {
        std::process::exit(1)
    }
}

/// Ignore SIGPIPE again (for Lisp code, which sees a closed pipe as an error), unless a trap
/// set it; see default_sigpipe.
pub fn ignore_sigpipe(jobs: &mut Jobs) {
    if !jobs.traps().has_trap(libc::SIGPIPE) {
        // Safety: setting a signal's action to ignore.
        let _ = unsafe { signal::signal(Signal::SIGPIPE, SigHandler::SigIgn) };
    }
}

/// default_sigpipe, unless a trap set SIGPIPE.
pub fn shell_sigpipe(jobs: &mut Jobs) {
    if !jobs.traps().has_trap(libc::SIGPIPE) {
        default_sigpipe();
    }
}

/// Let SIGPIPE end the shell, as it does sh: a shell writing to a pipe nobody reads (`slosh -c
/// 'while :; do umask; done' | head -1`) must stop.  The Rust runtime ignores it before main;
/// this puts back the default, unless it was ignored when the shell started (see
/// signals::save_startup_signals).
pub fn default_sigpipe() {
    if !signals::ignored_at_startup(libc::SIGPIPE) {
        // Safety: setting a signal's action to the default.
        let _ = unsafe { signal::signal(Signal::SIGPIPE, SigHandler::SigDfl) };
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bangs() {
        assert_eq!(history_bangs("! $ ", 12), "12 $ ");
        assert_eq!(history_bangs("!! !!!", 3), "! !3");
        assert_eq!(history_bangs("plain", 3), "plain");
    }
}
