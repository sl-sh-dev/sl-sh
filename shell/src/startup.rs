//! Starting a POSIX shell: what slosh does in POSIX-first mode (started as `sh`, or `--posix`)
//! and what the small `shell` program does.  Startup files, the prompts, the signals of an
//! interactive shell, and the environment a shell sets up for itself.
use crate::jobs::Jobs;
use crate::platform::{Platform, Sys};
use crate::posix::exec::expand_quietly;
use crate::signals;
use nix::libc;
use nix::sys::signal::{self, SigHandler, Signal};
use std::env;
use std::path::Path;

/// `$PATH` for a shell started without one (as dash: the usual places).
pub(crate) const DEFAULT_PATH: &str =
    "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin";

/// Set up the environment a shell needs: `$PATH` if it is unset, and `$PWD` (an inherited one
/// is kept if it names the current directory: it keeps symbolic links, as sh does).
/// Exported, so the commands the shell runs get them too.  Call at startup, before any threads.
pub fn init_env() {
    if env::var_os("PATH").is_none() {
        // Safety: at startup, before the shell starts threads.
        unsafe { env::set_var("PATH", DEFAULT_PATH) };
    }
    if let Some(dir) = crate::builtins::logical_pwd() {
        // Safety: as above.
        unsafe { env::set_var("PWD", dir) };
    }
    // $IFS from the environment is not used (as dash and bash; a script shouldn't split words
    // as its caller chose).
    if env::var_os("IFS").is_some() {
        // Safety: as above.
        unsafe { env::set_var("IFS", DEFAULT_IFS) };
    }
}

/// $IFS when the shell starts: space, tab and newline.
pub(crate) const DEFAULT_IFS: &str = " \t\n";

/// Set the shell variables a shell starts with (after init_env): $IFS and $OPTIND (POSIX 2.5.3).
pub fn init_vars(jobs: &mut Jobs) {
    if env::var_os("IFS").is_none() {
        jobs.set_local_var("IFS".into(), DEFAULT_IFS.into());
    }
    // OPTIND starts at 1 (POSIX), even if the environment had another value.
    if env::var_os("OPTIND").is_some() {
        // Safety: startup, before the shell runs anything (one thread).
        unsafe { env::set_var("OPTIND", "1") };
    } else {
        jobs.set_local_var("OPTIND".into(), "1".into());
    }
}

/// Read the startup files of a POSIX shell, as sh does: a login shell runs `/etc/profile` then
/// `~/.profile`; then an interactive one runs the file `$ENV` names (after parameter
/// expansion; only if the real and effective user and group are the same, as POSIX says).  A
/// file that doesn't exist is skipped.
pub fn read_startup_files(login: bool, interactive: bool, jobs: &mut Jobs) {
    if login {
        source_if_exists("/etc/profile", jobs);
        if let Some(home) = env::var_os("HOME") {
            let profile = Path::new(&home).join(".profile");
            source_if_exists(&profile.to_string_lossy(), jobs);
        }
    }
    if interactive
        && Sys::current_uid() == Sys::effective_uid()
        && unsafe { nix::libc::getgid() == nix::libc::getegid() }
        && let Some(file) = crate::posix::expand::param_value(jobs, "ENV")
    {
        let file = expand_quietly(&file, jobs);
        if !file.is_empty() {
            source_if_exists(&file, jobs);
        }
    }
}

/// `. file` if file is there.  The name must have a '/' so `.` doesn't look in `$PATH`.
fn source_if_exists(file: &str, jobs: &mut Jobs) {
    if Path::new(file).is_file() {
        let file = if file.contains('/') {
            file.to_string()
        } else {
            format!("./{file}")
        };
        crate::posix::exec::source(&file, Vec::new(), jobs);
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

/// The prompt to show, as sh makes it: `$PS1` (default `$ ` , or `# ` for root) or `$PS2`
/// (default `> `), expanded (parameters, `$(...)`, `$((...))`).  In `$PS1`, `!` is the number
/// the next command will have in the history (history_number), `!!` a `!`.
pub fn prompt(kind: PromptKind, history_number: usize, jobs: &mut Jobs) -> String {
    let (name, default) = match kind {
        PromptKind::Primary => (
            "PS1",
            if Sys::effective_uid() == 0 {
                "# "
            } else {
                "$ "
            },
        ),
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
