use crate::jobs::{Job, JobStatus, Jobs};
use crate::platform::{FileDesc, Platform, Sys};
use crate::signals::{install_sigint_handler, mask_signals};
use std::io;
use std::sync::atomic::{AtomicI32, Ordering};

/// Set up an interactive shell on its terminal: in the foreground, in its own process group,
/// with the terminal, and its signals.  Returns whether it can have job control (false if the
/// terminal can't be had; the shell is still interactive).
pub(crate) fn setup_shell_tty(shell_terminal: FileDesc) -> bool {
    // An interactive shell can trap what was ignored when it started.
    crate::signals::forget_entry_ignored();
    if !Sys::terminal_foreground(shell_terminal) {
        crate::startup::interactive_signals(false);
        if !install_sigint_handler() {
            std::process::exit(1)
        }
        return false;
    }

    mask_signals();

    // The terminal goes back to the process group the shell started in when it exits (as dash
    // and bash), or whoever ran it can't use it again.
    let started_in = nix::unistd::getpgrp().as_raw();
    if started_in != nix::unistd::getpid().as_raw()
        && STARTED_PGRP.swap(started_in, Ordering::Relaxed) == 0
    {
        SHELL_PID.store(nix::unistd::getpid().as_raw(), Ordering::Relaxed);
        // Safety: give_back_terminal only makes libc calls.
        unsafe { nix::libc::atexit(give_back_terminal) };
    }
    if let Err(err) = Sys::set_self_pgroup() {
        errln!("Couldn't put the shell in its own process group: {}\n", err)
    }
    /* Grab control of the terminal.  */
    let grabbed = match Sys::grab_terminal(shell_terminal) {
        Ok(()) => {
            Sys::keep_terminal(shell_terminal);
            true
        }
        Err(err) => {
            errln!(
                "{}: cannot take control of the terminal: {}",
                crate::msg_prefix(),
                crate::error_reason(&err)
            );
            false
        }
    };
    if !install_sigint_handler() {
        std::process::exit(1)
    }
    grabbed
}

/// The process group the interactive shell started in (0: none to give the terminal back to),
/// and the shell's pid (a forked child that exits must leave the terminal alone).
static STARTED_PGRP: AtomicI32 = AtomicI32::new(0);
static SHELL_PID: AtomicI32 = AtomicI32::new(0);

/// At exit: the terminal and the shell back to the process group the shell started in.
extern "C" fn give_back_terminal() {
    give_back();
}

/// The terminal and the shell back to the process group the shell started in, if it moved
/// (see setup_shell_tty).  True if they were.
fn give_back() -> bool {
    let pgrp = STARTED_PGRP.load(Ordering::Relaxed);
    // Safety: plain libc calls on the kept terminal fd.
    unsafe {
        if pgrp == 0 || nix::libc::getpid() != SHELL_PID.load(Ordering::Relaxed) {
            return false;
        }
        let terminal = std::os::fd::RawFd::from(Sys::terminal());
        if nix::libc::tcgetpgrp(terminal) == nix::libc::getpgrp() {
            nix::libc::tcsetpgrp(terminal, pgrp);
        }
        nix::libc::setpgid(0, pgrp) == 0
    }
}

/// The signals whose default action ends the shell, and that can come while it waits at its
/// prompt (SIGTERM and SIGQUIT are ignored by an interactive shell; SIGINT is a key then).
const ENDING: [i32; 9] = [
    nix::libc::SIGHUP,
    nix::libc::SIGTERM,
    nix::libc::SIGALRM,
    nix::libc::SIGUSR1,
    nix::libc::SIGUSR2,
    nix::libc::SIGVTALRM,
    nix::libc::SIGPROF,
    nix::libc::SIGXCPU,
    nix::libc::SIGPIPE,
];

/// The terminal's settings from before the line editor changed them (see editing), and the
/// fd they are for: for ending_signal, which can't take a lock.
static EDIT_SETTINGS: std::sync::atomic::AtomicPtr<nix::libc::termios> =
    std::sync::atomic::AtomicPtr::new(std::ptr::null_mut());
static EDIT_TERMINAL: AtomicI32 = AtomicI32::new(-1);

/// Run edit (the line editor reading a line, with the terminal in raw mode).  A signal that
/// ends the shell meanwhile (SIGHUP when the terminal closes, a kill) first puts the
/// terminal's settings back and gives it back to the process group the shell started in, as
/// bash does (L26): else whatever uses the terminal next finds it raw, without echo.  Signals
/// the shell ignores or traps are left as they are.
pub fn editing<R>(edit: impl FnOnce() -> R) -> R {
    use nix::libc;
    // The terminal shows ^C where a Ctrl-C stopped a command (a job, a loop, `wait`, a $( )):
    // the prompt goes on a line of its own, as in bash (L27).
    if crate::signals::take_newline_due() {
        errln!();
    }
    let terminal = std::os::fd::RawFd::from(Sys::terminal());
    // SAFETY: termios is plain C data (all zeros is valid); tcgetattr writes only it.
    let mut settings = unsafe { std::mem::zeroed::<libc::termios>() };
    if terminal < 0 || unsafe { libc::tcgetattr(terminal, &mut settings) } != 0 {
        return edit();
    }
    let mut kept = EDIT_SETTINGS.load(Ordering::Relaxed);
    if kept.is_null() {
        kept = Box::into_raw(Box::new(settings));
        EDIT_SETTINGS.store(kept, Ordering::Relaxed);
    } else {
        // SAFETY: kept is the Box leaked above, alive for good; ending_signal (which only
        // reads it) is not installed now.
        unsafe { *kept = settings };
    }
    EDIT_TERMINAL.store(terminal, Ordering::Relaxed);
    let mut caught = Vec::new();
    for sig in ENDING {
        // SAFETY: sigaction with a null new action only reads the current one into old.
        let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
        if unsafe { libc::sigaction(sig, std::ptr::null(), &mut old) } != 0
            || old.sa_sigaction != libc::SIG_DFL
        {
            continue;
        }
        // SAFETY: ending_signal only makes async-signal-safe calls (tcsetattr, tcsetpgrp,
        // setpgid, raise) and reads atomics.
        let mut action = unsafe { std::mem::zeroed::<libc::sigaction>() };
        action.sa_sigaction = ending_signal as extern "C" fn(libc::c_int) as libc::sighandler_t;
        // Back to the default as it runs, and not blocked in it: raise then ends the shell.
        action.sa_flags = libc::SA_RESETHAND | libc::SA_NODEFER;
        if unsafe { libc::sigaction(sig, &action, std::ptr::null_mut()) } == 0 {
            caught.push((sig, old));
        }
    }
    let result = edit();
    for (sig, old) in caught {
        // SAFETY: putting back the action read above.
        unsafe { libc::sigaction(sig, &old, std::ptr::null_mut()) };
    }
    result
}

/// A signal that ends the shell came while the line editor had the terminal (see editing).
extern "C" fn ending_signal(sig: nix::libc::c_int) {
    let settings = EDIT_SETTINGS.load(Ordering::Relaxed);
    let terminal = EDIT_TERMINAL.load(Ordering::Relaxed);
    // SAFETY: settings is the leaked Box editing filled before installing this handler.
    unsafe {
        if !settings.is_null() && terminal >= 0 {
            nix::libc::tcsetattr(terminal, nix::libc::TCSANOW, settings);
        }
    }
    give_back();
    // SAFETY: raise only takes the signal number; its action is the default again.
    unsafe { nix::libc::raise(sig) };
}

/// Run exec (which replaces the shell if it works) with the terminal and the shell back in
/// the process group the shell started in, as bash does: the program is then where the shell
/// was, and whoever started the shell has the terminal when it ends (L25).  If exec fails,
/// the shell takes them again.
pub(crate) fn exec_in_started_group(exec: impl FnOnce() -> i32) -> i32 {
    // (Whether or not job control is on now: after set +m the shell still has its own group
    // and the terminal.  give_back does nothing if the shell didn't move.)
    let moved = give_back();
    let status = exec();
    if moved {
        if let Err(err) = Sys::set_self_pgroup() {
            errln!("Couldn't put the shell in its own process group: {}", err);
        }
        let _ = Sys::grab_terminal(Sys::terminal());
    }
    status
}

/// Finish a job run.
///
/// For a foreground job, wait for it and return its exit status (128 plus the signal number if
/// it was killed by a signal).  If it stops (Ctrl-Z) it goes on the jobs list and the status is
/// 128 plus the stop signal, as in sh.  A background job goes on the jobs list and the status is
/// 0, as in sh; its last pid is recorded (see Jobs::last_background_pid).
pub(crate) fn finish_run(background: bool, mut job: Job, jobs: &mut Jobs) -> i32 {
    job.mark_running();
    if background {
        let last_pid = job.pids().last().map(|pid| pid.pid());
        let stealth = job.stealth();
        let id = jobs.push_job(job);
        if let Some(pid) = last_pid {
            jobs.set_last_background_pid(pid);
            // An interactive shell shows the job number and pid: [1] 12345
            if jobs.interactive() && !stealth {
                errln!("[{id}] {pid}");
            }
        }
        0
    } else {
        // wait_job only returns None for a job with no processes.
        let status = Sys::wait_job(&mut job).unwrap_or(0);
        jobs.terminal_back(&job);
        job.report_killed();
        if job.killed_by(nix::libc::SIGINT) {
            job_got_ctrl_c(jobs);
        }
        if job.status() == JobStatus::Stopped {
            let id = jobs.push_job(job);
            // The terminal shows ^Z, start a new line for the report.
            if jobs.interactive() {
                errln!();
            }
            jobs.report_job(id);
        }
        status
    }
}

/// A foreground job died of SIGINT (Ctrl-C), which reached only the job (in its own process
/// group).  An interactive shell with an INT trap runs it and goes on with the line, as dash
/// does (and as a script does, whose shell got the Ctrl-C too); otherwise the line stops (see
/// signals::note_interrupt), and a script with job control acts as if it got the SIGINT (see
/// interrupt_script).
pub(crate) fn job_got_ctrl_c(jobs: &Jobs) {
    if ctrl_c_trapped(jobs) {
        return;
    }
    crate::signals::note_interrupt();
    interrupt_script(jobs);
}

/// A Ctrl-C that reached only a job (or a `$(...)`): at an interactive shell with an INT trap,
/// note the trap to run (see job_got_ctrl_c) and start a new line after the ^C the terminal
/// shows, before what the trap and the rest of the line write (as L27 does when it stops the
/// line).  Whether it was.
pub(crate) fn ctrl_c_trapped(jobs: &Jobs) -> bool {
    if jobs.interactive() && crate::signals::note_trapped(nix::libc::SIGINT) {
        errln!();
        return true;
    }
    false
}

/// A foreground job died of SIGINT (Ctrl-C).  A script with job control (set -m) is not in
/// its job's process group, so the Ctrl-C reached only the job: the shell acts as if it had
/// reached it too, as dash: its INT trap runs, or it ends.  (Without job control it did get
/// it.)
fn interrupt_script(jobs: &Jobs) {
    if jobs.job_control() && !jobs.interactive() {
        // Safety: sending a signal to this process.
        unsafe { nix::libc::kill(nix::libc::getpid(), nix::libc::SIGINT) };
    }
}

/// Parse command (shell text) and run it.  A syntax error is returned as an InvalidInput
/// error and nothing runs.
pub fn run_one_command(command: &str, jobs: &mut Jobs) -> Result<i32, io::Error> {
    crate::posix::exec::run_text(command, jobs)
        .map_err(|err| io::Error::new(io::ErrorKind::InvalidInput, err))
}
