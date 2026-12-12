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

/// Run exec (which replaces the shell if it works) with the terminal and the shell back in
/// the process group the shell started in, as bash does: the program is then where the shell
/// was, and whoever started the shell has the terminal when it ends (L25).  If exec fails,
/// the shell takes them again.
pub(crate) fn exec_in_started_group(jobs: &Jobs, exec: impl FnOnce() -> i32) -> i32 {
    let moved = jobs.job_control() && give_back();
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
            crate::signals::note_interrupt();
            interrupt_script(jobs);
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

/// A foreground job died of SIGINT (Ctrl-C).  A script with job control (set -m) is not in
/// its job's process group, so the Ctrl-C reached only the job: the shell acts as if it had
/// reached it too, as dash: its INT trap runs, or it ends.  (Without job control it did get
/// it.)
pub(crate) fn interrupt_script(jobs: &Jobs) {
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
