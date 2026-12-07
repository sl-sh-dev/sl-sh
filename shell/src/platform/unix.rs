use std::collections::HashSet;
use std::ffi::{CString, OsStr, OsString, c_char};
use std::fmt::{Display, Formatter};
use std::fs::File;
use std::io::{self, Error, ErrorKind, Read};
use std::os::fd::{AsFd, BorrowedFd, IntoRawFd, RawFd};
use std::os::unix::ffi::OsStrExt;
use std::os::unix::io::FromRawFd;
use std::ptr;
use std::str::FromStr;

use crate::command_data::{Arg, CommandWithArgs, Run};
use crate::jobs::{Job, JobStatus, Jobs, PidStatus};
pub use crate::platform::unix::umask::mode_t;
use crate::platform::{FromFileDesc, Platform, RLimit, RLimitVals};
use crate::run::run_job;
use crate::signals::test_clear_sigint;
use nix::libc;
use nix::sys::signal::{self, SigHandler, Signal, kill};
use nix::sys::termios;
use nix::sys::wait::{self, WaitPidFlag, WaitStatus};
use nix::unistd::{self, Uid};

mod umask;

// macos does not define __rlimit_resource_t...
#[cfg(not(any(target_env = "gnu", target_env = "uclibc")))]
pub type RlimitResource = nix::libc::c_int;
#[cfg(any(target_env = "gnu", target_env = "uclibc"))]
pub type RlimitResource = nix::libc::__rlimit_resource_t;

pub struct Sys {}
impl Platform for Sys {
    type Pid = UnixPid;
    type FileDesc = UnixFileDesc;
    type TermSettings = UnixTermSettings;

    /// If terminal is a terminal then get it's term settings.
    fn get_term_settings(terminal: UnixFileDesc) -> Result<UnixTermSettings, io::Error> {
        Ok(UnixTermSettings(termios::tcgetattr(terminal)?))
    }

    /// Restore terminal settings and put the shell back into the foreground.
    fn restore_terminal(
        term_settings: &UnixTermSettings,
        shell_pid: UnixPid,
    ) -> Result<(), io::Error> {
        let stdin = UnixFileDesc(0);
        termios::tcsetattr(stdin, termios::SetArg::TCSANOW, &term_settings.0)?;
        // XXX TODO- be more specific if the next line fails (ie only turn off tty if that is the error)?
        unistd::tcsetpgrp(stdin, unistd::Pid::from_raw(shell_pid.0))?;
        Ok(())
    }

    /// Put terminal in the foreground, loop until this succeeds.
    /// Used during shell startup.
    fn terminal_foreground(terminal: UnixFileDesc) {
        /* Loop until we are in the foreground.  */
        let mut shell_pgid = unistd::getpgrp();
        while unistd::tcgetpgrp(terminal) != Ok(shell_pgid) {
            if let Err(err) = signal::kill(shell_pgid, Signal::SIGTTIN) {
                eprintln!("Error sending sigttin: {}.", err);
            }
            shell_pgid = unistd::getpgrp();
        }
    }

    /// Puts the running process into its own process group.
    /// Do this during shell initialization.
    fn set_self_pgroup() -> Result<(), io::Error> {
        /* Put ourselves in our own process group.  */
        let pgid = unistd::getpid();
        if let Err(err) = unistd::setpgid(pgid, pgid) {
            match err {
                nix::errno::Errno::EPERM => { /* ignore */ }
                _ => return Err(err.into()),
            }
        }
        Ok(())
    }

    /// Grab control of terminal.
    /// Used for shell startup.
    fn grab_terminal(terminal: UnixFileDesc) -> Result<(), io::Error> {
        /* Grab control of the terminal.  */
        let pgid = unistd::getpid();
        Ok(unistd::tcsetpgrp(terminal, pgid)?)
    }

    /// Return the input and output file descriptors for an anonymous pipe.
    fn anon_pipe() -> Result<(UnixFileDesc, UnixFileDesc), io::Error> {
        // Adapted from sys/unix/pipe.rs in std lib.
        let mut fds = [0; 2];

        // The only known way right now to create atomically set the CLOEXEC flag is
        // to use the `pipe2` syscall. This was added to Linux in 2.6.27, glibc 2.9
        // and musl 0.9.3, and some other targets also have it.
        cfg_if::cfg_if! {
        if #[cfg(any(
            target_os = "dragonfly",
            target_os = "freebsd",
            target_os = "linux",
            target_os = "netbsd",
            target_os = "openbsd",
            target_os = "redox"
        ))] {
            cvt(unsafe { libc::pipe2(fds.as_mut_ptr(), libc::O_CLOEXEC) })?;
            Ok((UnixFileDesc(fds[0]), UnixFileDesc(fds[1])))
        } else {
            unsafe {
                cvt(libc::pipe(fds.as_mut_ptr()))?;
                cvt(libc::fcntl(fds[0], libc::F_SETFD, libc::FD_CLOEXEC))?;
                cvt(libc::fcntl(fds[1], libc::F_SETFD, libc::FD_CLOEXEC))?;
            }
            Ok((UnixFileDesc(fds[0]), UnixFileDesc(fds[1])))
        }
        }
    }

    /// Close a raw Unix file descriptor.
    fn close_fd(fd: UnixFileDesc) -> Result<(), io::Error> {
        unsafe {
            cvt(libc::close(fd.0))?;
        }
        Ok(())
    }

    fn fork_run(run: &Run, job: &mut Job, jobs: &mut Jobs) -> Result<(), io::Error> {
        let result = unsafe { cvt(libc::fork())? };
        let pid = unsafe {
            match result {
                0 => {
                    reset_child_signals();
                    setup_group_term(UnixPid(unistd::getpid().into()), job);

                    let redir_fds = run.get_internal_fds();
                    close_extra_fds(&redir_fds);
                    jobs.set_interactive(false);
                    jobs.set_no_tty();
                    match run_job(run, jobs, false) {
                        Ok(status) => libc::_exit(status),
                        Err(e) => {
                            eprintln!("Error running subshell: {e}");
                            libc::_exit(1);
                        }
                    }
                }
                n => n,
            }
        };
        setup_group_term(UnixPid(pid), job);
        // Close any internal FDs (from pipes for instance) in this process.
        let redir_fds = run.get_internal_fds();
        for fd in redir_fds {
            if fd > STDERR_FILENO {
                let _ = Self::close_fd(fd);
            }
        }
        job.add_process(UnixPid(pid), format!("{run}"));
        Ok(())
    }

    fn fork_exec(
        command: &CommandWithArgs,
        job: &mut Job,
        jobs: &mut Jobs,
    ) -> Result<(), io::Error> {
        let program = if let Some(program) = command.command(jobs) {
            program?
        } else {
            return Err(io::Error::other("no program to execute"));
        };
        let args = command.args_iter();
        // The child holds the write end of this pipe until it execs (the pipe is close on exec) or
        // exits.  Reading it to EOF in the parent waits for the child to finish its setup
        // (process group, terminal), so the parent can't race it.
        let (UnixFileDesc(input), UnixFileDesc(output)) = Sys::anon_pipe()?;
        let result = unsafe { cvt(libc::fork())? };

        let pid = unsafe {
            match result {
                0 => {
                    reset_child_signals();
                    libc::close(input);
                    jobs.set_no_tty();
                    jobs.set_interactive(false);
                    match command.process_redirects(jobs) {
                        Ok(mut fds) => {
                            fds.insert(UnixFileDesc(output));
                            close_extra_fds(&fds);
                        }
                        Err(err) => {
                            // Like sh, report a failed redirect from the child and exit 1.
                            eprintln!("{}: {}", crate::shell_name(), err);
                            libc::_exit(1);
                        }
                    }
                    setup_group_term(UnixPid(unistd::getpid().into()), job);

                    // exec only returns on an error.
                    let status = match exec(&program, args, jobs) {
                        Ok(()) => 126,
                        Err(err) => exec_error_status(&program, &err),
                    };
                    libc::_exit(status);
                }
                n => n,
            }
        };
        setup_group_term(UnixPid(pid), job);
        unsafe {
            libc::close(output);
            // Close any FD for child stdio we don't care about.
            // This means any FDs we opened for pipes etc.
            let redir_fds = command.get_internal_fds();
            for fd in redir_fds {
                if fd > STDERR_FILENO {
                    let _ = Self::close_fd(fd);
                }
            }
        }
        // Wait for a foreground child to exec or exit; either closes its end of the pipe.  The
        // child reports its own errors, so nothing is ever written to this pipe.  Don't wait for
        // a background child: its redirects can block (opening a FIFO, for instance).
        let mut input = unsafe { File::from_raw_fd(input) };
        let mut bytes = [0; 8];
        while !job.background() {
            match input.read(&mut bytes) {
                Ok(0) => break,
                Ok(_) => {}
                Err(ref e) if e.kind() == io::ErrorKind::Interrupted => {}
                Err(_) => break,
            }
        }
        job.add_process(UnixPid(pid), command.to_string());
        Ok(())
    }

    fn try_wait_pid(pid: UnixPid, job: &mut Job) -> (bool, Option<i32>) {
        wait_pid(pid, job, false)
    }

    fn wait_job(job: &mut Job) -> Option<i32> {
        wait_job_inner(job, false)
    }

    fn wait_job_interruptible(job: &mut Job) -> Option<i32> {
        wait_job_inner(job, true)
    }
    /// Move the job to the foreground (give it the terminal), continue it if it is stopped, and
    /// wait for it.  Returns its exit status.
    fn foreground_job(
        job: &mut Job,
        term_settings: &Option<UnixTermSettings>,
    ) -> Result<i32, io::Error> {
        let pgid = job.pgid();
        job.set_background(false);
        unistd::tcsetpgrp(
            UnixFileDesc(libc::STDIN_FILENO),
            unistd::Pid::from_raw(pgid.0),
        )?;
        if let JobStatus::Stopped = job.status() {
            signal::kill(unistd::Pid::from_raw(-pgid.0), Signal::SIGCONT)?;
        }
        job.mark_running();
        let status = Self::wait_job(job).unwrap_or(0);
        if let Some(term_settings) = term_settings {
            Self::restore_terminal(term_settings, job.shell_pid())?;
        }
        Ok(status)
    }

    fn send_signal(pid: i32, signal: OsSignal) -> Result<(), io::Error> {
        // Signal 0 sends nothing, it only checks that the process exists (kill -0 pid).
        let signal = if signal == 0 {
            None
        } else {
            Some(Signal::try_from(signal)?)
        };
        Ok(kill(unistd::Pid::from_raw(pid), signal)?)
    }

    fn signal_number(name: &str) -> Option<OsSignal> {
        if let Ok(num) = name.parse::<i32>() {
            if num == 0 {
                return Some(0);
            }
            return Signal::try_from(num).ok().map(|signal| signal as i32);
        }
        let upper = name.to_ascii_uppercase();
        let full = if upper.starts_with("SIG") {
            upper
        } else {
            format!("SIG{upper}")
        };
        Signal::iterator()
            .find(|signal| signal.as_str() == full)
            .map(|signal| signal as i32)
    }

    fn signal_names() -> Vec<(OsSignal, String)> {
        let mut names: Vec<(OsSignal, String)> = Signal::iterator()
            .map(|signal| {
                let name = signal.as_str();
                (
                    signal as i32,
                    name.strip_prefix("SIG").unwrap_or(name).to_string(),
                )
            })
            .collect();
        names.sort();
        names
    }

    fn signal_description(signal: OsSignal) -> String {
        // strsignal returns a pointer to a static (or thread local) string, copy it right away.
        let desc = unsafe { libc::strsignal(signal) };
        if desc.is_null() {
            format!("Signal {signal}")
        } else {
            unsafe { std::ffi::CStr::from_ptr(desc) }
                .to_string_lossy()
                .to_string()
        }
    }

    /// Continue a stopped job in the background.
    fn background_job(job: &mut Job) -> Result<(), io::Error> {
        let pgid = job.pgid();
        job.set_background(true);
        if let JobStatus::Stopped = job.status() {
            let ppgid = unistd::Pid::from_raw(-pgid.0);
            signal::kill(ppgid, Signal::SIGCONT)?;
        }
        job.mark_running();
        Ok(())
    }

    /// Duplicate a raw file descriptor to another file descriptor.
    fn dup2_fd(src_fd: UnixFileDesc, dst_fd: UnixFileDesc) -> Result<UnixFileDesc, io::Error> {
        Ok(UnixFileDesc(unsafe {
            cvt(libc::dup2(src_fd.0, dst_fd.0))?
        }))
    }

    /// Get the current PID.
    fn getpid() -> UnixPid {
        UnixPid(unistd::getpid().into())
    }

    fn pid_from_raw(pid: i32) -> UnixPid {
        UnixPid(pid)
    }

    /// Get the current machines hostname if available.
    fn gethostname() -> Option<OsString> {
        nix::unistd::gethostname().ok()
    }

    /// Get current UID of the process.
    fn current_uid() -> u32 {
        Uid::current().into()
    }

    /// Get effective UID of the process.
    fn effective_uid() -> u32 {
        Uid::effective().into()
    }

    fn is_tty(terminal: UnixFileDesc) -> bool {
        unistd::isatty(terminal).unwrap_or(false)
    }

    fn set_rlimit(rlimit: RLimit, values: RLimitVals) -> Result<(), io::Error> {
        let val = libc::rlimit {
            rlim_cur: values.current,
            rlim_max: values.max,
        };
        unsafe {
            cvt(libc::setrlimit(
                rlimit_to_c(rlimit)?,
                &val as *const libc::rlimit,
            ))?;
        }
        Ok(())
    }

    fn get_rlimit(rlimit: RLimit) -> Result<RLimitVals, io::Error> {
        let mut val = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        unsafe {
            cvt(libc::getrlimit(
                rlimit_to_c(rlimit)?,
                &mut val as *mut libc::rlimit,
            ))?;
        }
        Ok(RLimitVals {
            current: val.rlim_cur,
            max: val.rlim_max,
        })
    }

    fn merge_and_set_umask(current_umask: mode_t, mask_string: &str) -> Result<mode_t, Error> {
        umask::merge_and_set_umask(current_umask, mask_string)
    }

    fn get_and_clear_umask() -> mode_t {
        umask::get_and_clear_umask()
    }

    fn set_umask(umask: mode_t) -> Result<(), Error> {
        umask::set_umask(umask)
    }
}

/// Process ID for the target platform.
#[derive(Copy, Clone, PartialEq, Eq, PartialOrd, Hash, Debug)]
pub struct UnixPid(i32);

impl Display for UnixPid {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

impl From<UnixPid> for i32 {
    fn from(value: UnixPid) -> Self {
        value.0
    }
}

/// Raw file descriptor for the target platform.
#[derive(Copy, Clone, PartialEq, Eq, PartialOrd, Hash, Debug)]
pub struct UnixFileDesc(RawFd);

impl FromStr for UnixFileDesc {
    type Err = io::Error;

    fn from_str(fd_str: &str) -> Result<Self, Self::Err> {
        match fd_str.parse::<i32>() {
            Ok(fd) => Ok(Self(fd)),
            Err(err) => Err(io::Error::other(err)),
        }
    }
}

impl Display for UnixFileDesc {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}
impl From<File> for UnixFileDesc {
    fn from(file: File) -> Self {
        Self(file.into_raw_fd())
    }
}
impl FromFileDesc for File {
    unsafe fn from_file_desc(fd: UnixFileDesc) -> Self {
        unsafe { File::from_raw_fd(fd.0) }
    }
}

impl AsFd for UnixFileDesc {
    fn as_fd(&self) -> BorrowedFd<'_> {
        unsafe { BorrowedFd::borrow_raw(self.0) }
    }
}

/// Saved terminal settings.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct UnixTermSettings(termios::Termios);

/// The rlimit value that means "no limit" (it is not u64::MAX on every platform).
#[allow(clippy::unnecessary_cast)]
pub const RLIM_INFINITY: u64 = libc::RLIM_INFINITY as u64;

pub const STDIN_FILENO: UnixFileDesc = UnixFileDesc(0);
pub const STDOUT_FILENO: UnixFileDesc = UnixFileDesc(1);
pub const STDERR_FILENO: UnixFileDesc = UnixFileDesc(2);

trait IsMinusOne {
    fn is_minus_one(&self) -> bool;
}

macro_rules! impl_is_minus_one {
    ($($t:ident)*) => ($(impl IsMinusOne for $t {
        fn is_minus_one(&self) -> bool {
            *self == -1
        }
    })*)
}

impl_is_minus_one! { i8 i16 i32 i64 isize }

fn cvt<T: IsMinusOne>(t: T) -> Result<T, io::Error> {
    if t.is_minus_one() {
        Err(io::Error::last_os_error())
    } else {
        Ok(t)
    }
}

/// An OS signal.
pub type OsSignal = i32;

fn os2c(s: &OsStr, saw_nul: &mut bool) -> CString {
    CString::new(s.as_bytes()).unwrap_or_else(|_e| {
        *saw_nul = true;
        CString::new("<string-with-nul>").unwrap()
    })
}

fn arg_into_args<S: AsRef<OsStr>>(
    arg: S,
    argv: &mut Vec<*const c_char>,
    args_t: &mut Vec<CString>,
    saw_nul: &mut bool,
) {
    // Overwrite the trailing NULL pointer in `argv` and then add a new null
    // pointer.
    let arg = os2c(arg.as_ref(), saw_nul);
    argv[args_t.len()] = arg.as_ptr();
    argv.push(ptr::null());
    // Also make sure we keep track of the owned value to schedule a
    // destructor for this memory.
    args_t.push(arg);
}

/// Replace the current (forked child) process with program.
///
/// Only returns if the exec failed, with the error.  If an argument can't be built (a failed
/// expansion, or a NUL byte in it) this prints the error and exits the child with status 1.
fn exec<'arg, I, P>(program: P, args: I, jobs: &mut Jobs) -> Result<(), io::Error>
where
    I: IntoIterator<Item = &'arg Arg>,
    P: AsRef<OsStr>,
{
    let mut saw_nul = false;
    let program = os2c(program.as_ref(), &mut saw_nul);
    let mut argv = vec![program.as_ptr(), ptr::null()];
    let mut args_t = vec![program.clone()];
    for arg in args {
        match arg.resolve_arg(jobs) {
            Ok(arg) => arg_into_args(arg, &mut argv, &mut args_t, &mut saw_nul),
            Err(err) => {
                eprintln!("{}: {err}", crate::shell_name());
                unsafe { libc::_exit(1) };
            }
        }
    }
    if saw_nul {
        eprintln!(
            "{}: {}: an argument contains a NUL byte",
            crate::shell_name(),
            program.to_string_lossy()
        );
        unsafe { libc::_exit(1) };
    }

    unsafe {
        libc::execvp(program.as_ptr(), argv.as_ptr());
    }
    Err(io::Error::last_os_error())
}

/// Set the signals the shell catches or ignores back to the default, in a new child process
/// (right after fork, before redirects or anything else that can block).  Ignored signals stay
/// ignored across exec, and the Rust runtime ignores SIGPIPE, so without this a program writing
/// to a closed pipe (yes | head -1) would never stop, and a child blocked opening a FIFO could
/// not be stopped with Ctrl-C or Ctrl-Z.  This can only fail for an invalid signal, so the
/// errors are ignored.
fn reset_child_signals() {
    for sig in [
        Signal::SIGINT,
        Signal::SIGHUP,
        Signal::SIGTERM,
        Signal::SIGQUIT,
        Signal::SIGTSTP,
        Signal::SIGTTIN,
        Signal::SIGTTOU,
        Signal::SIGCHLD,
        Signal::SIGPIPE,
    ] {
        let _ = unsafe { signal::signal(sig, SigHandler::SigDfl) };
    }
}

/// Wait for every process in the job to exit or stop.
///
/// Returns the exit status of the job (the status of its last process, as sh does for a
/// pipeline).  A process killed by a signal has status 128 plus the signal number.  If the job
/// stopped, it is marked stopped and the status is 128 plus the stop signal.  Returns None for
/// a job with no processes, or (when interruptible) if the shell got SIGINT while waiting.
fn wait_job_inner(job: &mut Job, interruptible: bool) -> Option<i32> {
    let mut stop_status = None;
    let mut int_cnt = 0;
    let pgid = job.pgid();
    // Forget a SIGINT from before this wait (Ctrl-C while the shell itself was busy), or it
    // would interrupt this job.
    test_clear_sigint();
    let mut i = 0;
    while let Some(pid) = job.pids().get(i) {
        if stop_status.is_some() {
            // The job stopped, go back to the shell (the rest of the job was stopped too).
            break;
        }
        i += 1;
        if pid.finished() {
            // Already reaped (by update_jobs, for a job that ran in the background); waiting
            // again would fail and lose its status.
            continue;
        }
        let pid = pid.pid();
        loop {
            // SIGINT interrupts waitpid (the handler is installed without SA_RESTART).  A
            // SIGINT that arrives between this check and the waitpid call is seen with the
            // next one.
            if test_clear_sigint() {
                if interruptible {
                    return None;
                }
                // A job in its own process group did not get the SIGINT (the shell got it from
                // something other than the terminal), so pass it on, harder each time.  A job
                // without job control is in the shell's group and already got it.
                if job.interactive() {
                    let signal = match int_cnt {
                        0 => Signal::SIGINT,
                        1 => Signal::SIGTERM,
                        _ => Signal::SIGKILL,
                    };
                    if let Err(err) = kill(unistd::Pid::from_raw(-pgid.0), signal) {
                        eprintln!("ERROR sending {signal} to child process group {pgid}, {err}");
                    }
                    int_cnt += 1;
                }
            }
            let (finished, status) = wait_pid(pid, job, true);
            if finished {
                if job.status() == JobStatus::Stopped {
                    stop_status = status;
                }
                break;
            }
        }
    }
    if stop_status.is_some() {
        return stop_status;
    }
    job.pids().last().map(PidStatus::exit_status)
}

/// Wait for pid and record what happened to it in job.
///
/// Returns (finished, status).  finished is true if the process exited, was killed or stopped
/// (or can't be waited for), false if it is still running or the wait was interrupted.  status
/// is the sh exit status: the exit code, or 128 plus the signal that killed or stopped it.
fn wait_pid(pid: UnixPid, job: &mut Job, block: bool) -> (bool, Option<i32>) {
    let mut opts = WaitPidFlag::WUNTRACED;
    opts.insert(WaitPidFlag::WCONTINUED);
    if !block {
        opts.insert(WaitPidFlag::WNOHANG);
    }
    match wait::waitpid(unistd::Pid::from_raw(pid.0), Some(opts)) {
        Err(nix::errno::Errno::EINTR) => (false, None),
        Err(nix::errno::Errno::ECHILD) => {
            // Already reaped, the status is lost.
            job.process_error(pid);
            (true, None)
        }
        Err(err) => {
            eprintln!("Error waiting for pid {pid}, {err}");
            job.process_error(pid);
            (true, None)
        }
        Ok(WaitStatus::Exited(_, status)) => {
            job.process_done(pid, status);
            (true, Some(status))
        }
        Ok(WaitStatus::Stopped(_, signal)) => {
            job.mark_stopped();
            (true, Some(128 + signal as i32))
        }
        Ok(WaitStatus::Signaled(pid, signal, _core_dumped)) => {
            job.process_signaled(UnixPid(pid.into()), signal as i32);
            (true, Some(128 + signal as i32))
        }
        Ok(WaitStatus::Continued(_)) => {
            // Continued by someone else (kill -CONT).
            job.mark_running();
            (false, None)
        }
        #[cfg(any(target_os = "linux", target_os = "android"))]
        Ok(WaitStatus::PtraceEvent(_pid, _signal, _)) => (false, None),
        #[cfg(any(target_os = "linux", target_os = "android"))]
        Ok(WaitStatus::PtraceSyscall(_pid)) => (false, None),
        Ok(WaitStatus::StillAlive) => (false, None),
    }
}

/// Print the error for a failed exec the way sh does, and return the exit status for it: 127
/// if the command was not found, 126 if it was found but could not be run.
fn exec_error_status(program: &OsStr, err: &io::Error) -> i32 {
    let shell = crate::shell_name();
    let program = program.to_string_lossy();
    let reason = crate::error_reason(err);
    if err.kind() == ErrorKind::NotFound {
        if program.contains('/') {
            eprintln!("{shell}: {program}: {reason}");
        } else {
            eprintln!("{shell}: {program}: command not found");
        }
        127
    } else {
        eprintln!("{shell}: {program}: {reason}");
        126
    }
}

/// Close every file descriptor above stderr that is not in opened (call in a forked child).
unsafe fn close_extra_fds(opened: &HashSet<UnixFileDesc>) {
    // List the open descriptors (/dev/fd on macOS and the BSDs, /proc/self/fd on Linux) rather
    // than calling close on every possible one: the limit can be very high (the review measured
    // most of a second per command), and this runs for every command.
    let fds = ["/proc/self/fd", "/dev/fd"].iter().find_map(|dir| {
        std::fs::read_dir(dir).ok().map(|entries| {
            entries
                .filter_map(|entry| entry.ok()?.file_name().to_str()?.parse::<RawFd>().ok())
                .collect::<Vec<RawFd>>()
        })
    });
    // The directory's own descriptor is in the list, but it is closed by now, so closing it again
    // does nothing.
    let close = |fd: RawFd| {
        if fd > 2 && !opened.contains(&UnixFileDesc(fd)) {
            unsafe {
                libc::close(fd);
            }
        }
    };
    match fds {
        Some(fds) => fds.into_iter().for_each(close),
        None => {
            let fd_max = unsafe { libc::sysconf(libc::_SC_OPEN_MAX) } as RawFd;
            (3..fd_max).for_each(close);
        }
    }
}

/// Setup the process group for the current pid as well term if interactive.
/// Call from both the parent and child proc to avoid race conditions.
fn setup_group_term(pid: UnixPid, job: &Job) {
    let pid = unistd::Pid::from_raw(pid.0);
    let pgid = if job.is_empty() {
        pid
    } else {
        unistd::Pid::from_raw(job.pgid().0)
    };
    if job.interactive() {
        if let Err(_err) = unistd::setpgid(pid, pgid) {
            // Ignore, do in parent and child.
        }
        // Only a foreground job gets the terminal.
        if !job.background()
            && let Err(_err) = unistd::tcsetpgrp(UnixFileDesc(libc::STDIN_FILENO), pgid)
        {
            // Ignore, do in parent and child.
        }
    }
    // Without job control a child stays in the process group it was born in (the shell's, or a
    // subshell's), as in sh.
}

fn rlimit_to_c(rlimit: RLimit) -> Result<RlimitResource, io::Error> {
    match rlimit {
        #[cfg(any(target_os = "freebsd", target_os = "dragonfly"))]
        RLimit::SocketBufferSize => Ok(libc::RLIMIT_SBSIZE),
        #[cfg(not(any(target_os = "freebsd", target_os = "dragonfly")))]
        RLimit::SocketBufferSize => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        RLimit::CoreSize => Ok(libc::RLIMIT_CORE),
        RLimit::DataSize => Ok(libc::RLIMIT_DATA),
        #[cfg(any(target_os = "android", target_os = "linux"))]
        RLimit::Nice => Ok(libc::RLIMIT_NICE),
        #[cfg(not(any(target_os = "android", target_os = "linux")))]
        RLimit::Nice => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        RLimit::FileSize => Ok(libc::RLIMIT_FSIZE),
        #[cfg(any(target_os = "android", target_os = "linux"))]
        RLimit::SigPending => Ok(libc::RLIMIT_SIGPENDING),
        #[cfg(not(any(target_os = "android", target_os = "linux")))]
        RLimit::SigPending => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(target_os = "freebsd")]
        RLimit::KQueues => Ok(libc::RLIMIT_KQUEUES),
        #[cfg(not(target_os = "freebsd"))]
        RLimit::KQueues => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd"
        ))]
        RLimit::MemLock => Ok(libc::RLIMIT_MEMLOCK),
        #[cfg(not(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd"
        )))]
        RLimit::MemLock => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd"
        ))]
        RLimit::RSS => Ok(libc::RLIMIT_RSS),
        #[cfg(not(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd"
        )))]
        RLimit::RSS => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        RLimit::MaxFiles => Ok(libc::RLIMIT_NOFILE),
        //RLimit::PipeBufferSize => {}
        #[cfg(any(target_os = "android", target_os = "linux"))]
        RLimit::MessageQueueByte => Ok(libc::RLIMIT_MSGQUEUE),
        #[cfg(not(any(target_os = "android", target_os = "linux")))]
        RLimit::MessageQueueByte => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(any(target_os = "android", target_os = "linux"))]
        RLimit::RealTimePriority => Ok(libc::RLIMIT_RTPRIO),
        #[cfg(not(any(target_os = "android", target_os = "linux")))]
        RLimit::RealTimePriority => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        RLimit::StackSize => Ok(libc::RLIMIT_STACK),
        RLimit::CpuTime => Ok(libc::RLIMIT_CPU),
        #[cfg(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd"
        ))]
        RLimit::MaxProcs => Ok(libc::RLIMIT_NPROC),
        #[cfg(not(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd"
        )))]
        RLimit::MaxProcs => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(not(any(target_os = "freebsd", target_os = "netbsd", target_os = "openbsd")))]
        RLimit::MaxMemory => Ok(libc::RLIMIT_AS),
        #[cfg(target_os = "freebsd")]
        RLimit::MaxMemory => Ok(libc::RLIMIT_VMEM),
        #[cfg(any(target_os = "netbsd", target_os = "openbsd"))]
        RLimit::MaxMemory => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(any(target_os = "android", target_os = "linux"))]
        RLimit::MaxFileLocks => Ok(libc::RLIMIT_LOCKS),
        #[cfg(not(any(target_os = "android", target_os = "linux")))]
        RLimit::MaxFileLocks => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(target_os = "freebsd")]
        RLimit::MaxPtty => Ok(libc::RLIMIT_NPTS),
        #[cfg(not(target_os = "freebsd"))]
        RLimit::MaxPtty => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(target_os = "linux")]
        RLimit::MaxRealTime => Ok(libc::RLIMIT_RTTIME),
        #[cfg(not(any(target_os = "linux")))]
        RLimit::MaxRealTime => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(target_os = "linux")]
        RLimit::MaxThreads => Ok(libc::RLIMIT_NPROC),
        #[cfg(not(any(target_os = "linux")))]
        RLimit::MaxThreads => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
    }
}
