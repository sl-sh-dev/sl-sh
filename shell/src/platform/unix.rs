use std::ffi::{CStr, CString, OsStr, OsString, c_char};
use std::fmt::{Display, Formatter};
use std::fs::File;
use std::io::{self, Error, ErrorKind};
use std::os::fd::{BorrowedFd, IntoRawFd, RawFd};
use std::os::unix::ffi::OsStrExt;
use std::os::unix::io::FromRawFd;
use std::path::Path;
use std::ptr;
use std::sync::atomic::{AtomicI32, Ordering};

use crate::builtins::Program;
use crate::jobs::{Job, JobStatus, Jobs};
pub(crate) use crate::platform::unix::umask::mode_t;
use crate::platform::{FromFileDesc, Platform, RLimit, RLimitVals};
use crate::signals::{note_interrupt, test_clear_sigint};
use nix::libc;
use nix::sys::signal::{self, SigHandler, Signal, kill};
use nix::sys::termios;
use nix::unistd::{self, Gid, Uid};

mod stack;
mod umask;

// macos does not define __rlimit_resource_t...
#[cfg(not(any(target_env = "gnu", target_env = "uclibc")))]
pub(crate) type RlimitResource = nix::libc::c_int;
#[cfg(any(target_env = "gnu", target_env = "uclibc"))]
pub(crate) type RlimitResource = nix::libc::__rlimit_resource_t;

/// The shell's terminal fd (see Platform::keep_terminal).
static TERMINAL: AtomicI32 = AtomicI32::new(libc::STDIN_FILENO);

pub struct Sys {}
impl Platform for Sys {
    type Pid = UnixPid;
    type FileDesc = UnixFileDesc;
    type TermSettings = UnixTermSettings;

    /// If terminal is a terminal then get it's term settings.
    fn get_term_settings(terminal: UnixFileDesc) -> Result<UnixTermSettings, io::Error> {
        Ok(UnixTermSettings(termios::tcgetattr(terminal.fd())?))
    }

    /// Restore terminal settings and put the shell's process group back into the foreground
    /// (an interactive shell leads its own; a script with set -m stays in the one it started
    /// in, as bash).
    fn restore_terminal(term_settings: &UnixTermSettings) -> Result<(), io::Error> {
        let terminal = Self::terminal();
        ttou_blocked(|| {
            termios::tcsetattr(terminal.fd(), termios::SetArg::TCSANOW, &term_settings.0)?;
            unistd::tcsetpgrp(terminal.fd(), unistd::getpgrp())?;
            Ok(())
        })
    }

    /// Wait until the shell's process group is the terminal's foreground one (shell startup):
    /// in the background (`shell -i &`), the shell's group stops itself with SIGTTIN (its
    /// default action, even if it was ignored) until it is brought to the foreground, as bash.
    /// False if terminal has no foreground group to wait for (it is not the controlling
    /// terminal), or the shell's group can't stop (the shell then has no job control).
    fn terminal_foreground(terminal: UnixFileDesc) -> bool {
        // The kernel discards a stop signal sent to an orphaned process group (no parent in
        // another group of the session to start it again), so SIGTTIN does nothing: give up
        // after a few tries rather than send it for ever (as bash).
        const TRIES: u32 = 16;
        for _ in 0..=TRIES {
            match unistd::tcgetpgrp(terminal.fd()) {
                Ok(foreground) if foreground == unistd::getpgrp() => return true,
                Ok(_) => {
                    // Safety: setting a signal's action, put back after.
                    let old = unsafe { signal::signal(Signal::SIGTTIN, SigHandler::SigDfl) };
                    // Nor blocked (inherited blocked, it would never stop: a busy loop).
                    let mut ttin = signal::SigSet::empty();
                    ttin.add(Signal::SIGTTIN);
                    let _ =
                        signal::pthread_sigmask(signal::SigmaskHow::SIG_UNBLOCK, Some(&ttin), None);
                    // (0: the shell's own process group.)
                    let stopped = signal::kill(unistd::Pid::from_raw(0), Signal::SIGTTIN);
                    // Put back what was installed before, whether or not the stop succeeded.
                    if let Ok(old) = old {
                        // SAFETY: old is the action signal returned above, so this puts back
                        // what was installed before.
                        let _ = unsafe { signal::signal(Signal::SIGTTIN, old) };
                    }
                    if let Err(err) = stopped {
                        errln!(
                            "{}: can't stop for the terminal: {err}",
                            crate::msg_prefix()
                        );
                        return false;
                    }
                }
                Err(err) => {
                    let reason = crate::error_reason(&io::Error::from(err));
                    errln!(
                        "{}: cannot set terminal process group ({reason}): no job control in this shell",
                        crate::msg_prefix()
                    );
                    return false;
                }
            }
        }
        errln!(
            "{}: can't stop until the terminal is ours (an orphaned process group?): no job control in this shell",
            crate::msg_prefix()
        );
        false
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
        Ok(unistd::tcsetpgrp(terminal.fd(), pgid)?)
    }

    fn keep_terminal(terminal: UnixFileDesc) {
        // High, out of the way of fds a user redirects (see dup_high), and closed in children
        // (close_cloexec_fds).
        if let Some(copy) = crate::signals::dup_high(terminal.0, 10) {
            let old = TERMINAL.swap(copy, Ordering::Relaxed);
            if old > 2 {
                // SAFETY: old is the shell's earlier copy of the terminal (from dup_high, here),
                // held only in TERMINAL, which now holds the new one: nothing else owns or uses it.
                unsafe { libc::close(old) };
            }
        }
    }

    fn terminal() -> UnixFileDesc {
        UnixFileDesc(TERMINAL.load(Ordering::Relaxed))
    }

    fn take_terminal() -> Result<(), io::Error> {
        ttou_blocked(|| unistd::tcsetpgrp(Self::terminal().fd(), unistd::getpgrp()))?;
        Ok(())
    }

    fn foreground_terminal() -> Option<UnixFileDesc> {
        // The controlling terminal (it has a foreground group); in the background, stop until
        // in its foreground (as bash and dash).
        [libc::STDIN_FILENO, libc::STDERR_FILENO]
            .into_iter()
            .map(UnixFileDesc)
            .find(|fd| unistd::tcgetpgrp(fd.fd()).is_ok())
            .filter(|&fd| Self::terminal_foreground(fd))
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
            // SAFETY: fds is a [c_int; 2], which pipe2 fills in with the two ends.
            cvt(unsafe { libc::pipe2(fds.as_mut_ptr(), libc::O_CLOEXEC) })?;
            Ok((UnixFileDesc(fds[0]), UnixFileDesc(fds[1])))
        } else {
            // SAFETY: pipe fills in fds, a [c_int; 2]; fcntl only takes integers and changes no
            // memory.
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
        // SAFETY: close only takes an integer; the caller gives up fd and doesn't use it after.
        unsafe {
            cvt(libc::close(fd.0))?;
        }
        Ok(())
    }

    fn fork_child(
        name: &str,
        job: &mut Job,
        jobs: &mut Jobs,
        keep: &[i32],
        child: &mut dyn FnMut(&mut Jobs) -> i32,
    ) -> Result<(), io::Error> {
        // A child of an interactive shell without job control (a command substitution) is in
        // the shell's process group, which has the terminal: Ctrl-Z must not stop it (the
        // shell, waiting for it, could never continue it), so it ignores the stop signals.
        let ignore_stops = jobs.job_control() && !job.interactive();
        crate::signals::block_trapped(true);
        // SAFETY: the shell runs on one thread, so the child (a copy of that thread) can't inherit
        // a lock another thread held (malloc's, stdout's), and can go on running ordinary code.
        // The trapped signals are blocked across the fork, so their handlers don't run in the
        // child before it resets them.
        let pid = unsafe { cvt(libc::fork()) };
        if !matches!(pid, Ok(0)) {
            crate::signals::block_trapped(false);
        }
        let pid = pid?;
        if pid == 0 {
            // Join the process group and take the terminal while SIGTTOU is still ignored.
            setup_group_term(UnixPid(unistd::getpid().into()), job);
            if ignore_stops {
                for sig in [Signal::SIGTSTP, Signal::SIGTTIN, Signal::SIGTTOU] {
                    crate::signals::keep_ignored(sig);
                }
            }
            reset_child_signals();
            // A Ctrl-C the shell noted is the shell's to act on, not the child's (I6).
            let _ = crate::signals::take_interrupt();
            crate::signals::forget_wake();
            // A trapped signal that came since the fork now gets its default action here.
            crate::signals::block_trapped(false);
            crate::signals::forget_int_handler();
            jobs.traps().enter_subshell();
            close_cloexec_fds(keep);
            // The shell's copy of the terminal was closed; a child has no job control.
            TERMINAL.store(libc::STDIN_FILENO, Ordering::Relaxed);
            jobs.set_interactive(false);
            jobs.set_job_control(false);
            jobs.set_no_tty();
            let status = child(jobs);
            // A subshell that ends runs its EXIT trap.
            let status = crate::traps::run_exit_trap(status, jobs);
            let _ = io::Write::flush(&mut io::stdout());
            // SAFETY: _exit only takes an integer and never returns.  stdout was flushed above; the
            // parent's destructors and atexit handlers are not the child's to run.
            unsafe { libc::_exit(status) };
        }
        setup_group_term(UnixPid(pid), job);
        job.add_process(UnixPid(pid), name);
        Ok(())
    }

    fn exec_argv(
        argv: &[OsString],
        file: Option<&Path>,
        path: Option<&OsStr>,
        env: &[CString],
    ) -> i32 {
        let Some(program) = argv.first() else {
            return 0;
        };
        let mut saw_nul = false;
        let args: Vec<CString> = argv.iter().map(|arg| os2c(arg, &mut saw_nul)).collect();
        if saw_nul {
            errln!(
                "{}: {}: an argument contains a NUL byte",
                crate::msg_prefix(),
                program.to_string_lossy()
            );
            return 126;
        }
        let argp = pointers(args.iter().map(CString::as_c_str));
        let envp = pointers(env.iter().map(CString::as_c_str));
        // The program is looked for on the shell's PATH (path), which can differ from the
        // environment's that execvp would search (not exported, or unset: then only a name
        // with a `/` runs, as sh).  As execvp: the first file this user may run, else the
        // first file (which then fails, Permission denied).
        let tried = if let Some(file) = file {
            file.to_path_buf()
        } else if program.as_bytes().contains(&b'/') {
            std::path::PathBuf::from(program)
        } else {
            match crate::builtins::search_path(program, path) {
                Program::Found(file) | Program::NotRunnable(file) => file,
                Program::NotFound => return Self::not_found(program),
            }
        };
        let file = os2c(tried.as_os_str(), &mut saw_nul);
        // SIGCHLD ignored in what the shell starts (trap '' CHLD, or ignored when it
        // started), but not in the shell itself (see reset_child_signals).
        let ignore_chld = crate::signals::kept_ignored(Signal::SIGCHLD);
        if ignore_chld {
            // SAFETY: SIG_IGN installs no handler, so there is no handler code to be
            // async-signal-safe.
            let _ = unsafe { signal::signal(Signal::SIGCHLD, SigHandler::SigIgn) };
        }
        // SAFETY: file is a NUL-terminated CString, and argp and envp are null-terminated arrays
        // of pointers into args and env: all of them are alive across the call.
        unsafe { libc::execve(file.as_ptr(), argp.as_ptr(), envp.as_ptr()) };
        let mut err = io::Error::last_os_error();
        if err.raw_os_error() == Some(libc::ENOEXEC) && !binary_file(&file) {
            // Not a binary or a #! script: sh runs it (as execvp does, and POSIX says).
            let shell_args = [c"sh", file.as_c_str()]
                .into_iter()
                .chain(args.iter().skip(1).map(CString::as_c_str));
            let shell_argp = pointers(shell_args);
            // SAFETY: as above; shell_argp points into file and args, and the path is a C string
            // literal.
            unsafe { libc::execve(c"/bin/sh".as_ptr(), shell_argp.as_ptr(), envp.as_ptr()) };
            err = io::Error::last_os_error();
        }
        if ignore_chld {
            // SAFETY: SIG_DFL installs no handler (as above).
            let _ = unsafe { signal::signal(Signal::SIGCHLD, SigHandler::SigDfl) };
        }
        exec_error_status(program, &err, Some(&tried))
    }

    fn dup_fd_high(fd: UnixFileDesc) -> Result<UnixFileDesc, io::Error> {
        // Out of the way of fds scripts use (see dup_high).
        crate::signals::dup_high(fd.0, 10)
            .map(UnixFileDesc)
            .ok_or_else(io::Error::last_os_error)
    }

    fn stack_lowest_address() -> usize {
        stack::lowest_address()
    }

    fn exec_shell(
        argv: &[OsString],
        file: Option<&Path>,
        path: Option<&OsStr>,
        env: &[CString],
    ) -> i32 {
        let mut old = Vec::new();
        let sigs = crate::signals::CHILD_SIGNALS
            .iter()
            .map(|sig| *sig as libc::c_int);
        for sig in sigs.chain(crate::signals::trapped()) {
            // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value; the query
            // only writes into action, and an invalid signal just fails.
            let mut action = unsafe { std::mem::zeroed::<libc::sigaction>() };
            if unsafe { libc::sigaction(sig, ptr::null(), &mut action) } == 0 {
                old.push((sig, action));
            }
        }
        reset_child_signals();
        let status = Self::exec_argv(argv, file, path, env);
        for (sig, action) in old {
            // SAFETY: action is what sigaction reported for sig above, so this puts back what was
            // installed before.
            unsafe { libc::sigaction(sig, &action, ptr::null_mut()) };
        }
        status
    }

    fn close_cloexec_fds(keep: &[i32]) {
        close_cloexec_fds(keep);
    }

    fn spawn(
        file: &Path,
        argv: &[OsString],
        env: &[CString],
        defaults: &[i32],
    ) -> Result<UnixPid, i32> {
        let program = argv.first().map_or(file.as_os_str(), OsString::as_os_str);
        let mut saw_nul = false;
        let args: Vec<CString> = argv.iter().map(|arg| os2c(arg, &mut saw_nul)).collect();
        let file_c = os2c(file.as_os_str(), &mut saw_nul);
        if saw_nul {
            errln!(
                "{}: {}: an argument contains a NUL byte",
                crate::msg_prefix(),
                program.to_string_lossy()
            );
            return Err(126);
        }
        let argp = pointers(args.iter().map(CString::as_c_str));
        let envp = pointers(env.iter().map(CString::as_c_str));
        let mut attr = std::mem::MaybeUninit::<libc::posix_spawnattr_t>::uninit();
        // SAFETY: init initializes the attributes at attr (destroyed below); sigemptyset and
        // sigaddset fill in set, which is plain C data; the setters only read their arguments.
        let mut attr = unsafe {
            let failed = libc::posix_spawnattr_init(attr.as_mut_ptr());
            if failed != 0 {
                let err = io::Error::from_raw_os_error(failed);
                return Err(exec_error_status(program, &err, Some(file)));
            }
            let mut attr = attr.assume_init();
            let mut set = std::mem::zeroed::<libc::sigset_t>();
            libc::sigemptyset(&mut set);
            for &sig in defaults {
                libc::sigaddset(&mut set, sig);
            }
            libc::posix_spawnattr_setsigdefault(&mut attr, &set);
            libc::posix_spawnattr_setflags(&mut attr, libc::POSIX_SPAWN_SETSIGDEF as _);
            attr
        };
        let spawn = |path: &CStr, argp: &[*const c_char]| {
            let mut pid: libc::pid_t = 0;
            // SAFETY: path is a C string, and argp and envp are null-terminated arrays of
            // pointers into args, env and file, all alive across the call; attr was initialized
            // above.  posix_spawn only reads them, and writes pid.
            let failed = unsafe {
                libc::posix_spawn(
                    &mut pid,
                    path.as_ptr(),
                    ptr::null(),
                    &attr,
                    argp.as_ptr().cast(),
                    envp.as_ptr().cast(),
                )
            };
            if failed == 0 { Ok(pid) } else { Err(failed) }
        };
        let mut result = spawn(&file_c, &argp);
        if result == Err(libc::ENOEXEC) && !binary_file(&file_c) {
            // Not a binary or a #! script: sh runs it (as exec_argv).
            let shell_args = [c"sh", file_c.as_c_str()]
                .into_iter()
                .chain(args.iter().skip(1).map(CString::as_c_str));
            result = spawn(c"/bin/sh", &pointers(shell_args));
        }
        // SAFETY: attr was initialized above and isn't used after this.
        unsafe { libc::posix_spawnattr_destroy(&mut attr) };
        result.map(UnixPid).map_err(|failed| {
            let err = io::Error::from_raw_os_error(failed);
            exec_error_status(program, &err, Some(file))
        })
    }

    fn not_found(program: &OsStr) -> i32 {
        let err = io::Error::from_raw_os_error(libc::ENOENT);
        exec_error_status(program, &err, None)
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
    fn foreground_job(job: &mut Job) -> Result<i32, io::Error> {
        let pgid = job.pgid();
        job.set_background(false);
        ttou_blocked(|| unistd::tcsetpgrp(Self::terminal().fd(), unistd::Pid::from_raw(pgid.0)))?;
        if let JobStatus::Stopped = job.status() {
            signal::kill(unistd::Pid::from_raw(-pgid.0), Signal::SIGCONT)?;
        }
        job.mark_running();
        Ok(Self::wait_job(job).unwrap_or(0))
    }

    fn send_signal(pid: i32, signal: OsSignal) -> Result<(), io::Error> {
        // Signal 0 sends nothing, it only checks that the process exists (kill -0 pid).
        // A number, as nix's Signal has no real-time signals.
        // SAFETY: kill only takes integers and changes no memory.
        if unsafe { libc::kill(pid, signal) } != 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    fn signal_number(name: &str) -> Option<OsSignal> {
        if let Ok(num) = name.parse::<i32>() {
            if num == 0 {
                return Some(0);
            }
            return Self::signal_names()
                .iter()
                .any(|(n, _)| *n == num)
                .then_some(num);
        }
        let upper = name.to_ascii_uppercase();
        let short = upper.strip_prefix("SIG").unwrap_or(&upper);
        Self::signal_names()
            .into_iter()
            .find(|(_, name)| name == short)
            .map(|(num, _)| num)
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
        names.extend(realtime_signals());
        names.sort();
        names
    }

    fn signal_description(signal: OsSignal) -> String {
        // strsignal returns a pointer to a static (or thread local) string, copy it right away.
        // SAFETY: strsignal only takes an integer; its result is checked for null below.
        let desc = unsafe { libc::strsignal(signal) };
        if desc.is_null() {
            format!("Signal {signal}")
        } else {
            // SAFETY: desc is not null, and points to a NUL-terminated string that strsignal keeps
            // until its next call; it is copied here first (the shell runs on one thread).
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
        // SAFETY: dup2 only takes integers and changes no memory.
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

    fn ids_differ() -> bool {
        Uid::current() != Uid::effective() || Gid::current() != Gid::effective()
    }

    fn drop_privileges() -> Result<(), io::Error> {
        let (uid, gid) = (Uid::current(), Gid::current());
        let (euid, egid) = (Uid::effective(), Gid::effective());
        // The group first: once the user id is the real one, changing the group may not be
        // allowed.  setres*id sets the saved id too, so the privileges can't come back.
        cfg_if::cfg_if! {
            if #[cfg(any(
                target_os = "linux",
                target_os = "android",
                target_os = "freebsd",
                target_os = "dragonfly",
                target_os = "openbsd",
            ))] {
                unistd::setresgid(gid, gid, gid)?;
                unistd::setresuid(uid, uid, uid)?;
            } else {
                // Setting the real id (even to itself) sets the saved id to the effective one.
                // SAFETY: setregid and setreuid only take ids, and change nothing in memory.
                if unsafe { libc::setregid(gid.as_raw(), gid.as_raw()) } != 0
                    || unsafe { libc::setreuid(uid.as_raw(), uid.as_raw()) } != 0
                {
                    return Err(io::Error::last_os_error());
                }
            }
        }
        // Nor can they come back (a saved id kept by setre*id on some systems).
        let regained = (egid != gid && unistd::setegid(egid).is_ok())
            || (euid != uid && unistd::seteuid(euid).is_ok());
        if Self::ids_differ() || regained {
            return Err(io::Error::other(
                "the effective ids are still not the real ones",
            ));
        }
        Ok(())
    }

    fn is_tty(terminal: UnixFileDesc) -> bool {
        unistd::isatty(terminal.fd()).unwrap_or(false)
    }

    fn set_rlimit(rlimit: RLimit, values: RLimitVals) -> Result<(), io::Error> {
        let val = libc::rlimit {
            rlim_cur: values.current,
            rlim_max: values.max,
        };
        // SAFETY: val is a valid rlimit on the stack, which setrlimit only reads.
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
        // SAFETY: val is a valid rlimit on the stack, which getrlimit only writes into.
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

    fn umask_symbolic(mask: mode_t) -> String {
        umask::symbolic(mask)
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

/// Raw file descriptor for the target platform.  Only this module makes one, from a standard
/// descriptor or one a call just returned: never -1 (a standard one may be closed).
#[derive(Copy, Clone, PartialEq, Eq, PartialOrd, Hash, Debug)]
pub struct UnixFileDesc(RawFd);

impl UnixFileDesc {
    /// The descriptor as nix's calls take it, for this module's own calls (not AsFd, which
    /// would let anyone borrow any value).
    fn fd(&self) -> BorrowedFd<'_> {
        // SAFETY: never -1 (see UnixFileDesc).  It is open while borrowed, unless it was closed
        // (a standard one, or a copy of the value closed first): the call then fails with EBADF
        // (or acts on whatever was opened there since); no memory is involved either way.
        unsafe { BorrowedFd::borrow_raw(self.0) }
    }
}

impl Display for UnixFileDesc {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}
impl From<UnixFileDesc> for RawFd {
    fn from(fd: UnixFileDesc) -> Self {
        fd.0
    }
}

impl From<File> for UnixFileDesc {
    fn from(file: File) -> Self {
        Self(file.into_raw_fd())
    }
}
impl FromFileDesc for File {
    /// # Safety
    ///
    /// fd must be open, and the caller gives it up: the File owns it and closes it when
    /// dropped, so nothing else may use or close it after.
    unsafe fn from_file_desc(fd: UnixFileDesc) -> Self {
        // SAFETY: fd is open and the caller gave it up (see above): the File is its only owner.
        unsafe { File::from_raw_fd(fd.0) }
    }
}

/// Saved terminal settings.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct UnixTermSettings(termios::Termios);

/// The rlimit value that means "no limit" (it is not u64::MAX on every platform).
#[allow(clippy::unnecessary_cast)]
pub(crate) const RLIM_INFINITY: u64 = libc::RLIM_INFINITY as u64;

pub const STDIN_FILENO: UnixFileDesc = UnixFileDesc(0);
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
pub(crate) type OsSignal = i32;

fn os2c(s: &OsStr, saw_nul: &mut bool) -> CString {
    CString::new(s.as_bytes()).unwrap_or_else(|_e| {
        *saw_nul = true;
        CString::new("<string-with-nul>").unwrap()
    })
}

/// Linux's real-time signals, named as bash does: RTMIN, RTMIN+1 ... up to the middle, then
/// ... RTMAX-1, RTMAX.
#[cfg(target_os = "linux")]
fn realtime_signals() -> Vec<(OsSignal, String)> {
    let (min, max) = (libc::SIGRTMIN(), libc::SIGRTMAX());
    (min..=max)
        .map(|sig| {
            let name = if sig == min {
                "RTMIN".to_string()
            } else if sig == max {
                "RTMAX".to_string()
            } else if sig - min <= (max - min) / 2 {
                format!("RTMIN+{}", sig - min)
            } else {
                format!("RTMAX-{}", max - sig)
            };
            (sig, name)
        })
        .collect()
}

#[cfg(not(target_os = "linux"))]
fn realtime_signals() -> Vec<(OsSignal, String)> {
    Vec::new()
}

/// Set the signals the shell catches or ignores back to the default, in a new child process
/// (right after fork, before redirects or anything else that can block).  Ignored signals stay
/// ignored across exec, and the Rust runtime ignores SIGPIPE, so without this a program writing
/// to a closed pipe (yes | head -1) would never stop, and a child blocked opening a FIFO could
/// not be stopped with Ctrl-C or Ctrl-Z.  This can only fail for an invalid signal, so the
/// errors are ignored.
fn reset_child_signals() {
    for sig in crate::signals::CHILD_SIGNALS {
        // Not SIGCHLD, even if it is to stay ignored: a child that is a shell (a subshell,
        // `$(...)`) waits for its own children.  It is ignored just before exec (exec_argv).
        let handler = if crate::signals::kept_ignored(sig) && sig != Signal::SIGCHLD {
            SigHandler::SigIgn
        } else {
            SigHandler::SigDfl
        };
        // SAFETY: SIG_IGN and SIG_DFL install no handler, so there is no handler code to be
        // async-signal-safe.
        let _ = unsafe { signal::signal(sig, handler) };
    }
    // The other trapped ones too (their handler is the shell's).
    for sig in crate::signals::trapped() {
        if !crate::signals::CHILD_SIGNALS
            .iter()
            .any(|child| *child as i32 == sig)
        {
            // (A number: nix's Signal has no real-time signals.)
            // SAFETY: signal with SIG_DFL only takes integers and installs no handler.
            unsafe { libc::signal(sig, libc::SIG_DFL) };
        }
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
    // A SIGINT from before this wait (Ctrl-C while the shell itself was busy) must not
    // interrupt this job, but the shell still stops what it is running (see note_interrupt).
    if test_clear_sigint() {
        note_interrupt();
    }
    // A child ending or stopping wakes wait_for below, as do SIGINT and trapped signals.
    let _child_wake = crate::signals::ChildWake::new();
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
        let mut block = false;
        loop {
            // Check for signals, then for the process, then wait for either.  A signal or
            // the process ending after these checks wakes wait_for (the wake pipe), so none
            // is missed.  A trapped signal interrupts wait (its trap runs after it).
            if interruptible && crate::signals::pending_trap().is_some() {
                return None;
            }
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
                        errln!(
                            "{}: cannot send {signal} to process group {pgid}: {}",
                            crate::msg_prefix(),
                            err.desc()
                        );
                    }
                    int_cnt += 1;
                }
            }
            let (finished, status) = wait_pid(pid, job, block);
            if finished {
                if job.status() == JobStatus::Stopped {
                    stop_status = status;
                }
                break;
            }
            // Without a wake pipe, block in waitpid (a signal interrupts it, but one that
            // comes just before is only seen after the process is done).
            block = crate::signals::wait_for(None) == crate::signals::Ready::Fd;
        }
    }
    if stop_status.is_some() {
        return stop_status;
    }
    job.pids().last().map(|_| job.exit_status())
}

/// Wait for pid and record what happened to it in job.
///
/// Returns (finished, status).  finished is true if the process exited, was killed or stopped
/// (or can't be waited for), false if it is still running or the wait was interrupted.  status
/// is the sh exit status: the exit code, or 128 plus the signal that killed or stopped it.
fn wait_pid(pid: UnixPid, job: &mut Job, block: bool) -> (bool, Option<i32>) {
    // Only a job under job control stops (and goes back to the shell): without job control a
    // stopped process is waited for until it ends, as in sh.
    let mut opts = if job.interactive() {
        libc::WUNTRACED | libc::WCONTINUED
    } else {
        0
    };
    if !block {
        opts |= libc::WNOHANG;
    }
    // (libc's waitpid, not nix's: nix fails with EINVAL for a status with a signal it has no
    // name for, such as Linux's real-time signals, and the status is lost.)
    let mut status = 0;
    // SAFETY: status is an int for waitpid to write.
    let waited = unsafe { libc::waitpid(pid.0, &mut status, opts) };
    if waited < 0 {
        let err = io::Error::last_os_error();
        match err.raw_os_error() {
            Some(libc::EINTR) => return (false, None),
            // Already reaped, the status is lost.
            Some(libc::ECHILD) => {}
            _ => errln!(
                "{}: cannot wait for {pid}: {}",
                crate::msg_prefix(),
                crate::error_reason(&err)
            ),
        }
        job.process_error(pid);
        return (true, None);
    }
    if waited == 0 {
        // Still running (WNOHANG).
        return (false, None);
    }
    if libc::WIFEXITED(status) {
        let status = libc::WEXITSTATUS(status);
        job.process_done(pid, status);
        (true, Some(status))
    } else if libc::WIFSIGNALED(status) {
        let signal = libc::WTERMSIG(status);
        job.process_signaled(pid, signal);
        (true, Some(128 + signal))
    } else if libc::WIFSTOPPED(status) {
        let signal = libc::WSTOPSIG(status);
        job.mark_stopped(signal);
        (true, Some(128 + signal))
    } else if libc::WIFCONTINUED(status) {
        // Continued by someone else (kill -CONT).
        job.mark_running();
        (false, None)
    } else {
        (false, None)
    }
}

/// A null-terminated array of pointers to strings, for exec and posix_spawn.  (It points into
/// the strings, which must outlive it.)
fn pointers<'a>(strings: impl Iterator<Item = &'a CStr>) -> Vec<*const c_char> {
    let mut pointers: Vec<*const c_char> = strings.map(CStr::as_ptr).collect();
    pointers.push(ptr::null());
    pointers
}

/// Print the error for a failed exec the way sh does, and return the exit status for it: 127
/// if the command was not found, 126 if it was found but could not be run.
/// Does the file look like a binary (a NUL before the end of its first line, in its first 80
/// bytes), not a script for sh?  As bash asks before giving a file the system can't run to sh;
/// /bin/sh (dash on some systems) would run it as text.  Only open(2) and read(2): it is called
/// in a forked child too.
fn binary_file(path: &CStr) -> bool {
    let mut sample = [0u8; 80];
    // SAFETY: path is a NUL-terminated C string; sample has sample.len() bytes; the fd opened
    // is closed before returning.
    let len = unsafe {
        let fd = libc::open(path.as_ptr(), libc::O_RDONLY | libc::O_CLOEXEC);
        if fd < 0 {
            return false;
        }
        let len = libc::read(fd, sample.as_mut_ptr().cast(), sample.len());
        libc::close(fd);
        len
    };
    let Ok(len) = usize::try_from(len) else {
        return false;
    };
    sample[..len]
        .iter()
        .take_while(|&&byte| byte != b'\n')
        .any(|&byte| byte == 0)
}

fn exec_error_status(program: &OsStr, err: &io::Error, tried: Option<&std::path::Path>) -> i32 {
    let shell = crate::msg_prefix();
    let program = program.to_string_lossy();
    let reason = crate::error_reason(err);
    // tried: the file exec tried (none if none was found).
    match tried {
        Some(path) if path.is_dir() => {
            errln!("{shell}: {program}: Is a directory");
            126
        }
        // (A file sh would run is run by it: this is one binary_file turned away.)
        Some(_) if err.raw_os_error() == Some(libc::ENOEXEC) => {
            errln!("{shell}: {program}: cannot execute binary file: {reason}");
            126
        }
        // The file is there, so the #! interpreter is what is missing.
        Some(path) if err.kind() == ErrorKind::NotFound && path.exists() => {
            let mut first = Vec::new();
            if let Ok(file) = std::fs::File::open(path) {
                let _ = io::Read::read_to_end(&mut io::Read::take(file, 256), &mut first);
            }
            let first = first.split(|&b| b == b'\n').next().unwrap_or_default();
            let interpreter =
                String::from_utf8_lossy(first.strip_prefix(b"#!").unwrap_or_default());
            let interpreter = interpreter.split_whitespace().next().unwrap_or_default();
            errln!("{shell}: {program}: {interpreter}: bad interpreter: {reason}");
            126
        }
        _ if err.kind() == ErrorKind::NotFound && !program.contains('/') => {
            errln!("{shell}: {program}: command not found");
            127
        }
        _ if err.kind() == ErrorKind::NotFound => {
            errln!("{shell}: {program}: {reason}");
            127
        }
        _ => {
            errln!("{shell}: {program}: {reason}");
            126
        }
    }
}

/// Close every file descriptor above stderr that is not in opened (call in a forked child).
fn close_cloexec_fds(keep: &[RawFd]) {
    // List the open descriptors (/dev/fd on macOS and the BSDs, /proc/self/fd on Linux) rather
    // than trying every possible one: the limit can be very high, and this runs for every fork.
    // A listing with nothing above 2 is not a real one (FreeBSD's /dev/fd without fdescfs lists
    // only 0 to 2): the directory's own descriptor would be there.
    let fds = ["/proc/self/fd", "/dev/fd"].iter().find_map(|dir| {
        let fds = std::fs::read_dir(dir)
            .ok()?
            .filter_map(|entry| entry.ok()?.file_name().to_str()?.parse::<RawFd>().ok())
            .collect::<Vec<RawFd>>();
        fds.iter().any(|&fd| fd > 2).then_some(fds)
    });
    // The directory's own descriptor is in the list, but it is closed by now, so F_GETFD fails.
    let close = |fd: RawFd| {
        if fd > 2 && !keep.contains(&fd) {
            // SAFETY: fcntl F_GETFD only takes integers and changes no memory.
            let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
            if flags >= 0 && flags & libc::FD_CLOEXEC != 0 {
                // SAFETY: close only takes an integer.  The fd is one of the shell's own
                // (close-on-exec), and the caller lists in keep the ones the child still uses, so
                // the child uses none of those closed here.
                unsafe { libc::close(fd) };
            }
        }
    };
    match fds {
        Some(fds) => fds.into_iter().for_each(close),
        None => each_open_fd(close),
    }
}

/// Call f with each open descriptor from 3 up to the limit on open files, found with poll (a
/// closed one comes back POLLNVAL), 1,024 to a call, on Linux: for when the open ones can't be
/// listed (no /proc).  Trying each possible descriptor would take a call for each, for
/// every fork, and stopped at 65,536.  No allocation: it runs in a forked child.
fn each_open_fd(mut f: impl FnMut(RawFd)) {
    const BATCH: usize = 1024;
    // SAFETY: rlimit is plain C data (all zeros is a valid value), and getrlimit writes only
    // the struct it is given.
    let mut limit: libc::rlimit = unsafe { std::mem::zeroed() };
    let max = if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &mut limit) } == 0 {
        // No further than Linux's default maximum (2^20), even with no limit or a higher one
        // (systemd allows 2^30): each poll is a call for every fork.
        let max = limit.rlim_cur.min(1 << 20);
        RawFd::try_from(max).unwrap_or(RawFd::MAX)
    } else {
        1 << 16
    };
    let mut fds = [libc::pollfd {
        fd: 0,
        events: 0,
        revents: 0,
    }; BATCH];
    let mut first: RawFd = 3;
    while first < max {
        let n = usize::try_from(max - first).map_or(BATCH, |left| left.min(BATCH));
        // (POLLIN: macOS reports no POLLNVAL for an entry asking for nothing.)
        for (fd, entry) in (first..).zip(fds[..n].iter_mut()) {
            *entry = libc::pollfd {
                fd,
                events: libc::POLLIN,
                revents: 0,
            };
        }
        // Only Linux's poll is trusted with this: macOS's says POLLNVAL for an open device
        // (/dev/null) too.  Elsewhere each descriptor is tried (f checks).
        // SAFETY: fds holds n initialized entries, and poll writes only their revents.  A
        // timeout of 0 doesn't wait.
        let polled = cfg!(any(target_os = "linux", target_os = "android"))
            && unsafe { libc::poll(fds.as_mut_ptr(), n as libc::nfds_t, 0) } >= 0;
        for entry in &fds[..n] {
            // (If poll failed, each is tried.)
            if !polled || entry.revents & libc::POLLNVAL == 0 {
                f(entry.fd);
            }
        }
        first = first.saturating_add(n as RawFd);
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
        // Only a foreground job gets the terminal.  (Ignore an error: this is done in both
        // parent and child.)
        if !job.background() {
            let _ = ttou_blocked(|| unistd::tcsetpgrp(Sys::terminal().fd(), pgid));
        }
    }
    // Without job control a child stays in the process group it was born in (the shell's, or a
    // subshell's), as in sh.
}

/// Run f with SIGTTOU blocked, so that a process outside the terminal's foreground process
/// group may set the terminal's foreground group and settings instead of being stopped: a new
/// job's child taking the terminal before the shell has given it, and a non-interactive shell
/// with set -m (which doesn't ignore SIGTTOU) taking it back after a job.
fn ttou_blocked<T>(f: impl FnOnce() -> T) -> T {
    let mut ttou = signal::SigSet::empty();
    ttou.add(Signal::SIGTTOU);
    let mut old = signal::SigSet::empty();
    let _ = signal::pthread_sigmask(signal::SigmaskHow::SIG_BLOCK, Some(&ttou), Some(&mut old));
    let result = f();
    let _ = signal::pthread_sigmask(signal::SigmaskHow::SIG_SETMASK, Some(&old), None);
    result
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
            target_os = "netbsd",
            target_vendor = "apple"
        ))]
        RLimit::MemLock => Ok(libc::RLIMIT_MEMLOCK),
        #[cfg(not(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd",
            target_vendor = "apple"
        )))]
        RLimit::MemLock => Err(Error::new(ErrorKind::Unsupported, "not on platform")),
        #[cfg(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd",
            target_vendor = "apple"
        ))]
        RLimit::RSS => Ok(libc::RLIMIT_RSS),
        #[cfg(not(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd",
            target_vendor = "apple"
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
            target_os = "netbsd",
            target_vendor = "apple"
        ))]
        RLimit::MaxProcs => Ok(libc::RLIMIT_NPROC),
        #[cfg(not(any(
            target_os = "android",
            target_os = "freebsd",
            target_os = "openbsd",
            target_os = "linux",
            target_os = "netbsd",
            target_vendor = "apple"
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

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::fd::AsRawFd;

    #[test]
    fn each_open_fd_finds_the_open_ones() {
        // An open descriptor, and one high up (other tests' threads open and close low ones).
        let file = File::open("/dev/null").unwrap();
        // SAFETY: fcntl F_DUPFD_CLOEXEC only takes integers; the copy is closed below.
        let high = unsafe { libc::fcntl(file.as_raw_fd(), libc::F_DUPFD_CLOEXEC, 200) };
        assert!(high >= 200);
        let mut open = Vec::new();
        each_open_fd(|fd| open.push(fd));
        assert!(open.contains(&file.as_raw_fd()));
        assert!(open.contains(&high));
        assert!(open.iter().all(|&fd| fd > 2));
        // SAFETY: high is this test's own descriptor, not used after.
        unsafe { libc::close(high) };
        // (Elsewhere every descriptor is given, open or not.)
        if cfg!(any(target_os = "linux", target_os = "android")) {
            let mut open = Vec::new();
            each_open_fd(|fd| open.push(fd));
            assert!(!open.contains(&high));
        }
    }
}
