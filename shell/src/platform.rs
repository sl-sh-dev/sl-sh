mod unix;

use crate::jobs::{Job, Jobs};
pub use crate::platform::unix::*;
use std::ffi::{CString, OsStr, OsString};
use std::io;
use std::path::Path;

/// Abstraction for a "platform" (for instance Unix or Windows).
pub trait Platform {
    type Pid;
    type FileDesc;
    type TermSettings;

    /// If terminal is a terminal then get it's term settings.
    fn get_term_settings(terminal: FileDesc) -> Result<TermSettings, io::Error>;
    /// Restore terminal settings and put the shell back into the foreground.
    fn restore_terminal(term_settings: &TermSettings) -> Result<(), io::Error>;
    /// Wait (stopped) until the shell is in terminal's foreground, at shell startup.  False if
    /// it can't be (not the controlling terminal): no job control then.
    fn terminal_foreground(terminal: FileDesc) -> bool;
    /// Puts the running process into its own process group.
    /// Do this during shell initialization.
    fn set_self_pgroup() -> Result<(), io::Error>;
    /// Grab control of terminal.
    /// Used for shell startup.
    fn grab_terminal(terminal: FileDesc) -> Result<(), io::Error>;
    /// Keep a private copy of the shell's terminal for job control, so redirecting stdin (as
    /// `{ ...; } < file` does in the shell) doesn't lose it.  Used for shell startup.
    fn keep_terminal(terminal: FileDesc);
    /// The shell's terminal (see keep_terminal; stdin before that).
    fn terminal() -> FileDesc;
    /// Put the shell's process group back in the terminal's foreground (settings unchanged).
    fn take_terminal() -> Result<(), io::Error>;
    /// stdin, or else stderr, if it is the controlling terminal: the terminal `set -m` in a
    /// script can use.  If the shell is in the background, it first stops until it is in the
    /// foreground (see terminal_foreground), as bash and dash.
    fn foreground_terminal() -> Option<FileDesc>;
    /// Return the input and output file descriptors for an anonymous pipe.
    fn anon_pipe() -> Result<(FileDesc, FileDesc), io::Error>;
    /// Close a raw file descriptor.
    fn close_fd(fd: FileDesc) -> Result<(), io::Error>;
    /// A close-on-exec copy of fd at 255 or above (10 if the fd limit is lower), for the
    /// shell's own files, out of the way of the fds scripts use.  The original stays open.
    fn dup_fd_high(fd: FileDesc) -> Result<FileDesc, io::Error>;

    /// Fork a process for job.  The child sets its signals back to the defaults, joins the job's
    /// process group (taking the terminal for a foreground job with job control), closes the
    /// close-on-exec fds except those in keep (see close_cloexec_fds), turns job control off for
    /// itself, runs child and exits with the status it returns.  The parent adds the process
    /// (named name) to the job.
    fn fork_child(
        name: &str,
        job: &mut Job,
        jobs: &mut Jobs,
        keep: &[i32],
        child: &mut dyn FnMut(&mut Jobs) -> i32,
    ) -> Result<(), io::Error>;
    /// Replace this (forked) process with the program argv\[0\]: file if the caller found it,
    /// else looked for on path (the shell's $PATH, which needn't be exported).  env
    /// (`NAME=value` entries) is its environment.  Only returns if that fails, after printing
    /// the error as sh does, with the status to exit with: 127 if it was not found, 126 if it
    /// could not be run.
    fn exec_argv(
        argv: &[OsString],
        file: Option<&Path>,
        path: Option<&OsStr>,
        env: &[CString],
    ) -> i32;
    /// The exec built-in: replace the shell itself with argv\[0\], with the signals its
    /// children get.  Only returns if that fails (as exec_argv), with the shell's signals as
    /// they were.
    fn exec_shell(
        argv: &[OsString],
        file: Option<&Path>,
        path: Option<&OsStr>,
        env: &[CString],
    ) -> i32;
    /// Start the program file (named argv\[0\]) without forking the shell (posix_spawn): in
    /// the shell's process group, with its fds and signal mask, the signals in defaults set to
    /// their default action and the others as the shell has them (ignored stays ignored).
    /// Err if it couldn't be started, after printing why as exec_argv does, with the status
    /// for it.
    fn spawn(file: &Path, argv: &[OsString], env: &[CString], defaults: &[i32])
    -> Result<Pid, i32>;
    /// The error for a program that isn't on $PATH (the shell knows it without exec): printed
    /// as exec_argv does, with its status, 127.
    fn not_found(program: &OsStr) -> i32;
    /// The lowest address of the calling thread's stack (it grows down to there), or 0 if
    /// unknown (see crate::stack).
    fn stack_lowest_address() -> usize;
    /// Close the fds marked close-on-exec (in a forked child, as exec would).  The shell's
    /// private fds (saved copies, the Lisp side of `sh` pipes, files Lisp opened) are all
    /// close-on-exec, so a child that runs shell code without exec (a subshell, a pipeline's
    /// built-in) does not keep them open either; fds the shell inherited stay open.
    fn close_cloexec_fds(keep: &[i32]);
    fn try_wait_pid(pid: Pid, job: &mut Job) -> (bool, Option<i32>);
    /// Wait for the job to finish or stop and return its exit status (None for a job with no
    /// processes).
    fn wait_job(job: &mut Job) -> Option<i32>;
    /// Like wait_job, but stop waiting and return None if the shell gets SIGINT (for the `wait`
    /// builtin).
    fn wait_job_interruptible(job: &mut Job) -> Option<i32>;
    /// Move the job to the foreground, continue it if stopped, and wait for it.  Returns its
    /// exit status.  The caller takes the terminal back (Jobs::terminal_back).
    fn foreground_job(job: &mut Job) -> Result<i32, io::Error>;
    /// Send signal to pid (a negative pid is a process group).
    fn send_signal(pid: i32, signal: OsSignal) -> Result<(), io::Error>;
    /// The signal number for a name (TERM, SIGTERM or term) or a number.
    fn signal_number(name: &str) -> Option<OsSignal>;
    /// The names of the signals (without SIG) with their numbers, in number order.
    fn signal_names() -> Vec<(OsSignal, String)>;
    /// The description of a signal as the C library gives it ("Terminated", or "Terminated: 15"
    /// on macOS); bash uses this to report a job killed by the signal.
    fn signal_description(signal: OsSignal) -> String;
    /// Move the job for job_num to te background and running (start a stopped job in the background).
    fn background_job(job: &mut Job) -> Result<(), io::Error>;
    /// Duplicate a raw file descriptor to another file descriptor.
    fn dup2_fd(src_fd: FileDesc, dst_fd: FileDesc) -> Result<FileDesc, io::Error>;
    /// Get the current PID.
    fn getpid() -> Pid;
    /// A Pid from its number.
    fn pid_from_raw(pid: i32) -> Pid;
    /// Get the current machines hostname if available.
    fn gethostname() -> Option<OsString>;
    /// Get current UID of the process.
    fn current_uid() -> u32;
    /// Get effective UID of the process.
    fn effective_uid() -> u32;
    /// Do the real and effective user ids, or group ids, differ (a setuid or setgid program)?
    fn ids_differ() -> bool;
    /// Set the effective and saved user and group ids to the real ones, for good.
    fn drop_privileges() -> Result<(), io::Error>;
    fn is_tty(terminal: FileDesc) -> bool;

    fn set_rlimit(rlimit: RLimit, values: RLimitVals) -> Result<(), io::Error>;
    fn get_rlimit(rlimit: RLimit) -> Result<RLimitVals, io::Error>;

    // umask operations, these can be NoOps if platform does not have umasks.
    /// If mask_string is a mode string then merge it with umask and set the current umask.
    /// If mask_string is an int then treat it as a umask and set the current umask (no merge)).
    fn merge_and_set_umask(current_umask: mode_t, mask_string: &str) -> Result<mode_t, io::Error>;
    /// Clears the current umask and returns the previous umask.
    fn get_and_clear_umask() -> mode_t;
    /// Set current umask to umask.
    fn set_umask(umask: mode_t) -> Result<(), io::Error>;
    /// The mask as `umask -S` writes it: the permissions it allows (`u=rwx,g=rx,o=rx`).
    fn umask_symbolic(umask: mode_t) -> String;
    /// Convert mode to the octal string umask format.
    fn to_octal_string(mode: mode_t) -> Result<String, io::Error> {
        let mut octal = format!("{:o}", mode);
        if octal.len() < 4 {
            while octal.len() < 4 {
                octal = "0".to_owned() + &octal;
            }
            Ok(octal)
        } else {
            let msg = format!("encountered invalid umask {octal}.");
            Err(io::Error::other(msg))
        }
    }
}

pub(crate) type Pid = <Sys as Platform>::Pid;
pub type FileDesc = <Sys as Platform>::FileDesc;
pub(crate) type TermSettings = <Sys as Platform>::TermSettings;

/// Trait to turn a UnixFileDesc into another object (like File).
pub trait FromFileDesc {
    /// Constructs a new instance of Self from the given UnixFileDesc.
    /// # Safety
    /// The fd passed in must be a valid and open file descriptor.
    /// It must also be the caller's to give up: the result owns it, and closes it when dropped.
    unsafe fn from_file_desc(fd: FileDesc) -> Self;
}

/// Holder for setting or getting rlimits (get/setrlimit).
#[derive(Copy, Clone, Debug)]
pub struct RLimitVals {
    pub(crate) current: u64,
    pub(crate) max: u64,
}

/// Abstraction over the various rlimits.
#[derive(Copy, Clone, Debug)]
pub enum RLimit {
    ///-b: The maximum socket buffer size. RLIMIT_SBSIZE (freebsd, dragonfly)
    SocketBufferSize,
    /// -c; The maximum size of core files created. RLIMIT_CORE
    /// The maximum size core file that this process can create. If the process terminates and would
    /// dump a core file larger than this, then no core file is created. So setting this limit to zero
    /// prevents core files from ever being created.
    CoreSize,
    /// -d: The maximum size of a process’s data segment. RLIMIT_DATA
    /// The maximum size of data memory for the process. If the process tries to allocate data memory
    /// beyond this amount, the allocation function fails.
    DataSize,
    /// -e: The maximum scheduling priority ("nice"). RLIMIT_NICE
    /// Specifies a ceiling to which the process's nice value can be raised using setpriority(2) or
    /// nice(2). The actual ceiling for the nice value is calculated as 20 - rlim_cur. (This
    /// strangeness occurs because negative numbers cannot be specified as resource limit values,
    /// since they typically have special meanings. For example, RLIM_INFINITY typically is the
    /// same as -1.)
    Nice,
    /// -f: The maximum size of files written by the shell and its children. RLIMIT_FSIZE
    /// The maximum size of file the process can create. Trying to write a larger file causes a signal: SIGXFSZ.
    FileSize,
    /// -i: The maximum number of pending signals.RLIMIT_SIGPENDING
    /// Specifies the limit on the number of signals that may be queued for the real user ID of the
    /// calling process. Both standard and real-time signals are counted for the purpose of checking
    /// this limit. However, the limit is only enforced for sigqueue(3); it is always possible to use
    /// kill(2) to queue one instance of any of the signals that are not already queued to the process.
    SigPending,
    /// -k: The maximum number of kqueues that may be allocated. RLIMIT_KQUEUES (freebsd)
    KQueues,
    /// -l: The maximum size that may be locked into memory. RLIMIT_MEMLOCK,
    /// The maximum size (in bytes) which a process may lock into memory
    /// using the mlock(2) system call.
    MemLock,
    /// -m: The maximum resident set size (many systems do not honor this limit). RLIMIT_RSS
    /// When there is memory pressure and swap is available, prioritize
    /// eviction of a process' resident pages beyond this amount (in bytes).
    RSS,
    /// -n: The maximum number of open file descriptors (most systems do not allow this value to be set). RLIMIT_NOFILE
    MaxFiles,
    // -p: The pipe buffer size.
    //PipeBufferSize,
    /// -q: The maximum number of bytes in POSIX message queues. RLIMIT_MSGQUEUE
    /// A limit on the number of bytes that can be allocated for POSIX
    /// message queues  for  the  real  user  ID  of  the  calling process.
    MessageQueueByte,
    /// -r: The maximum real-time scheduling priority. RLIMIT_RTPRIO
    RealTimePriority,
    /// -s: The maximum stack size. RLIMIT_STACK
    StackSize,
    /// -t: The maximum amount of cpu time in seconds. RLIMIT_CPU
    CpuTime,
    /// -u: The maximum number of processes available to a single user. RLIMIT_NPROC
    MaxProcs,
    /// -v: The maximum amount of virtual memory available to the shell, and, on some systems, to its children. RLIMIT_AS
    MaxMemory,
    /// -x: The maximum number of file locks. RLIMIT_LOCKS
    MaxFileLocks,
    /// -P: The maximum number of pseudoterminals. RLIMIT_NPTS
    MaxPtty,
    /// -R: The maximum time a real-time process can run before blocking, in microseconds. RLIMIT_RTTIME
    MaxRealTime,
    /// -T: The maximum number of threads. RLIMIT_NPROC (Same as MaxProcs- Linux)
    MaxThreads,
}
