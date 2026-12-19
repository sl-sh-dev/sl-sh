use std::os::fd::RawFd;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU64, AtomicUsize, Ordering};

use nix::{
    errno::Errno,
    libc,
    sys::signal::{self, SigHandler, Signal, sigaction},
};

static SIG_INT: AtomicBool = AtomicBool::new(false);

/// Is the shell's SIGINT handler (sig_int_handle) installed?
static SIG_INT_HANDLED: AtomicBool = AtomicBool::new(false);

/// The wake pipe (a self-pipe), read and write ends, or -1.  The shell's signal handlers write
/// a byte to it after recording the signal, so a wait or read that blocks in poll or select
/// with it (see wait_for) wakes for a signal that comes after it last looked: checking for a
/// signal and then blocking in waitpid or read would miss one that comes in between.  Made when
/// first needed (see wake_fd), non-blocking and close-on-exec, at a high fd.
static WAKE_READ: AtomicI32 = AtomicI32::new(-1);
static WAKE_WRITE: AtomicI32 = AtomicI32::new(-1);

/// Write a byte to the wake pipe, if there is one.  Called from signal handlers (only
/// async-signal-safe calls, errno kept).  A full pipe already wakes, so a failed write is
/// fine.
fn wake() {
    let fd = WAKE_WRITE.load(Ordering::Relaxed);
    if fd >= 0 {
        let errno = Errno::last_raw();
        let byte = 0u8;
        // SAFETY: byte is a local u8, valid to read for the 1 byte written; write is
        // async-signal-safe.
        unsafe { libc::write(fd, (&byte as *const u8).cast(), 1) };
        Errno::set_raw(errno);
    }
}

/// Make the wake pipe if there isn't one yet, and return its read end.  Call before the
/// checks wait_for follows: a signal that comes before the pipe is there doesn't write to it.
/// None if it can't be made: wait_for then returns at once and the caller blocks as before
/// (and can miss a signal, see WAKE_READ).
pub(crate) fn wake_fd() -> Option<RawFd> {
    let fd = WAKE_READ.load(Ordering::Relaxed);
    if fd >= 0 {
        return Some(fd);
    }
    let mut fds = [-1; 2];
    // SAFETY: fds is a [c_int; 2], which pipe fills in with the two ends.
    if unsafe { libc::pipe(fds.as_mut_ptr()) } != 0 {
        return None;
    }
    // Out of the way of the fds scripts use (see dup_high); not at all if that would be below
    // 64.
    let [read, write] = fds.map(|fd| {
        let high = dup_high(fd, 64);
        // SAFETY: fd is a pipe end made above and owned only here, and not used after (high is
        // its copy, if there is one).
        unsafe { libc::close(fd) };
        if let Some(high) = high {
            // SAFETY: fcntl only takes integers; high is the open copy dup_high just made.
            unsafe {
                let flags = libc::fcntl(high, libc::F_GETFL);
                libc::fcntl(high, libc::F_SETFL, flags | libc::O_NONBLOCK);
            }
        }
        high
    });
    let (Some(read), Some(write)) = (read, write) else {
        for fd in [read, write].into_iter().flatten() {
            // SAFETY: fd is a copy dup_high just made, owned only here and not used after.
            unsafe { libc::close(fd) };
        }
        return None;
    };
    WAKE_READ.store(read, Ordering::Relaxed);
    // Last: a handler only writes once the pipe is complete.
    WAKE_WRITE.store(write, Ordering::Relaxed);
    Some(read)
}

/// A close-on-exec copy of fd for the shell's own use, out of the way of the fds scripts use
/// (exec 10>file): 255 and up, as bash, or with a lower fd limit (256 is common, 64 some) the
/// highest free one under it, but not below floor.  None if there is none.
pub(crate) fn dup_high(fd: RawFd, floor: libc::c_int) -> Option<RawFd> {
    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: limit is a valid rlimit, which getrlimit only writes into.
    let top = if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &mut limit) } == 0 {
        limit.rlim_cur.saturating_sub(1).min(255) as libc::c_int
    } else {
        255
    };
    // (F_DUPFD gives the lowest free fd from min up.)
    // SAFETY: fcntl only takes integers; the new fd is the caller's.
    (floor..=top)
        .rev()
        .map(|min| unsafe { libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, min) })
        .find(|high| *high >= 0)
}

/// Empty the wake pipe.
fn drain_wake(fd: RawFd) {
    let mut buf = [0u8; 64];
    loop {
        // SAFETY: buf is a local array, valid to write for the buf.len() bytes asked for.
        let n = unsafe { libc::read(fd, buf.as_mut_ptr().cast(), buf.len()) };
        if n <= 0 && !(n < 0 && Errno::last() == Errno::EINTR) {
            break;
        }
    }
}

/// In a new child, before its handlers can run: the wake pipe is the parent's (its fds are
/// closed with the other close-on-exec ones), so forget it.  The child makes its own if it
/// needs one; sharing the parent's, it could take a wakeup meant for the parent.
pub(crate) fn forget_wake() {
    WAKE_WRITE.store(-1, Ordering::Relaxed);
    WAKE_READ.store(-1, Ordering::Relaxed);
}

/// In a new child, once block_trapped(false) has unblocked SIGINT (blocked for the fork): the
/// child doesn't handle SIGINT (see reset_child_signals), until it sets that up itself.
pub(crate) fn forget_int_handler() {
    SIG_INT_HANDLED.store(false, Ordering::Relaxed);
}

/// What wait_for saw.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Ready {
    /// The fd can be read (or wait_for can't tell: read it, it blocks or fails as before).
    Fd,
    /// A signal came (or the wait was interrupted): check for it, then wait again.
    Signal,
}

/// Block until a signal handler writes to the wake pipe (Ready::Signal) or, with an fd, until
/// it can be read (Ready::Fd).  Make the pipe first (wake_fd), then check for the signals that
/// matter before each call: one that comes after the check wakes the call.  Without a wake
/// pipe, or with an fd select can't take, returns Ready::Fd at once (the caller blocks as
/// before).
pub(crate) fn wait_for(fd: Option<RawFd>) -> Ready {
    let wake = WAKE_READ.load(Ordering::Relaxed);
    if wake < 0 {
        return Ready::Fd;
    }
    let ready = match fd {
        // poll: it takes any fd (and a pipe on macOS, whose poll takes no devices).
        None => {
            let mut pfd = libc::pollfd {
                fd: wake,
                events: libc::POLLIN,
                revents: 0,
            };
            // SAFETY: pfd is one valid pollfd, and the count passed is 1.
            if unsafe { libc::poll(&mut pfd, 1, -1) } < 0 && Errno::last() != Errno::EINTR {
                return Ready::Fd;
            }
            Ready::Signal
        }
        // select: fd may be a terminal, which macOS's poll does not take.
        Some(fd) => {
            let limit = libc::FD_SETSIZE as RawFd;
            if !(0..limit).contains(&fd) || wake >= limit {
                return Ready::Fd;
            }
            // Safety: set is a valid fd_set, cleared before use, and both fds are below
            // FD_SETSIZE.
            unsafe {
                let mut set = std::mem::zeroed::<libc::fd_set>();
                libc::FD_ZERO(&mut set);
                libc::FD_SET(wake, &mut set);
                libc::FD_SET(fd, &mut set);
                let none = std::ptr::null_mut();
                let n = libc::select(fd.max(wake) + 1, &mut set, none, none, std::ptr::null_mut());
                if n < 0 {
                    return if Errno::last() == Errno::EINTR {
                        Ready::Signal
                    } else {
                        // (A bad fd: read reports it.)
                        Ready::Fd
                    };
                }
                if libc::FD_ISSET(fd, &set) {
                    Ready::Fd
                } else {
                    Ready::Signal
                }
            }
        }
    };
    drain_wake(wake);
    ready
}

/// Could a signal wake a read (see wait_for)?  A trapped signal (but SIGCHLD, which doesn't
/// end a read), or SIGINT with the shell's handler.  Without one, a read just blocks.
pub(crate) fn read_wakeable() -> bool {
    TRAPPED.load(Ordering::Relaxed) & !bit(libc::SIGCHLD) != 0
        || SIG_INT_HANDLED.load(Ordering::Relaxed)
}

extern "C" fn child_wake(_: libc::c_int, _: *mut libc::siginfo_t, _: *mut libc::c_void) {
    wake();
}

/// While one is alive, SIGCHLD wakes wait_for: a child that ends or stops.  Its handler is the
/// shell's only while it waits (it does no more than wake, with SA_RESTART), then is put back.
/// A trapped SIGCHLD keeps its trap's handler, which wakes too.
pub(crate) struct ChildWake(Option<libc::sigaction>);

impl ChildWake {
    /// Also makes the wake pipe (wake_fd).
    pub(crate) fn new() -> Self {
        wake_fd();
        if TRAPPED.load(Ordering::Relaxed) & bit(libc::SIGCHLD) != 0 {
            return ChildWake(None);
        }
        let old = signal_action(libc::SIGCHLD);
        let handler: extern "C" fn(libc::c_int, *mut libc::siginfo_t, *mut libc::c_void) =
            child_wake;
        // (A handler, unlike SIG_IGN, also keeps the children waitable.)
        if set_handler(
            libc::SIGCHLD,
            handler as usize,
            libc::SA_SIGINFO | libc::SA_RESTART,
        )
        .is_err()
        {
            return ChildWake(None);
        }
        ChildWake(Some(old))
    }
}

impl Default for ChildWake {
    fn default() -> Self {
        Self::new()
    }
}

impl Drop for ChildWake {
    fn drop(&mut self) {
        if let Some(old) = &self.0 {
            // SAFETY: old is the action signal_action read in new, so this puts back what was
            // installed before.
            unsafe { libc::sigaction(libc::SIGCHLD, old, std::ptr::null_mut()) };
        }
    }
}

/// Ctrl-C happened: the shell got SIGINT before a wait, or a foreground command was killed by
/// SIGINT (see note_interrupt).
static INTERRUPTED: AtomicBool = AtomicBool::new(false);

/// Signals (a bit per number) that commands started from here keep ignored: those ignored when
/// the shell started (nohup, `trap '' INT` in the parent), and those a background subshell
/// ignores.  The shell's own handlers and ignores are reset in its children.
static KEEP_IGNORED: AtomicU64 = AtomicU64::new(0);

/// Signals (a bit per number) that were ignored when the shell started: a non-interactive
/// shell can't trap them (POSIX trap).  Cleared when the shell is interactive (see
/// forget_entry_ignored), which can.
static ENTRY_IGNORED: AtomicU64 = AtomicU64::new(0);

/// Signals (a bit per number) that were ignored when the shell started, kept as it was (see
/// ignored_at_startup).
static STARTUP_IGNORED: AtomicU64 = AtomicU64::new(0);

/// Was SIGPIPE ignored when the program started (see record_sigpipe)?
static SIGPIPE_IGNORED: AtomicBool = AtomicBool::new(false);

/// Record how SIGPIPE was handled when the program started, before the Rust runtime ignores
/// it (it does so in main, after a program's initializers run).  Run as an initializer: a
/// function in the platform's list of them.
extern "C" fn record_sigpipe() {
    // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value; the query
    // only writes into old.  A plain system call: it works before main has set anything up.
    let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
    let ignored = unsafe { libc::sigaction(libc::SIGPIPE, std::ptr::null(), &mut old) } == 0
        && old.sa_sigaction == libc::SIG_IGN;
    SIGPIPE_IGNORED.store(ignored, Ordering::Relaxed);
}

#[used]
// SAFETY: the section is an array of pointers to `extern "C" fn()`, called before main,
// and this static is one; record_sigpipe needs nothing set up (see above).
#[cfg_attr(
    any(target_os = "linux", target_os = "android", target_os = "freebsd"),
    unsafe(link_section = ".init_array")
)]
// SAFETY: as above: __mod_init_func is Mach-O's array of initializer pointers.
#[cfg_attr(
    target_vendor = "apple",
    unsafe(link_section = "__DATA,__mod_init_func")
)]
static RECORD_SIGPIPE: extern "C" fn() = record_sigpipe;

/// Signals with a trap command: the shell's handler (trap_handle) is installed, and is reset in
/// a child.
static TRAPPED: AtomicU64 = AtomicU64::new(0);

/// Trapped signals that came and whose command has not run yet (see traps::run_pending).
static PENDING: AtomicU64 = AtomicU64::new(0);

/// Trapped signals whose command is running: they wait until it is done (other signals' traps
/// can run meanwhile, as bash).
static RUNNING: AtomicU64 = AtomicU64::new(0);

/// The bit for a signal (1 to 64: Linux's real-time signals go to 64) in a mask.
fn bit(sig: i32) -> u64 {
    if (1..=64).contains(&sig) {
        1 << (sig - 1)
    } else {
        0
    }
}

/// The lowest signal in a mask that isn't empty.
fn lowest(mask: u64) -> i32 {
    mask.trailing_zeros() as i32 + 1
}

/// The signals in a mask.
fn signals_in(mask: u64) -> impl Iterator<Item = i32> {
    (1..=64).filter(move |sig| mask & bit(*sig) != 0)
}

/// The signals reset (or kept ignored) in a new child process.
pub(crate) const CHILD_SIGNALS: [Signal; 9] = [
    Signal::SIGINT,
    Signal::SIGHUP,
    Signal::SIGTERM,
    Signal::SIGQUIT,
    Signal::SIGTSTP,
    Signal::SIGTTIN,
    Signal::SIGTTOU,
    Signal::SIGCHLD,
    Signal::SIGPIPE,
];

/// The signals a program started with Platform::spawn gets the default action for: what
/// reset_child_signals gives a forked child.  None if spawn can't give it that: a signal kept
/// ignored in children that the shell doesn't ignore itself (spawn can only leave it as it
/// is), or SIGCHLD kept ignored (ignored only in the program, see exec_argv).
pub(crate) fn spawn_defaults() -> Option<Vec<i32>> {
    let keep = KEEP_IGNORED.load(Ordering::Relaxed);
    let mut defaults = Vec::with_capacity(CHILD_SIGNALS.len());
    for sig in CHILD_SIGNALS {
        let sig = sig as i32;
        if keep & bit(sig) == 0 {
            defaults.push(sig);
        } else if sig == libc::SIGCHLD || signal_action(sig).sa_sigaction != libc::SIG_IGN {
            return None;
        }
    }
    defaults
        .extend(trapped().filter(|sig| !CHILD_SIGNALS.iter().any(|child| *child as i32 == *sig)));
    Some(defaults)
}

/// Record which signals were ignored when the shell started, so its commands keep them ignored
/// (as sh does).  Call first thing, before the shell sets up its own signals.  SIGPIPE, which
/// the Rust runtime ignores before main, is as record_sigpipe found it.  Only the first call
/// does anything: a second would take the shell's own fault handler for the runtime's (see
/// forward_sent_faults), and a fault would then call it until the stack ran out.
pub fn save_startup_signals() {
    static SAVED: AtomicBool = AtomicBool::new(false);
    if SAVED.swap(true, Ordering::Relaxed) {
        return;
    }
    // (Using the initializer keeps it in the program on every platform's linker.)
    let pipe_ignored = std::hint::black_box(RECORD_SIGPIPE) as usize != 0
        && SIGPIPE_IGNORED.load(Ordering::Relaxed);
    for sig in Signal::iterator() {
        if matches!(sig, Signal::SIGKILL | Signal::SIGSTOP) {
            continue;
        }
        let ignored = if sig == Signal::SIGPIPE {
            pipe_ignored
        } else {
            // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value; the query
            // only writes into old.
            let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
            let found = unsafe { libc::sigaction(sig as libc::c_int, std::ptr::null(), &mut old) };
            found == 0 && old.sa_sigaction == libc::SIG_IGN
        };
        if ignored {
            keep_ignored(sig);
            ENTRY_IGNORED.fetch_or(bit(sig as i32), Ordering::Relaxed);
            STARTUP_IGNORED.fetch_or(bit(sig as i32), Ordering::Relaxed);
        }
    }
    // Signals nix has no name for (Linux's real-time ones), by number.  Ignored ones stay so
    // in children (an ignored signal stays ignored across fork and exec).
    for sig in (1..=64).filter(|&sig| Signal::try_from(sig).is_err()) {
        // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value.
        let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
        // Safety: old is a valid sigaction to fill in; an invalid number just fails.
        let found = unsafe { libc::sigaction(sig, std::ptr::null(), &mut old) };
        if found == 0 && old.sa_sigaction == libc::SIG_IGN {
            set_kept_ignored(sig, true);
            ENTRY_IGNORED.fetch_or(bit(sig), Ordering::Relaxed);
            STARTUP_IGNORED.fetch_or(bit(sig), Ordering::Relaxed);
        }
    }
    forward_sent_faults();
}

/// The handlers the Rust runtime set for SIGSEGV and SIGBUS (to report a stack overflow), by
/// index in FAULT_SIGNALS; 0 if none.
static FAULT_HANDLERS: [AtomicUsize; 2] = [AtomicUsize::new(0), AtomicUsize::new(0)];
const FAULT_SIGNALS: [libc::c_int; 2] = [libc::SIGSEGV, libc::SIGBUS];

/// The Rust runtime catches SIGSEGV and SIGBUS (to report a stack overflow), so `kill -s SEGV
/// $$` would do nothing: put a handler in front of its handler that then gives the signal its
/// default action, as any program gets.
fn forward_sent_faults() {
    for (i, &sig) in FAULT_SIGNALS.iter().enumerate() {
        // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value; the query
        // only writes into old.
        let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
        if unsafe { libc::sigaction(sig, std::ptr::null(), &mut old) } != 0
            || old.sa_sigaction == libc::SIG_DFL
            || old.sa_sigaction == libc::SIG_IGN
            || old.sa_flags & libc::SA_SIGINFO == 0
        {
            continue;
        }
        FAULT_HANDLERS[i].store(old.sa_sigaction, Ordering::Relaxed);
        let mut new = old;
        new.sa_sigaction = forward_fault as *const () as usize;
        // Safety: new is a valid action whose handler only uses async-signal-safe calls.
        unsafe { libc::sigaction(sig, &new, std::ptr::null_mut()) };
    }
}

/// Run the runtime's handler: for a stack overflow it reports it and aborts; otherwise it
/// puts the default action back and returns.  Then raise the signal: one sent by a process
/// (which wouldn't come again) ends the shell as it would any program, and a real fault ends
/// it the same way (the signal is blocked here, so it comes as the handler returns).
extern "C" fn forward_fault(
    sig: libc::c_int,
    info: *mut libc::siginfo_t,
    context: *mut libc::c_void,
) {
    let handler = FAULT_SIGNALS
        .iter()
        .position(|&fault_sig| fault_sig == sig)
        .map_or(0, |i| FAULT_HANDLERS[i].load(Ordering::Relaxed));
    if handler != 0 {
        // FAULT_HANDLERS[i] is only stored in forward_sent_faults, from the sa_sigaction that
        // sigaction reported for this signal, and only when it is not SIG_DFL or SIG_IGN and
        // SA_SIGINFO is set: then it is a handler the kernel calls as void (*)(int, siginfo_t *,
        // void *), which is this type (the Rust runtime's handler is declared so), and it is not
        // null (checked above).  It is stored before forward_fault is installed, and
        // save_startup_signals runs once (first thing in main), so it is never forward_fault.
        // Safety: it was installed as an SA_SIGINFO handler (checked in forward_sent_faults).
        let handler: extern "C" fn(libc::c_int, *mut libc::siginfo_t, *mut libc::c_void) =
            unsafe { std::mem::transmute(handler) };
        handler(sig, info, context);
    }
    // Safety: sigaction and raise are async-signal-safe.
    unsafe {
        let mut default = std::mem::zeroed::<libc::sigaction>();
        default.sa_sigaction = libc::SIG_DFL;
        libc::sigaction(sig, &default, std::ptr::null_mut());
        libc::raise(sig);
    }
}

/// Was sig ignored when the shell started, as a non-interactive shell must leave it?
pub(crate) fn ignored_on_entry(sig: i32) -> bool {
    ENTRY_IGNORED.load(Ordering::Relaxed) & bit(sig) != 0
}

/// Was sig ignored when the shell started (even if the shell is interactive)?
pub(crate) fn ignored_at_startup(sig: i32) -> bool {
    STARTUP_IGNORED.load(Ordering::Relaxed) & bit(sig) != 0
}

/// The shell is interactive: it can trap signals that were ignored when it started, and so
/// can its subshells (POSIX trap).  What it runs still gets them ignored until a trap
/// changes them.
pub(crate) fn forget_entry_ignored() {
    ENTRY_IGNORED.store(0, Ordering::Relaxed);
}

/// The default action of a signal, as signal_action gives an action.
pub(crate) fn default_action() -> libc::sigaction {
    // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value.
    let mut action = unsafe { std::mem::zeroed::<libc::sigaction>() };
    action.sa_sigaction = libc::SIG_DFL;
    action
}

/// The shell has job control at a terminal: the stop signals are its to manage, so its jobs
/// get their default actions even if they were ignored when it started (tmux starts every
/// pane's command with SIGTTIN and SIGTTOU ignored; a job reading the terminal in the
/// background must stop, not get EIO), as in bash and dash.
pub(crate) fn take_stop_signals() {
    for sig in [libc::SIGTSTP, libc::SIGTTIN, libc::SIGTTOU] {
        set_kept_ignored(sig, false);
    }
}

/// Keep sig ignored in children (on), or not.  Only the record: see keep_ignored.
pub(crate) fn set_kept_ignored(sig: i32, on: bool) {
    if on {
        KEEP_IGNORED.fetch_or(bit(sig), Ordering::Relaxed);
    } else {
        KEEP_IGNORED.fetch_and(!bit(sig), Ordering::Relaxed);
    }
}

extern "C" fn trap_handle(sig: libc::c_int, _: *mut libc::siginfo_t, _: *mut libc::c_void) {
    // Only the trap runs: a trapped SIGINT doesn't stop what the shell runs (as bash).
    PENDING.fetch_or(bit(sig), Ordering::Relaxed);
    wake();
}

/// sig came (Ctrl-C typed at the prompt, which the line editor reads as a key, or one that
/// reached only a foreground job): run its trap as if the signal had come, if it has one.
/// Whether it has one.
pub(crate) fn note_trapped(sig: i32) -> bool {
    let trapped = TRAPPED.load(Ordering::Relaxed) & bit(sig) != 0;
    if trapped {
        PENDING.fetch_or(bit(sig), Ordering::Relaxed);
    }
    trapped
}

/// Ctrl-C typed at the prompt (see note_trapped).
pub fn note_ctrl_c() {
    let _ = note_trapped(libc::SIGINT);
}

/// Block (true) or unblock the trapped signals, and SIGINT if the shell handles it.  fork
/// blocks them so that one that comes before the child has reset its handlers gets the default
/// action in the child (not lost as a trap the child has forgotten, or a Ctrl-C the child's
/// copy of the shell's handler swallows), and is still the parent's when it is for the parent.
pub(crate) fn block_trapped(block: bool) {
    let mut mask = TRAPPED.load(Ordering::Relaxed);
    if SIG_INT_HANDLED.load(Ordering::Relaxed) {
        mask |= bit(libc::SIGINT);
    }
    if mask == 0 {
        return;
    }
    // Safety: set is a valid sigset_t, set up by sigemptyset before use.
    unsafe {
        let mut set = std::mem::zeroed::<libc::sigset_t>();
        libc::sigemptyset(&mut set);
        for sig in signals_in(mask) {
            libc::sigaddset(&mut set, sig);
        }
        let how = if block {
            libc::SIG_BLOCK
        } else {
            libc::SIG_UNBLOCK
        };
        libc::sigprocmask(how, &set, std::ptr::null_mut());
    }
}

/// How sig is handled now.
pub(crate) fn signal_action(sig: i32) -> libc::sigaction {
    // SAFETY: sigaction is plain C data, so all-zero bytes are a valid value; the query
    // only writes into old (an invalid sig just fails and leaves it zero: SIG_DFL).
    let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
    unsafe { libc::sigaction(sig, std::ptr::null(), &mut old) };
    old
}

/// Handle sig as action says (one from signal_action).
pub(crate) fn set_signal_action(sig: i32, action: &libc::sigaction) {
    // SAFETY: action is one signal_action or default_action gave, so its handler is SIG_DFL,
    // SIG_IGN or one that was installed before.
    unsafe { libc::sigaction(sig, action, std::ptr::null_mut()) };
    TRAPPED.fetch_and(!bit(sig), Ordering::Relaxed);
}

/// Catch sig for a trap: it is recorded as pending (see run_pending).  Without SA_RESTART, so
/// it interrupts a wait or a read.
pub(crate) fn catch_signal(sig: i32) -> Result<(), nix::errno::Errno> {
    let handler: extern "C" fn(libc::c_int, *mut libc::siginfo_t, *mut libc::c_void) = trap_handle;
    set_handler(sig, handler as usize, libc::SA_SIGINFO)?;
    TRAPPED.fetch_or(bit(sig), Ordering::Relaxed);
    Ok(())
}

/// Ignore sig (trap '' SIG).  Not SIGCHLD in the shell itself: ignored, the system reaps the
/// children and their statuses are lost.  It stays ignored in the commands the shell starts
/// (see set_kept_ignored), as bash.
pub(crate) fn ignore_signal(sig: i32) -> Result<(), nix::errno::Errno> {
    let handler = if sig == libc::SIGCHLD {
        libc::SIG_DFL
    } else {
        libc::SIG_IGN
    };
    set_handler(sig, handler, 0)?;
    TRAPPED.fetch_and(!bit(sig), Ordering::Relaxed);
    Ok(())
}

/// sigaction for any signal number (nix's Signal has no real-time signals), with an empty mask.
fn set_handler(sig: i32, handler: usize, flags: libc::c_int) -> Result<(), nix::errno::Errno> {
    if bit(sig) == 0 {
        return Err(nix::errno::Errno::EINVAL);
    }
    // Safety: action is a valid sigaction; handler is SIG_IGN or an async-signal-safe handler
    // of the kind flags says.
    unsafe {
        let mut action = std::mem::zeroed::<libc::sigaction>();
        action.sa_sigaction = handler;
        action.sa_flags = flags;
        libc::sigemptyset(&mut action.sa_mask);
        if libc::sigaction(sig, &action, std::ptr::null_mut()) != 0 {
            return Err(nix::errno::Errno::last());
        }
    }
    Ok(())
}

/// The signals that have a trap command (their handler is the shell's).
pub(crate) fn trapped() -> impl Iterator<Item = i32> {
    signals_in(TRAPPED.load(Ordering::Relaxed))
}

/// In a new child: its handlers were reset, and the traps that came are the parent's.
pub(crate) fn forget_traps() {
    TRAPPED.store(0, Ordering::Relaxed);
    PENDING.store(0, Ordering::Relaxed);
    RUNNING.store(0, Ordering::Relaxed);
}

/// A trapped signal that came and whose trap can run now (its own isn't running), if any (the
/// lowest), without taking it.
pub fn pending_trap() -> Option<i32> {
    let mask = PENDING.load(Ordering::Relaxed) & !RUNNING.load(Ordering::Relaxed);
    (mask != 0).then(|| lowest(mask))
}

/// A Ctrl-C came while a command ran (the terminal shows ^C): the next prompt starts a new
/// line (see take_newline_due).
static NEWLINE_DUE: AtomicBool = AtomicBool::new(false);

/// Is a new line due before the next prompt (a Ctrl-C came since the last)?  Clears it.
pub(crate) fn take_newline_due() -> bool {
    NEWLINE_DUE.swap(false, Ordering::Relaxed)
}

/// pending_trap, but not sig.
pub(crate) fn pending_trap_but(sig: i32) -> Option<i32> {
    let mask = PENDING.load(Ordering::Relaxed) & !RUNNING.load(Ordering::Relaxed) & !bit(sig);
    (mask != 0).then(|| lowest(mask))
}

/// Take the trapped signals that came and whose traps can run now (see pending_trap).
pub(crate) fn take_pending_traps() -> Vec<i32> {
    let mask = PENDING.load(Ordering::Relaxed) & !RUNNING.load(Ordering::Relaxed);
    PENDING.fetch_and(!mask, Ordering::Relaxed);
    signals_in(mask).collect()
}

/// sig's trap is running (true) or done.
pub(crate) fn set_trap_running(sig: i32, running: bool) {
    if running {
        RUNNING.fetch_or(bit(sig), Ordering::Relaxed);
    } else {
        RUNNING.fetch_and(!bit(sig), Ordering::Relaxed);
    }
}

/// Forget that sig came (since it was last taken).
pub(crate) fn clear_pending(sig: i32) {
    PENDING.fetch_and(!bit(sig), Ordering::Relaxed);
}

/// Ignore sig in this process and keep it ignored in the commands it starts.  SIGCHLD only in
/// those (see ignore_signal): the shell gets the default action.
pub(crate) fn keep_ignored(sig: Signal) {
    let handler = if sig == Signal::SIGCHLD {
        SigHandler::SigDfl
    } else {
        SigHandler::SigIgn
    };
    // SAFETY: SIG_IGN and SIG_DFL install no handler, so there is no handler code to be
    // async-signal-safe.
    let _ = unsafe { signal::signal(sig, handler) };
    KEEP_IGNORED.fetch_or(bit(sig as i32), Ordering::Relaxed);
}

/// Should sig stay ignored in a child (see keep_ignored)?
pub(crate) fn kept_ignored(sig: Signal) -> bool {
    KEEP_IGNORED.load(Ordering::Relaxed) & bit(sig as i32) != 0
}

extern "C" fn sig_int_handle(_: libc::c_int, _: *mut libc::siginfo_t, _: *mut libc::c_void) {
    SIG_INT.store(true, Ordering::Relaxed);
    NEWLINE_DUE.store(true, Ordering::Relaxed);
    wake();
}

pub(crate) fn install_sigint_handler() -> bool {
    // SAFETY: sig_int_handle only stores to an atomic and calls wake, both
    // async-signal-safe.
    let result = unsafe {
        let sig_action = signal::SigAction::new(
            signal::SigHandler::SigAction(sig_int_handle),
            signal::SaFlags::empty(),
            signal::SigSet::empty(),
        );
        sigaction(signal::SIGINT, &sig_action)
    };

    if let Err(errno) = result {
        errln!(
            "ERROR Failed to install SIGINT handler due to: {} ({}).",
            errno.desc(),
            errno
        );
        false
    } else {
        SIG_INT_HANDLED.store(true, Ordering::Relaxed);
        true
    }
}

pub fn mask_signals() {
    take_stop_signals();
    /* Ignore interactive and job-control signals.  */
    // SAFETY: SIG_IGN installs no handler, so there is no handler code to be
    // async-signal-safe.
    unsafe {
        // Do not ignore SIGINT because we want the thread below to handle it (block it instead).
        //signal::signal(Signal::SIGINT, SigHandler::SigIgn).unwrap();
        // Only EINVAL is a realistic failure and these are static constants, so the results
        // are ignored (as elsewhere in the crate) rather than unwrapped.
        let _ = signal::signal(Signal::SIGQUIT, SigHandler::SigIgn);
        // An interactive shell is not killed by SIGTERM (POSIX), as bash and dash.
        let _ = signal::signal(Signal::SIGTERM, SigHandler::SigIgn);
        let _ = signal::signal(Signal::SIGTSTP, SigHandler::SigIgn);
        let _ = signal::signal(Signal::SIGTTIN, SigHandler::SigIgn);
        let _ = signal::signal(Signal::SIGTTOU, SigHandler::SigIgn);
        // Ignoring sigchild will mess up waitpid and cause Command::spawn to panic under some conditions.
        //signal::signal(Signal::SIGCHLD, SigHandler::SigIgn).unwrap();
    }
}

/// Has SIGINT come (to an interactive shell, see sig_int_handle) and not been taken yet?
pub(crate) fn sigint_pending() -> bool {
    SIG_INT.load(Ordering::Relaxed)
}

pub(crate) fn test_clear_sigint() -> bool {
    SIG_INT.swap(false, Ordering::Relaxed)
}

/// Record a Ctrl-C the shell should act on: a foreground command killed by SIGINT, or a
/// SIGINT that came while the shell was busy.  An interactive shell then stops the loop or
/// list it is running (take_interrupt).
pub(crate) fn note_interrupt() {
    INTERRUPTED.store(true, Ordering::Relaxed);
    NEWLINE_DUE.store(true, Ordering::Relaxed);
}

/// Was there a Ctrl-C since the last call (note_interrupt, or SIGINT to the shell)?  Clears it.
pub(crate) fn take_interrupt() -> bool {
    let noted = INTERRUPTED.swap(false, Ordering::Relaxed);
    test_clear_sigint() || noted
}
