use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

use nix::{
    libc,
    sys::signal::{self, SigHandler, Signal, sigaction},
};

static SIG_INT: AtomicBool = AtomicBool::new(false);

/// Ctrl-C happened: the shell got SIGINT before a wait, or a foreground command was killed by
/// SIGINT (see note_interrupt).
static INTERRUPTED: AtomicBool = AtomicBool::new(false);

/// Signals (a bit per number) that commands started from here keep ignored: those ignored when
/// the shell started (nohup, `trap '' INT` in the parent), and those a background subshell
/// ignores.  The shell's own handlers and ignores are reset in its children.
static KEEP_IGNORED: AtomicU64 = AtomicU64::new(0);

/// The signals reset (or kept ignored) in a new child process.
pub const CHILD_SIGNALS: [Signal; 9] = [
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

/// Record which signals were ignored when the shell started, so its commands keep them ignored
/// (as sh does).  Call first thing, before the shell sets up its own signals.  SIGPIPE is left
/// out: the Rust runtime ignores it before main.
pub fn save_startup_signals() {
    for sig in CHILD_SIGNALS {
        if sig == Signal::SIGPIPE {
            continue;
        }
        let mut old = unsafe { std::mem::zeroed::<libc::sigaction>() };
        let ignored = unsafe { libc::sigaction(sig as libc::c_int, std::ptr::null(), &mut old) }
            == 0
            && old.sa_sigaction == libc::SIG_IGN;
        if ignored {
            keep_ignored(sig);
        }
    }
}

/// Ignore sig in this process and keep it ignored in the commands it starts.
pub fn keep_ignored(sig: Signal) {
    let _ = unsafe { signal::signal(sig, SigHandler::SigIgn) };
    KEEP_IGNORED.fetch_or(1 << sig as u32, Ordering::Relaxed);
}

/// Should sig stay ignored in a child (see keep_ignored)?
pub fn kept_ignored(sig: Signal) -> bool {
    KEEP_IGNORED.load(Ordering::Relaxed) & (1 << sig as u32) != 0
}

extern "C" fn sig_int_handle(_: libc::c_int, _: *mut libc::siginfo_t, _: *mut libc::c_void) {
    SIG_INT.store(true, Ordering::Relaxed);
}

pub fn install_sigint_handler() -> bool {
    let result = unsafe {
        let sig_action = signal::SigAction::new(
            signal::SigHandler::SigAction(sig_int_handle),
            signal::SaFlags::empty(),
            signal::SigSet::empty(),
        );
        sigaction(signal::SIGINT, &sig_action)
    };

    if let Err(errno) = result {
        eprint!("ERROR Failed to install SIGINT handler due to: ");
        errln!("{} ({}).", errno.desc(), errno);
        false
    } else {
        true
    }
}

pub fn mask_signals() {
    /* Ignore interactive and job-control signals.  */
    unsafe {
        // Do not ignore SIGINT because we want the thread below to handle it (block it instead).
        //signal::signal(Signal::SIGINT, SigHandler::SigIgn).unwrap();
        signal::signal(Signal::SIGQUIT, SigHandler::SigIgn).unwrap();
        signal::signal(Signal::SIGTSTP, SigHandler::SigIgn).unwrap();
        signal::signal(Signal::SIGTTIN, SigHandler::SigIgn).unwrap();
        signal::signal(Signal::SIGTTOU, SigHandler::SigIgn).unwrap();
        // Ignoring sigchild will mess up waitpid and cause Command::spawn to panic under some conditions.
        //signal::signal(Signal::SIGCHLD, SigHandler::SigIgn).unwrap();
    }
}

pub fn test_clear_sigint() -> bool {
    SIG_INT.swap(false, Ordering::Relaxed)
}

/// Record a Ctrl-C the shell should act on: a foreground command killed by SIGINT, or a
/// SIGINT that came while the shell was busy.  An interactive shell then stops the loop or
/// list it is running (take_interrupt).
pub fn note_interrupt() {
    INTERRUPTED.store(true, Ordering::Relaxed);
}

/// Was there a Ctrl-C since the last call (note_interrupt, or SIGINT to the shell)?  Clears it.
pub fn take_interrupt() -> bool {
    let noted = INTERRUPTED.swap(false, Ordering::Relaxed);
    test_clear_sigint() || noted
}
