//! Where the calling thread's stack ends (see Platform::stack_lowest_address).

use nix::libc;

/// The lowest address of the calling thread's stack (stacks grow down to it), or 0 if this
/// system can't say.
#[cfg(target_vendor = "apple")]
pub(super) fn lowest_address() -> usize {
    unsafe {
        // The address is the stack's top (its highest address).
        let thread = libc::pthread_self();
        let top = libc::pthread_get_stackaddr_np(thread) as usize;
        top.saturating_sub(libc::pthread_get_stacksize_np(thread))
    }
}

#[cfg(target_os = "openbsd")]
pub(super) fn lowest_address() -> usize {
    unsafe {
        // ss_sp is the stack's top.
        let mut stack = std::mem::zeroed::<libc::stack_t>();
        if libc::pthread_stackseg_np(libc::pthread_self(), &mut stack) != 0 {
            return 0;
        }
        (stack.ss_sp as usize).saturating_sub(stack.ss_size)
    }
}

/// From the thread's attributes (pthread_attr_getstack gives the lowest address), which
/// pthread_getattr_np or pthread_attr_get_np fill in.
#[cfg(any(
    target_os = "linux",
    target_os = "android",
    target_os = "netbsd",
    target_os = "haiku",
    target_os = "hurd",
    target_os = "cygwin",
    target_os = "solaris",
    target_os = "freebsd",
    target_os = "dragonfly",
    target_os = "illumos",
))]
pub(super) fn lowest_address() -> usize {
    unsafe {
        let mut attr = std::mem::zeroed::<libc::pthread_attr_t>();
        if !thread_attributes(&mut attr) {
            return 0;
        }
        let mut addr = std::ptr::null_mut();
        let mut size = 0;
        let found = libc::pthread_attr_getstack(&attr, &mut addr, &mut size) == 0;
        libc::pthread_attr_destroy(&mut attr);
        if !found {
            return 0;
        }
        let low = addr as usize;
        #[cfg(any(target_os = "linux", target_os = "android"))]
        if let Some(low) = main_thread_low(low, low + size) {
            return low;
        }
        low
    }
}

/// Linux's main thread: its stack grows on demand up to the stack size limit.  glibc's
/// attributes count that, but with no limit they go down to the next mapping: keep above the
/// guard gap the kernel leaves there (256 pages: up to 16 MB with 64 KB pages).  musl's give
/// only what is mapped so far: use the top less the limit (unknown, 0, with no limit).  None
/// for other threads (their attributes are right).
#[cfg(any(target_os = "linux", target_os = "android"))]
fn main_thread_low(low: usize, top: usize) -> Option<usize> {
    const GUARD_GAP: usize = 16 << 20;
    unsafe {
        if libc::gettid() != libc::getpid() {
            return None;
        }
        let mut limit = std::mem::zeroed::<libc::rlimit>();
        if libc::getrlimit(libc::RLIMIT_STACK, &mut limit) != 0 {
            return None;
        }
        let unlimited = limit.rlim_cur == libc::RLIM_INFINITY;
        Some(if cfg!(target_env = "musl") {
            if unlimited {
                0
            } else {
                top.saturating_sub(limit.rlim_cur as usize)
            }
        } else if unlimited {
            low + GUARD_GAP
        } else {
            low
        })
    }
}

/// Fill attr in for the calling thread (true if done: destroy it after).
#[cfg(any(
    target_os = "linux",
    target_os = "android",
    target_os = "netbsd",
    target_os = "haiku",
    target_os = "hurd",
    target_os = "cygwin",
    target_os = "solaris",
))]
unsafe fn thread_attributes(attr: &mut libc::pthread_attr_t) -> bool {
    unsafe { libc::pthread_getattr_np(libc::pthread_self(), attr) == 0 }
}

#[cfg(any(target_os = "freebsd", target_os = "dragonfly", target_os = "illumos"))]
unsafe fn thread_attributes(attr: &mut libc::pthread_attr_t) -> bool {
    unsafe {
        // pthread_attr_get_np fills in an initialized attr.
        if libc::pthread_attr_init(attr) != 0 {
            return false;
        }
        if libc::pthread_attr_get_np(libc::pthread_self(), attr) != 0 {
            libc::pthread_attr_destroy(attr);
            return false;
        }
        true
    }
}

#[cfg(not(any(
    target_vendor = "apple",
    target_os = "openbsd",
    target_os = "linux",
    target_os = "android",
    target_os = "netbsd",
    target_os = "haiku",
    target_os = "hurd",
    target_os = "cygwin",
    target_os = "solaris",
    target_os = "freebsd",
    target_os = "dragonfly",
    target_os = "illumos",
)))]
pub(super) fn lowest_address() -> usize {
    0
}
