//! How much stack the current thread has left, so deep nesting (the parser, functions, `eval`,
//! `.`, arithmetic) stops with an error instead of overflowing the stack and killing the shell.

use nix::libc;
use std::cell::Cell;

/// Stop going deeper with less than this left: a debug build's frames are large, and the
/// furthest apart two checks are (arithmetic between two shell levels) takes about this much.
const RESERVE: usize = 512 * 1024;

thread_local! {
    /// The lowest address of this thread's stack: None until looked up, Some(0) if unknown.
    static LOW: Cell<Option<usize>> = const { Cell::new(None) };
}

/// True if the stack is nearly used up (never true where its size can't be found).
pub fn low() -> bool {
    let low = LOW.with(|cell| match cell.get() {
        Some(low) => low,
        None => {
            let low = lowest_address();
            cell.set(Some(low));
            low
        }
    });
    if low == 0 {
        return false;
    }
    let here = 0u8;
    let sp = std::hint::black_box(&here) as *const u8 as usize;
    sp.saturating_sub(low) < RESERVE
}

#[cfg(target_vendor = "apple")]
fn lowest_address() -> usize {
    unsafe {
        let thread = libc::pthread_self();
        let top = libc::pthread_get_stackaddr_np(thread) as usize;
        top.saturating_sub(libc::pthread_get_stacksize_np(thread))
    }
}

#[cfg(any(target_os = "linux", target_os = "android"))]
fn lowest_address() -> usize {
    unsafe {
        let mut attr = std::mem::zeroed::<libc::pthread_attr_t>();
        if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) != 0 {
            return 0;
        }
        let mut addr = std::ptr::null_mut();
        let mut size = 0;
        let found = libc::pthread_attr_getstack(&attr, &mut addr, &mut size) == 0;
        libc::pthread_attr_destroy(&mut attr);
        if found { addr as usize } else { 0 }
    }
}

#[cfg(not(any(target_vendor = "apple", target_os = "linux", target_os = "android")))]
fn lowest_address() -> usize {
    0
}

#[cfg(test)]
mod tests {
    #[test]
    fn deep_recursion_is_seen() {
        fn down(n: usize) -> usize {
            let pad = std::hint::black_box([0u8; 1024]);
            if super::low() {
                n
            } else {
                down(n + 1) + pad[0] as usize
            }
        }
        // A 2 MB test thread: the check fires well before it overflows.
        assert!(down(0) > 100);
        assert!(!super::low());
    }
}
