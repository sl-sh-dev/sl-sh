//! How much stack the current thread has left, so deep nesting (the parser, functions, `eval`,
//! `.`, arithmetic, `test`, writing a command out) stops with an error instead of overflowing
//! the stack and killing the shell.  The stack's end comes from the platform
//! (Platform::stack_lowest_address); where it is unknown there are no checks, and only
//! jobs::MAX_NESTING limits recursion.

use crate::platform::{Platform, Sys};
use std::cell::Cell;

/// Stop going deeper with less than this left: a debug build's frames are large, and the
/// furthest apart two checks are (arithmetic between two shell levels) takes about this much.
/// A smaller stack (`ulimit -s 512`) keeps half of what it has free instead, so commands still
/// run (see near_end).
const RESERVE: usize = 512 * 1024;

/// The error for nesting that goes too deep.
pub(crate) const TOO_DEEP: &str = "nesting too deep";

thread_local! {
    /// The lowest address of this thread's stack we can use and the reserve to keep above it:
    /// None until looked up, Some((0, _)) if unknown.
    static LOW: Cell<Option<(usize, usize)>> = const { Cell::new(None) };
    /// Has low() been true since take_hit()?
    static HIT: Cell<bool> = const { Cell::new(false) };
}

/// Has the stack been nearly used up (low() true) since the last call?  Whatever failed then
/// failed for that, so the shell stops the command (see exec::run_list).
pub(crate) fn take_hit() -> bool {
    HIT.with(|hit| hit.replace(false))
}

/// True if the stack is nearly used up (never true where its end can't be found).
pub(crate) fn low() -> bool {
    let low = near_end();
    if low {
        HIT.with(|hit| hit.set(true));
    }
    low
}

fn near_end() -> bool {
    let here = 0u8;
    let sp = std::hint::black_box(&here) as *const u8 as usize;
    let (low, reserve) = LOW.with(|cell| match cell.get() {
        Some(found) => found,
        None => {
            // Looked up near the top of the stack (the first check, or the first after
            // `ulimit -s`): what is free now is about the whole stack.
            let low = Sys::stack_lowest_address();
            let found = (low, RESERVE.min(sp.saturating_sub(low) / 2));
            cell.set(Some(found));
            found
        }
    });
    if low == 0 {
        return false;
    }
    sp.saturating_sub(low) < reserve
}

/// Look the stack's end up again (the stack size limit changed: `ulimit -s`).
pub(crate) fn forget_end() {
    LOW.with(|cell| cell.set(None));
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
        assert!(super::take_hit());
        assert!(!super::low());
        assert!(!super::take_hit());
    }
}
