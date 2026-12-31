//! Keep values that only Rust code holds alive while user code runs during a compile (macros and
//! comp-time).  Guards nest strictly, so the sticky bit is enough: each one releases only the bits
//! it set itself.
use crate::{CompileState, SloshVm};
use slvm::Value;

#[must_use]
pub(crate) struct Guard(Vec<Value>);

impl Guard {
    pub(crate) fn new(vm: &mut SloshVm, vals: impl IntoIterator<Item = Value>) -> Self {
        let mut held = Vec::new();
        for val in vals {
            if !vm.heap_is_sticky(val) {
                vm.heap_sticky(val);
                // (Not sticky even now: not a heap value.)
                if vm.heap_is_sticky(val) {
                    held.push(val);
                }
            }
        }
        Self(held)
    }

    /// Guard what a chunk still being compiled holds.
    pub(crate) fn state(vm: &mut SloshVm, state: &CompileState) -> Self {
        Self::new(
            vm,
            state
                .chunk
                .constants
                .iter()
                .copied()
                .chain(state.doc_string),
        )
    }

    pub(crate) fn release(self, vm: &mut SloshVm) {
        for val in self.0 {
            vm.heap_unsticky(val);
        }
    }
}
