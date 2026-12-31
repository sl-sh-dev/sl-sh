//! Rooted: a heap value held by Rust for longer than any scope.

use std::cell::RefCell;
use std::rc::Rc;

use crate::{GVm, Value};

#[derive(Debug, Default)]
struct Slots {
    vals: Vec<Option<Value>>,
    free: Vec<usize>,
}

/// The values of every live Rooted.  Each holder has a slot of its own (there is no bit on the
/// object), so any number of them can hold the same value and drop in any order.
#[derive(Clone, Debug, Default)]
pub(super) struct RootTable(Rc<RefCell<Slots>>);

impl RootTable {
    pub(super) fn for_each(&self, f: impl FnMut(Value)) {
        self.0.borrow().vals.iter().flatten().copied().for_each(f);
    }
}

/// Keeps a heap value alive until it is dropped, see GVm::root.
#[must_use = "the value is only rooted until this is dropped"]
#[derive(Debug)]
pub struct Rooted {
    val: Value,
    slot: usize,
    table: RootTable,
}

impl Rooted {
    pub fn value(&self) -> Value {
        self.val
    }
}

impl Drop for Rooted {
    fn drop(&mut self) {
        let mut slots = self.table.0.borrow_mut();
        slots.vals[self.slot] = None;
        slots.free.push(self.slot);
    }
}

impl<ENV> GVm<ENV> {
    /// Root val until the Rooted returned is dropped.  For Rust code that stores a value (in a
    /// struct or a closure) past the current call; within one, its scope is enough.
    pub fn root(&mut self, val: Value) -> Rooted {
        let table = self.roots.rooted.clone();
        let mut slots = table.0.borrow_mut();
        let slot = if let Some(slot) = slots.free.pop() {
            slots.vals[slot] = Some(val);
            slot
        } else {
            slots.vals.push(Some(val));
            slots.vals.len() - 1
        };
        drop(slots);
        Rooted { val, slot, table }
    }
}

#[cfg(test)]
mod tests {
    use crate::{Value, Vm};

    fn survives(vm: &mut Vm, val: Value) -> bool {
        vm.collect_and_live_objects().unwrap();
        vm.heap.is_live(val)
    }

    #[test]
    fn test_rooted() {
        let mut vm = Vm::new();
        let a = vm.new_string("a".into());
        let b = vm.new_string("b".into());
        // Two holders of one value, dropped in either order.
        for first in [true, false] {
            let (one, two, other) = (vm.root(a), vm.root(a), vm.root(b));
            let (dropped, held) = if first { (one, two) } else { (two, one) };
            drop(dropped);
            assert!(survives(&mut vm, a), "{held:?} still holds it");
            assert!(survives(&mut vm, other.value()));
        }
        // The slots are used again, and nothing is left in them.
        assert_eq!(vm.roots.rooted.0.borrow().vals.len(), 3);
        assert!(!survives(&mut vm, a));
        assert!(!survives(&mut vm, b));
    }

    #[test]
    fn test_rooted_outlives_the_vm() {
        let mut vm = Vm::new();
        let val = vm.new_string("a".into());
        let rooted = vm.root(val);
        drop(vm);
        drop(rooted);
    }
}
