use crate::bits::{
    FLAG_FREED, FLAG_MARK, FLAG_MUT, FLAG_TRACED, is_freed, is_live, is_marked, is_mutable,
    is_traced,
};
use crate::{clear_bit, is_bit_set, set_bit};

#[derive(Debug)]
pub(super) struct Storage<T: Clone> {
    flags: Vec<u8>,
    vals: Vec<T>,
    capacity: usize,
    /// No slot before this one is free: slots are only freed by clear_marks.
    next_free: usize,
    live_objects: usize,
    grow_factor: f64,
    /// See set_strict.
    strict: bool,
}

impl<T: Clone> Storage<T> {
    pub fn with_capacity(capacity: usize) -> Self {
        Self {
            flags: Vec::with_capacity(capacity),
            // Keep one extra slot to do sway on replace.
            vals: Vec::with_capacity(capacity + 1),
            capacity,
            next_free: 0,
            live_objects: 0,
            grow_factor: 2.0,
            strict: false,
        }
    }

    /// Make any use of a freed slot (marking, reading or writing it) panic, and use freed slots
    /// again as late as possible.  Without this a stale handle often goes unnoticed: its slot soon
    /// holds another object, or the old one if it is marked again.
    pub fn set_strict(&mut self, strict: bool) {
        self.strict = strict;
    }

    fn check_not_freed(&self, idx: usize) {
        if self.strict && self.flags.get(idx).is_some_and(|flag| is_freed(*flag)) {
            panic!("Use of a freed object, handle {idx}!");
        }
    }

    pub fn get(&self, idx: usize) -> Option<&T> {
        self.check_not_freed(idx);
        self.vals.get(idx)
    }

    pub fn get_mut(&mut self, idx: usize) -> Option<&mut T> {
        self.check_not_freed(idx);
        self.vals.get_mut(idx)
    }

    pub fn set_grow_factor(&mut self, grow_factor: f64) {
        self.grow_factor = grow_factor;
    }

    pub fn capacity(&self) -> usize {
        self.capacity
    }

    pub fn live_objects(&self) -> usize {
        self.live_objects
    }

    pub fn alloc(&mut self, obj: T, flags: u8) -> u32 {
        if self.live_objects >= self.capacity {
            let new_min = (self.live_objects as f64 * self.grow_factor) as usize;
            if new_min > self.capacity {
                self.capacity = new_min;
                self.flags.reserve(new_min - self.flags.len());
                self.vals.reserve((new_min - self.vals.len()) + 1);
            }
        }
        if self.vals.len() < self.capacity {
            let idx = self.vals.len();
            self.vals.push(obj);
            self.flags.push(flags | FLAG_MARK);
            self.live_objects += 1;
            idx as u32
        } else {
            if self.strict && !self.flags[self.next_free..].iter().any(|f| !is_live(*f)) {
                self.next_free = 0;
            }
            for (idx, flag) in self.flags.iter_mut().enumerate().skip(self.next_free) {
                if !is_live(*flag) {
                    self.live_objects += 1;
                    *flag = flags | FLAG_MARK;
                    self.next_free = idx + 1;
                    self.vals.push(obj);
                    self.vals.swap_remove(idx);
                    return idx as u32;
                }
            }
            panic!("Failed to allocate to heap- no free objects and no capacity!");
        }
    }

    /// Hold at least capacity objects before the next collection (never shrinks).
    pub fn grow_to(&mut self, capacity: usize) {
        if capacity > self.capacity {
            self.capacity = capacity;
            self.flags.reserve(capacity - self.flags.len());
            self.vals.reserve(capacity - self.vals.len() + 1);
        }
    }

    pub fn clear_marks(&mut self) {
        self.live_objects = 0;
        // Strict: go on from the last slot used, the ones just freed come last.
        if !self.strict {
            self.next_free = 0;
        }
        for flag in self.flags.iter_mut() {
            clear_bit!(*flag, FLAG_MARK);
            clear_bit!(*flag, FLAG_TRACED);
        }
    }

    /// Is the object at index still alive after GC.
    pub fn is_live(&self, idx: usize) -> bool {
        if let Some(flag) = self.flags.get(idx) {
            is_live(*flag)
        } else {
            false
        }
    }

    /// Is the object at index mutable.
    pub fn is_mutable(&self, idx: usize) -> bool {
        if let Some(flag) = self.flags.get(idx) {
            is_mutable(*flag)
        } else {
            false
        }
    }

    /// Mark the object at index immutable.
    pub fn immutable(&mut self, idx: usize) {
        if let Some(flag) = self.flags.get_mut(idx) {
            clear_bit!(*flag, FLAG_MUT);
        } else {
            panic!("Invalid object handle in immutable!")
        }
    }

    pub fn mark(&mut self, idx: usize) {
        if let Some(flag) = self.flags.get_mut(idx) {
            if is_freed(*flag) {
                panic!("A freed object is still held somewhere, handle {idx}!");
            }
            if !is_marked(*flag) {
                self.live_objects += 1;
                set_bit!(*flag, FLAG_MARK);
            }
        } else {
            panic!("Invalid object handle in mark!")
        }
    }

    pub fn is_traced_and_set(&mut self, idx: usize) -> bool {
        if let Some(flag) = self.flags.get_mut(idx) {
            let ret = is_traced(*flag);
            set_bit!(*flag, FLAG_TRACED);
            ret
        } else {
            panic!("Invalid object handle in traced!")
        }
    }

    /// The end of a collection: remember which slots it freed, if strict.
    pub fn flag_freed(&mut self) {
        if self.strict {
            for flag in self.flags.iter_mut().filter(|flag| !is_live(**flag)) {
                *flag = FLAG_FREED;
            }
        }
    }

    /// For any dead, live bit not set, objects in heap set them to val.
    pub fn set_all_dead(&mut self, val: T) {
        for (cur, flag) in self.flags.iter().enumerate() {
            if !is_live(*flag) {
                self.vals.push(val.clone());
                self.vals.swap_remove(cur);
            }
        }
    }

    pub fn trace_all_live<FN: FnMut(&T)>(&mut self, mut trace: FN) {
        for (flag, value) in self.flags.iter_mut().zip(self.vals.iter()) {
            if is_live(*flag) {
                set_bit!(*flag, FLAG_TRACED);
                trace(value);
            }
        }
    }
}

impl<T: Clone> Default for Storage<T> {
    fn default() -> Self {
        Self::with_capacity(512)
    }
}
