//! Last-read relation of one checked typed program.
//!
//! Registers are single-assignment and a region body owns its own register
//! namespace, so the operation that reads a register or a read-only slot last
//! is fixed by construction. Every executor derives its value lifetimes from
//! this one relation: the interpreter releases a shared payload at its last
//! read, which lets a functional update of an aggregate reuse the payload of
//! an aggregate nothing reads afterwards, and the compiled backends end a
//! register's storage there.

use super::{SolveOperation, SolveSlot, SolveSlotAccess, SolveSpannedOperation};

/// The operation index of the last read of every register and of the last
/// load of every read-only slot.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub(super) struct ReadFlow {
    register_last_read: Box<[Option<usize>]>,
    register_reads: Box<[RegisterReadFlags]>,
    slot_last_load: Box<[Option<usize>]>,
}

/// The occurrence facts of a register in this program's direct operations.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct RegisterReadFlags {
    repeated: bool,
    repeated_in_last: bool,
}

struct RegisterReads {
    last_read: Vec<Option<usize>>,
    flags: Vec<RegisterReadFlags>,
}

impl RegisterReads {
    fn record(&mut self, register: usize, operation: usize) {
        let (Some(last), Some(flags)) = (
            self.last_read.get_mut(register),
            self.flags.get_mut(register),
        ) else {
            return;
        };
        flags.repeated |= last.is_some();
        flags.repeated_in_last = *last == Some(operation);
        *last = Some(operation);
    }
}

impl ReadFlow {
    pub(super) fn of(
        operations: &[SolveSpannedOperation],
        register_count: usize,
        slots: &[SolveSlot],
    ) -> Self {
        let mut reads = RegisterReads {
            last_read: vec![None; register_count],
            flags: vec![RegisterReadFlags::default(); register_count],
        };
        let mut slot_last_load = vec![None; slots.len()];
        for (index, operation) in operations.iter().enumerate() {
            operation
                .operation()
                .visit_input_registers(|register| reads.record(register.index(), index));
            if let SolveOperation::Load { slot, .. } = operation.operation()
                && let Some(last) = slot_last_load.get_mut(slot.index())
            {
                *last = Some(index);
            }
        }
        // Only a slot nothing stores to can release its value at its last
        // load: a read-write slot is read again as the program's result.
        for (last, slot) in slot_last_load.iter_mut().zip(slots) {
            if slot.access() != SolveSlotAccess::ReadOnly {
                *last = None;
            }
        }
        Self {
            register_last_read: reads.last_read.into_boxed_slice(),
            register_reads: reads.flags.into_boxed_slice(),
            slot_last_load: slot_last_load.into_boxed_slice(),
        }
    }

    pub(super) fn register_last_reads(&self) -> &[Option<usize>] {
        &self.register_last_read
    }

    /// Whether `operation` reads `register` last and lists it once, so that it
    /// can move the value out: a second listing would find it gone.
    pub(super) fn register_moves_at(&self, register: usize, operation: usize) -> bool {
        self.register_last_read.get(register).copied().flatten() == Some(operation)
            && self
                .register_reads
                .get(register)
                .is_some_and(|flags| !flags.repeated_in_last)
    }

    pub(super) fn register_sole_read(&self, register: usize) -> Option<usize> {
        if self.register_reads.get(register)?.repeated {
            return None;
        }
        self.register_last_read[register]
    }

    pub(super) fn slot_last_load_at(&self, slot: usize, operation: usize) -> bool {
        self.slot_last_load.get(slot).copied().flatten() == Some(operation)
    }
}
