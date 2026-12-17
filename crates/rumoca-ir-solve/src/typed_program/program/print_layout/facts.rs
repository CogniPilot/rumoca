//! The storage facts of a program's [`PrintLayout`] that Solve lowering reads
//! to plan printing, as one read-only view.
//!
//! Lowering decides some print preparation itself, such as which fold carry
//! keeps its update chain in its own storage ([`super::super::SolveFoldHome`]),
//! from what this layout already decided: which loads the C serves by naming
//! the slot, which registers it forwards, prints at their use or keeps in
//! another register's storage, and where it prints each operation.

use super::super::register_uses::RegisterUses;
use super::super::{SolveRegisterId, TypedProgram};
use super::PrintLayout;
use super::storage::{output_slot, printed_at, single_store};

/// Read-only storage facts of one program's print layout.
pub struct SolvePrintFacts<'a> {
    program: &'a TypedProgram,
    layout: &'a PrintLayout,
    uses: RegisterUses,
    printed: RegisterUses,
}

impl TypedProgram {
    /// The storage facts of this program's print layout, building the layout
    /// if no printer has yet; `None` when the layout cannot be built.
    #[must_use]
    pub fn print_facts(&self) -> Option<SolvePrintFacts<'_>> {
        let layout = self.print_layout().ok()?;
        Some(SolvePrintFacts {
            program: self,
            layout,
            uses: RegisterUses::for_program(self),
            printed: RegisterUses::printed(
                self.register_types().len(),
                self.operations(),
                self.storage_plan().element_offsets(),
            ),
        })
    }
}

fn set(table: &[Option<usize>], register: SolveRegisterId) -> Option<usize> {
    table.get(register.index()).copied().flatten()
}

impl SolvePrintFacts<'_> {
    /// Whether the C serves load result `register` by naming its slot.
    #[must_use]
    pub fn named_in_place(&self, register: SolveRegisterId) -> bool {
        set(&self.layout.alias_of, register).is_some()
    }

    /// Whether the fold at `operation` keeps its carried output `output` in
    /// its own storage (written in place, its update chain there).
    #[must_use]
    pub fn fold_keeps_home(&self, operation: usize, output: usize) -> bool {
        self.layout
            .storage_layout
            .fold_keeps_home(operation, output)
    }

    /// Whether the C forwards `register` to another register's storage.
    #[must_use]
    pub fn forwarded(&self, register: SolveRegisterId) -> bool {
        set(self.layout.storage_layout.forward_to(), register).is_some()
    }

    /// Whether the C prints `register`'s defining operation at its use.
    #[must_use]
    pub fn inlined(&self, register: SolveRegisterId) -> bool {
        set(self.layout.storage_layout.inline_of(), register).is_some()
    }

    /// The register whose storage the C updates `register` in, if another.
    #[must_use]
    pub fn same_as(&self, register: SolveRegisterId) -> Option<usize> {
        set(self.layout.storage_layout.same_as(), register)
    }

    /// Where the C prints `operation`: at the reader it is inlined into,
    /// followed on through further inlining, or where it stands.
    #[must_use]
    pub fn printed_at(&self, operation: usize) -> usize {
        printed_at(
            self.program,
            self.layout.storage_layout.inline_of(),
            self.printed.all_readers(),
            operation,
        )
    }

    /// The operations whose printed C reads `register`.
    #[must_use]
    pub fn printed_readers(&self, register: SolveRegisterId) -> &[usize] {
        self.printed
            .all_readers()
            .get(register.index())
            .map_or(&[], Vec::as_slice)
    }

    /// The operation before `before` that defines `register`.
    #[must_use]
    pub fn producer(&self, register: SolveRegisterId, before: usize) -> Option<usize> {
        (register.index() < self.program.register_types().len())
            .then(|| self.uses.producer(register, before))
            .flatten()
    }

    /// For output `output`: its one store, as (operation, stored register),
    /// when nothing else stores or loads that output.
    #[must_use]
    pub fn output_store(&self, output: usize) -> Option<(usize, SolveRegisterId)> {
        let slot = output_slot(self.program, output)?;
        single_store(self.program, slot.id().index())
    }
}
