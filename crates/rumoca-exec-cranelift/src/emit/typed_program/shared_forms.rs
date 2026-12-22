//! Owners that are one body share that body's compiled forms.
//!
//! An independent invocation of a declared body names it as its
//! `body_source`, and `add_invocation_of` issues it as a clone of the declared
//! owner: the same body and directional body allocations, the same interface,
//! and, as a declared body, outside every recursive group. Emitted code
//! reaches its body's operations by address and its callees by their ids in
//! that body, and the caller, not the callee, announces which owner a call
//! enters. So such an owner is its source's program: its admission is the
//! source's, and its directional and observation forms are the source's
//! code. Its value form is too, unless either owner records a trial fault,
//! whose code encodes the owner id. Those forms reuse the source's functions
//! instead of being built again; every other form is the owner's own.
//!
//! A replayed table re-derives each owner's body, so its owners are separate
//! allocations and compile separately: reuse follows the allocation, not
//! equality.

use rumoca_ir_solve as solve;

/// The earlier owner whose work an owner reuses.
#[derive(Clone, Copy, Default)]
pub(super) struct ReusedForms {
    /// The owner whose program this one is: it reuses that owner's
    /// admission and its directional and observation forms.
    pub(super) program: Option<usize>,
    /// The owner whose value form this one reuses.
    pub(super) primal: Option<usize>,
}

/// What each owner reuses from an earlier owner.
pub(super) fn reused_forms(table: &solve::SolvePureCallTable) -> Vec<ReusedForms> {
    let owners = table.owners();
    owners
        .iter()
        .map(|owner| {
            let index = owner.id().index() as usize;
            // The table issues a body source earlier than its invocation;
            // the bound only keeps the reads of earlier results in range.
            let Some(source) = table
                .shared_body_source(owner.id())
                .map(|source| source.index() as usize)
                .filter(|&source| source < index)
            else {
                return ReusedForms::default();
            };
            let declared = &owners[source];
            let same_program = std::ptr::eq(owner.body(), declared.body());
            // Only a clone shares a body allocation, and it shares the
            // directional body with it.
            debug_assert!(
                !same_program
                    || match (owner.directional(), declared.directional()) {
                        (None, None) => true,
                        (Some(own), Some(source)) => std::ptr::eq(own.body(), source.body()),
                        _ => false,
                    }
            );
            let no_trial_faults =
                |owner| table.trial_fault_codes(owner).iter().all(Option::is_none);
            ReusedForms {
                program: same_program.then_some(source),
                primal: (same_program && no_trial_faults(owner) && no_trial_faults(declared))
                    .then_some(source),
            }
        })
        .collect()
}
