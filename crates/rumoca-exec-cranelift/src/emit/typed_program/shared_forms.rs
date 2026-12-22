//! Owners that are one body share that body's compiled forms.
//!
//! An independent invocation of a declared body names it as its
//! `body_source`. Construction (`add_invocation_of`) and wire replay both
//! issue it as a clone of the declared owner: the same body and directional
//! body allocations, the same interface, and, as a declared body, outside
//! every recursive group. Emitted code reaches its body's operations by
//! address and its callees by their ids in that body, and the caller, not the
//! callee, announces which owner a call enters. So such an owner is its
//! source's program: its admission is the source's, and its directional and
//! observation forms are the source's code. Its value form is too, unless
//! either owner records a trial fault, whose code encodes the owner id. Those
//! forms reuse the source's functions instead of being built again; every
//! other form is the owner's own.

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
            debug_assert!(
                std::ptr::eq(owner.body(), declared.body())
                    && match (owner.directional(), declared.directional()) {
                        (None, None) => true,
                        (Some(own), Some(source)) => std::ptr::eq(own.body(), source.body()),
                        _ => false,
                    },
                "an invocation is a clone of its declared source"
            );
            // Whether a check records follows the shared assertion flow, so
            // both owners record or neither does.
            let records = |owner| table.trial_fault_codes(owner).iter().any(Option::is_some);
            debug_assert_eq!(records(owner), records(declared));
            ReusedForms {
                program: Some(source),
                primal: (!records(owner)).then_some(source),
            }
        })
        .collect()
}
