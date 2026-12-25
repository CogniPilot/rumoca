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
//! the owners record trial faults, whose codes name the owner. Then the body
//! is still compiled once and takes the owner's part of the code as an
//! argument, which only a failed check reads. Each owner enters it through a
//! function of its own that passes that part and keeps the owner's last
//! result: a result kept for another owner would skip a check whose failure
//! this owner has to record.

use rumoca_ir_solve as solve;

/// The earlier owner whose work an owner reuses.
#[derive(Clone, Copy, Default)]
pub(super) struct ReusedForms {
    /// The owner whose program this one is: it reuses that owner's
    /// admission and its directional and observation forms.
    pub(super) program: Option<usize>,
    /// The owner whose value form this one reuses.
    pub(super) primal: Option<usize>,
    /// The owner whose fault-recording body this owner's value form enters:
    /// the declared source, for itself and for every invocation of it. `None`
    /// for a body one owner has alone.
    pub(super) recording_body: Option<usize>,
}

/// What each owner reuses from an earlier owner.
pub(super) fn reused_forms(table: &solve::SolvePureCallTable) -> Vec<ReusedForms> {
    let owners = table.owners();
    let mut reused: Vec<_> = owners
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
            // Which checks record follows the shared assertion flow, so both
            // owners record the same ones, or neither records any. The shared
            // body is compiled with the source's check parts.
            debug_assert_eq!(
                table.trial_fault_check_parts(owner),
                table.trial_fault_check_parts(declared)
            );
            let records = |owner| table.trial_fault_codes(owner).iter().any(Option::is_some);
            ReusedForms {
                program: Some(source),
                primal: (!records(owner)).then_some(source),
                recording_body: records(owner).then_some(source),
            }
        })
        .collect();
    for index in 0..reused.len() {
        if let Some(source) = reused[index].recording_body {
            reused[source].recording_body = Some(source);
        }
    }
    reused
}
