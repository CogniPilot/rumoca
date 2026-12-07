//! Which bodies an assertion-observation form can record from.
//!
//! An observation form announces every call, loop and region it enters so a
//! RECORD (a failed checked assertion) can be located in its invocation. A body
//! that cannot reach a RECORD has nothing to locate: entering and leaving it is
//! bookkeeping only. Solve IR decides which bodies can record, once per table,
//! and a backend announces only those (the thin-backend rule).

use super::*;

impl SolvePureCallTable {
    /// Whether each owner's observation form can record an assertion, indexed
    /// by owner: its body checks one, or calls an owner that can, through any
    /// chain of calls. The least fixpoint over the call graph, so a recursive
    /// group records only when one of its members checks something.
    #[must_use]
    pub fn observation_may_record(&self) -> Vec<bool> {
        let mut records = vec![false; self.owners().len()];
        loop {
            let newly = self
                .owners()
                .iter()
                .map(|owner| owner.id().index() as usize)
                .filter(|&index| {
                    !records[index] && self.owners()[index].body().may_record_observation(&records)
                })
                .collect::<Vec<_>>();
            if newly.is_empty() {
                return records;
            }
            for index in newly {
                records[index] = true;
            }
        }
    }
}

impl TypedProgram {
    /// Whether this program (with every region nested in it) can record an
    /// assertion when run as part of an observation form, given which owners
    /// can (`SolvePureCallTable::observation_may_record`). A call to an owner
    /// outside `records` counts as recording.
    #[must_use]
    pub fn may_record_observation(&self, records: &[bool]) -> bool {
        let mut found = false;
        super::recursion::visit_programs(self, &mut |program| {
            found = found
                || program
                    .operations()
                    .iter()
                    .any(|operation| match operation.operation() {
                        SolveOperation::CheckAssertion { .. } => true,
                        SolveOperation::Call { owner, .. } => {
                            records.get(owner.index() as usize).copied().unwrap_or(true)
                        }
                        _ => false,
                    });
        });
        found
    }
}
