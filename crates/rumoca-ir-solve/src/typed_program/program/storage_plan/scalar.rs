//! Address-free scalar homes issued after alias and fusion ownership is known.
//!
//! A unique scalar definition can stay a value when it is made by a scalar
//! step or an element read, and every operation that reads it takes it as a
//! scalar operand: a scalar step, or an element access reading it as an index
//! or element value. Operations that do not read it may lie inside its live
//! interval; a value dominates every later operation of its program. A
//! deferred reader, an alias member, or any reader that takes its operands
//! through storage (a call, a region capture, a broadcast) keeps the existing
//! addressable home. Construction is linear in the source.

use super::{
    SolveFusionPlan, SolveOperation, SolveRegisterHome, SolveSpannedOperation, SolveValueType,
};

/// A source definition and its final reader, proved to need no scratch cell.
/// Only the storage constructor can issue this capability for a resolved home.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SolveScalarLifetime {
    definition: usize,
    last_read: usize,
}

impl SolveScalarLifetime {
    #[must_use]
    pub const fn definition(&self) -> usize {
        self.definition
    }

    #[must_use]
    pub const fn last_read(&self) -> usize {
        self.last_read
    }
}

pub(super) fn issue(
    types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
    fusion: &SolveFusionPlan,
    homes: &mut [SolveRegisterHome],
) {
    let mut writes = vec![0_usize; types.len()];
    let mut scalar_reads = vec![true; types.len()];
    for issued in operations {
        let operation = issued.operation();
        operation.visit_output_registers(|r| writes[r.index()] += 1);
        let scalar = scalar_step(operation, types, fusion);
        operation.visit_input_registers(|r| {
            scalar_reads[r.index()] &= scalar || reads_scalar_operand(operation, r);
        });
    }
    let members = alias_members(homes);
    for (definition, issued) in operations.iter().enumerate() {
        let operation = issued.operation();
        let defines_value = scalar_step(operation, types, fusion) || reads_element(operation);
        operation.visit_output_registers(|r| {
            let r = r.index();
            let last_read = fusion.last_reads()[r].unwrap_or(definition);
            if defines_value
                && scalar_reads[r]
                && matches!(homes[r], SolveRegisterHome::Own)
                && writes[r] == 1
                && members[r] == 1
                && types[r].dimensions().is_empty()
                && types[r].scalar_count() == 1
                && fusion.registers()[r].is_none()
                && last_read >= definition
            {
                homes[r] = SolveRegisterHome::Scalar {
                    lifetime: SolveScalarLifetime {
                        definition,
                        last_read,
                    },
                };
            }
        });
    }
}

/// An element access whose result is one element, read as a value.
fn reads_element(operation: &SolveOperation) -> bool {
    matches!(
        operation,
        SolveOperation::ProjectElement { .. }
            | SolveOperation::ProjectElementDynamic { .. }
            | SolveOperation::SelectElement { .. }
    )
}

/// Whether `operation` reads `register` as a scalar operand: an index, the
/// out-of-range value of a selected element, or the element an update writes.
fn reads_scalar_operand(operation: &SolveOperation, register: crate::SolveRegisterId) -> bool {
    use SolveOperation as O;
    match operation {
        O::ProjectElementDynamic { indices, .. } => indices.contains(&register),
        O::SelectElement {
            indices,
            out_of_range,
            ..
        } => indices.contains(&register) || *out_of_range == register,
        O::UpdateElement { value, indices, .. } => {
            *value == register || indices.contains(&register)
        }
        _ => false,
    }
}

fn alias_members(homes: &[SolveRegisterHome]) -> Vec<usize> {
    let mut members = vec![0_usize; homes.len()];
    for (r, home) in homes.iter().enumerate() {
        match home {
            SolveRegisterHome::Own => members[r] += 1,
            SolveRegisterHome::Register { register } => members[*register] += 1,
            SolveRegisterHome::Scalar { .. }
            | SolveRegisterHome::InputSlot { .. }
            | SolveRegisterHome::OutputSlot { .. } => {}
        }
    }
    members
}

fn scalar_step(
    operation: &SolveOperation,
    types: &[SolveValueType],
    fusion: &SolveFusionPlan,
) -> bool {
    use SolveOperation as O;
    let mut scalar = matches!(
        operation,
        O::Load { .. }
            | O::Constant { .. }
            | O::Unary { .. }
            | O::Binary { .. }
            | O::Compare { .. }
            | O::Convert { .. }
            | O::Select { .. }
            | O::CheckFinite { .. }
    );
    let mut check = |r: crate::SolveRegisterId| {
        scalar &= types[r.index()].dimensions().is_empty()
            && types[r.index()].scalar_count() == 1
            && fusion.registers()[r.index()].is_none();
    };
    operation.visit_input_registers(&mut check);
    operation.visit_output_registers(check);
    scalar
}
