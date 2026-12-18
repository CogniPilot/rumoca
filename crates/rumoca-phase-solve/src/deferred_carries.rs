//! Private storage for guarded folds that can borrow their initial value.

mod retained;

pub use retained::RetainedFold;

use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::marker::PhantomData;

use rumoca_ir_solve::{
    SolveOperation, SolvePureCallTable, SolveRegisterHome, SolveRegisterPlacement, SolveScalarType,
    SolveStorageClass, SolveVisitor, TypedProgram, walk_typed_program,
};
use serde::Serialize;

use crate::packed_substitution::PackedCallPaths;

/// A guarded fold initially reads an immutable argument. The private carry
/// normally materializes before its first continuing pass. A retained route
/// can keep borrowing until the transition publishes a replacement.
#[derive(Debug, Default, Serialize)]
pub struct DeferredFoldCarries {
    folds: BTreeMap<usize, Vec<usize>>,
    registers: BTreeSet<usize>,
    retained: BTreeMap<usize, RetainedFold>,
}

impl DeferredFoldCarries {
    /// The selected carry positions by fold operation.
    pub fn folds(&self) -> &BTreeMap<usize, Vec<usize>> {
        &self.folds
    }

    /// The result registers that read through a carry view.
    pub fn registers(&self) -> &BTreeSet<usize> {
        &self.registers
    }

    /// Checked routes for reusing a fold's current private buffers.
    pub fn retained(&self) -> &BTreeMap<usize, RetainedFold> {
        &self.retained
    }
}

/// Borrow plans for the exact bodies of a prepared table or specialization.
pub struct PreparedDeferredCarries<'source> {
    bodies: BTreeMap<usize, DeferredFoldCarries>,
    source: PhantomData<&'source TypedProgram>,
}

impl PreparedDeferredCarries<'_> {
    /// Read the exact body's plan for a host ABI that publishes private results
    /// only in its epilogue.
    pub fn private_staged_host(&self, body: &TypedProgram) -> Option<&DeferredFoldCarries> {
        self.bodies.get(&std::ptr::from_ref(body).addr())
    }
}

/// Issue private carry storage before linking or pruning the C owners.
pub fn prepare_deferred_carries<'table>(
    table: &'table SolvePureCallTable,
    packed: Option<&PackedCallPaths>,
) -> PreparedDeferredCarries<'table> {
    let mut collector = CarryCollector {
        bodies: BTreeMap::new(),
        packed,
    };
    for owner in table.owners() {
        collector.packed = packed;
        let Ok(()) = collector.visit_typed_program(owner.body());
        if let Some(directional) = owner.directional() {
            collector.packed = None;
            let Ok(()) = collector.visit_typed_program(directional.body());
        }
    }
    PreparedDeferredCarries {
        bodies: collector.bodies,
        source: PhantomData,
    }
}

/// Issue the storage proof for an already specialized typed body. Binding
/// Boolean inputs rebuilds the storage plan and may change alias placement.
pub fn prepare_deferred_body<'body>(
    body: &'body TypedProgram,
    packed: Option<&PackedCallPaths>,
) -> PreparedDeferredCarries<'body> {
    let mut collector = CarryCollector {
        bodies: BTreeMap::new(),
        packed,
    };
    let Ok(()) = collector.visit_typed_program(body);
    PreparedDeferredCarries {
        bodies: collector.bodies,
        source: PhantomData,
    }
}

struct CarryCollector<'packed> {
    bodies: BTreeMap<usize, DeferredFoldCarries>,
    packed: Option<&'packed PackedCallPaths>,
}

impl SolveVisitor for CarryCollector<'_> {
    type Error = Infallible;

    fn visit_typed_program(&mut self, program: &TypedProgram) -> Result<(), Self::Error> {
        walk_typed_program(self, program)?;
        let mut proof = prove_deferred_fold_carries(program);
        proof.retained = retained::prove_folds(program, &proof.folds, &self.bodies, self.packed);
        if !proof.folds().is_empty() || !proof.retained().is_empty() {
            self.bodies
                .insert(std::ptr::from_ref(program).addr(), proof);
        }
        Ok(())
    }
}

/// Prove storage for a body rendered with private carry buffers. All reads of
/// a borrowed result must pass it as a conditional capture, whose ABI only
/// needs a read-only address. Fold transitions may share input and output
/// buffers, so no output store may occur between the fold and its last reader.
/// In the eligible FMI C render mode, output-homed registers still have private
/// backing, with publication in the epilogue. The renderer excludes this plan
/// from carry-edit and private or bound output modes that can write early.
fn prove_deferred_fold_carries(body: &TypedProgram) -> DeferredFoldCarries {
    let mut plan = DeferredFoldCarries::default();
    if !body.operations().iter().any(|issued| {
        matches!(
            issued.operation(),
            SolveOperation::Fold {
                continuation: Some(_),
                ..
            }
        )
    }) {
        return plan;
    }
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let mut facts = vec![RegisterFacts::default(); homes.len()];
    mark_aliased_homes(homes, &mut facts);
    let mut output_stores = Vec::new();
    for (index, issued) in body.operations().iter().enumerate() {
        let operation = issued.operation();
        if let SolveOperation::Store { slot, .. } = operation
            && body.slots()[slot.index()].storage() == SolveStorageClass::Output
        {
            output_stores.push(index);
        }
        let reads_by_address = matches!(
            operation,
            SolveOperation::Conditional { .. } | SolveOperation::AssignedConditional { .. }
        );
        operation.visit_input_registers(|register| {
            facts[register.index()].other_reader |= !reads_by_address;
        });
        operation.visit_output_registers(|register| {
            let writes = &mut facts[register.index()].writes;
            *writes = writes.saturating_add(1);
        });
    }
    for (operation, issued) in body.operations().iter().enumerate() {
        let SolveOperation::Fold {
            initial,
            destinations,
            continuation: Some(_),
            ..
        } = issued.operation()
        else {
            continue;
        };
        let first_later_store = output_stores
            .get(output_stores.partition_point(|&store| store < operation))
            .copied();
        for (carry, (&initial, &result)) in initial.iter().zip(destinations).enumerate() {
            let result = result.index();
            let ty = &body.register_types()[result];
            let last_reader = body.register_last_reads()[result].unwrap_or(operation);
            if ty.scalar_count() > 1
                && matches!(ty.element_type(), SolveScalarType::Real { .. })
                && facts[result].can_borrow()
                && first_later_store.is_none_or(|store| last_reader < store)
                && matches!(
                    storage.registers()[initial.index()],
                    SolveRegisterPlacement::View { .. }
                )
            {
                plan.folds.entry(operation).or_default().push(carry);
                plan.registers.insert(result);
            }
        }
    }
    plan
}

fn mark_aliased_homes(homes: &[SolveRegisterHome], facts: &mut [RegisterFacts]) {
    for (index, home) in homes.iter().enumerate() {
        facts[index].aliased |= *home != SolveRegisterHome::Own;
        if let SolveRegisterHome::Register { register } = *home {
            facts[register].aliased = true;
        }
    }
}

#[derive(Clone, Default)]
struct RegisterFacts {
    aliased: bool,
    other_reader: bool,
    writes: u8,
}

impl RegisterFacts {
    fn can_borrow(&self) -> bool {
        !self.aliased && !self.other_reader && self.writes == 1
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn both_registers_of_a_shared_home_are_refused() {
        let homes = [
            SolveRegisterHome::Own,
            SolveRegisterHome::Register { register: 0 },
            SolveRegisterHome::Own,
        ];
        let mut facts = [(); 3].map(|()| RegisterFacts {
            writes: 1,
            ..RegisterFacts::default()
        });
        mark_aliased_homes(&homes, &mut facts);
        assert_eq!(
            facts.map(|register| register.can_borrow()),
            [false, false, true]
        );
    }
}
