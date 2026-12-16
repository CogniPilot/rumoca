//! Private storage for guarded folds that can borrow their initial value.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{
    SolveOperation, SolveRegisterHome, SolveRegisterPlacement, SolveScalarType, TypedProgram,
};

/// A guarded fold initially reads an immutable argument. Its first continuing
/// pass copies that argument into the usual private carry. If the fold never
/// continues, its consumers read the original argument through the same view.
#[derive(Debug, Default)]
pub struct DeferredFoldCarries {
    folds: BTreeMap<usize, Vec<usize>>,
    registers: BTreeSet<usize>,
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
}

/// Prove storage for a body rendered with private carry buffers. All reads of
/// a borrowed result must pass it as a conditional capture, whose ABI only
/// needs a read-only address. No other register can use its private buffer as
/// an alias, and the input's storage must remain readable for the whole body.
pub fn prove_deferred_fold_carries(body: &TypedProgram) -> DeferredFoldCarries {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let mut facts = vec![RegisterFacts::default(); homes.len()];
    for (index, home) in homes.iter().enumerate() {
        match *home {
            SolveRegisterHome::Register { register } => facts[register].aliased = true,
            SolveRegisterHome::Own => {}
            _ => facts[index].aliased = true,
        }
    }
    for issued in body.operations() {
        let operation = issued.operation();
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
    let mut plan = DeferredFoldCarries::default();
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
        for (carry, (&initial, &result)) in initial.iter().zip(destinations).enumerate() {
            let result = result.index();
            let ty = &body.register_types()[result];
            if ty.scalar_count() > 1
                && matches!(ty.element_type(), SolveScalarType::Real { .. })
                && facts[result].can_borrow()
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
