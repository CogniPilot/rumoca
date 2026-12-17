//! Carry exact literal Integer vectors across checked invocation boundaries.

use std::collections::BTreeSet;
use std::iter;
use std::sync::Arc;

use rumoca_ir_solve::{
    AncestryElimination, CompactPatternLayout, SolveIntegerIntervals, SolveOperation,
    SolveProgramRegion, SolvePureCallOwnerId, SolvePureCallTable, SolveRegisterId, SolveScalarType,
    SolveSlotAccess, SolveStorageClass, SolveValueType, TypedProgram,
};

mod scalar;
pub use scalar::ScalarLiteralInputs;

pub(crate) type IntegerVector = Arc<[i64]>;

/// The input facts for a path through an exact typed call table. At the outer
/// entry all runtime inputs are unknown. Each step can import the caller's
/// literals or forward a previously proved immutable input.
pub struct LiteralCallInputs<'table> {
    table: &'table SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    body: &'table TypedProgram,
    inputs: Vec<Option<IntegerVector>>,
}

/// A child region with an unambiguous capture interface.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum LiteralInputRegion {
    Map,
    FoldTransition,
    FoldContinuation,
    IfTrue,
    Otherwise,
}

impl<'table> LiteralCallInputs<'table> {
    pub fn entry(table: &'table SolvePureCallTable, owner: SolvePureCallOwnerId) -> Option<Self> {
        let callable = table.owner(owner)?;
        Some(Self {
            table,
            owner,
            body: callable.body(),
            inputs: vec![None; callable.inputs().len()],
        })
    }

    pub(crate) fn call_table(&self) -> &'table SolvePureCallTable {
        self.table
    }

    pub(crate) fn input_tables(&self) -> &[Option<IntegerVector>] {
        &self.inputs
    }

    pub fn site(&self) -> (SolvePureCallOwnerId, &'table TypedProgram) {
        (self.owner, self.body)
    }

    /// The proof applies to the callee reached by this specific invocation.
    pub fn call(&self, operation: usize) -> Option<Self> {
        let SolveOperation::Call {
            owner, arguments, ..
        } = self.body.operations().get(operation)?.operation()
        else {
            return None;
        };
        let mut callee = Self::entry(self.table, *owner)?;
        callee.inputs = self.capture(operation, arguments);
        Some(callee)
    }

    /// Fold carried values and binders can change at each point. Only the
    /// invariant capture cells may inherit a table from the enclosing body.
    pub fn region(&self, operation: usize, child: LiteralInputRegion) -> Option<Self> {
        let issued = self.body.operations().get(operation)?.operation();
        let (region, leading, captures) = region_captures(issued, child)?;
        let mut inputs = vec![None; leading];
        inputs.extend(self.capture(operation, captures));
        inputs.resize(region.inputs().len(), None);
        Some(Self {
            table: self.table,
            owner: self.owner,
            body: region.body(),
            inputs,
        })
    }

    pub fn input(&self, input: usize) -> Option<&[i64]> {
        self.inputs.get(input)?.as_deref()
    }

    /// Check one-based packed columns and the inclusive end of each row.
    /// Admission proves storage and dependence order. The caller still needs
    /// the numeric operation proof before executing a specialized solve.
    pub fn packed_ancestry(&self, row_ends: usize, columns: usize) -> Option<AncestryElimination> {
        AncestryElimination::from_packed(self.packed_layout(row_ends, columns)?)
    }

    pub(crate) fn packed_layout(
        &self,
        row_ends: usize,
        columns: usize,
    ) -> Option<CompactPatternLayout> {
        packed_integer_layout(self.input(row_ends)?, self.input(columns)?)
    }

    pub(crate) fn capture(
        &self,
        operation: usize,
        registers: &[SolveRegisterId],
    ) -> Vec<Option<IntegerVector>> {
        let requested: BTreeSet<_> = registers
            .iter()
            .map(|register| register.index())
            .filter(|&register| is_integer_vector(&self.body.register_types()[register]))
            .collect();
        if requested.is_empty() {
            return vec![None; registers.len()];
        }
        let inputs = self.read_only_input_slots();
        let entered = self.body.integer_intervals();
        let mut proven = vec![None; self.body.register_types().len()];
        for issued in &self.body.operations()[..operation] {
            match issued.operation() {
                SolveOperation::Load { destination, slot }
                    if requested.contains(&destination.index()) =>
                {
                    proven[destination.index()] = inputs[slot.index()].cloned();
                }
                SolveOperation::ConstructAggregate {
                    destination,
                    elements,
                } if requested.contains(&destination.index()) => {
                    proven[destination.index()] = vector_constants(entered, *destination, elements);
                }
                _ => {}
            }
        }
        registers
            .iter()
            .map(|id| proven[id.index()].clone())
            .collect()
    }

    fn read_only_input_slots(&self) -> Vec<Option<&IntegerVector>> {
        let mut slots = vec![None; self.body.slots().len()];
        for (slot, input) in self
            .body
            .slots()
            .iter()
            .filter(|slot| slot.storage() == SolveStorageClass::Input)
            .zip(&self.inputs)
        {
            if slot.access() == SolveSlotAccess::ReadOnly {
                slots[slot.id().index()] = input.as_ref();
            }
        }
        slots
    }
}

fn is_integer_vector(ty: &SolveValueType) -> bool {
    matches!(ty.element_type(), SolveScalarType::Integer(_)) && ty.dimensions().len() == 1
}

pub(crate) fn packed_integer_layout(ends: &[i64], columns: &[i64]) -> Option<CompactPatternLayout> {
    let offsets = iter::once(0)
        .chain(ends.iter().copied())
        .map(usize::try_from)
        .collect::<Result<Box<[_]>, _>>()
        .ok()?;
    let columns = columns
        .iter()
        .map(|value| usize::try_from(value.checked_sub(1)?).ok())
        .collect::<Option<Box<[_]>>>()?;
    CompactPatternLayout::packed_square(offsets, columns)
}

fn vector_constants(
    entered: SolveIntegerIntervals<'_>,
    destination: SolveRegisterId,
    cells: &[SolveRegisterId],
) -> Option<IntegerVector> {
    let types = entered.program().register_types();
    let [extent] = types[destination.index()].dimensions() else {
        return None;
    };
    if cells.len() != *extent as usize {
        return None;
    }
    cells
        .iter()
        .map(|&cell| {
            let range = entered.register(cell)?;
            (range.low() == range.high() && types[cell.index()].dimensions().is_empty())
                .then_some(range.low())
        })
        .collect()
}

fn region_captures(
    operation: &SolveOperation,
    child: LiteralInputRegion,
) -> Option<(&SolveProgramRegion, usize, &[SolveRegisterId])> {
    use LiteralInputRegion as R;
    use SolveOperation as O;
    match (operation, child) {
        (O::Map { body, captures, .. }, R::Map) => Some((body, 0, captures)),
        (
            O::Fold {
                initial,
                captures,
                transition,
                ..
            },
            R::FoldTransition,
        ) => Some((transition, initial.len(), captures)),
        (
            O::Fold {
                initial,
                captures,
                continuation,
                ..
            },
            R::FoldContinuation,
        ) => Some((continuation.as_deref()?, initial.len(), captures)),
        (
            O::Conditional {
                captures, if_true, ..
            },
            R::IfTrue,
        ) => Some((if_true, 0, captures)),
        (
            O::Conditional {
                captures,
                otherwise,
                else_ifs,
                ..
            },
            R::Otherwise,
        ) if else_ifs.is_empty() => Some((otherwise, 0, captures)),
        (O::AssignedConditional { program }, R::IfTrue) => {
            Some((program.if_true(), 0, program.captures()))
        }
        (O::AssignedConditional { program }, R::Otherwise) => {
            Some((program.if_false(), 0, program.captures()))
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests;
