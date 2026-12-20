//! Carry exact literal Integer vectors across checked invocation boundaries.

use std::iter;
use std::sync::{Arc, OnceLock};

use rumoca_ir_solve::{
    AncestryElimination, CompactPatternLayout, SolveConditionalArm, SolveOperation,
    SolveProgramRegion, SolvePureCallOwnerId, SolvePureCallTable, SolveRegisterId, SolveScalarType,
    SolveSlotAccess, SolveStorageClass, SolveValueType, TypedProgram,
};

mod scalar;
pub use scalar::{ScalarLiteralInputs, constant_integer_result};
mod vectors;

pub(crate) type IntegerVector = Arc<[i64]>;

/// The input facts for a path through an exact typed call table. At the outer
/// entry all runtime inputs are unknown. Each step can import the caller's
/// literals or forward a previously proved immutable input.
pub struct LiteralCallInputs<'table> {
    table: &'table SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    body: &'table TypedProgram,
    inputs: Vec<Option<IntegerVector>>,
    /// Literal Boolean arguments of the entered call, by input.
    booleans: Vec<Option<bool>>,
    vectors: OnceLock<Vec<Option<IntegerVector>>>,
}

/// A child region with an unambiguous capture interface.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum LiteralInputRegion {
    Map,
    FoldTransition,
    FoldContinuation,
    IfTrue,
    /// The body of the `else if` arm at this index.
    ElseIf(usize),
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
            booleans: vec![None; callable.inputs().len()],
            vectors: OnceLock::new(),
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
        callee.inputs = self.capture(arguments);
        let literals = self.body.literal_boolean_call_inputs();
        for binding in literals.get(&operation).into_iter().flatten() {
            if let Some(slot) = callee.booleans.get_mut(binding.input) {
                *slot = Some(binding.value);
            }
        }
        Some(callee)
    }

    /// Fold carried values and binders can change at each point. Only the
    /// invariant capture cells may inherit a table from the enclosing body.
    pub fn region(&self, operation: usize, child: LiteralInputRegion) -> Option<Self> {
        let issued = self.body.operations().get(operation)?.operation();
        let (region, leading, captures) = region_captures(issued, child)?;
        let mut inputs = vec![None; leading];
        inputs.extend(self.capture(captures));
        inputs.resize(region.inputs().len(), None);
        Some(Self {
            table: self.table,
            owner: self.owner,
            body: region.body(),
            booleans: vec![None; inputs.len()],
            inputs,
            vectors: OnceLock::new(),
        })
    }

    pub fn input(&self, input: usize) -> Option<&[i64]> {
        self.inputs.get(input)?.as_deref()
    }

    /// The literal Boolean the entered call passes for `input`.
    pub fn boolean(&self, input: usize) -> Option<bool> {
        *self.booleans.get(input)?
    }

    pub(crate) fn input_booleans(&self) -> &[Option<bool>] {
        &self.booleans
    }

    /// Check one-based packed columns and the inclusive end of each row.
    /// Admission proves storage and dependence order. The caller still needs
    /// the numeric operation proof before executing a specialized solve.
    pub fn packed_ancestry(&self, row_ends: usize, columns: usize) -> Option<AncestryElimination> {
        AncestryElimination::from_packed(self.packed_layout(row_ends, columns)?)
    }

    /// Admit the same ancestry layout from one-based row starts with a sentinel.
    pub(crate) fn ancestry_row_starts(
        &self,
        row_starts: usize,
        columns: usize,
    ) -> Option<AncestryElimination> {
        let starts = self.input(row_starts)?;
        let offsets = one_based_offsets(starts)?;
        let columns = one_based_offsets(self.input(columns)?)?;
        AncestryElimination::from_packed(CompactPatternLayout::packed_square(offsets, columns)?)
    }

    pub(crate) fn packed_layout(
        &self,
        row_ends: usize,
        columns: usize,
    ) -> Option<CompactPatternLayout> {
        packed_integer_layout(self.input(row_ends)?, self.input(columns)?)
    }

    pub(crate) fn capture(&self, registers: &[SolveRegisterId]) -> Vec<Option<IntegerVector>> {
        if !registers
            .iter()
            .any(|register| is_integer_vector(&self.body.register_types()[register.index()]))
        {
            return vec![None; registers.len()];
        }
        let proven = self
            .vectors
            .get_or_init(|| vectors::prove(self.body, &self.read_only_input_slots()));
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
    CompactPatternLayout::packed_square(offsets, one_based_offsets(columns)?)
}

fn one_based_offsets(values: &[i64]) -> Option<Box<[usize]>> {
    values
        .iter()
        .map(|value| usize::try_from(value.checked_sub(1)?).ok())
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
        // A later arm sees the conditional's captures unchanged only when no
        // earlier guard rebinds a capture position.
        (
            O::Conditional {
                captures, else_ifs, ..
            },
            R::ElseIf(arm),
        ) => {
            let arms = else_ifs.get(..=arm)?;
            arms.iter()
                .all(SolveConditionalArm::guard_is_transparent)
                .then(|| (else_ifs[arm].body(), 0, captures.as_ref()))
        }
        (
            O::Conditional {
                captures,
                otherwise,
                else_ifs,
                ..
            },
            R::Otherwise,
        ) if else_ifs
            .iter()
            .all(SolveConditionalArm::guard_is_transparent) =>
        {
            Some((otherwise, 0, captures))
        }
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
