//! Checked operand access for an ordered row carried by nested folds.

use super::*;
use crate::SolveValueKind;

/// The bounded computation `out[j] = fold(+0, A[i,k] * B[k,j])`, with
/// ascending `k`. The owning folds retain the exact checks and publication.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
pub struct SolveRowContraction {
    target: SolveRegisterId,
    left: SolveRegisterId,
    left_row: SolveRegisterId,
    right: SolveRegisterId,
    columns: u32,
    terms: u32,
}

impl SolveRowContraction {
    pub fn target(&self) -> SolveRegisterId {
        self.target
    }

    pub fn left(&self) -> SolveRegisterId {
        self.left
    }

    pub fn left_row(&self) -> SolveRegisterId {
        self.left_row
    }

    pub fn right(&self) -> SolveRegisterId {
        self.right
    }

    pub fn columns(&self) -> u32 {
        self.columns
    }

    pub fn terms(&self) -> u32 {
        self.terms
    }
}

impl TypedProgramBuilder<'_> {
    /// Retain the source-attested row only if the just-built fold still has
    /// the same ordered reads, seed, update and publication.
    pub fn retain_row_contraction(
        &mut self,
        carried: usize,
        captures: [usize; 3],
        columns: u32,
        terms: u32,
    ) {
        let Some(operation) = self.operations.last_mut() else {
            return;
        };
        operation.row_contraction = check(
            &operation.operation,
            &self.register_types,
            carried,
            captures,
            columns,
            terms,
        )
        .map(Box::new);
    }
}

struct Fold<'a> {
    initial: &'a [SolveRegisterId],
    captures: &'a [SolveRegisterId],
    destinations: &'a [SolveRegisterId],
    body: Region<'a>,
}

impl<'a> Fold<'a> {
    fn checked(operation: &'a SolveOperation, extent: u32) -> Option<Self> {
        let SolveOperation::Fold {
            domain,
            initial,
            captures,
            state_captures,
            destinations,
            transition,
            continuation: None,
        } = operation
        else {
            return None;
        };
        let [binder] = domain.binders.as_slice() else {
            return None;
        };
        if extent == 0
            || !state_captures.is_empty()
            || (binder.lower, binder.upper, binder.step) != (1, i64::from(extent), 1)
        {
            return None;
        }
        Some(Self {
            initial,
            captures,
            destinations,
            body: Region::checked(transition)?,
        })
    }
}

struct Region<'a> {
    loads: &'a [SolveSpannedOperation],
    body: &'a [SolveSpannedOperation],
    stores: &'a [SolveSpannedOperation],
}

impl<'a> Region<'a> {
    fn checked(region: &'a SolveProgramRegion) -> Option<Self> {
        let (loads, remaining) = region
            .body()
            .operations()
            .split_at_checked(region.inputs().len())?;
        let operation_count = remaining.len().checked_sub(region.outputs().len())?;
        let (body, stores) = remaining.split_at(operation_count);
        if !loads.iter().enumerate().all(|(index, op)| {
            matches!(op.operation(), SolveOperation::Load { slot, .. } if slot.index() == index)
        }) || !stores.iter().enumerate().all(|(index, op)| {
            matches!(op.operation(), SolveOperation::Store { slot, .. }
                if slot.index() == loads.len() + index)
        }) {
            return None;
        }
        Some(Self {
            loads,
            body,
            stores,
        })
    }

    fn input(&self, index: usize) -> Option<SolveRegisterId> {
        match self.loads.get(index)?.operation() {
            SolveOperation::Load { destination, .. } => Some(*destination),
            _ => None,
        }
    }

    fn output(&self, index: usize) -> Option<SolveRegisterId> {
        match self.stores.get(index)?.operation() {
            SolveOperation::Store { source, .. } => Some(*source),
            _ => None,
        }
    }
}

fn check(
    operation: &SolveOperation,
    types: &[SolveValueType],
    carried: usize,
    [left, left_row, right]: [usize; 3],
    columns: u32,
    terms: u32,
) -> Option<SolveRowContraction> {
    let outer = Fold::checked(operation, columns)?;
    let captures_begin = outer.initial.len();
    let row = SolveRowContraction {
        target: *outer.destinations.get(carried)?,
        left: *outer.captures.get(left)?,
        left_row: *outer.captures.get(left_row)?,
        right: *outer.captures.get(right)?,
        columns,
        terms,
    };
    let [seed, initialize, inner] = outer.body.body else {
        return None;
    };
    let SolveOperation::Constant { destination, value } = seed.operation() else {
        return None;
    };
    let column = outer.body.input(captures_begin + outer.captures.len())?;
    let seeded = checked_update(initialize, outer.body.input(carried)?, column, *destination)?;
    let reduction = Fold::checked(inner.operation(), terms)?;
    if !matches!(
        value.kind(),
        SolveValueKind::Real32(0) | SolveValueKind::Real64(0)
    ) || !row.types_match(types, value.value_type().element_type())
        || reduction.initial.len() != outer.initial.len()
        || !(0..outer.initial.len()).all(|index| {
            outer.body.output(index) == reduction.destinations.get(index).copied()
                && reduction.initial.get(index).copied()
                    == if index == carried {
                        Some(seeded)
                    } else {
                        outer.body.input(index)
                    }
        })
    {
        return None;
    }
    let inputs = [
        outer.body.input(captures_begin + left)?,
        outer.body.input(captures_begin + left_row)?,
        outer.body.input(captures_begin + right)?,
        column,
    ];
    check_reduction(&reduction, carried, inputs).then_some(row)
}

impl SolveRowContraction {
    fn types_match(&self, types: &[SolveValueType], real: SolveScalarType) -> bool {
        let data = [self.target, self.left, self.right].map(|register| &types[register.index()]);
        let [target, left, right] = data;
        target.dimensions() == [self.columns]
            && matches!(left.dimensions(), [_, terms] if *terms == self.terms)
            && right.dimensions() == [self.terms, self.columns]
            && data.iter().all(|ty| ty.element_type() == real)
            && matches!(
                types[self.left_row.index()].element_type(),
                SolveScalarType::Integer(_)
            )
            && types[self.left_row.index()].dimensions().is_empty()
    }
}

fn check_reduction(fold: &Fold<'_>, carried: usize, inputs: [SolveRegisterId; 4]) -> bool {
    let verified = || {
        let capture = |source| {
            let index = fold.captures.iter().position(|&r| r == source)?;
            fold.body.input(fold.initial.len() + index)
        };
        let [left, left_row, right, column] = inputs;
        let term = fold.body.input(fold.initial.len() + fold.captures.len())?;
        let target = fold.body.input(carried)?;
        let [previous, lhs, rhs, multiply, add, update] = fold.body.body else {
            return None;
        };
        let previous = checked_element(previous, target, &[capture(column)?])?;
        let lhs = checked_element(lhs, capture(left)?, &[capture(left_row)?, term])?;
        let rhs = checked_element(rhs, capture(right)?, &[term, capture(column)?])?;
        let term = checked_binary(multiply, SolveBinaryOperator::Multiply, lhs, rhs)?;
        let sum = checked_binary(add, SolveBinaryOperator::Add, previous, term)?;
        let updated = checked_update(update, target, capture(column)?, sum)?;
        (0..fold.initial.len())
            .all(|index| {
                fold.body.output(index)
                    == if index == carried {
                        Some(updated)
                    } else {
                        fold.body.input(index)
                    }
            })
            .then_some(())
    };
    verified().is_some()
}

fn checked_element(
    operation: &SolveSpannedOperation,
    operand: SolveRegisterId,
    coordinates: &[SolveRegisterId],
) -> Option<SolveRegisterId> {
    match operation.operation() {
        SolveOperation::ProjectElementDynamic {
            destination,
            aggregate,
            indices,
        } if *aggregate == operand && indices.as_ref() == coordinates => Some(*destination),
        _ => None,
    }
}

fn checked_update(
    operation: &SolveSpannedOperation,
    target: SolveRegisterId,
    column: SolveRegisterId,
    source: SolveRegisterId,
) -> Option<SolveRegisterId> {
    match operation.operation() {
        SolveOperation::UpdateElement {
            destination,
            aggregate,
            value,
            indices,
        } if (*aggregate, *value) == (target, source) && indices.as_ref() == [column] => {
            Some(*destination)
        }
        _ => None,
    }
}

fn checked_binary(
    operation: &SolveSpannedOperation,
    expected: SolveBinaryOperator,
    left: SolveRegisterId,
    right: SolveRegisterId,
) -> Option<SolveRegisterId> {
    match operation.operation() {
        SolveOperation::Binary {
            destination,
            operator,
            lhs,
            rhs,
        } if (*operator, *lhs, *rhs) == (expected, left, right) => Some(*destination),
        _ => None,
    }
}
