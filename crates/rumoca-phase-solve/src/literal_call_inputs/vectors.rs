//! Exact immutable Integer vectors in one entered typed body.

use rumoca_ir_solve::{
    MAX_UNROLLED_OPERATIONS, SolveIntegerIntervals, SolveOperation, SolveRegisterId,
    SolveScalarType, TypedProgram, fold_scalar_binary,
};

use super::IntegerVector;

pub(super) fn prove(
    body: &TypedProgram,
    inputs: &[Option<&IntegerVector>],
) -> Vec<Option<IntegerVector>> {
    let intervals = body.integer_intervals();
    let mut values = vec![None; body.register_types().len()];
    for issued in body.operations() {
        let operation = issued.operation();
        let destination = match *operation {
            SolveOperation::Load { destination, .. }
            | SolveOperation::ConstructAggregate { destination, .. }
            | SolveOperation::Fill { destination, .. }
            | SolveOperation::ProjectSlice { destination, .. }
            | SolveOperation::Binary { destination, .. } => destination,
            _ => continue,
        };
        let ty = &body.register_types()[destination.index()];
        if let [extent] = ty.dimensions()
            && matches!(ty.element_type(), SolveScalarType::Integer(_))
        {
            values[destination.index()] = compute(
                operation,
                *extent as usize,
                ty.element_type(),
                intervals,
                inputs,
                &values,
            );
        }
    }
    values
}

fn compute(
    operation: &SolveOperation,
    extent: usize,
    element: SolveScalarType,
    intervals: SolveIntegerIntervals<'_>,
    inputs: &[Option<&IntegerVector>],
    values: &[Option<IntegerVector>],
) -> Option<IntegerVector> {
    match operation {
        SolveOperation::Load { slot, .. } => inputs[slot.index()].cloned(),
        SolveOperation::ConstructAggregate { elements, .. } if elements.len() == extent => elements
            .iter()
            .map(|&cell| singleton(intervals, cell))
            .collect(),
        _ if extent > MAX_UNROLLED_OPERATIONS => None,
        SolveOperation::Fill { value, .. } => {
            Some(vec![singleton(intervals, *value)?; extent].into())
        }
        SolveOperation::ProjectSlice {
            aggregate, origin, ..
        } => {
            let [start] = origin.as_ref() else {
                return None;
            };
            let start = *start as usize;
            let source = values[aggregate.index()].as_ref()?;
            Some(source.get(start..start + extent)?.into())
        }
        SolveOperation::Binary {
            operator, lhs, rhs, ..
        } => {
            let lhs = values[lhs.index()].as_ref()?;
            let rhs = values[rhs.index()].as_ref()?;
            lhs.iter()
                .zip(rhs.iter())
                .map(|(&left, &right)| fold_scalar_binary(element, *operator, (left, right)))
                .collect()
        }
        _ => None,
    }
}

fn singleton(intervals: SolveIntegerIntervals<'_>, cell: SolveRegisterId) -> Option<i64> {
    let range = intervals.register(cell)?;
    let ty = &intervals.program().register_types()[cell.index()];
    (range.low() == range.high() && ty.dimensions().is_empty()).then_some(range.low())
}

#[cfg(test)]
mod tests {
    use std::num::NonZeroU64;

    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolveBinaryOperator, SolvePureCallIdentity, SolvePureCallOutput,
        SolvePureCallTable, SolveValue, SolveValueType,
    };

    use super::*;

    #[test]
    fn entered_slice_and_offset_produce_only_complete_vectors() {
        let profile = SolveArithmeticProfile::BINARY64;
        let at = Span::from_offsets(SourceId::from_source_name("diagonalOffsets"), 0, 15);
        let integer = SolveScalarType::integer(profile);
        let starts = SolveValueType::tensor(integer, vec![3]).unwrap();
        let ends = SolveValueType::tensor(integer, vec![2]).unwrap();
        let table = SolvePureCallTable::construct(profile, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![starts],
                vec![SolvePureCallOutput::result(ends)],
                at,
                |b, inputs, outputs| {
                    let starts = b.load(inputs[0], at)?;
                    let tail = b.project_slice(starts, vec![1], vec![2], at)?;
                    let one = b.constant(SolveValue::integer(profile, 1).unwrap(), at)?;
                    let offset = b.fill(one, vec![2], at)?;
                    let ends = b.binary(SolveBinaryOperator::Subtract, tail, offset, at)?;
                    b.store(outputs[0], ends, at)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let body = table.owners()[0].body();
        let starts = [1, 2, 4].into();
        let values = prove(body, &[Some(&starts), None]);
        assert_eq!(values.last().unwrap().as_deref(), Some([1, 3].as_slice()));
        let unknown = prove(body, &[None, None]);
        assert!(unknown.last().unwrap().is_none());
        let overflowing = [1, i64::MIN, 4].into();
        let values = prove(body, &[Some(&overflowing), None]);
        assert!(values.last().unwrap().is_none());
    }
}
