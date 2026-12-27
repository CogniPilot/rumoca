//! Ordered compact lifting of the scalar extremum relation.
//!
//! Carry the winning coordinate instead of storing a comparison trace. The
//! forward derivative reads a direction there and the reverse scatters its
//! seed there. An equality mask on the final value would duplicate the
//! gradient on ties and cannot reproduce unordered comparisons.
use super::pointwise::{load_indices, tensor_domain};
use super::*;

impl<'program> DirectionalBuilder<'_, 'program> {
    pub(super) fn reduce_extremum_tangent(
        &mut self,
        operator: SolveBinaryOperator,
        operand: Directional<ProgramRegister<'program>>,
        operand_type: &SolveValueType,
        provenance: Span,
    ) -> Result<Option<ProgramRegister<'program>>, SolveProgramConstructionError> {
        let Some(tangent) = operand.tangent else {
            return Ok(None);
        };
        let index = winning_indices(
            self.builder,
            operator,
            operand.primal,
            operand_type.dimensions(),
            provenance,
        )?;
        self.builder
            .project_element_dynamic(tangent, &index, provenance)
            .map(Some)
    }
}

/// First operand wins an ordered tie. An unordered comparison transfers
/// the derivative to the new operand, even when the primal keeps the old one.
pub(super) fn prefer_prefix(
    operator: SolveBinaryOperator,
    provenance: Span,
) -> Result<SolveCompareOperator, SolveProgramConstructionError> {
    match operator {
        SolveBinaryOperator::Max => Ok(SolveCompareOperator::GreaterEqual),
        SolveBinaryOperator::Min => Ok(SolveCompareOperator::LessEqual),
        _ => Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance }),
    }
}

pub(super) fn winning_indices<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    operator: SolveBinaryOperator,
    operand: ProgramRegister<'program>,
    dimensions: &[u32],
    provenance: Span,
) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
    let comparison = prefer_prefix(operator, provenance)?;
    let initial = builder.project_element(operand, vec![0; dimensions.len()], provenance)?;
    let one = SolveValue::integer(builder.arithmetic, 1)
        .map_err(|_| SolveProgramConstructionError::InvalidFold { provenance })?;
    let one = builder.constant(one, provenance)?;
    let mut state = vec![one; dimensions.len() + 1];
    state[0] = initial;
    let result = builder.fold(
        tensor_domain(dimensions),
        &state,
        &[operand],
        provenance,
        |builder, carried, captures, binders, outputs| {
            let indices = load_indices(builder, binders, provenance)?;
            let first = is_first_point(builder, &indices, provenance)?;
            let prefix = builder.load(carried[0], provenance)?;
            let input = builder.load(captures[0], provenance)?;
            let cell = builder.project_element_dynamic(input, &indices, provenance)?;
            let prefer = builder.compare(comparison, prefix, cell, provenance)?;
            let next = builder.binary(operator, prefix, cell, provenance)?;
            let primal = builder.select(first, prefix, next, provenance)?;
            builder.store(outputs[0], primal, provenance)?;
            for (i, &index) in indices.iter().enumerate() {
                let previous = builder.load(carried[i + 1], provenance)?;
                let winner = builder.select(prefer, previous, index, provenance)?;
                builder.store(outputs[i + 1], winner, provenance)?;
            }
            Ok(())
        },
    )?;
    Ok(result[1..].to_vec())
}

fn is_first_point<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    indices: &[ProgramRegister<'program>],
    provenance: Span,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let one = SolveValue::integer(builder.arithmetic, 1)
        .map_err(|_| SolveProgramConstructionError::InvalidFold { provenance })?;
    let one = builder.constant(one, provenance)?;
    let mut first = builder.constant(SolveValue::boolean(true), provenance)?;
    for &index in indices {
        let equal = builder.compare(SolveCompareOperator::Equal, index, one, provenance)?;
        first = builder.binary(SolveBinaryOperator::And, first, equal, provenance)?;
    }
    Ok(first)
}
