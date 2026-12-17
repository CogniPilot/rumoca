//! Check the ordered packed elimination and its pivot failure paths.

use rumoca_ir_solve::{
    CompactPatternLayout, MAX_UNROLLED_OPERATIONS, SolvePureCallOutputKind, SolvePureCallOwner,
    SolveRealFormat, SolveScalarType,
};
use serde::Serialize;

use super::expression::Value;
use super::loop_program::{self, LoopProgram};
use super::{PackedSubstitutionRefusal as Refusal, Trace, index_input};
use crate::literal_call_inputs::LiteralCallInputs;

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary64,
};
const LOWER_PIVOT: f64 = 1.0e-300;
const UPPER_PIVOT: f64 = 1.0e300;
const PROOF_WORK: usize = 12_000_000;

#[derive(Debug, Serialize)]
#[serde(transparent)]
pub struct PackedAncestryFactor(LoopProgram);

impl PackedAncestryFactor {
    pub(super) fn into_program(self) -> LoopProgram {
        self.0
    }

    pub fn prove(invocation: &LiteralCallInputs<'_>) -> Result<Self, Refusal> {
        let ancestry = invocation
            .ancestry_row_starts(1, 2)
            .ok_or(Refusal::Layout)?;
        let layout = ancestry.layout();
        let table = invocation.call_table();
        let (owner, body) = invocation.site();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        if !std::ptr::eq(definition.body(), body) || !interface(definition, layout) {
            return Err(Refusal::Interface);
        }
        let mut trace = Trace::for_ancestry(table, PROOF_WORK, layout);
        let packed = trace.expressions.real_inputs(0, layout.len());
        let starts = index_input(invocation, 1, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let columns = index_input(invocation, 2, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let arguments = vec![packed, starts, columns];
        let program =
            loop_program::expand_small(loop_program::factor(layout, LOWER_PIVOT, UPPER_PIVOT));
        for failure in (0..layout.rows()).map(Some).chain([None]) {
            check(&mut trace, definition, &arguments, &program, failure)?;
        }
        Ok(Self(program))
    }
}

fn interface(owner: &SolvePureCallOwner, layout: &CompactPatternLayout) -> bool {
    use SolvePureCallOutputKind as Output;
    let ([packed, starts, columns], [matrix, inverse, status, predicates @ ..]) =
        (owner.inputs(), owner.outputs())
    else {
        return false;
    };
    layout.len() <= MAX_UNROLLED_OPERATIONS
        && packed.element_type() == REAL
        && packed.dimensions() == [layout.len() as u32]
        && starts.dimensions() == [(layout.rows() + 1) as u32]
        && columns.dimensions() == [layout.len() as u32]
        && matrix.kind() == Output::Result
        && matrix.value_type() == packed
        && inverse.kind() == Output::Result
        && inverse.value_type().element_type() == REAL
        && inverse.value_type().dimensions() == [layout.rows() as u32]
        && status.kind() == Output::Result
        && status.value_type().element_type() == SolveScalarType::Boolean
        && status.value_type().dimensions().is_empty()
        && predicates
            .iter()
            .all(|output| output.kind() == Output::AssertionPredicate)
        && owner.body().assigned_state_types().is_empty()
        && owner.body().runtime_tensor_count() == 0
}

fn check(
    trace: &mut Trace<'_>,
    owner: &SolvePureCallOwner,
    arguments: &[Value],
    program: &LoopProgram,
    failure: Option<usize>,
) -> Result<(), Refusal> {
    let expected = loop_program::evaluate(program, arguments, failure, &mut trace.expressions)
        .ok_or(Refusal::Result)?;
    let actual = trace
        .owner_assuming(owner.id(), arguments.to_vec(), &expected.guards)
        .ok_or(Refusal::Trace {
            operation: trace.first_refusal,
        })?;
    let (results, predicates) = actual
        .values
        .split_at_checked(expected.outputs.len())
        .ok_or(Refusal::Result)?;
    if results != expected.outputs
        || predicates
            .iter()
            .any(|check| check.len() != 1 || trace.expressions.known_bool(check[0]) != Some(true))
    {
        return Err(Refusal::Result);
    }
    Ok(())
}
