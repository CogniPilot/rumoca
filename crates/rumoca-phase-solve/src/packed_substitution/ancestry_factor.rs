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

const LOWER_PIVOT: f64 = 1.0e-300;
const UPPER_PIVOT: f64 = 1.0e300;
const PROOF_WORK: usize = 12_000_000;
/// No target selects the separated factorization until a target profile
/// declares concurrent lanes for a component invocation (SOLVE-C148,
/// proposed SOLVE-C141); its own tests check it directly.
const SELECT_SEPARATED: bool = false;

#[derive(Debug, Serialize)]
#[serde(transparent)]
pub struct PackedAncestryFactor(LoopProgram);

impl PackedAncestryFactor {
    pub(super) fn into_program(self) -> LoopProgram {
        self.0
    }

    /// `budget` is the target's straight-line operation budget (SOLVE-C150):
    /// the serial program is expanded when it fits.
    pub fn prove(invocation: &LiteralCallInputs<'_>, budget: usize) -> Result<Self, Refusal> {
        let ancestry = invocation
            .ancestry_row_starts(1, 2)
            .ok_or(Refusal::Layout)?;
        let layout = ancestry.layout();
        let table = invocation.call_table();
        let (owner, body) = invocation.site();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let format = table.arithmetic().real_format();
        if !std::ptr::eq(definition.body(), body) || !interface(definition, layout, format) {
            return Err(Refusal::Interface);
        }
        let mut trace = Trace::for_ancestry(table, PROOF_WORK, layout);
        let packed = trace.expressions.real_inputs(0, layout.len());
        let starts = index_input(invocation, 1, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let columns = index_input(invocation, 2, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let arguments = vec![packed, starts, columns];
        let serial = || {
            let program = loop_program::factor(layout, LOWER_PIVOT, UPPER_PIVOT);
            loop_program::expand_within(program, budget)
        };
        let separated = SELECT_SEPARATED
            .then(|| loop_program::factor_separated(layout, LOWER_PIVOT, UPPER_PIVOT))
            .flatten();
        let mut refusal = Refusal::Result;
        for program in separated.into_iter().chain([serial()]) {
            let program = program.in_format(format);
            match (0..layout.rows())
                .map(Some)
                .chain([None])
                .try_for_each(|failure| {
                    check(&mut trace, definition, &arguments, &program, failure)
                }) {
                Ok(()) => return Ok(Self(program)),
                Err(error) => refusal = error,
            }
        }
        Err(refusal)
    }
}

fn interface(
    owner: &SolvePureCallOwner,
    layout: &CompactPatternLayout,
    format: SolveRealFormat,
) -> bool {
    use SolvePureCallOutputKind as Output;
    let real = SolveScalarType::Real { format };
    let ([packed, starts, columns], [matrix, inverse, status, predicates @ ..]) =
        (owner.inputs(), owner.outputs())
    else {
        return false;
    };
    layout.len() <= MAX_UNROLLED_OPERATIONS
        && packed.element_type() == real
        && packed.dimensions() == [layout.len() as u32]
        && starts.dimensions() == [(layout.rows() + 1) as u32]
        && columns.dimensions() == [layout.len() as u32]
        && matrix.kind() == Output::Result
        && matrix.value_type() == packed
        && inverse.kind() == Output::Result
        && inverse.value_type().element_type() == real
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
