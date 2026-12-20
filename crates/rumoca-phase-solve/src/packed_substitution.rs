//! Verify ordered packed arithmetic after exact call layout admission.

mod accumulate;
pub use accumulate::PackedLowerAccumulation;
mod ancestry_factor;
pub use ancestry_factor::{CooperativeCudaFactor, PackedAncestryFactor};
mod ancestry_solve;
pub use ancestry_solve::PackedAncestrySolve;
mod call_paths;
pub use call_paths::{
    PackedCallContext, PackedCallEdge, PackedCallPaths, PackedGatherStage, PackedHostLeaf,
    prepare_cuda_packed_calls, prepare_device_packed_gathers, prepare_packed_call_paths,
};
mod cholesky;
mod expression;
mod pass_schedule;
pub use pass_schedule::{PassSchedule, prove_pass_schedules};
mod loop_program;
pub use loop_program::LoopProgram;
mod literal_gather;
pub use literal_gather::LiteralGather;
mod packed_gather;
pub use packed_gather::PackedFmaGather;
mod panel_factor;
pub use panel_factor::PanelCholeskyFactor;
mod rank_update;
pub use rank_update::RankOneUpdate;
mod symmetric;
pub use symmetric::{PackedSymmetricHostPlan, PackedSymmetricProduct};
mod trace;
mod unilateral;
pub use unilateral::GuardedUnilateralPrefix;

use rumoca_core::Span;
use rumoca_ir_solve::{
    AncestryElimination, CompactPatternLayout, MAX_UNROLLED_OPERATIONS, MAX_UNROLLED_PASSES,
    SolvePureCallOutput, SolvePureCallOutputKind, SolveRealFormat, SolveScalarType, SolveValueType,
};

use crate::literal_call_inputs::LiteralCallInputs;
use expression::{Expressions, Value};
use trace::Trace;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum PackedSubstitutionRefusal {
    Layout,
    Interface,
    Trace { operation: Option<Span> },
    Result,
}

/// Arithmetic and address proof for the exact entered invocation. The layout
/// stays compact. A target can emit the verified ordered row operations using
/// its own buffer placement and SIMD policy.
pub struct PackedSubstitution<'proof, 'source> {
    invocation: &'proof LiteralCallInputs<'source>,
    layout: AncestryElimination,
    program: LoopProgram,
}

impl<'proof, 'source> PackedSubstitution<'proof, 'source> {
    fn into_program(self) -> LoopProgram {
        self.program
    }

    pub fn invocation(&self) -> &'proof LiteralCallInputs<'source> {
        self.invocation
    }

    pub fn layout(&self) -> &CompactPatternLayout {
        self.layout.layout()
    }

    /// Prove equality to the packed descending updates, inverse diagonal,
    /// and four-lane parent-first substitution. Ordered Real operators are
    /// never reassociated. The trace must also discharge every reachable
    /// checked Integer operation, access, and assertion.
    pub fn prove(
        invocation: &'proof LiteralCallInputs<'source>,
    ) -> Result<Self, PackedSubstitutionRefusal> {
        let layout = invocation
            .packed_ancestry(2, 1)
            .ok_or(PackedSubstitutionRefusal::Layout)?;
        let (owner, body) = invocation.site();
        let table = invocation.call_table();
        let definition = table
            .owner(owner)
            .ok_or(PackedSubstitutionRefusal::Interface)?;
        if !std::ptr::eq(definition.body(), body)
            || !interface(definition.inputs(), &layout)
            || !body.assigned_state_types().is_empty()
            || body.runtime_tensor_count() != 0
        {
            return Err(PackedSubstitutionRefusal::Interface);
        }
        let mut trace = Trace::new(table, 250_000);
        let values = inputs(invocation, &layout, &mut trace.expressions)
            .ok_or(PackedSubstitutionRefusal::Layout)?;
        let program = loop_program::substitute_diagonal_last(layout.layout());
        let expected = loop_program::evaluate(&program, &values, None, &mut trace.expressions)
            .ok_or(PackedSubstitutionRefusal::Result)?;
        let [expected] = expected.outputs.as_slice() else {
            return Err(PackedSubstitutionRefusal::Result);
        };
        let result =
            trace
                .owner(owner, values, Vec::new())
                .ok_or(PackedSubstitutionRefusal::Trace {
                    operation: trace.first_refusal,
                })?;
        if !checked_result(
            definition.outputs(),
            &result.values,
            expected,
            &trace.expressions,
        ) {
            return Err(PackedSubstitutionRefusal::Result);
        }
        Ok(Self {
            invocation,
            layout,
            program,
        })
    }
}

fn checked_result(
    outputs: &[SolvePureCallOutput],
    values: &[Value],
    expected: &Value,
    expressions: &Expressions,
) -> bool {
    outputs
        .first()
        .is_some_and(|output| output.kind() == SolvePureCallOutputKind::Result)
        && values.first() == Some(expected)
        && values.len() == outputs.len()
        && values.iter().zip(outputs).skip(1).all(|(value, output)| {
            output.kind() == SolvePureCallOutputKind::AssertionPredicate
                && value.len() == 1
                && expressions.known_bool(value[0]) == Some(true)
        })
}

fn interface(types: &[SolveValueType], layout: &AncestryElimination) -> bool {
    let rows = layout.layout().rows();
    let entries = layout.layout().len();
    // At most one product and addition per entry in each sweep.
    // The per-row allowance covers the guard, scale, and lane reduction.
    if rows > MAX_UNROLLED_PASSES
        || 4 * entries + 8 * rows > MAX_UNROLLED_OPERATIONS
        || types.len() != 5
    {
        return false;
    }
    let real = SolveScalarType::Real {
        format: SolveRealFormat::Binary64,
    };
    let vector = |index: usize, width: usize| {
        types[index].dimensions().len() == 1 && types[index].scalar_count() as usize == width
    };
    vector(0, entries)
        && vector(1, entries)
        && (2..5).all(|i| vector(i, rows))
        && [0, 3, 4]
            .into_iter()
            .all(|i| types[i].element_type() == real)
        && [1, 2]
            .into_iter()
            .all(|i| matches!(types[i].element_type(), SolveScalarType::Integer(_)))
}

fn inputs(
    invocation: &LiteralCallInputs<'_>,
    layout: &AncestryElimination,
    arena: &mut Expressions,
) -> Option<Vec<Value>> {
    let matrix = arena.real_inputs(0, layout.layout().len());
    let columns = index_input(invocation, 1, arena)?;
    let ends = index_input(invocation, 2, arena)?;
    let inverse = arena.real_inputs(3, layout.layout().rows());
    let rhs = arena.real_inputs(4, layout.layout().rows());
    Some(vec![matrix, columns, ends, inverse, rhs])
}

fn index_input(
    invocation: &LiteralCallInputs<'_>,
    index: usize,
    arena: &mut Expressions,
) -> Option<Value> {
    Some(
        invocation
            .input(index)?
            .iter()
            .map(|&i| arena.integer(i))
            .collect(),
    )
}

#[cfg(test)]
mod tests;
