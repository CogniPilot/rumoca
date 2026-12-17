//! Verify ordered packed arithmetic after exact call layout admission.

mod accumulate;
pub use accumulate::PackedLowerAccumulation;
mod ancestry_factor;
pub use ancestry_factor::PackedAncestryFactor;
mod ancestry_solve;
pub use ancestry_solve::PackedAncestrySolve;
mod call_paths;
pub use call_paths::{
    PackedCallContext, PackedCallEdge, PackedCallPaths, PackedHostLeaf, prepare_packed_call_paths,
};
mod cholesky;
pub use cholesky::BlockedCholeskySolve;
mod expression;
mod host;
pub use host::PackedSubstitutionHostPlan;
mod loop_program;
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
    AncestryElimination, CompactPatternLayout, MAX_UNROLLED_PASSES, SolveBinaryOperator as Binary,
    SolveCompareOperator as Compare, SolvePureCallOutput, SolvePureCallOutputKind, SolveRealFormat,
    SolveScalarType, SolveValueType,
};

use crate::literal_call_inputs::LiteralCallInputs;
use expression::{Cell, Expressions, Value};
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
}

impl<'proof, 'source> PackedSubstitution<'proof, 'source> {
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
            || !body.assigned_state_inputs().is_empty()
            || !body.runtime_tensor_inputs().is_empty()
        {
            return Err(PackedSubstitutionRefusal::Interface);
        }
        let mut trace = Trace::new(table, 250_000);
        let values = inputs(invocation, &layout, &mut trace.expressions)
            .ok_or(PackedSubstitutionRefusal::Layout)?;
        let result = trace.owner(owner, values.clone(), Vec::new()).ok_or(
            PackedSubstitutionRefusal::Trace {
                operation: trace.first_refusal,
            },
        )?;
        let expected = packed_result(layout.layout(), &values, &mut trace.expressions)
            .ok_or(PackedSubstitutionRefusal::Result)?;
        if !checked_result(
            definition.outputs(),
            &result.values,
            &expected,
            &trace.expressions,
        ) {
            return Err(PackedSubstitutionRefusal::Result);
        }
        Ok(Self { invocation, layout })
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
    if rows > MAX_UNROLLED_PASSES || types.len() != 5 {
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

fn packed_result(
    layout: &CompactPatternLayout,
    inputs: &[Value],
    arena: &mut Expressions,
) -> Option<Value> {
    let factor = &inputs[0];
    let inverse = &inputs[3];
    let mut rhs = inputs[4].clone();
    let ty = SolveScalarType::Real {
        format: SolveRealFormat::Binary64,
    };
    let zero = arena.real(0);
    for row in (0..layout.rows()).rev() {
        let (entries, columns) = layout.row(row);
        let pivot = rhs[row];
        let test = arena.compare(ty, Compare::NotEqual, pivot, zero)?;
        for (entry, &column) in entries.zip(columns).take(columns.len() - 1) {
            let delta = arena.real_binary(Binary::Multiply, factor[entry], pivot)?;
            let adjusted = arena.real_binary(Binary::Subtract, rhs[column], delta)?;
            rhs[column] = arena.select(test, adjusted, rhs[column])?;
        }
    }
    for (cell, &inverse) in rhs.iter_mut().zip(inverse) {
        *cell = arena.real_binary(Binary::Multiply, *cell, inverse)?;
    }
    for row in 0..layout.rows() {
        let (entries, columns) = layout.row(row);
        let terms = entries
            .zip(columns)
            .take(columns.len() - 1)
            .map(|(entry, &column)| arena.real_binary(Binary::Multiply, factor[entry], rhs[column]))
            .collect::<Option<Vec<_>>>()?;
        if let Some(total) = grouped_sum(arena, &terms, zero)? {
            rhs[row] = arena.real_binary(Binary::Subtract, rhs[row], total)?;
        }
    }
    Some(rhs)
}

fn grouped_sum(arena: &mut Expressions, terms: &[Cell], zero: Cell) -> Option<Option<Cell>> {
    match terms {
        [] => return Some(None),
        [a] => return Some(Some(*a)),
        [a, b] => return Some(Some(arena.real_binary(Binary::Add, *a, *b)?)),
        _ => {}
    }
    let mut groups = terms.chunks_exact(4);
    let mut lanes = [zero; 4];
    if let Some(first) = groups.next() {
        lanes.copy_from_slice(first);
    }
    for group in groups.by_ref() {
        for (lane, &term) in lanes.iter_mut().zip(group) {
            *lane = arena.real_binary(Binary::Add, *lane, term)?;
        }
    }
    let even = arena.real_binary(Binary::Add, lanes[0], lanes[2])?;
    let odd = arena.real_binary(Binary::Add, lanes[1], lanes[3])?;
    let mut total = arena.real_binary(Binary::Add, even, odd)?;
    for &term in groups.remainder() {
        total = arena.real_binary(Binary::Add, total, term)?;
    }
    Some(Some(total))
}

#[cfg(test)]
mod tests;
