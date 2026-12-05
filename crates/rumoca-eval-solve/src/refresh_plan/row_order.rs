//! Issue order of algebraic refresh rows: for a causal candidate, a Kahn order
//! over the rows' execution reads when those are acyclic; otherwise over their
//! value footprints. The execution-order check still decides certification.

use std::collections::BTreeMap;

use rumoca_ir_solve as solve;

use super::ready_queue::SourceBatchedQueue;
use super::{
    AlgebraicRefreshRow, EvalSolveError, RefreshPlan, RefreshProgramAccess, RefreshRowSelection,
    RowDependencyCache, execution, refresh_row_dependency_positions, reserve_refresh_vec_capacity,
};

/// Kahn order of `rows` under `dependencies_of`, batching ready rows by source
/// program. Returns the emitted row positions in order and, per row, whether
/// it was emitted; rows on a dependency cycle are not.
fn topological_refresh_order<'ops, A: RefreshProgramAccess + ?Sized>(
    rows: &[AlgebraicRefreshRow],
    block: &'ops A,
    span: Option<rumoca_core::Span>,
    mut dependencies_of: impl FnMut(&AlgebraicRefreshRow, &'ops [solve::LinearOp]) -> Vec<usize>,
) -> Result<(Vec<usize>, Vec<bool>), EvalSolveError> {
    let mut edges = Vec::new();
    reserve_refresh_vec_capacity(&mut edges, rows.len(), "refresh order edges", span)?;
    edges.resize_with(rows.len(), Vec::new);
    let mut indegree = Vec::new();
    reserve_refresh_vec_capacity(&mut indegree, rows.len(), "refresh order indegree", span)?;
    indegree.resize(rows.len(), 0usize);
    for (row_pos, row) in rows.iter().enumerate() {
        let Some(ops) = block.source_program(row.source()) else {
            continue;
        };
        for dep_pos in dependencies_of(row, ops) {
            // Positions are distinct per row and each row is visited once, so
            // no edge repeats.
            if dep_pos == row_pos {
                continue;
            }
            reserve_refresh_vec_capacity(
                &mut edges[dep_pos],
                1,
                "refresh order edge list",
                block.source_span(row.source()).or(span),
            )?;
            edges[dep_pos].push(row_pos);
            indegree[row_pos] += 1;
        }
    }
    let mut ready = SourceBatchedQueue::default();
    for (idx, degree) in indegree.iter().enumerate() {
        if *degree == 0 {
            ready.push(rows[idx].source(), idx);
        }
    }
    let mut order = Vec::new();
    reserve_refresh_vec_capacity(&mut order, rows.len(), "ordered refresh rows", span)?;
    let mut emitted = Vec::new();
    reserve_refresh_vec_capacity(&mut emitted, rows.len(), "refresh emitted flags", span)?;
    emitted.resize(rows.len(), false);
    while let Some(row_pos) = ready.pop() {
        order.push(row_pos);
        emitted[row_pos] = true;
        for &next in &edges[row_pos] {
            indegree[next] -= 1;
            if indegree[next] == 0 {
                ready.push(rows[next].source(), next);
            }
        }
    }
    Ok((order, emitted))
}

pub(super) fn order_refresh_rows<A: RefreshProgramAccess + ?Sized>(
    rows: Vec<AlgebraicRefreshRow>,
    block: &A,
    state_count: usize,
    causal_solution_certified: bool,
) -> Result<RefreshPlan, EvalSolveError> {
    let span = block.first_span();
    let mut producer_by_target = BTreeMap::new();
    for (pos, row) in rows.iter().enumerate() {
        producer_by_target.insert(row.target_index(), pos);
    }
    let mut dependencies = RowDependencyCache::default();
    // A causal solution executes each row's whole evaluated prefix once, in
    // issued order, and `check_causal_execution_order` proves every read that
    // prefix performs, guards included. Order by those execution reads first,
    // so a row whose prefix reads a coordinate outside its value footprint
    // (a tuple call's argument guarded by an assertion, say) follows that
    // coordinate's producer. When the execution reads are cyclic, fall back to
    // the value footprint, as before; the checker still decides.
    let execution_order = if causal_solution_certified {
        let order = topological_refresh_order(&rows, block, span, |row, ops| {
            execution::refresh_row_execution_dependency_positions(
                row,
                ops,
                state_count,
                &producer_by_target,
                &mut dependencies,
            )
        })?;
        order.1.iter().all(|emitted| *emitted).then_some(order)
    } else {
        None
    };
    let (order, emitted) = match execution_order {
        Some(order) => order,
        None => topological_refresh_order(&rows, block, span, |row, ops| {
            refresh_row_dependency_positions(
                row,
                ops,
                state_count,
                &producer_by_target,
                &mut dependencies,
            )
        })?,
    };
    let mut ordered = Vec::new();
    reserve_refresh_vec_capacity(&mut ordered, rows.len(), "ordered refresh rows", span)?;
    ordered.extend(order.iter().map(|&row_pos| rows[row_pos].clone()));
    tracing::debug!(
        target: "rumoca_eval_solve::refresh",
        candidate = causal_solution_certified,
        ordered = ordered.len(),
        rows = rows.len(),
        "refresh causal ordering result"
    );
    let causal_solution_certified = causal_solution_certified && ordered.len() == rows.len();
    if !causal_solution_certified {
        ordered.extend(
            rows.into_iter()
                .enumerate()
                .filter_map(|(idx, row)| (!emitted[idx]).then_some(row)),
        );
    }
    let mut plan = RefreshPlan {
        static_causal_sequence: Default::default(),
        dynamic_causal_sequence: Default::default(),
        simultaneous_plan: solve::AlgebraicProjectionPlan::default(),
        simultaneous_block_indices: Vec::new(),
        value_projection_plan: solve::AlgebraicProjectionPlan::default(),
        causal_seed_rows: RefreshRowSelection::all(ordered.len()).map_err(|error| {
            EvalSolveError::InvalidRow {
                message: error.to_string(),
                span,
            }
        })?,
        static_causal_seed_rows: RefreshRowSelection::default(),
        dynamic_causal_seed_rows: RefreshRowSelection::default(),
        value_stages: Vec::new(),
        rows: ordered,
        causal_solution_certified,
        execution_order_refusal: None,
    };
    plan.check_causal_execution_order(|source| block.source_program(source));
    Ok(plan)
}
