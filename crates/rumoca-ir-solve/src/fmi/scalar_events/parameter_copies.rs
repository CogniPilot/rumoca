//! Contiguous structured equations whose entire source is an unchanged parameter run.

use std::collections::BTreeSet;
use std::ops::Range;

use serde::Serialize;

use crate::{
    ComputeNode, DiscreteEventPreMode, DiscreteRowRole, IntegratorHistoryEffect, LinearOp,
    PreParamSource, ScalarSlot, SolveProblem, SolveVariableStorageRole, SolveVariableValueKind,
    StructuredDiscreteUpdate, TensorOutputMap,
};

const REFUSAL: &str =
    "the C profile requires a contiguous parameter copy for a structured discrete equation";

#[derive(Debug, Default, Serialize)]
pub(super) struct ParameterCopies {
    runs: Vec<ParameterCopy>,
    #[serde(skip)]
    initial_history_count: usize,
}

#[derive(Debug, Serialize)]
struct ParameterCopy {
    source: usize,
    target: usize,
    count: usize,
    pre: Option<usize>,
    history_offset: usize,
}

impl ParameterCopies {
    pub(super) fn initial_history_count(&self) -> usize {
        self.initial_history_count
    }

    pub(super) fn is_empty(&self) -> bool {
        self.runs.is_empty()
    }

    pub(super) fn target_slots(&self) -> impl Iterator<Item = usize> + '_ {
        self.runs
            .iter()
            .flat_map(|run| run.target..run.target + run.count)
    }

    pub(super) fn derive(problem: &SolveProblem) -> Result<Self, &'static str> {
        let discrete = &problem.discrete;
        let nodes = &discrete.structured_rhs.nodes;
        if nodes.is_empty() && discrete.structured_updates.is_empty() {
            return Ok(Self::default());
        }
        if nodes.len() != discrete.structured_updates.len() {
            return Err(REFUSAL);
        }
        let writes = problem.parameter_epoch_writes().ok_or(REFUSAL)?;
        let mut indices = BTreeSet::new();
        let mut copies = Self::default();
        for update in &discrete.structured_updates {
            if !indices.insert(update.node_index) {
                return Err(REFUSAL);
            }
            let (source, target) = checked_copy(problem, update, nodes).ok_or(REFUSAL)?;
            if writes.range(source.clone()).next().is_some() {
                return Err(REFUSAL);
            }
            let pre = contiguous_pre(problem, target.clone())?;
            let history_offset = copies.initial_history_count;
            if pre.is_some() {
                copies.initial_history_count =
                    history_offset.checked_add(target.len()).ok_or(REFUSAL)?;
            }
            copies.runs.push(ParameterCopy {
                source: source.start,
                target: target.start,
                count: target.len(),
                pre,
                history_offset,
            });
        }
        Ok(copies)
    }
}

fn checked_copy(
    problem: &SolveProblem,
    update: &StructuredDiscreteUpdate,
    nodes: &[ComputeNode],
) -> Option<(Range<usize>, Range<usize>)> {
    if update.role != DiscreteRowRole::Equation
        || update.pre_mode != DiscreteEventPreMode::FollowCurrent
        || update.observation_refresh
        || update.clock_owner.is_some()
        || update.integrator_history_effect != IntegratorHistoryEffect::Preserve
    {
        return None;
    }
    let ScalarSlot::P { index: target, .. } = update.target.base else {
        return None;
    };
    let ComputeNode::Map {
        domain,
        output_map,
        base_ops,
        load_strides,
        const_strides,
        ..
    } = nodes.get(update.node_index)?
    else {
        return None;
    };
    let [
        LinearOp::LoadP { dst, index: source },
        LinearOp::StoreOutput { src },
    ] = base_ops.as_slice()
    else {
        return None;
    };
    let dense = TensorOutputMap::dense_contiguous(0, domain).ok()?;
    let count = domain.scalar_count().ok()?;
    let source_strides = crate::AffineStencilLoadStride {
        op_position: 0,
        terms: dense.strides.clone(),
    };
    if count == 0
        || dst != src
        || !const_strides.is_empty()
        || load_strides.as_slice() != [source_strides]
        || update.target.map != dense
        || output_map.strides != dense.strides
    {
        return None;
    }
    let source = *source..source.checked_add(count)?;
    let target = target..target.checked_add(count)?;
    let source_run = problem
        .solve_layout
        .variable_storage_runs
        .iter()
        .find(|run| {
            matches!(run.base, ScalarSlot::P { index, .. } if index == source.start)
                && run.scalar_count == count
                && matches!(
                    run.role,
                    SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant
                )
        })?;
    let target_run = problem
        .solve_layout
        .variable_storage_runs
        .iter()
        .find(|run| {
            matches!(run.base, ScalarSlot::P { index, .. } if index == target.start)
                && run.scalar_count == count
                && run.role == SolveVariableStorageRole::DiscreteValue
        })?;
    (source_run.value_kind == target_run.value_kind
        && matches!(
            target_run.value_kind,
            SolveVariableValueKind::Integer | SolveVariableValueKind::Boolean
        )
        && source.end <= problem.layout.p_scalars()
        && target.end <= problem.layout.p_scalars())
    .then_some((source, target))
}

fn contiguous_pre(
    problem: &SolveProblem,
    target: Range<usize>,
) -> Result<Option<usize>, &'static str> {
    let mut bindings = problem
        .solve_layout
        .pre_param_bindings
        .iter()
        .filter_map(|binding| {
            let PreParamSource::P { index } = binding.source else {
                return None;
            };
            target
                .contains(&index)
                .then_some((index, binding.dest_p_index))
        });
    let Some((first, pre)) = bindings.next() else {
        return Ok(None);
    };
    let expected = target.start + 1..target.end;
    let actual = bindings.map(|(source, dest)| (source, dest.checked_sub(pre)));
    if first != target.start
        || !actual.eq(expected
            .enumerate()
            .map(|(offset, source)| (source, Some(offset + 1))))
        || pre
            .checked_add(target.len())
            .is_none_or(|end| end > problem.layout.p_scalars())
    {
        return Err(REFUSAL);
    }
    Ok(Some(pre))
}
