//! Borrow the contiguous history ranges proved by event-iteration construction.

#[cfg(test)]
mod tests;

use super::*;
use crate::runtime::event_history::{EventIterationRange, copy_validated_event_iteration_ranges};

struct HistoryRange<'a> {
    current: &'a [f64],
    destination: usize,
    value_kind: solve::EventIterationValueKind,
    fixed_point: bool,
}

pub(super) fn settled(
    bindings: &[solve::PreParamBinding],
    start: usize,
    count: usize,
    kind: solve::EventIterationValueKind,
    run: usize,
    y: &[f64],
    p: &[f64],
) -> Result<bool, RuntimeSolveError> {
    if let Some((current, pre)) = paired_slices(bindings, start, count, y, p) {
        if kind == solve::EventIterationValueKind::Real && finite_equal(current, pre) {
            return Ok(true);
        }
        for (&current, &pre) in current.iter().zip(pre) {
            if !settled_lane(kind, run, current, pre)? {
                return Ok(false);
            }
        }
        return Ok(true);
    }
    // A short caller buffer can still contain an earlier unequal lane.
    // Preserve the first result in lane order, including bounds diagnostics.
    for index in start..start + count {
        let binding = bindings.get(index).ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "event-iteration run {run} binding {index} is out of bounds"
            ))
        })?;
        let current = pre_binding_source_value(binding, y, p).ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "event-iteration run {run} current source is out of bounds"
            ))
        })?;
        let pre = p.get(binding.dest_p_index).copied().ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "event-iteration run {run} pre parameter {} is out of bounds",
                binding.dest_p_index
            ))
        })?;
        if !settled_lane(kind, run, current, pre)? {
            return Ok(false);
        }
    }
    Ok(true)
}

fn finite_equal(current: &[f64], pre: &[f64]) -> bool {
    let mut pairs = current.iter().zip(pre);
    if current.len() < 16 {
        return pairs.all(|(&a, &b)| a.is_finite() && a == b);
    }
    // A full reduction lets the compiler vectorize long, normally settled
    // Real histories. The caller walks lanes in order if it finds a difference.
    pairs.fold(true, |equal, (&a, &b)| equal & a.is_finite() & (a == b))
}

fn paired_slices<'a>(
    bindings: &[solve::PreParamBinding],
    start: usize,
    count: usize,
    y: &'a [f64],
    p: &'a [f64],
) -> Option<(&'a [f64], &'a [f64])> {
    let binding = bindings.get(start..)?.get(..count)?.first()?;
    let (source, base) = binding_source(binding, y, p);
    Some((
        source.get(base..)?.get(..count)?,
        p.get(binding.dest_p_index..)?.get(..count)?,
    ))
}

fn settled_lane(
    kind: solve::EventIterationValueKind,
    run: usize,
    current: f64,
    pre: f64,
) -> Result<bool, RuntimeSolveError> {
    validate_event_iteration_value(kind, current, run, "current")?;
    validate_event_iteration_value(kind, pre, run, "pre")?;
    Ok(current == pre)
}

pub(super) fn advance(
    model: &solve::SolveModel,
    source_y: &[f64],
    source_p: &[f64],
    params: &mut [f64],
) -> Result<bool, RuntimeSolveError> {
    let mut owners = Vec::with_capacity(model.problem.discrete.event_iteration_plan.runs.len());
    for (index, run) in model
        .problem
        .discrete
        .event_iteration_plan
        .runs
        .iter()
        .enumerate()
    {
        if let Some(range) = history_range(model, run, index, source_y, source_p, params)? {
            owners.push(range);
        }
    }
    owners.sort_by_key(|range| range.destination);
    let mut ranges = Vec::with_capacity(owners.len());
    let mut remaining = params;
    let mut cursor = 0;
    for owner in owners {
        let offset = owner
            .destination
            .checked_sub(cursor)
            .ok_or_else(|| RuntimeSolveError::solve_ir("event-iteration history ranges overlap"))?;
        let (_, tail) = remaining.split_at_mut(offset);
        let (pre, tail) = tail.split_at_mut(owner.current.len());
        remaining = tail;
        cursor = owner.destination + owner.current.len();
        ranges.push(EventIterationRange {
            current: owner.current,
            pre,
            value_kind: owner.value_kind,
            fixed_point: owner.fixed_point,
        });
    }
    // history_range validated every current and pre value of every run, with
    // equal extents, before any write; validating again would only repeat it.
    Ok(copy_validated_event_iteration_ranges(&mut ranges))
}

fn history_range<'a>(
    model: &solve::SolveModel,
    run: &solve::EventIterationRun,
    index: usize,
    source_y: &'a [f64],
    source_p: &'a [f64],
    params: &[f64],
) -> Result<Option<HistoryRange<'a>>, RuntimeSolveError> {
    let storage = &model.problem.solve_layout.variable_storage_runs[run.variable];
    let fixed_point = event_iteration_run_iterates(model, run)?;
    if storage.scalar_count == 0 {
        return Ok(None);
    }
    let binding = model
        .problem
        .solve_layout
        .pre_param_bindings
        .get(run.pre_binding_start)
        .ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "event-iteration run {index} binding range is out of bounds"
            ))
        })?;
    let (source, base) = binding_source(binding, source_y, source_p);
    let current = checked_range(source, base, storage.scalar_count, index, "current")?;
    let pre = checked_range(
        params,
        binding.dest_p_index,
        storage.scalar_count,
        index,
        "pre",
    )?;
    let value_kind = storage
        .event_iteration_kind()
        .expect("validated event plan references a typed discrete variable");
    for (&current, &pre) in current.iter().zip(pre) {
        validate_event_iteration_value(value_kind, current, index, "current")?;
        validate_event_iteration_value(value_kind, pre, index, "pre")?;
    }
    Ok(Some(HistoryRange {
        current,
        destination: binding.dest_p_index,
        value_kind,
        fixed_point,
    }))
}

fn binding_source<'a>(
    binding: &solve::PreParamBinding,
    y: &'a [f64],
    p: &'a [f64],
) -> (&'a [f64], usize) {
    match binding.source {
        solve::PreParamSource::Y { index } => (y, index),
        solve::PreParamSource::P { index } => (p, index),
    }
}

fn checked_range<'a>(
    values: &'a [f64],
    start: usize,
    count: usize,
    run: usize,
    kind: &str,
) -> Result<&'a [f64], RuntimeSolveError> {
    start
        .checked_add(count)
        .and_then(|end| values.get(start..end))
        .ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "event-iteration run {run} {kind} range is out of bounds"
            ))
        })
}
