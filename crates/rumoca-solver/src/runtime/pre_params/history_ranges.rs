//! Borrow the contiguous history ranges proved by event-iteration construction.

#[cfg(test)]
mod tests;

use super::*;
use crate::runtime::event_history::{EventIterationRange, copy_validated_event_iteration_ranges};

struct HistorySpan {
    source: solve::PreParamSource,
    destination: usize,
    count: usize,
    value_kind: solve::EventIterationValueKind,
    fixed_point: bool,
}

struct CheckedHistory<'current, 'pre> {
    current: &'current [f64],
    pre: &'pre [f64],
    same_bits: bool,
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
    let (source, base) = binding_source(&binding.source, y, p);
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

/// Advance ordinary history from the parameter buffer of the just-completed
/// pass. The Solve contract proves all current lanes are P-backed and disjoint
/// from every history destination and from the initial-event flag.
pub(crate) fn advance_in_place(
    model: &solve::SolveModel,
    y: &[f64],
    params: &mut [f64],
) -> Result<bool, RuntimeSolveError> {
    let runs = &model.problem.discrete.event_iteration_plan.runs;
    let mut copies = Vec::with_capacity(runs.len());
    let mut changed = false;
    for (index, run) in runs.iter().enumerate() {
        let Some(span) = history_span(model, run, index)? else {
            continue;
        };
        let values = span.checked_slices(y, params, params, index)?;
        if span.fixed_point && !values.same_bits {
            changed = changed || values.current != values.pre;
            copies.push(span);
        }
    }
    for span in copies {
        let count = span.count;
        let destination = span.destination;
        match span.source {
            solve::PreParamSource::P { index } => {
                params.copy_within(index..index + count, destination);
            }
            solve::PreParamSource::Y { index } => {
                params[destination..destination + count].copy_from_slice(&y[index..index + count]);
            }
        }
    }
    Ok(changed)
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
        if let Some(span) = history_span(model, run, index)? {
            let values = span.checked_slices(source_y, source_p, params, index)?;
            owners.push((span, values.current));
        }
    }
    owners.sort_by_key(|(span, _)| span.destination);
    let mut ranges = Vec::with_capacity(owners.len());
    let mut remaining = params;
    let mut cursor = 0;
    for (span, current) in owners {
        let offset = span
            .destination
            .checked_sub(cursor)
            .ok_or_else(|| RuntimeSolveError::solve_ir("event-iteration history ranges overlap"))?;
        let (_, tail) = remaining.split_at_mut(offset);
        let (pre, tail) = tail.split_at_mut(span.count);
        remaining = tail;
        cursor = span.destination + span.count;
        ranges.push(EventIterationRange {
            current,
            pre,
            value_kind: span.value_kind,
            fixed_point: span.fixed_point,
        });
    }
    // checked_slices validated every current and pre value of every run, with
    // equal extents, before any write; validating again would only repeat it.
    Ok(copy_validated_event_iteration_ranges(&mut ranges))
}

fn history_span(
    model: &solve::SolveModel,
    run: &solve::EventIterationRun,
    index: usize,
) -> Result<Option<HistorySpan>, RuntimeSolveError> {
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
    let value_kind = storage
        .event_iteration_kind()
        .expect("validated event plan references a typed discrete variable");
    Ok(Some(HistorySpan {
        source: binding.source.clone(),
        destination: binding.dest_p_index,
        count: storage.scalar_count,
        value_kind,
        fixed_point,
    }))
}

impl HistorySpan {
    fn checked_slices<'a, 'b>(
        &self,
        y: &'a [f64],
        p: &'a [f64],
        params: &'b [f64],
        index: usize,
    ) -> Result<CheckedHistory<'a, 'b>, RuntimeSolveError> {
        let (source, base) = binding_source(&self.source, y, p);
        let current = checked_range(source, base, self.count, index, "current")?;
        let pre = checked_range(params, self.destination, self.count, index, "pre")?;
        if self.value_kind == solve::EventIterationValueKind::Real
            && self.count >= 16
            && let Some(same_bits) = finite_history_bits_equal(current, pre)
        {
            return Ok(CheckedHistory {
                current,
                pre,
                same_bits,
            });
        }
        for (&current, &pre) in current.iter().zip(pre) {
            validate_event_iteration_value(self.value_kind, current, index, "current")?;
            validate_event_iteration_value(self.value_kind, pre, index, "pre")?;
        }
        Ok(CheckedHistory {
            current,
            pre,
            same_bits: false,
        })
    }
}

/// A valid, bit-equal range already holds the required history. Comparing
/// bits preserves the transfer of a changed sign of zero without reporting
/// a numerical change. Invalid input returns to the ordered diagnostic walk.
fn finite_history_bits_equal(current: &[f64], pre: &[f64]) -> Option<bool> {
    let (valid, different) =
        current
            .iter()
            .zip(pre)
            .fold((true, 0), |(valid, different), (&a, &b)| {
                (
                    valid & a.is_finite() & b.is_finite(),
                    different | (a.to_bits() ^ b.to_bits()),
                )
            });
    valid.then_some(different == 0)
}

fn binding_source<'a>(
    source: &solve::PreParamSource,
    y: &'a [f64],
    p: &'a [f64],
) -> (&'a [f64], usize) {
    match *source {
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
