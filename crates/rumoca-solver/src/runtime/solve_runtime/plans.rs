use rumoca_ir_solve as solve;
use rustc_hash::{FxHashMap, FxHasher};
use std::hash::Hasher;
use std::io::{self, Write};
use std::ops::Range;

use super::RowEvalPoint;
use crate::RuntimeSolveError;
use rumoca_eval_solve::EvalSolveError;

#[derive(Clone, Copy)]
pub(super) enum DirectVisibleSource {
    Time,
    SolverY {
        index: usize,
        span: Option<rumoca_core::Span>,
    },
    Param {
        index: usize,
        span: Option<rumoca_core::Span>,
    },
}

#[derive(Clone, Copy)]
pub(super) enum VisibleValuePlanEntry {
    Direct(DirectVisibleSource),
    /// Holds the value of expression row `source_row`: its own row, or the
    /// first row that runs the same program.
    Expression {
        source_row: usize,
    },
}

#[derive(Clone)]
pub(super) struct VisibleExpressionGroup {
    pub(super) row_index: usize,
    pub(super) output_indices: Vec<usize>,
}

#[derive(Clone)]
pub(super) struct VisibleValuePlan {
    pub(super) entries: Vec<VisibleValuePlanEntry>,
    direct_runs: Vec<Range<usize>>,
    pub(super) expression_rows: Vec<usize>,
    pub(super) expression_groups: Vec<VisibleExpressionGroup>,
}

#[derive(Clone, Copy)]
pub(super) struct DirectTimeRoot {
    param_index: usize,
    sign: solve::TimeRootSign,
    span: Option<rumoca_core::Span>,
}

#[derive(Clone, Copy)]
pub(super) enum RootConditionPlanEntry {
    DirectTime(DirectTimeRoot),
    ContinuousStatic,
    Dynamic,
}

#[derive(Clone)]
pub(super) struct RootConditionPlan {
    pub(super) entries: Vec<RootConditionPlanEntry>,
    pub(super) search_rows: Vec<usize>,
    /// The evaluated (static and searched) and the searched root outputs,
    /// grouped by owning program with the plan.
    pub(super) evaluated: super::native_specialization::ProgramSelection,
    pub(super) search: super::native_specialization::ProgramSelection,
}

pub(super) fn visible_value_plan(
    rows: &solve::ScalarProgramBlock,
    visible_count: usize,
) -> Option<VisibleValuePlan> {
    if rows.row_count() != visible_count
        || rows.output_count() != visible_count
        || !rows.uses_local_contiguous_output_indices()
    {
        return None;
    }
    let mut entries = Vec::with_capacity(rows.row_count());
    let mut expression_rows = Vec::new();
    let mut expression_groups = Vec::new();
    let mut expression_groups_by_fingerprint = FxHashMap::<u64, Vec<usize>>::default();
    for (row_idx, row) in rows.programs().iter().enumerate() {
        let output_count = solve::ScalarProgramBlock::program_output_count(row);
        if output_count != 1 {
            return None;
        }
        if let Some(source) = direct_visible_source(row, rows.program_span(row_idx)) {
            entries.push(VisibleValuePlanEntry::Direct(source));
            continue;
        }
        let fingerprint = visible_program_fingerprint(row)?;
        let source_row = match visible_expression_group_index(
            rows,
            &expression_groups,
            expression_groups_by_fingerprint
                .get(&fingerprint)
                .map_or(&[], Vec::as_slice),
            row,
        ) {
            Some(group_idx) => {
                expression_groups[group_idx].output_indices.push(row_idx);
                expression_groups[group_idx].row_index
            }
            None => {
                expression_rows.push(row_idx);
                let group_index = expression_groups.len();
                expression_groups.push(VisibleExpressionGroup {
                    row_index: row_idx,
                    output_indices: vec![row_idx],
                });
                expression_groups_by_fingerprint
                    .entry(fingerprint)
                    .or_default()
                    .push(group_index);
                row_idx
            }
        };
        entries.push(VisibleValuePlanEntry::Expression { source_row });
    }
    Some(VisibleValuePlan {
        direct_runs: direct_runs(&entries),
        entries,
        expression_rows,
        expression_groups,
    })
}

/// Consecutive output slots can share a copy only when their inputs advance
/// by one in the same storage. Retain the scalar entries for selected reads
/// and for the exact source location of any missing input.
fn direct_runs(entries: &[VisibleValuePlanEntry]) -> Vec<Range<usize>> {
    use DirectVisibleSource::{Param, SolverY};
    use VisibleValuePlanEntry::Direct;
    // With a scalar read between runs, the slice setup cost breaks even
    // around six doubles. Keep shorter bursts on the scalar path.
    const MIN_COPY_VALUES: usize = 8;
    if entries.len() < MIN_COPY_VALUES {
        return Vec::new();
    }
    let adjacent = |left: &VisibleValuePlanEntry, right: &VisibleValuePlanEntry| match (left, right)
    {
        (Direct(SolverY { index: a, .. }), Direct(SolverY { index: b, .. }))
        | (Direct(Param { index: a, .. }), Direct(Param { index: b, .. })) => {
            a.checked_add(1) == Some(*b)
        }
        _ => false,
    };
    let mut runs = Vec::new();
    let mut first = 0;
    for chunk in entries.chunk_by(adjacent) {
        let end = first + chunk.len();
        if chunk.len() >= MIN_COPY_VALUES {
            runs.push(first..end);
        }
        first = end;
    }
    runs
}

impl VisibleValuePlan {
    #[inline]
    fn write_scalar_reads(
        &self,
        range: Range<usize>,
        point: RowEvalPoint<'_>,
        values: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let entries = &self.entries[range.clone()];
        for (slot, entry) in values[range].iter_mut().zip(entries.iter().copied()) {
            if let VisibleValuePlanEntry::Direct(source) = entry {
                *slot = direct_visible_value(source, point.y, point.p, point.t)?;
            }
        }
        Ok(())
    }

    #[inline]
    pub(super) fn write_direct_values(
        &self,
        point: RowEvalPoint<'_>,
        values: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        use DirectVisibleSource::{Param, SolverY};
        use VisibleValuePlanEntry::Direct;
        let mut first = 0;
        for run in &self.direct_runs {
            let tail = match self.entries[run.start] {
                Direct(SolverY { index, .. }) => point.y.get(index..),
                Direct(Param { index, .. }) => point.p.get(index..),
                Direct(DirectVisibleSource::Time) | VisibleValuePlanEntry::Expression { .. } => {
                    None
                }
            };
            // On short input the scalar path reports the first missing slot,
            // including any earlier scalar read before this run.
            let Some(input) = tail.and_then(|s| s.get(..run.len())) else {
                break;
            };
            if first != run.start {
                self.write_scalar_reads(first..run.start, point, values)?;
            }
            values[run.clone()].copy_from_slice(input);
            first = run.end;
        }
        self.write_scalar_reads(first..self.entries.len(), point, values)
    }
}

pub(super) fn root_condition_plan(model: &solve::SolveModel) -> Option<RootConditionPlan> {
    let roots = &model.problem.events.root_conditions;
    if !roots.uses_local_contiguous_output_indices() {
        return None;
    }
    let search = solve::RootSearchPlan::derive(&model.problem);
    let mut entries = Vec::with_capacity(search.len());
    let mut search_rows = Vec::new();
    let mut evaluated = Vec::new();
    let mut search_groups = Vec::new();
    let mut output = 0;
    for (program, row) in roots.programs().iter().enumerate() {
        let span = roots.program_span(program);
        let first = output;
        output += solve::ScalarProgramBlock::program_output_count(row);
        let mut evaluated_group = Vec::new();
        let mut search_group = Vec::new();
        for index in first..output {
            let role = *search.roles().get(index)?;
            entries.push(match role {
                solve::RootSearchRole::AnnouncedTime { param_index, sign } => {
                    RootConditionPlanEntry::DirectTime(DirectTimeRoot {
                        param_index,
                        sign,
                        span,
                    })
                }
                solve::RootSearchRole::Static => {
                    evaluated_group.push((index, index - first));
                    RootConditionPlanEntry::ContinuousStatic
                }
                solve::RootSearchRole::Search => {
                    search_rows.push(index);
                    evaluated_group.push((index, index - first));
                    search_group.push((index, index - first));
                    RootConditionPlanEntry::Dynamic
                }
            });
        }
        if !evaluated_group.is_empty() {
            evaluated.push((program, evaluated_group));
        }
        if !search_group.is_empty() {
            search_groups.push((program, search_group));
        }
    }
    if output != search.len() {
        return None;
    }
    tracing::debug!(
        target: "rumoca_solver::root_plan",
        interval_fixed_input_search = solve::RootSearchPlan::derive_with_interval_fixed_inputs(
            &model.problem
        )
        .searched()
        .count(),
        roots = entries.len(),
        evaluated = evaluated.iter().map(|(_, group)| group.len()).sum::<usize>(),
        search = search_rows.len(),
        scheduled = model.problem.events.scheduled_root_conditions.len(),
        "root condition execution plan"
    );
    Some(RootConditionPlan {
        entries,
        search_rows,
        evaluated: super::native_specialization::ProgramSelection::from_groups(evaluated),
        search: super::native_specialization::ProgramSelection::from_groups(search_groups),
    })
}

fn visible_expression_group_index(
    rows: &solve::ScalarProgramBlock,
    groups: &[VisibleExpressionGroup],
    candidates: &[usize],
    row: &[solve::LinearOp],
) -> Option<usize> {
    candidates
        .iter()
        .copied()
        .find(|&group| rows.programs()[groups[group].row_index].as_slice() == row)
}

/// Hash a checked program without allocating a second encoded buffer.
///
/// The fingerprint is only a lookup accelerator: a bucket hit is always
/// confirmed by exact `LinearOp` slice equality above, so neither a collision
/// nor a future wire-format change can become semantic identity.
fn visible_program_fingerprint(row: &[solve::LinearOp]) -> Option<u64> {
    let mut hasher = FxHasher::default();
    serde_json::to_writer(HasherWriter(&mut hasher), row).ok()?;
    Some(hasher.finish())
}

struct HasherWriter<'a>(&'a mut FxHasher);

impl Write for HasherWriter<'_> {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0.write(bytes);
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

fn direct_visible_source(
    row: &[solve::LinearOp],
    span: Option<rumoca_core::Span>,
) -> Option<DirectVisibleSource> {
    match row {
        [
            solve::LinearOp::LoadTime { dst },
            solve::LinearOp::StoreOutput { src },
        ] if dst == src => Some(DirectVisibleSource::Time),
        [
            solve::LinearOp::LoadY { dst, index },
            solve::LinearOp::StoreOutput { src },
        ] if dst == src => Some(DirectVisibleSource::SolverY {
            index: *index,
            span,
        }),
        [
            solve::LinearOp::LoadP { dst, index },
            solve::LinearOp::StoreOutput { src },
        ] if dst == src => Some(DirectVisibleSource::Param {
            index: *index,
            span,
        }),
        _ => None,
    }
}

pub(super) fn direct_visible_value(
    source: DirectVisibleSource,
    y: &[f64],
    params: &[f64],
    t: f64,
) -> Result<f64, RuntimeSolveError> {
    match source {
        DirectVisibleSource::Time => Ok(t),
        DirectVisibleSource::SolverY { index, span } => y
            .get(index)
            .copied()
            .ok_or_else(|| missing_direct_visible_input("y", index, span)),
        DirectVisibleSource::Param { index, span } => params
            .get(index)
            .copied()
            .ok_or_else(|| missing_direct_visible_input("p", index, span)),
    }
}

fn missing_direct_visible_input(
    input: &'static str,
    index: usize,
    span: Option<rumoca_core::Span>,
) -> RuntimeSolveError {
    RuntimeSolveError::solve_ir_with_span(format!("missing {input}[{index}]"), span)
}

pub(super) fn direct_time_root_value(
    root: DirectTimeRoot,
    params: &[f64],
    t: f64,
) -> Result<f64, RuntimeSolveError> {
    let event_time = direct_time_root_time(root, params)?;
    Ok(match root.sign {
        solve::TimeRootSign::ParamMinusTime => crate::fixed_step::duration(t, event_time),
        solve::TimeRootSign::TimeMinusParam => crate::fixed_step::duration(event_time, t),
    })
}

pub(super) fn direct_time_root_search_default(
    root: DirectTimeRoot,
    params: &[f64],
    t: f64,
) -> Result<f64, RuntimeSolveError> {
    let value = direct_time_root_value(root, params, t)?;
    Ok(if value.is_finite() { 1.0 } else { value })
}

pub(super) fn direct_time_root_time(
    root: DirectTimeRoot,
    params: &[f64],
) -> Result<f64, RuntimeSolveError> {
    params
        .get(root.param_index)
        .copied()
        .ok_or_else(|| missing_direct_visible_input("p", root.param_index, root.span))
}

pub(super) fn copy_grouped_expression_values(
    plan: &VisibleValuePlan,
    values: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    for group in &plan.expression_groups {
        let value = values
            .get(group.row_index)
            .copied()
            .ok_or_else(|| visible_plan_output_index_error(group.row_index, values.len()))?;
        for &output_index in &group.output_indices {
            let len = values.len();
            let slot = values
                .get_mut(output_index)
                .ok_or_else(|| visible_plan_output_index_error(output_index, len))?;
            *slot = value;
        }
    }
    Ok(())
}

pub(super) fn visible_plan_output_index_error(index: usize, len: usize) -> RuntimeSolveError {
    RuntimeSolveError::solve_ir(format!(
        "visible value plan output index {index} out of bounds for {len} values"
    ))
}

/// Total root-condition count: the model's own conditions plus the roots the
/// delay runtime schedules.
pub(super) fn total_root_condition_count(
    model: &solve::SolveModel,
    delay_event_roots: usize,
) -> Result<usize, EvalSolveError> {
    model
        .problem
        .events
        .root_conditions
        .len()
        .checked_add(delay_event_roots)
        .ok_or_else(|| EvalSolveError::ShapeContract {
            message: "combined model and delay root count exceeds host index range".to_string(),
            span: None,
        })
}
