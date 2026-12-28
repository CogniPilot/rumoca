//! Native specialization of single-owner scalar rows.
//!
//! Every row an event pass evaluates more than a handful of times is compiled
//! once through the execution backend and replayed; the reference interpreter
//! stays the fallback and the oracle, never the plan. The cache and the failure
//! set are passed in, so one mechanism serves the discrete rows, the root
//! conditions, the visible-value rows, and the SOLVE-C57 clock-partition
//! intermediates without any of them re-deriving compilation policy.

use super::*;

/// One prepared scalar program block together with the compiled
/// specializations and the refusals already recorded for its rows.
///
/// The discrete rows, the root conditions, the visible-value rows, and the
/// clock-partition intermediates each own a block, a cache, and a failure set;
/// naming the trio keeps one compilation policy serving all of them.
#[derive(Clone, Copy)]
pub(super) struct SpecializedRows<'a> {
    pub(super) block: &'a PreparedScalarProgramBlock,
    pub(super) cache: &'a RefCell<FxHashMap<usize, Vec<CompiledDiscreteSpecialization>>>,
    pub(super) failed: &'a RefCell<BTreeSet<usize>>,
}

impl ScalarExecutionView<'_> {
    pub(super) fn compile_discrete_specialization(&self, program: usize) {
        let Some(backend) = &self.scalar.execution_backend else {
            return;
        };
        if self.scalar.failed_discrete_rows.borrow().contains(&program) {
            return;
        }
        let (program_ops, output_count, guard_expectations) = if let Some(specialization) =
            self.scalar.discrete_rhs.specialized_row_program(program)
        {
            (
                specialization.program,
                specialization.output_count,
                specialization.guard_expectations,
            )
        } else {
            let Some(program_ops) = self
                .scalar
                .discrete_rhs
                .block()
                .programs()
                .get(program)
                .cloned()
            else {
                return;
            };
            let Some(output_count) = self.scalar.discrete_rhs.row_output_count(program) else {
                return;
            };
            (program_ops, output_count, Vec::new().into_boxed_slice())
        };
        let Some(total_outputs) = output_count.checked_add(guard_expectations.len()) else {
            return;
        };
        let Some(span) = self.scalar.discrete_rhs.block().program_span(program) else {
            return;
        };
        let block = match solve::ScalarProgramBlock::with_output_indices(
            vec![program_ops],
            vec![span],
            (0..total_outputs).collect(),
        ) {
            Ok(block) => block,
            Err(error) => {
                trace_native_execution_failure(program, &error.to_string());
                self.scalar
                    .failed_discrete_rows
                    .borrow_mut()
                    .insert(program);
                return;
            }
        };
        let expression = match backend.compile_expression(&block) {
            Ok(expression) => expression,
            Err(error) => {
                trace_native_execution_failure(program, &error.to_string());
                self.scalar
                    .failed_discrete_rows
                    .borrow_mut()
                    .insert(program);
                return;
            }
        };
        tracing::debug!(
            target: "rumoca_solver::native_execution",
            program,
            ops = block.programs()[0].len(),
            outputs = output_count,
            guards = guard_expectations.len(),
            "compiled discrete specialization"
        );
        self.scalar
            .compiled_discrete_rows
            .borrow_mut()
            .entry(program)
            .or_default()
            .push(CompiledDiscreteSpecialization {
                source_span: span,
                expression,
                output_count,
                guard_expectations,
            });
    }

    pub(super) fn eval_single_output_rows_with_native(
        &self,
        rows: SpecializedRows<'_>,
        row_indices: &[usize],
        point: RowEvalPoint<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let SpecializedRows {
            block,
            cache,
            failed,
        } = rows;
        for &row in row_indices {
            if self.scalar.lifecycle().is_some() {
                let value = self.eval_lifecycle_row(block, row, point)?;
                copy_compiled_program_outputs(&[value], row, &[(row, 0)], out)?;
                continue;
            }
            if self.try_compiled_single_output(cache, row, point, out)? {
                continue;
            }
            // Retained tensor/fold programs can be dramatically more expensive
            // in the reference interpreter than in the native loop backend.
            // Try the complete checked program before paying for a profiling /
            // specialization pass. If that eager form is unsupported, clear
            // only this provisional failure so the interpreter can learn a
            // guarded specialization and compile it below.
            failed.borrow_mut().remove(&row);
            self.compile_cached_row(rows, row);
            if self.try_compiled_single_output(cache, row, point, out)? {
                continue;
            }
            let value = block.eval_row_unchecked_with_context(
                row,
                point.y,
                point.p,
                point.t,
                self.row_eval_context(),
            )?;
            let out_len = out.len();
            let slot = out.get_mut(row).ok_or_else(|| {
                RuntimeSolveError::solve_ir(format!(
                    "selected expression row {row} is outside output length {out_len}"
                ))
            })?;
            *slot = value;
            self.compile_cached_row(rows, row);
        }
        Ok(())
    }

    /// The outputs `selection` names, with the event observations a root or
    /// action condition reads, into `out`.
    pub(super) fn eval_program_selection_with_native(
        &self,
        rows: SpecializedRows<'_>,
        selection: &ProgramSelection,
        point: RowEvalPoint<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let observations = (std::ptr::eq(rows.block, &self.scalar.root_condition_rows)
            || std::ptr::eq(rows.block, &self.scalar.event_action_conditions))
        .then(|| self.event_observations());
        let context = RowEvalContext {
            event_observations: observations.as_ref(),
            ..self.row_eval_context()
        };
        self.eval_program_selection(rows, selection, point, out, context)
    }

    /// Both event passes and warning observations select a subsequence
    /// of action rows in order. A complete call is valid only if no row
    /// has been omitted and the invocation needs no individual receipts.
    pub(super) fn eval_action_selection(
        &self,
        selected: &ActionSelection,
        point: RowEvalPoint<'_>,
        out: &mut [f64],
        context: RowEvalContext<'_>,
    ) -> Result<(), RuntimeSolveError> {
        if selected.complete
            && selected.rows.len() == out.len()
            && let Some(result) = self.eval_complete_action_conditions(point, out)
        {
            return result;
        }
        self.eval_program_selection(
            SpecializedRows {
                block: &self.scalar.event_action_conditions,
                cache: &self.scalar.compiled_event_action_rows,
                failed: &self.scalar.failed_event_action_rows,
            },
            &selected.programs,
            point,
            out,
            context,
        )
    }

    /// The outputs `selection` names, program by program, into `out`.
    pub(super) fn eval_program_selection(
        &self,
        rows: SpecializedRows<'_>,
        selection: &ProgramSelection,
        point: RowEvalPoint<'_>,
        out: &mut [f64],
        context: RowEvalContext<'_>,
    ) -> Result<(), RuntimeSolveError> {
        let receipts = &self.scalar.parameter_assertion_receipts;
        let actions = std::ptr::eq(rows.block, &self.scalar.event_action_conditions);
        let owned_checks = match self.instance_parameter_access {
            InstanceParameterAccess::Observe(checks) if actions => Some(checks),
            _ => None,
        };
        let reuse = actions && !receipts.borrow().is_empty();
        let reuse_roots = std::ptr::eq(rows.block, &self.scalar.root_condition_rows)
            && !receipts.borrow().is_empty();
        let mut values = Vec::new();
        for (program, selected) in &selection.groups {
            if reuse_roots && self.project_checked_root_program(*program, selected, point.p, out)? {
                continue;
            }
            let owned = owned_checks.and_then(|checks| checks.passed(*program));
            if owned == Some(true)
                || (owned.is_none() && reuse && receipts.borrow_mut().reuse(*program, point.p))
            {
                fill_successful_action_outputs(*program, selected, out)?;
                continue;
            }
            self.eval_selected_program(
                rows,
                (*program, selected),
                point,
                out,
                context,
                &mut values,
            )?;
            if let Some(checks) = owned_checks.filter(|_| owned.is_some()) {
                checks.record(*program, selected, out);
            } else if reuse {
                receipts
                    .borrow_mut()
                    .record(*program, point.p, selected, out);
            }
        }
        Ok(())
    }

    pub(super) fn project_checked_root_program(
        &self,
        program: usize,
        selected: &[(usize, usize)],
        parameters: &[f64],
        out: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        if let InstanceParameterAccess::Observe(checks) = self.instance_parameter_access
            && let Some(roots) = checks.root_outputs(program)
        {
            copy_interpreted_program_outputs(roots, program, selected, out)?;
            return Ok(true);
        }
        let mut receipts = self.scalar.parameter_assertion_receipts.borrow_mut();
        let Some(roots) = receipts.root_outputs(program, parameters) else {
            return Ok(false);
        };
        copy_interpreted_program_outputs(roots, program, selected, out)?;
        Ok(true)
    }

    fn eval_selected_program(
        &self,
        rows: SpecializedRows<'_>,
        (program, selected): (usize, &[(usize, usize)]),
        point: RowEvalPoint<'_>,
        out: &mut [f64],
        context: RowEvalContext<'_>,
        values: &mut Vec<f64>,
    ) -> Result<(), RuntimeSolveError> {
        let SpecializedRows {
            block,
            cache,
            failed,
        } = rows;
        if self.eval_lifecycle_program_outputs(block, program, point, values)? {
            return copy_compiled_program_outputs(values, program, selected, out);
        }
        if self.try_compiled_program_outputs(cache, program, selected, point, out)? {
            return Ok(());
        }
        failed.borrow_mut().remove(&program);
        self.compile_cached_row(rows, program);
        if self.try_compiled_program_outputs(cache, program, selected, point, out)? {
            return Ok(());
        }
        block.eval_row_outputs_unchecked_with_context(
            program, point.y, point.p, point.t, context, values,
        )?;
        copy_interpreted_program_outputs(values, program, selected, out)?;
        self.compile_cached_row(rows, program);
        Ok(())
    }

    pub(super) fn try_compiled_program_outputs(
        &self,
        cache: &RefCell<FxHashMap<usize, Vec<CompiledDiscreteSpecialization>>>,
        program: usize,
        selected: &[(usize, usize)],
        point: RowEvalPoint<'_>,
        out: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let mut cache = cache.borrow_mut();
        let Some(compiled_variants) = cache.get_mut(&program) else {
            return Ok(false);
        };
        for variant_index in (0..compiled_variants.len()).rev() {
            let compiled = &compiled_variants[variant_index];
            let total_outputs = compiled
                .output_count
                .checked_add(compiled.guard_expectations.len())
                .ok_or_else(|| RuntimeSolveError::solve_ir("compiled output count overflow"))?;
            let mut scratch = self.scalar.compiled_output_scratch.borrow_mut();
            scratch.resize(total_outputs, 0.0);
            compiled
                .expression
                .call(
                    point.y,
                    point.p,
                    point.t,
                    self.model.external_tables.as_slice(),
                    &mut scratch,
                )
                .map_err(|error| {
                    admitted_compiled_error(
                        "program specialization",
                        &[compiled.source_span],
                        error,
                    )
                })?;
            let valid = scratch[compiled.output_count..]
                .iter()
                .zip(&compiled.guard_expectations)
                .all(|(actual, expected)| (*actual != 0.0) == *expected);
            if !valid {
                continue;
            }
            copy_compiled_program_outputs(&scratch, program, selected, out)?;
            drop(scratch);
            if variant_index + 1 != compiled_variants.len() {
                let compiled = compiled_variants.remove(variant_index);
                compiled_variants.push(compiled);
            }
            return Ok(true);
        }
        Ok(false)
    }

    pub(super) fn try_compiled_single_output(
        &self,
        cache: &RefCell<FxHashMap<usize, Vec<CompiledDiscreteSpecialization>>>,
        row: usize,
        point: RowEvalPoint<'_>,
        out: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let mut cache = cache.borrow_mut();
        let Some(compiled_variants) = cache.get_mut(&row) else {
            return Ok(false);
        };
        for variant_index in (0..compiled_variants.len()).rev() {
            let compiled = &compiled_variants[variant_index];
            let total_outputs = compiled
                .output_count
                .checked_add(compiled.guard_expectations.len())
                .ok_or_else(|| RuntimeSolveError::solve_ir("compiled output count overflow"))?;
            let mut scratch = self.scalar.compiled_output_scratch.borrow_mut();
            scratch.resize(total_outputs, 0.0);
            compiled
                .expression
                .call(
                    point.y,
                    point.p,
                    point.t,
                    self.model.external_tables.as_slice(),
                    &mut scratch,
                )
                .map_err(|error| {
                    admitted_compiled_error(
                        "single-output specialization",
                        &[compiled.source_span],
                        error,
                    )
                })?;
            let valid = scratch[compiled.output_count..]
                .iter()
                .zip(&compiled.guard_expectations)
                .all(|(actual, expected)| (*actual != 0.0) == *expected);
            if !valid {
                continue;
            }
            let out_len = out.len();
            let slot = out.get_mut(row).ok_or_else(|| {
                RuntimeSolveError::solve_ir(format!(
                    "selected expression row {row} is outside output length {out_len}"
                ))
            })?;
            *slot = scratch[0];
            drop(scratch);
            if variant_index + 1 != compiled_variants.len() {
                let compiled = compiled_variants.remove(variant_index);
                compiled_variants.push(compiled);
            }
            return Ok(true);
        }
        Ok(false)
    }

    pub(super) fn compile_cached_row(&self, rows: SpecializedRows<'_>, row: usize) {
        let SpecializedRows {
            block: prepared,
            cache,
            failed,
        } = rows;
        let Some(backend) = &self.scalar.execution_backend else {
            return;
        };
        // Only the checked event-action adapter evaluates an observation, so
        // no backend is asked to compile the program, now or on any later
        // evaluation.
        if prepared.program_requires_checked_observation(row) {
            return;
        }
        if failed.borrow().contains(&row) {
            return;
        }
        let Some((program, output_count, guard_expectations)) = cached_row_program(prepared, row)
        else {
            failed.borrow_mut().insert(row);
            return;
        };
        let Some(total_outputs) = output_count.checked_add(guard_expectations.len()) else {
            failed.borrow_mut().insert(row);
            return;
        };
        let Some(span) = prepared.block().program_span(row) else {
            failed.borrow_mut().insert(row);
            return;
        };
        let block = match solve::ScalarProgramBlock::with_output_indices(
            vec![program],
            vec![span],
            (0..total_outputs).collect(),
        ) {
            Ok(block) => block,
            Err(error) => {
                trace_native_execution_failure(row, &error.to_string());
                failed.borrow_mut().insert(row);
                return;
            }
        };
        let expression = match backend.compile_expression(&block) {
            Ok(expression) => expression,
            Err(error) => {
                trace_native_execution_failure(row, &error.to_string());
                failed.borrow_mut().insert(row);
                return;
            }
        };
        cache
            .borrow_mut()
            .entry(row)
            .or_default()
            .push(CompiledDiscreteSpecialization {
                source_span: span,
                expression,
                output_count,
                guard_expectations,
            });
    }
}

fn copy_interpreted_program_outputs(
    values: &[f64],
    program: usize,
    selected: &[(usize, usize)],
    out: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    for &(output, offset) in selected {
        let value = values.get(offset).copied().ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "selected expression output {output} offset {offset} is outside program {program}"
            ))
        })?;
        let out_len = out.len();
        let slot = out.get_mut(output).ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "selected expression output {output} is outside output length {out_len}"
            ))
        })?;
        *slot = value;
    }
    Ok(())
}

pub(super) fn copy_compiled_program_outputs(
    values: &[f64],
    program: usize,
    selected: &[(usize, usize)],
    out: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    for &(output, offset) in selected {
        let value = values.get(offset).copied().ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "compiled expression output {offset} is outside program {program}"
            ))
        })?;
        let out_len = out.len();
        let slot = out.get_mut(output).ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "selected expression output {output} is outside output length {out_len}"
            ))
        })?;
        *slot = value;
    }
    Ok(())
}

fn fill_successful_action_outputs(
    program: usize,
    selected: &[(usize, usize)],
    out: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    for (row, _) in selected {
        *out.get_mut(*row).ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "action program {program} cannot write output {row}"
            ))
        })? = 0.0;
    }
    Ok(())
}

/// One program and its selected `(output, offset)` pairs.
pub(super) type ProgramGroup = (usize, Box<[(usize, usize)]>);

/// Selected outputs of a scalar program block grouped by owning program, in
/// ascending program order, each with its offset in the program's outputs:
/// formed once for a fixed selection such as a root plan's.
#[derive(Clone, Debug, Default)]
pub(super) struct ProgramSelection {
    pub(super) groups: Box<[ProgramGroup]>,
}

/// Keep only the order and offsets. Every observation runs the conditions
/// again with its own point, clock activations and assertion receipts.
#[derive(Clone, Default)]
pub(super) struct ActionSelection {
    rows: Vec<usize>,
    programs: ProgramSelection,
    complete: bool,
}

impl ActionSelection {
    pub(super) fn new(
        block: &PreparedScalarProgramBlock,
        rows: Vec<usize>,
    ) -> Result<Self, RuntimeSolveError> {
        let programs = ProgramSelection::of(block, &rows)?;
        let complete = rows.iter().copied().eq(0..block.len());
        Ok(Self {
            rows,
            programs,
            complete,
        })
    }

    pub(super) fn rows(&self) -> &[usize] {
        &self.rows
    }
}

#[derive(Clone, Default)]
pub(super) struct ActiveActions {
    pub(super) pending: Vec<usize>,
    last: ActionSelection,
}

impl ActiveActions {
    pub(super) fn select(
        &mut self,
        block: &PreparedScalarProgramBlock,
    ) -> Result<&ActionSelection, RuntimeSolveError> {
        if self.pending != self.last.rows {
            let next = ActionSelection::new(block, std::mem::take(&mut self.pending))?;
            self.pending = std::mem::replace(&mut self.last, next).rows;
        }
        Ok(&self.last)
    }
}

impl ProgramSelection {
    pub(super) fn of(
        block: &PreparedScalarProgramBlock,
        output_indices: &[usize],
    ) -> Result<Self, RuntimeSolveError> {
        let mut programs = BTreeMap::<usize, Vec<(usize, usize)>>::new();
        for &output in output_indices {
            let (program, offset) = block.row_output_position(output).ok_or_else(|| {
                RuntimeSolveError::solve_ir(format!(
                    "selected expression output {output} has no owning program"
                ))
            })?;
            programs.entry(program).or_default().push((output, offset));
        }
        Ok(Self {
            groups: programs
                .into_iter()
                .map(|(program, selected)| (program, selected.into_boxed_slice()))
                .collect(),
        })
    }
}

impl ProgramSelection {
    /// The selection of `groups`, already in ascending program order with
    /// each output's offset in its program.
    pub(super) fn from_groups(groups: Vec<(usize, Vec<(usize, usize)>)>) -> Self {
        debug_assert!(groups.windows(2).all(|pair| pair[0].0 < pair[1].0));
        Self {
            groups: groups
                .into_iter()
                .map(|(program, selected)| (program, selected.into_boxed_slice()))
                .collect(),
        }
    }
}

#[cfg(test)]
impl ProgramSelection {
    /// Every selected output, in program order.
    pub(super) fn outputs(&self) -> Vec<usize> {
        self.groups
            .iter()
            .flat_map(|(_, selected)| selected.iter().map(|&(output, _)| output))
            .collect()
    }
}
