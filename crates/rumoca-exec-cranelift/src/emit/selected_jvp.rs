//! Evaluate all outputs of one retained JVP program in one invocation.

use super::*;
use rumoca_eval_solve::JacobianEvalInputs;

impl CompiledJacobianRows {
    pub(crate) fn independent_program_output_count(&self, program: usize) -> Option<usize> {
        self.rows.get(program).map(|row| row.plan.output_count())
    }

    fn program_row(&self, program: usize) -> Result<&CompiledJacobianRow, CompileError> {
        self.rows.get(program).ok_or_else(|| {
            CompileError::Input(format!(
                "Jacobian program {program} is outside compiled rows"
            ))
        })
    }

    fn checked_output_row(
        &self,
        (program, offset): (usize, usize),
    ) -> Result<&CompiledJacobianRow, CompileError> {
        let row = self.program_row(program)?;
        let count = row.plan.output_count();
        if offset >= count {
            return Err(CompileError::Input(format!(
                "Jacobian program {program} output {offset} is outside {count} outputs"
            )));
        }
        Ok(row)
    }

    #[inline]
    pub(super) fn checked_context<'a>(
        &self,
        inputs: JacobianEvalInputs<'a>,
        _external_tables: &'a [ExternalTableData],
    ) -> Result<JacobianCallContext<'a>, CompileError> {
        validate_input_requirements(
            self.input_requirements,
            inputs.y,
            inputs.p,
            Some(inputs.seed),
        )?;
        Ok(JacobianCallContext {
            y: inputs.y,
            p: inputs.p,
            t: inputs.t,
            v: inputs.seed,
            #[cfg(test)]
            external_tables: _external_tables,
        })
    }

    fn program_workspace(&self) -> Result<std::cell::RefMut<'_, Vec<f64>>, CompileError> {
        self.output_scratch
            .try_borrow_mut()
            .map_err(|_| CompileError::Input("Jacobian output workspace is already in use".into()))
    }

    // One program is its own transaction. Stage its complete local tuple and
    // publish only after the native status and any interpreter checks succeed.
    #[inline]
    fn with_program_outputs<T>(
        &self,
        row: &CompiledJacobianRow,
        context: &JacobianCallContext<'_>,
        external_tables: &[ExternalTableData],
        publish: impl FnOnce(&[f64]) -> T,
    ) -> Result<T, CompileError> {
        self.with_tables(external_tables, || {
            let mut single = [0.0];
            let mut workspace;
            let count = row.plan.output_count();
            let staged: &mut [f64] = if count == 1 {
                &mut single
            } else {
                workspace = self.program_workspace()?;
                resize_native_outputs(&mut workspace, count)?;
                &mut workspace
            };
            self.call_jacobian_row(row, context, staged)?;
            Ok(publish(staged))
        })
    }

    pub(crate) fn call_program_outputs(
        &self,
        program: usize,
        inputs: JacobianEvalInputs<'_>,
        external_tables: &[ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<(), CompileError> {
        let row = self.program_row(program)?;
        let context = self.checked_context(inputs, external_tables)?;
        reserve_native_outputs(out, row.plan.output_count())?;
        self.with_program_outputs(row, &context, external_tables, |staged| {
            out.clear();
            out.extend_from_slice(staged);
        })
    }
}

impl CompiledJacobianRows {
    /// Execute only the listed programs, in list order. Each successful
    /// program commits before the next reads its seed; failures leave earlier
    /// commits standing and stop the sequence. Validate every index before
    /// execution, then check inputs and borrow scratch once for the sweep.
    pub(crate) fn call_selected_programs_committing<E: From<CompileError>>(
        &self,
        programs: &[usize],
        inputs: (&[f64], &[f64], f64),
        seed: &mut [f64],
        external_tables: &[ExternalTableData],
        commit: &mut crate::ProgramCommit<'_, E>,
    ) -> Result<(), E> {
        if let Some(program) = programs.iter().find(|&&program| program >= self.rows.len()) {
            return Err(CompileError::Input(format!(
                "Jacobian program {program} is outside compiled rows"
            ))
            .into());
        }
        let rows = programs
            .iter()
            .filter_map(|&program| self.rows.get(program).map(|row| (program, row)));
        self.call_rows_committing(rows, inputs, seed, external_tables, commit)
    }

    fn call_rows_committing<'r, E: From<CompileError>>(
        &self,
        rows: impl Iterator<Item = (usize, &'r CompiledJacobianRow)>,
        inputs: (&[f64], &[f64], f64),
        seed: &mut [f64],
        external_tables: &[ExternalTableData],
        commit: &mut crate::ProgramCommit<'_, E>,
    ) -> Result<(), E> {
        let (y, p, t) = inputs;
        validate_input_requirements(self.input_requirements, y, p, Some(seed))?;
        self.with_tables(external_tables, || {
            let mut staged = self.program_workspace()?;
            for (program, row) in rows {
                resize_native_outputs(&mut staged, row.plan.output_count())?;
                self.call_jacobian_row(
                    row,
                    &JacobianCallContext {
                        y,
                        p,
                        t,
                        v: seed,
                        #[cfg(test)]
                        external_tables,
                    },
                    &mut staged,
                )?;
                commit(program, &staged, seed)?;
            }
            Ok(())
        })
    }

    pub(crate) fn call_program_output(
        &self,
        coordinate: (usize, usize),
        y: &[f64],
        p: &[f64],
        t: f64,
        seed: &[f64],
        external_tables: &[ExternalTableData],
    ) -> Result<f64, CompileError> {
        let row = self.checked_output_row(coordinate)?;
        let context =
            self.checked_context(JacobianEvalInputs { y, p, t, seed }, external_tables)?;
        self.with_program_outputs(row, &context, external_tables, |values| {
            values[coordinate.1]
        })
    }

    /// Output `offset` of each program at `coordinates`, in order, into
    /// `out`: the values [`Self::call_program_output`] returns one call at a
    /// time, with the inputs checked and the external tables installed once
    /// for the whole set.
    pub(crate) fn call_program_outputs_at(
        &self,
        coordinates: &[(usize, usize)],
        inputs: JacobianEvalInputs<'_>,
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        validate_output_len(out, coordinates.len())?;
        if let &[coordinate] = coordinates {
            out[0] = self.call_program_output(
                coordinate,
                inputs.y,
                inputs.p,
                inputs.t,
                inputs.seed,
                external_tables,
            )?;
            return Ok(());
        }
        for &coordinate in coordinates {
            self.checked_output_row(coordinate)?;
        }
        let context = self.checked_context(inputs, external_tables)?;
        self.with_tables(external_tables, || {
            let mut output = self.program_workspace()?;
            let mut staged = self.transaction_scratch.try_borrow_mut().map_err(|_| {
                CompileError::Input("Jacobian transaction workspace is already in use".into())
            })?;
            resize_native_outputs(&mut staged, coordinates.len())?;
            for (&(program, offset), value) in coordinates.iter().zip(staged.iter_mut()) {
                let row = &self.rows[program];
                resize_native_outputs(&mut output, row.plan.output_count())?;
                self.call_jacobian_row(row, &context, &mut output)?;
                *value = output[offset];
            }
            out[..coordinates.len()].copy_from_slice(&staged);
            Ok(())
        })
    }
}
