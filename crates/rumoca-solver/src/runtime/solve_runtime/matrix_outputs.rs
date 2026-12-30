//! A captured array is evaluated at the accepted event. An initialization
//! writer has a Boolean receiver, so the completed MAT buffer must be
//! available before initialization equations can read that receiver.

use super::*;
use rumoca_mat::{MatBuffer, MatVersion};
use solve::SolveMatrixWrite;
use std::sync::Arc;

impl ScalarExecutionView<'_> {
    pub(super) fn evaluate_matrix(
        &self,
        row: usize,
        output: &solve::SolveMatrixOutput,
        point: RowEvalPoint<'_>,
        time: f64,
    ) -> Result<crate::SimMatrixOutput, RuntimeSolveError> {
        let program = output.program();
        let mut values = zero_runtime_values(program.output_count(), "event matrix output")?;
        match &self.scalar.expressions {
            PreparedExpressions::Compiled(code) => code.messages.matrix(row)?.call(
                point.y,
                point.p,
                point.t,
                self.model.external_tables.as_slice(),
                &mut values,
            )?,
            PreparedExpressions::Reference => solve_eval::eval_scalar_program_block_with_context(
                program,
                point.y,
                point.p,
                point.t,
                self.row_eval_context(),
                &mut values,
            )?,
        }
        Ok(crate::SimMatrixOutput {
            name: output.name().to_owned(),
            shape: output.shape(),
            time,
            values: values.into(),
            format: match output.write() {
                SolveMatrixWrite::Replace4 | SolveMatrixWrite::Append4 => MatVersion::V4,
                SolveMatrixWrite::Replace6 => MatVersion::V6,
                SolveMatrixWrite::Replace7 => MatVersion::V7,
            },
            encoded: None,
        })
    }
}

impl SolveRuntime {
    /// Called once at exit from Initialization Mode, outside all projection
    /// and event iteration loops. Every operand is a fixed parameter.
    pub(crate) fn publish_initial_matrices(
        &self,
        y: &[f64],
        p: &mut [f64],
        t: f64,
    ) -> Result<(), RuntimeSolveError> {
        let problem = &self.model.problem;
        for (row, action) in problem.events.actions.iter().enumerate() {
            let solve::SolveEventActionKind::Matrix(output) = &action.kind else {
                continue;
            };
            let Some(variable) = action.matrix_receiver() else {
                continue;
            };
            let fault =
                |reason: &str| RuntimeSolveError::solve_ir_with_span(reason, Some(action.span));
            let Some(solve::ScalarSlot::P { index, .. }) =
                problem.solve_layout.variable_scalar_slot(variable, 0)
            else {
                return Err(fault("matrix writer has no Boolean receiver"));
            };
            let mut matrix = self.scalar_execution()?.evaluate_matrix(
                row,
                output,
                RowEvalPoint { y, p, t },
                t,
            )?;
            let receiver = p
                .get_mut(index)
                .ok_or_else(|| fault("matrix receiver exceeds P storage"))?;
            if !matrix.values.iter().all(|value| value.is_finite()) {
                return Err(fault("MAT output requires finite matrix entries"));
            }
            let mut reports = self.event_reports.borrow_mut();
            let outputs = &mut reports.matrices;
            let label = output.label();
            matrix.encoded = Some(
                encode(&matrix, output.write(), outputs.get_mut(label))
                    .map_err(|error| fault(&error.to_string()))?,
            );
            outputs.insert(label.to_owned(), matrix);
            *receiver = f64::from(true);
        }
        Ok(())
    }
}

fn encode(
    matrix: &crate::SimMatrixOutput,
    write: SolveMatrixWrite,
    previous: Option<&mut crate::SimMatrixOutput>,
) -> Result<Arc<MatBuffer>, rumoca_mat::MatEncodeError> {
    let [rows, cols] = matrix.shape.map(|n| n as usize);
    if write == SolveMatrixWrite::Append4 {
        let buffer = previous
            .and_then(|entry| entry.encoded.as_mut())
            .ok_or(rumoca_mat::MatEncodeError::InvalidAppend)?;
        Arc::make_mut(buffer).append_v4(&matrix.name, rows, cols, &matrix.values)?;
        return Ok(Arc::clone(buffer));
    }
    matrix.encode_values().map(Arc::new)
}
