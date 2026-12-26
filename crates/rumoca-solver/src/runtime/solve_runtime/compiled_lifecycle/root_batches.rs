//! Prepared root selections. Retained observation programs remain ordered
//! boundaries between batches of independent numeric programs.

use super::*;
use native_specialization::{ProgramGroup, ProgramSelection, copy_compiled_program_outputs};

#[derive(Clone)]
pub(super) struct RootSelections {
    pub(super) evaluated: Option<RootSelection>,
    pub(super) search: Option<RootSelection>,
}

#[derive(Clone)]
pub(super) struct RootSelection {
    runs: Box<[RootRun]>,
}

#[derive(Clone)]
enum RootRun {
    Single(ProgramGroup),
    Batch(NumericBatch),
}

#[derive(Clone)]
pub(super) struct NumericBatch {
    expression: Rc<dyn CompiledSolveExpression>,
    unchanged: Option<unchanged::Unchanged>,
    placements: Box<[(usize, usize)]>,
    spans: Box<[rumoca_core::Span]>,
    scratch: RefCell<Vec<f64>>,
}

impl RootSelection {
    pub(super) fn prepare(
        selection: &ProgramSelection,
        roots: &CompiledPrograms,
        source: &solve::ScalarProgramBlock,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Option<Self>, EvalSolveError> {
        let mut runs = Vec::new();
        let mut has_batch = false;
        let is_numeric = |program: usize| {
            matches!(
                roots.programs[program].expression,
                ProgramExecution::Numeric(_)
            )
        };
        for run in selection
            .groups
            .chunk_by(|(a, _), (b, _)| is_numeric(*a) && is_numeric(*b))
        {
            if run.len() > 1
                && let Some(batch) = NumericBatch::prepare(run, source, roots, backend)?
            {
                runs.push(RootRun::Batch(batch));
                has_batch = true;
            } else {
                runs.extend(run.iter().cloned().map(RootRun::Single));
            }
        }
        Ok(has_batch.then(|| Self {
            runs: runs.into_boxed_slice(),
        }))
    }

    pub(super) fn call(
        &self,
        view: &ScalarExecutionView<'_>,
        roots: &CompiledPrograms,
        point: RowEvalPoint<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        let tables = view.model.external_tables.as_slice();
        let reuse_roots = !view.scalar.parameter_assertion_receipts.borrow().is_empty();
        let mut values = Vec::new();
        for run in &self.runs {
            match run {
                RootRun::Batch(batch) => {
                    batch.for_each_value(point, tables, |target, value| out[target] = value)?;
                }
                RootRun::Single((program, selected))
                    if reuse_roots
                        && view
                            .project_checked_root_program(*program, selected, point.p, out)? => {}
                RootRun::Single((program, selected)) => {
                    roots.call(*program, point, tables, &mut values)?;
                    copy_compiled_program_outputs(&values, *program, selected, out)?;
                }
            }
        }
        Ok(())
    }
}

impl NumericBatch {
    pub(super) fn prepare(
        groups: &[ProgramGroup],
        source: &solve::ScalarProgramBlock,
        compiled: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Option<Self>, EvalSolveError> {
        let mut programs = Vec::new();
        let mut spans = Vec::new();
        let mut placements = Vec::new();
        let mut output_count = 0;
        for (program, selected) in groups {
            let ops = &source.programs()[*program];
            spans.push(
                source
                    .program_span(*program)
                    .expect("checked lifecycle program span"),
            );
            placements.extend(
                selected
                    .iter()
                    .map(|&(target, local)| (target, output_count + local)),
            );
            output_count += solve::ScalarProgramBlock::program_output_count(ops);
            programs.push(*program);
        }
        let bound = compiled
            .whole
            .as_deref()
            .map(|code| code.bind_programs(source, &programs))
            .transpose()
            .map_err(|message| EvalSolveError::CompiledExecution {
                message: format!("compiled lifecycle batch could not bind its source: {message}"),
                span: spans.first().copied(),
            })?
            .flatten();
        let (expression, unchanged) = match bound {
            Some(code) => {
                let reuse = unchanged::Unchanged::prepare(source, compiled, programs);
                (Some(code), reuse)
            }
            None => (Self::compile(source, &programs, &spans, backend)?, None),
        };
        Ok(expression.map(|expression| Self {
            expression,
            unchanged,
            placements: placements.into_boxed_slice(),
            spans: spans.into_boxed_slice(),
            scratch: RefCell::new(vec![0.0; output_count]),
        }))
    }

    fn compile(
        source: &solve::ScalarProgramBlock,
        indices: &[usize],
        spans: &[rumoca_core::Span],
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, EvalSolveError> {
        let programs = indices
            .iter()
            .map(|&index| source.programs()[index].clone())
            .collect();
        let block = solve::ScalarProgramBlock::with_program_spans(programs, spans.to_vec())
            .map_err(|error| EvalSolveError::InvalidRow {
                message: error.to_string(),
                span: spans.first().copied(),
            })?;
        backend
            .compile_expression_batch(block)
            .map_err(|error| EvalSolveError::CompiledExecution {
                message: format!("compiled lifecycle batch could not be lowered: {error}"),
                span: error.span(),
            })
    }

    pub(super) fn for_each_value(
        &self,
        point: RowEvalPoint<'_>,
        tables: &[rumoca_core::ExternalTableData],
        mut publish: impl FnMut(usize, f64),
    ) -> Result<(), RuntimeSolveError> {
        let mut values = self.scratch.borrow_mut();
        let whole = |out: &mut [f64]| {
            self.expression
                .call(point.y, point.p, point.t, tables, out)
                .map_err(|error| admitted_compiled_error("lifecycle program", &self.spans, error))
        };
        match &self.unchanged {
            Some(reuse) => reuse.evaluate(point, tables, &mut values, whole)?,
            None => whole(&mut values)?,
        }
        for &(target, local) in &self.placements {
            publish(target, values[local]);
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::super::super::test_kernels::expression;
    use super::*;

    struct BatchBackend;

    impl SolveExecutionBackend for BatchBackend {
        fn compile_expression(
            &self,
            source: &solve::ScalarProgramBlock,
        ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
            expression(source).map_err(Into::into)
        }

        fn compile_expression_batch(
            &self,
            block: solve::ScalarProgramBlock,
        ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, crate::CompileRefusal> {
            self.compile_expression(&block).map(Some)
        }
    }

    #[test]
    fn root_batch_publishes_selected_offsets_from_complete_program_outputs() {
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("batched_root_outputs.mo"),
            3,
            7,
        );
        let source = solve::ScalarProgramBlock::with_program_spans(
            vec![
                vec![
                    solve::LinearOp::LoadY { dst: 0, index: 0 },
                    solve::LinearOp::StoreOutput { src: 0 },
                    solve::LinearOp::LoadTime { dst: 1 },
                    solve::LinearOp::StoreOutput { src: 1 },
                ],
                vec![
                    solve::LinearOp::LoadY { dst: 0, index: 1 },
                    solve::LinearOp::StoreOutput { src: 0 },
                ],
            ],
            vec![span; 2],
        )
        .unwrap();
        let selection = ProgramSelection::from_groups(vec![(0, vec![(1, 1)]), (1, vec![(2, 0)])]);
        let code = CompiledPrograms::new("batch", &source, &BatchBackend).unwrap();
        let batch = NumericBatch::prepare(&selection.groups, &source, &code, &BatchBackend)
            .unwrap()
            .unwrap();
        let mut out = [1.0; 3];
        batch
            .for_each_value(
                RowEvalPoint {
                    y: &[4.0, 7.0],
                    p: &[],
                    t: 3.0,
                },
                &[],
                |target, value| out[target] = value,
            )
            .unwrap();
        assert_eq!(out, [1.0, 3.0, 7.0]);
    }
}
