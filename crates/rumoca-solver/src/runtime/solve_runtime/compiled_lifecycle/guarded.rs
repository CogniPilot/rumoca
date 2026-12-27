//! Contiguous guarded programs at one coordinate. A run ends before the
//! first read of any preceding write or a change in activation policy.

use super::super::guarded_assignments::GuardedWrites;
use super::*;

#[derive(Clone)]
pub(in crate::runtime::solve_runtime) struct GuardedPrograms {
    runs: Box<[Run]>,
    run_for: Box<[usize]>,
}

#[derive(Clone)]
struct Run {
    start: usize,
    end: usize,
    width: usize,
    code: CompiledPrograms,
    unchanged: Option<unchanged::Unchanged>,
}

impl Run {
    fn evaluate_all(
        &self,
        point: RowEvalPoint<'_>,
        tables: &[rumoca_core::ExternalTableData],
        outputs: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        if self.end == self.start + 1 {
            return self.code.programs[0].call(point, tables, outputs);
        }
        self.code
            .call_whole(point, tables, outputs)
            .expect("prepared whole entry")
    }
}

impl GuardedPrograms {
    pub(super) fn prepare(
        discrete: &solve::DiscreteSolveSystem,
        coverage: &PreparedEventTransactionCoverage,
        prepared: &[PreparedGuardedAssignmentProgram],
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Self, EvalSolveError> {
        let mut runs = Vec::new();
        let mut run_for = Vec::with_capacity(prepared.len());
        while run_for.len() < prepared.len() {
            let start = run_for.len();
            let end = if backend.selects_programs() {
                run_end(discrete, coverage, start)
            } else {
                start + 1
            };
            let group = &prepared[start..end];
            let block = solve::ScalarProgramBlock::with_program_spans(
                group.iter().map(|p| p.program().to_vec()).collect(),
                group.iter().map(|p| p.span()).collect(),
            )
            .map_err(|error| EvalSolveError::InvalidRow {
                message: error.to_string(),
                span: Some(group[0].span()),
            })?;
            run_for.resize(end, runs.len());
            let code = CompiledPrograms::new("guarded_assignment", &block, backend)?;
            let independent = code.whole.is_some() || group.len() == 1;
            let unchanged = if independent
                && backend.selects_programs()
                && !discrete.guarded_assignments[start].is_clock_owned()
                && !coverage.guarded_assignments[start]
            {
                unchanged::Unchanged::prepare(&block, &code, 0..group.len())
            } else {
                None
            };
            runs.push(Run {
                start,
                end,
                width: block.output_count(),
                code,
                unchanged,
            });
        }
        Ok(Self {
            runs: runs.into(),
            run_for: run_for.into(),
        })
    }

    pub(in crate::runtime::solve_runtime) fn one(
        &self,
        index: usize,
        point: RowEvalPoint<'_>,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<(), RuntimeSolveError> {
        let run = &self.runs[self.run_for[index]];
        run.code.call(index - run.start, point, tables, out)
    }

    pub(in crate::runtime::solve_runtime) fn append(
        &self,
        start: usize,
        point: RowEvalPoint<'_>,
        tables: &[rumoca_core::ExternalTableData],
        outputs: &mut Vec<f64>,
    ) -> Result<Option<usize>, RuntimeSolveError> {
        let run = &self.runs[self.run_for[start]];
        if run.start != start || (run.code.whole.is_none() && run.end != start + 1) {
            return Ok(None);
        }
        let offset = outputs.len();
        let width = offset
            .checked_add(run.width)
            .ok_or_else(|| RuntimeSolveError::solve_ir("guarded result count overflows"))?;
        resize_runtime_values(outputs, width, 0.0, "guarded assignment run")?;
        let values = &mut outputs[offset..];
        let all = |out: &mut [f64]| run.evaluate_all(point, tables, out);
        let result = match &run.unchanged {
            Some(reuse) => reuse.evaluate(point, tables, values, all),
            None => all(values),
        };
        if result.is_err() {
            outputs.truncate(offset);
        }
        result.map(|()| Some(run.end))
    }
}

fn run_end(
    discrete: &solve::DiscreteSolveSystem,
    coverage: &PreparedEventTransactionCoverage,
    start: usize,
) -> usize {
    let owners = &discrete.guarded_assignments;
    let first = &owners[start];
    if coverage.guarded_assignments[start] || first.is_clock_owned() {
        return start + 1;
    }
    let mut writes = GuardedWrites::default();
    for (index, owner) in owners.iter().enumerate().skip(start) {
        if owner.is_clock_owned()
            || coverage.guarded_assignments[index]
            || first.role() != owner.role()
            || first.pre_mode() != owner.pre_mode()
            || first.observation_refresh() != owner.observation_refresh()
            || !writes.admit(owner)
        {
            return index.max(start + 1);
        }
    }
    owners.len()
}

#[cfg(test)]
mod tests {
    use super::super::super::guarded_assignments::frozen_event_entry_tests::reads_parameter;
    use super::*;

    #[test]
    fn the_first_current_reader_starts_a_new_run() {
        let mut model = solve::SolveModel::default();
        model.problem.discrete.guarded_assignments = vec![
            reads_parameter(0, 2),
            reads_parameter(1, 3),
            reads_parameter(2, 4),
            reads_parameter(3, 5),
        ];
        let mut coverage = PreparedEventTransactionCoverage::new(&model);
        let discrete = &model.problem.discrete;
        assert_eq!(run_end(discrete, &coverage, 0), 2);
        assert_eq!(run_end(discrete, &coverage, 2), 4);
        coverage.guarded_assignments[1] = true;
        assert_eq!(run_end(discrete, &coverage, 0), 1);
        assert_eq!(run_end(discrete, &coverage, 1), 2);
    }

    #[test]
    fn a_change_in_pre_mode_keeps_the_two_programs_separate() {
        let mut model = solve::SolveModel::default();
        let first = reads_parameter(0, 2);
        let second = solve::GuardedAssignmentProgram::checked(
            first.program().to_vec(),
            first.span().require_provenance("fixed pre mode").unwrap(),
            [(solve::scalar_slot_p(3), 1)],
            first.role(),
            solve::DiscreteEventPreMode::Fixed,
            first.observation_refresh(),
            first.integrator_history_effect(),
            Vec::new(),
        )
        .unwrap();
        model.problem.discrete.guarded_assignments = vec![first, second];
        let coverage = PreparedEventTransactionCoverage::new(&model);
        assert_eq!(run_end(&model.problem.discrete, &coverage, 0), 1);
    }
}
