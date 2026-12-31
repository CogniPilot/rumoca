//! A Newton trial evaluates the point the next sweep can start from.
//! Other blocks can change its inputs in between, even within one sweep.

use super::{PrimalProgram, RowEvalPoint, RuntimeSolveError, solve};
use crate::runtime::execution_inputs::{ExecutionInputs, Extent};
use std::cell::RefCell;

#[derive(Clone, Default)]
pub(super) struct ScalarResiduals {
    programs: Box<[Option<Box<Entry>>]>,
}

#[derive(Clone)]
struct Entry {
    reads: ExecutionInputs,
    extent: Extent,
    last: RefCell<Snapshot>,
}

#[derive(Clone, Default)]
struct Snapshot {
    inputs: Vec<f64>,
    result: Option<(u64, f64)>,
}

impl ScalarResiduals {
    pub(super) fn prepare(
        continuous: &solve::ContinuousSolveSystem,
        owner: &PrimalProgram,
        programs: &solve::ScalarProgramBlock,
    ) -> Self {
        let source = owner.source();
        if !owner.is_compiled() || !source.shares_program_owner(programs) {
            return Self::default();
        }
        let blocks = continuous.algebraic_projection_plan.blocks.scalar_blocks();
        let mut entries = Vec::new();
        for (index, block) in blocks.iter().enumerate() {
            let [row] = block.rows.as_slice() else {
                continue;
            };
            if continuous
                .refresh_owners
                .algebraic_projection_block_is_affine(index)
            {
                continue;
            }
            let Some(program) = source.single_output_row_for_output_index(*row) else {
                continue;
            };
            let Some(entry) = Entry::prepare(programs, program) else {
                continue;
            };
            if entries.is_empty() {
                entries.resize_with(programs.row_count(), || None);
            }
            entries[program] = Some(Box::new(entry));
        }
        Self {
            programs: entries.into_boxed_slice(),
        }
    }

    pub(super) fn evaluate(
        &self,
        program: usize,
        point: RowEvalPoint<'_>,
        run: impl FnOnce() -> Result<f64, RuntimeSolveError>,
    ) -> Result<f64, RuntimeSolveError> {
        let Some(Some(entry)) = self.programs.get(program) else {
            return run();
        };
        entry.evaluate(point, run)
    }
}

impl Entry {
    fn prepare(programs: &solve::ScalarProgramBlock, program: usize) -> Option<Self> {
        // A successful call may still have issued an observable warning.
        if !programs.reusable_seed_reads(program)?.is_empty() {
            return None;
        }
        let mut extent = Extent::default();
        let reads = ExecutionInputs::for_program(
            programs.program(program)?,
            programs.program_span(program)?,
            &mut extent,
        )?;
        let mut last = Snapshot::default();
        last.inputs.try_reserve_exact(extent.packed).ok()?;
        last.inputs.resize(extent.packed, 0.0);
        Some(Self {
            reads,
            extent,
            last: RefCell::new(last),
        })
    }

    fn evaluate(
        &self,
        point: RowEvalPoint<'_>,
        run: impl FnOnce() -> Result<f64, RuntimeSolveError>,
    ) -> Result<f64, RuntimeSolveError> {
        let mut last = self.last.borrow_mut();
        let previous = last.result.take();
        if !self.extent.fits(point.y, point.p) || rumoca_eval_solve::nan_trace::nan_trace_enabled()
        {
            return run();
        }
        let time = previous.map_or(0, |(time, _)| time);
        let changed = self
            .reads
            .update((point.y, point.p, point.t), time, &mut last.inputs);
        if let Some((_, value)) = previous
            && !changed
        {
            last.result = previous;
            return Ok(value);
        }
        let value = run()?;
        if value.is_finite() {
            last.result = Some((point.t.to_bits(), value));
        }
        Ok(value)
    }
}
