//! Reuse complete results of independent numeric programs at an identical
//! input coordinate. Reads include guards and discarded computations.

use super::*;
use crate::runtime::execution_inputs::{ExecutionInputs, Extent};

#[derive(Clone)]
pub(super) struct Unchanged {
    programs: Box<[Owner]>,
    extent: Extent,
    previous: RefCell<Option<Snapshot>>,
}

#[derive(Clone)]
struct Owner {
    code: CompiledProgram,
    inputs: ExecutionInputs,
}

#[derive(Clone)]
struct Snapshot {
    time: u64,
    inputs: Vec<f64>,
    outputs: Vec<f64>,
}

impl Owner {
    fn prepare(
        program: &[solve::LinearOp],
        code: &CompiledProgram,
        extent: &mut Extent,
    ) -> Option<Self> {
        if !matches!(code.expression, ProgramExecution::Numeric(_)) {
            return None;
        }
        Some(Self {
            code: code.clone(),
            inputs: ExecutionInputs::for_program(program, code.span, extent)?,
        })
    }
}

impl Unchanged {
    pub(super) fn prepare(
        block: &solve::ScalarProgramBlock,
        code: &CompiledPrograms,
        indices: impl IntoIterator<Item = usize>,
    ) -> Option<Self> {
        if !block.success_can_be_reused() {
            return None;
        }
        let mut extent = Extent::default();
        let programs = indices
            .into_iter()
            .map(|index| {
                Owner::prepare(&block.programs()[index], &code.programs[index], &mut extent)
            })
            .collect::<Option<Box<[_]>>>()?;
        Some(Self {
            programs,
            extent,
            previous: RefCell::default(),
        })
    }

    pub(super) fn evaluate(
        &self,
        point: RowEvalPoint<'_>,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
        whole: impl FnOnce(&mut [f64]) -> Result<(), RuntimeSolveError>,
    ) -> Result<(), RuntimeSolveError> {
        // No receipt survives an incomplete invocation or a fault. Check
        // every input extent before dispatching even the first entry.
        let prior = self.previous.take();
        if solve_eval::nan_trace::nan_trace_enabled() || !self.extent.fits(point.y, point.p) {
            return whole(out);
        }
        let (mut snapshot, refresh) = if let Some(old) = prior {
            (old, true)
        } else {
            whole(out)?;
            let first = Snapshot {
                time: point.t.to_bits(),
                inputs: zero_runtime_values(self.extent.packed, "lifecycle read values")?,
                outputs: copy_runtime_values(out, "lifecycle results")?,
            };
            (first, false)
        };
        let mut outputs = snapshot.outputs.as_mut_slice();
        for owner in &self.programs {
            let (tuple, rest) = outputs.split_at_mut(owner.code.output_count);
            outputs = rest;
            let changed = owner.inputs.update(
                (point.y, point.p, point.t),
                snapshot.time,
                &mut snapshot.inputs,
            );
            if refresh && changed {
                owner.code.call(point, tables, tuple)?;
            }
        }
        if refresh {
            out.copy_from_slice(&snapshot.outputs);
        }
        snapshot.time = point.t.to_bits();
        self.previous.replace(Some(snapshot));
        Ok(())
    }
}
