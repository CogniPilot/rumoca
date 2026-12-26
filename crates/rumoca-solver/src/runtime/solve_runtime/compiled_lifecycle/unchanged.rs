//! Reuse complete results of independent numeric programs at an identical
//! input coordinate. Reads include guards and discarded computations.

use super::*;
use std::sync::Arc;

#[derive(Clone)]
pub(super) struct Unchanged {
    programs: Box<[Owner]>,
    extent: Extent,
    previous: RefCell<Option<Snapshot>>,
}

#[derive(Clone, Default)]
struct Extent {
    y: usize,
    p: usize,
    packed: usize,
}

#[derive(Clone)]
struct Owner {
    code: CompiledProgram,
    y: Arc<solve::IndexIntervals>,
    p: Arc<solve::IndexIntervals>,
    time: bool,
}

#[derive(Clone)]
struct Snapshot {
    time: u64,
    inputs: Vec<f64>,
    outputs: Vec<f64>,
}

impl Extent {
    fn include(&mut self, reads: &Owner) -> Option<()> {
        for (end, slots) in [(&mut self.y, &reads.y), (&mut self.p, &reads.p)] {
            if let Some(last) = slots.intervals().last() {
                *end = (*end).max(last.end().checked_add(1)?);
            }
            self.packed = self.packed.checked_add(slots.len())?;
        }
        Some(())
    }
}

impl Owner {
    fn prepare(program: &[solve::LinearOp], code: &CompiledProgram) -> Option<Self> {
        use solve::StructuralPattern as Pattern;
        let span = Some(code.span);
        if !matches!(code.expression, ProgramExecution::Numeric(_))
            || Pattern::execution_has_effect(program, span).ok()?
            || Pattern::execution_reads_seed(program, span).ok()?
        {
            return None;
        }
        Some(Self {
            code: code.clone(),
            y: Pattern::derive_execution_y_dependency_ranges(program, span).ok()?,
            p: Pattern::derive_execution_p_dependency_ranges(program, span).ok()?,
            time: Pattern::execution_reads_time(program, span).ok()?,
        })
    }

    fn update_key(
        &self,
        point: RowEvalPoint<'_>,
        time: u64,
        inputs: &mut [f64],
        pos: &mut usize,
    ) -> bool {
        let mut changed = self.time && time != point.t.to_bits();
        for (indices, values) in [(&self.y, point.y), (&self.p, point.p)] {
            for range in indices.intervals() {
                let current = &values[range];
                let key = &mut inputs[*pos..*pos + current.len()];
                changed |= replace_bits(key, current);
                *pos += current.len();
            }
        }
        changed
    }
}

fn replace_bits(key: &mut [f64], current: &[f64]) -> bool {
    if key
        .iter()
        .zip(current)
        .all(|(a, b)| a.to_bits() == b.to_bits())
    {
        return false;
    }
    key.copy_from_slice(current);
    true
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
                let owner = Owner::prepare(&block.programs()[index], &code.programs[index])?;
                extent.include(&owner)?;
                Some(owner)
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
        if solve_eval::nan_trace::nan_trace_enabled()
            || point.y.len() < self.extent.y
            || point.p.len() < self.extent.p
        {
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
        let mut pos = 0;
        let mut outputs = snapshot.outputs.as_mut_slice();
        for owner in &self.programs {
            let (tuple, rest) = outputs.split_at_mut(owner.code.output_count);
            outputs = rest;
            let changed = owner.update_key(point, snapshot.time, &mut snapshot.inputs, &mut pos);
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
