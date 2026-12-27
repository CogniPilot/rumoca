//! Reuse complete results of independent numeric programs at an identical
//! input coordinate. Reads include guards and discarded computations.

use super::super::support::publish_changed_range;
use super::*;
use std::ops::Range;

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
    y: Box<[ReadRange]>,
    p: Box<[ReadRange]>,
    time: bool,
}

#[derive(Clone)]
struct Snapshot {
    time: u64,
    inputs: Vec<f64>,
    outputs: Vec<f64>,
}

/// One complete read range and the corresponding private snapshot slots.
#[derive(Clone)]
struct ReadRange {
    source: Range<usize>,
    saved: Range<usize>,
}

impl ReadRange {
    fn pack(
        indices: &solve::IndexIntervals,
        end: &mut usize,
        packed: &mut usize,
    ) -> Option<Box<[Self]>> {
        indices
            .intervals()
            .map(|range| {
                let source = *range.start()..range.end().checked_add(1)?;
                *end = (*end).max(source.end);
                let saved = *packed..packed.checked_add(source.len())?;
                *packed = saved.end;
                Some(Self { source, saved })
            })
            .collect()
    }

    fn update(&self, data: &[f64], saved: &mut [f64]) -> bool {
        publish_changed_range(&mut saved[self.saved.clone()], &data[self.source.clone()])
    }
}

impl Owner {
    fn prepare(
        program: &[solve::LinearOp],
        code: &CompiledProgram,
        extent: &mut Extent,
    ) -> Option<Self> {
        use solve::StructuralPattern as Pattern;
        let span = Some(code.span);
        if !matches!(code.expression, ProgramExecution::Numeric(_))
            || Pattern::execution_has_effect(program, span).ok()?
            || Pattern::execution_reads_seed(program, span).ok()?
        {
            return None;
        }
        let y = Pattern::derive_execution_y_dependency_ranges(program, span).ok()?;
        let p = Pattern::derive_execution_p_dependency_ranges(program, span).ok()?;
        Some(Self {
            code: code.clone(),
            y: ReadRange::pack(&y, &mut extent.y, &mut extent.packed)?,
            p: ReadRange::pack(&p, &mut extent.p, &mut extent.packed)?,
            time: Pattern::execution_reads_time(program, span).ok()?,
        })
    }

    fn update_key(&self, point: RowEvalPoint<'_>, time: u64, inputs: &mut [f64]) -> bool {
        let mut changed = self.time && time != point.t.to_bits();
        for read in &self.y {
            changed |= read.update(point.y, inputs);
        }
        for read in &self.p {
            changed |= read.update(point.p, inputs);
        }
        changed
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
        let mut outputs = snapshot.outputs.as_mut_slice();
        for owner in &self.programs {
            let (tuple, rest) = outputs.split_at_mut(owner.code.output_count);
            outputs = rest;
            let changed = owner.update_key(point, snapshot.time, &mut snapshot.inputs);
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
