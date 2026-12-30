//! Snapshot the complete reads of repeatable scalar programs. Checked
//! obligations contribute reads even when their results are discarded.

use std::ops::Range;
use std::sync::Arc;

use rumoca_ir_solve as solve;

#[derive(Clone, Default)]
pub(super) struct Extent {
    y: usize,
    p: usize,
    pub(super) packed: usize,
}

impl Extent {
    pub(super) fn fits(&self, y: &[f64], p: &[f64]) -> bool {
        y.len() >= self.y && p.len() >= self.p
    }
}

#[derive(Clone)]
pub(super) struct ExecutionInputs {
    y: Box<[ReadRange]>,
    p: Box<[ReadRange]>,
    time: bool,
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

    #[inline]
    fn matches(&self, data: &[f64], saved: &[f64]) -> bool {
        if self.source.len() == 1 {
            return saved[self.saved.start].to_bits() == data[self.source.start].to_bits();
        }
        same_range(&saved[self.saved.clone()], &data[self.source.clone()])
    }

    #[inline]
    fn update(&self, data: &[f64], saved: &mut [f64]) -> bool {
        if self.source.len() == 1 {
            let slot = &mut saved[self.saved.start];
            let value = data[self.source.start];
            let changed = value.to_bits() != slot.to_bits();
            *slot = value;
            return changed;
        }
        publish_changed_range(&mut saved[self.saved.clone()], &data[self.source.clone()])
    }
}

struct Reads {
    y: Arc<solve::IndexIntervals>,
    p: Arc<solve::IndexIntervals>,
    time: bool,
}

impl Reads {
    fn of(program: &[solve::LinearOp], span: rumoca_core::Span) -> Option<Self> {
        use solve::StructuralPattern as Pattern;
        let span = Some(span);
        if Pattern::execution_has_effect(program, span).ok()?
            || Pattern::execution_reads_seed(program, span).ok()?
        {
            return None;
        }
        Some(Self {
            y: Pattern::derive_execution_y_dependency_ranges(program, span).ok()?,
            p: Pattern::derive_execution_p_dependency_ranges(program, span).ok()?,
            time: Pattern::execution_reads_time(program, span).ok()?,
        })
    }
}

impl ExecutionInputs {
    pub(super) fn for_program(
        program: &[solve::LinearOp],
        span: rumoca_core::Span,
        extent: &mut Extent,
    ) -> Option<Self> {
        let reads = Reads::of(program, span)?;
        Self::prepare(&reads.y, &reads.p, reads.time, extent)
    }

    /// The affine origin supplies +0 for every block unknown, regardless
    /// of the incoming guess. Only reads outside that set can vary.
    pub(super) fn for_affine_origin(
        block: &solve::ScalarProgramBlock,
        unknowns: &[usize],
        extent: &mut Extent,
    ) -> Option<Self> {
        if !block.success_can_be_reused() {
            return None;
        }
        let programs = block
            .programs()
            .iter()
            .zip(block.program_spans())
            .map(|(row, &span)| (row.as_slice(), span));
        Self::for_programs(programs, unknowns, extent)
    }

    /// Union the reads of one invocation. Locally supplied Y slots need
    /// no incoming value, but must still fit the destination coordinate.
    pub(super) fn for_programs<'a>(
        programs: impl IntoIterator<Item = (&'a [solve::LinearOp], rumoca_core::Span)>,
        local_y: &[usize],
        extent: &mut Extent,
    ) -> Option<Self> {
        // Merge all ranges once. Repeated unions would copy an
        // increasingly large prefix for a sparse block.
        let mut y = Vec::new();
        let mut p = Vec::new();
        let mut time = false;
        for (program, span) in programs {
            let reads = Reads::of(program, span)?;
            y.extend(reads.y.intervals());
            p.extend(reads.p.intervals());
            time |= reads.time;
        }
        if let Some(&last) = local_y.iter().max() {
            extent.y = extent.y.max(last.checked_add(1)?);
        }
        let local = solve::IndexIntervals::of(local_y.iter().copied());
        Self::prepare(
            &solve::IndexIntervals::of_intervals(y).difference(&local),
            &solve::IndexIntervals::of_intervals(p),
            time,
            extent,
        )
    }

    fn prepare(
        y: &solve::IndexIntervals,
        p: &solve::IndexIntervals,
        time: bool,
        extent: &mut Extent,
    ) -> Option<Self> {
        Some(Self {
            y: ReadRange::pack(y, &mut extent.y, &mut extent.packed)?,
            p: ReadRange::pack(p, &mut extent.p, &mut extent.packed)?,
            time,
        })
    }

    /// Replay the original values into a private coordinate of the same
    /// extent. The invocation supplies its time separately.
    pub(super) fn restore(&self, y: &mut [f64], p: &mut [f64], saved: &[f64]) {
        for (target, reads) in [(y, &self.y), (p, &self.p)] {
            for range in reads {
                target[range.source.clone()].copy_from_slice(&saved[range.saved.clone()]);
            }
        }
    }

    /// Probe without replacing a successful snapshot. The first difference
    /// is enough to try another one.
    pub(super) fn matches(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        previous_time: u64,
        inputs: &[f64],
    ) -> bool {
        (!self.time || previous_time == t.to_bits())
            && self.y.iter().all(|read| read.matches(y, inputs))
            && self.p.iter().all(|read| read.matches(p, inputs))
    }

    /// Check every range even when the first changed, so the new snapshot
    /// describes precisely this point.
    pub(super) fn update(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        previous_time: u64,
        inputs: &mut [f64],
    ) -> bool {
        let mut changed = self.time && previous_time != t.to_bits();
        for read in &self.y {
            changed |= read.update(y, inputs);
        }
        for read in &self.p {
            changed |= read.update(p, inputs);
        }
        changed
    }
}

/// Compare every bit of a stored range, including signed zeros and NaN payloads.
#[inline]
pub(super) fn same_range(target: &[f64], source: &[f64]) -> bool {
    debug_assert_eq!(target.len(), source.len());
    target
        .iter()
        .zip(source)
        .fold(0u64, |bits, (a, b)| bits | (a.to_bits() ^ b.to_bits()))
        == 0
}

/// Copy equal-width slices when any lane's bits differ.
pub(super) fn publish_changed_range(target: &mut [f64], source: &[f64]) -> bool {
    if same_range(target, source) {
        return false;
    }
    target.copy_from_slice(source);
    true
}
