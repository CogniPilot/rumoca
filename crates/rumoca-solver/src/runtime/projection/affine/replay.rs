//! Repeat the origin solve when every input bit is unchanged. A row
//! scale derived from its target instead of its Jacobian can depend on
//! a coordinate outside the residual reads. That solve is never stored.

use super::{AffineWorkspace, solve};
use crate::runtime::execution_inputs::{ExecutionInputs, Extent};

#[derive(Clone)]
pub(super) struct AffineReplay {
    reads: ExecutionInputs,
    extent: Extent,
    // A step's endpoint can be queried again after a midpoint evaluation.
    current: Snapshot,
    previous: Snapshot,
}

#[derive(Clone)]
struct Snapshot {
    inputs: Vec<f64>,
    time: u64,
    /// Only a successful solve at this tolerance publishes the snapshot.
    certified_at: Option<u64>,
    solution: Solution,
}

/// The latest Jacobian can belong to the other point. Keep the free
/// columns of this origin with its solution, independently of the guess.
#[derive(Clone)]
pub(super) struct Solution {
    values: Vec<f64>,
    free: Vec<usize>,
}

impl Solution {
    pub(super) fn restore(
        &self,
        candidate: &mut [f64],
        block: &solve::AlgebraicProjectionBlock,
        incoming: &[f64],
    ) {
        super::super::restore_block_values(candidate, &block.y_indices, &self.values);
        super::keep_undetermined(&self.free, candidate, block, incoming);
    }
}

impl Snapshot {
    fn new(packed: usize, width: usize) -> Option<Self> {
        let mut inputs = Vec::new();
        inputs.try_reserve_exact(packed).ok()?;
        inputs.resize(packed, 0.0);
        let mut values = Vec::new();
        values.try_reserve_exact(width).ok()?;
        Some(Self {
            inputs,
            time: 0,
            certified_at: None,
            solution: Solution {
                values,
                free: Vec::new(),
            },
        })
    }
}

impl AffineWorkspace {
    pub(in crate::runtime::projection) fn with_replay(
        programs: &solve::ScalarProgramBlock,
        block: &solve::AlgebraicProjectionBlock,
    ) -> Option<Box<Self>> {
        let mut extent = Extent::default();
        let reads = ExecutionInputs::for_block(programs, &mut extent)?;
        let snapshot = || Snapshot::new(extent.packed, block.y_indices.len());
        Some(Box::new(Self {
            replay: Some(AffineReplay {
                current: snapshot()?,
                previous: snapshot()?,
                reads,
                extent,
            }),
            ..Self::default()
        }))
    }
}

impl AffineReplay {
    /// A fault, a declined solve or an untracked call revokes both entries.
    /// Only a successful commit can publish the new pair.
    pub(super) fn begin(&mut self, y: &[f64], p: &[f64], t: f64, tol: f64) -> Option<Attempt<'_>> {
        if !self.extent.fits(y, p) || rumoca_eval_solve::nan_trace::nan_trace_enabled() {
            self.current.certified_at = None;
            self.previous.certified_at = None;
            return None;
        }
        let tolerance = tol.to_bits();
        let point = (y, p, t);
        if self.current.certified_at == Some(tolerance)
            && self
                .reads
                .matches(point, self.current.time, &self.current.inputs)
        {
            return Some(Attempt::Reuse(&self.current.solution));
        }
        std::mem::swap(&mut self.current, &mut self.previous);
        let changed = self
            .reads
            .update(point, self.current.time, &mut self.current.inputs);
        self.current.time = t.to_bits();
        if !changed && self.current.certified_at == Some(tolerance) {
            return Some(Attempt::Reuse(&self.current.solution));
        }
        self.current.certified_at = None;
        let previous = self.previous.certified_at.take();
        Some(Attempt::Solve(Pending {
            replay: self,
            tolerance,
            previous,
        }))
    }
}

pub(super) enum Attempt<'a> {
    Reuse(&'a Solution),
    Solve(Pending<'a>),
}

pub(super) struct Pending<'a> {
    replay: &'a mut AffineReplay,
    tolerance: u64,
    previous: Option<u64>,
}

impl Pending<'_> {
    pub(super) fn commit(
        self,
        candidate: &[f64],
        block: &solve::AlgebraicProjectionBlock,
        free: &[usize],
    ) {
        let solution = &mut self.replay.current.solution;
        solution.values.clear();
        solution
            .values
            .extend(block.y_indices.iter().map(|&i| candidate[i]));
        solution.free.clear();
        solution.free.extend_from_slice(free);
        self.replay.current.certified_at = Some(self.tolerance);
        self.replay.previous.certified_at = self.previous;
    }
}
