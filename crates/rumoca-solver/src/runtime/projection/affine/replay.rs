//! Repeat the origin solve when every input bit is unchanged. A row
//! scale derived from its target instead of its Jacobian can depend on
//! a coordinate outside the residual reads. That solve is never stored.

use super::{AffineWorkspace, solve};
use crate::runtime::execution_inputs::{ExecutionInputs, Extent};

#[derive(Clone)]
pub(super) struct AffineReplay {
    reads: ExecutionInputs,
    extent: Extent,
    inputs: Vec<f64>,
    time: u64,
    /// Only a successful solve at this tolerance publishes the snapshot.
    certified_at: Option<u64>,
    solution: Vec<f64>,
}

impl AffineWorkspace {
    pub(in crate::runtime::projection) fn with_replay(
        programs: &solve::ScalarProgramBlock,
        block: &solve::AlgebraicProjectionBlock,
    ) -> Option<Box<Self>> {
        let mut extent = Extent::default();
        let reads = ExecutionInputs::for_block(programs, &mut extent)?;
        let mut inputs = Vec::new();
        inputs.try_reserve_exact(extent.packed).ok()?;
        inputs.resize(extent.packed, 0.0);
        let mut solution = Vec::new();
        solution.try_reserve_exact(block.y_indices.len()).ok()?;
        Some(Box::new(Self {
            replay: Some(AffineReplay {
                reads,
                extent,
                inputs,
                time: 0,
                certified_at: None,
                solution,
            }),
            ..Self::default()
        }))
    }
}

impl AffineReplay {
    /// Take the receipt before checking inputs. A fault, a declined
    /// solve or an untracked call all leave this snapshot unpublished.
    pub(super) fn begin(&mut self, y: &[f64], p: &[f64], t: f64, tol: f64) -> Option<Attempt<'_>> {
        let previous = self.certified_at.take();
        if !self.extent.fits(y, p) || rumoca_eval_solve::nan_trace::nan_trace_enabled() {
            return None;
        }
        let changed = self.reads.update((y, p, t), self.time, &mut self.inputs);
        self.time = t.to_bits();
        let tolerance = tol.to_bits();
        if !changed && previous == Some(tolerance) {
            self.certified_at = previous;
            return Some(Attempt::Reuse(&self.solution));
        }
        Some(Attempt::Solve(Pending {
            replay: self,
            tolerance,
        }))
    }
}

pub(super) enum Attempt<'a> {
    Reuse(&'a [f64]),
    Solve(Pending<'a>),
}

pub(super) struct Pending<'a> {
    replay: &'a mut AffineReplay,
    tolerance: u64,
}

impl Pending<'_> {
    pub(super) fn commit(self, candidate: &[f64], block: &solve::AlgebraicProjectionBlock) {
        self.replay.solution.clear();
        self.replay
            .solution
            .extend(block.y_indices.iter().map(|&i| candidate[i]));
        self.replay.certified_at = Some(self.tolerance);
    }
}
