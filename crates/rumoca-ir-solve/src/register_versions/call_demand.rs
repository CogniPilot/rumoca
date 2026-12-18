//! Result leaves read by a scalar caller of a typed function.
use super::RegisterVersionProgram;
use crate::{LinearOp, SolvePureCallOutput, SolvePureCallOutputKind, SolvePureCallOwnerId};
use std::collections::BTreeMap;
use std::ops::Range;

/// A scalar call with at least one unread result leaf. Register reuse is
/// resolved at the original use, before associating a read with its producer.
pub struct ScalarCallDemand {
    pub owner: SolvePureCallOwnerId,
    pub directional: bool,
    pub observation: bool,
    pub reads: Vec<bool>,
}

impl ScalarCallDemand {
    pub fn in_program(ops: &[LinearOp]) -> BTreeMap<usize, Self> {
        Self::with_assertion_outputs(ops, |_| true)
    }

    /// Derive one register-version read mask per value call, seeded with any
    /// outputs the consuming interface requires independently of reads.
    pub fn with_assertion_outputs(
        ops: &[LinearOp],
        retain_assertions: impl Fn(&LinearOp) -> bool,
    ) -> BTreeMap<usize, Self> {
        let mut calls = Self::value_calls(ops, retain_assertions);
        // Observation registers contain compact predicates. They never name
        // the ordinary return leaves of the original function. Preserve all
        // assertion predicates and captures, including forwarded assertions.
        for (index, op) in ops.iter().enumerate() {
            let LinearOp::PureCallObservation { site, .. } = op else {
                continue;
            };
            let value = site.value_site();
            let reads: Vec<_> = value
                .outputs()
                .iter()
                .map(|output| output.kind() != SolvePureCallOutputKind::Result)
                .collect();
            if reads.contains(&false) {
                calls.insert(
                    index,
                    Self {
                        owner: value.owner(),
                        directional: false,
                        observation: true,
                        reads,
                    },
                );
            }
        }
        calls
    }

    fn value_calls(
        ops: &[LinearOp],
        retain_assertions: impl Fn(&LinearOp) -> bool,
    ) -> BTreeMap<usize, Self> {
        let mut calls = BTreeMap::new();
        let mut leaves = BTreeMap::new();
        for (index, op) in ops.iter().enumerate() {
            let (owner, directional, start, outputs) = match op {
                LinearOp::PureCall {
                    dst_start, site, ..
                } => (site.owner(), false, *dst_start, site.outputs()),
                LinearOp::PureCallDirectional {
                    dst_start, site, ..
                } => (site.owner(), true, *dst_start, site.outputs()),
                _ => continue,
            };
            let retain_assertions = retain_assertions(op);
            if outputs.len() < 2
                && (retain_assertions
                    || !outputs
                        .iter()
                        .any(|output| output.assertion_level().is_some()))
            {
                continue;
            }
            leaves.insert(index, output_ranges(start as usize, outputs));
            let reads = outputs
                .iter()
                .map(|output| retain_assertions && output.kind() != SolvePureCallOutputKind::Result)
                .collect();
            calls.insert(
                index,
                Self {
                    owner,
                    directional,
                    observation: false,
                    reads,
                },
            );
        }
        if calls.is_empty() {
            return calls;
        }
        let Some(program) = RegisterVersionProgram::derive(ops) else {
            return BTreeMap::new();
        };
        for piece in program.operations().iter().flat_map(|op| op.operands()) {
            let Some(call) = calls.get_mut(&piece.producer()) else {
                continue;
            };
            mark_read_leaves(
                &mut call.reads,
                &leaves[&piece.producer()],
                piece.registers(),
            );
        }
        calls.retain(|_, call| call.reads.contains(&false));
        calls
    }
}

impl RegisterVersionProgram {
    /// Per output of the call at operation `call`, whose results start at
    /// register `dst_start`: whether some operation reads one of its
    /// registers. This is the read rule of [`ScalarCallDemand`] for one call,
    /// with no output assumed read.
    pub fn call_output_reads(
        &self,
        call: usize,
        dst_start: usize,
        outputs: &[SolvePureCallOutput],
    ) -> Vec<bool> {
        let leaves = output_ranges(dst_start, outputs);
        let mut reads = vec![false; leaves.len()];
        let later = self.operations().iter().skip(call + 1);
        for piece in later.flat_map(|operation| operation.operands()) {
            if piece.producer() == call {
                mark_read_leaves(&mut reads, &leaves, piece.registers());
            }
        }
        reads
    }
}

/// Mark the leaves a read of `registers` touches. Keeping a leaf touched only
/// by a stride hole is conservative.
fn mark_read_leaves(reads: &mut [bool], leaves: &[Range<usize>], registers: Range<usize>) {
    for (read, range) in reads.iter_mut().zip(leaves) {
        *read |= range.start < registers.end && registers.start < range.end;
    }
}

fn output_ranges(mut start: usize, outputs: &[SolvePureCallOutput]) -> Vec<Range<usize>> {
    outputs
        .iter()
        .map(|output| {
            let end = start + output.value_type().scalar_count() as usize;
            let range = start..end;
            start = end;
            range
        })
        .collect()
}
