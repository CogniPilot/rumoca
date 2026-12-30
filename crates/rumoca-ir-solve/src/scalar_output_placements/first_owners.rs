//! Invert checked output placements without expanding tensor stores.

use super::{ScalarOutputSegmentRef, ScalarProgramOutputPlacement};
use std::collections::BTreeSet;
use std::ops::Range;

/// Disjoint output runs, each mapped to its earliest stored ordinal.
#[derive(Debug)]
pub(super) struct FirstOwners(Box<[Run]>);

#[derive(Debug)]
struct Run {
    outputs: Range<usize>,
    ordinal: usize,
}

impl FirstOwners {
    pub(super) fn new(entries: &[ScalarProgramOutputPlacement]) -> Self {
        let mut source = source_runs(entries);
        if !source.is_sorted_by(|a, b| a.outputs.end <= b.outputs.start) {
            source = partition(&source);
        }
        Self(source.into_boxed_slice())
    }

    pub(super) fn ordinal(&self, slot: usize) -> Option<usize> {
        let index = self.0.partition_point(|run| run.outputs.end <= slot);
        let run = self.0.get(index)?;
        (run.outputs.start <= slot).then(|| run.ordinal + (slot - run.outputs.start))
    }
}

fn source_runs(entries: &[ScalarProgramOutputPlacement]) -> Vec<Run> {
    let mut source = Vec::new();
    let mut ordinal = 0;
    for segment in entries
        .iter()
        .flat_map(ScalarProgramOutputPlacement::segments)
    {
        match segment {
            ScalarOutputSegmentRef::Range(outputs) => {
                append(&mut source, outputs.clone(), ordinal);
                ordinal += outputs.len();
            }
            ScalarOutputSegmentRef::Explicit(indices) => {
                for &slot in indices {
                    append(&mut source, slot..slot + 1, ordinal);
                    ordinal += 1;
                }
            }
        }
    }
    source
}

fn append(runs: &mut Vec<Run>, outputs: Range<usize>, ordinal: usize) {
    if outputs.is_empty() {
        return;
    }
    if let Some(last) = runs.last_mut()
        && last.outputs.end == outputs.start
        && last.ordinal + last.outputs.len() == ordinal
    {
        last.outputs.end = outputs.end;
    } else {
        runs.push(Run { outputs, ordinal });
    }
}

/// Between two endpoints the covering runs are constant. Their source order
/// is the order of their stored ordinals, even when their output slots overlap.
fn partition(source: &[Run]) -> Vec<Run> {
    let mut edges = source
        .iter()
        .enumerate()
        .flat_map(|(index, run)| [(run.outputs.start, index), (run.outputs.end, index)])
        .collect::<Vec<_>>();
    edges.sort_unstable();
    let mut active = BTreeSet::<usize>::new();
    let mut first = Vec::new();
    let mut start = 0;
    for changes in edges.chunk_by(|a, b| a.0 == b.0) {
        let end = changes[0].0;
        if let Some(&index) = active.first() {
            let run = &source[index];
            let ordinal = run.ordinal + (start - run.outputs.start);
            append(&mut first, start..end, ordinal);
        }
        for &(slot, index) in changes {
            if slot == source[index].outputs.start {
                active.insert(index);
            } else {
                active.remove(&index);
            }
        }
        start = end;
    }
    first
}
