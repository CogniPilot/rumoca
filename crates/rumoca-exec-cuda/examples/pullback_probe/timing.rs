// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Paired, interleaved device measurements of complete pullbacks.
use super::{Candidate, Result};
use rumoca_exec_cuda::{
    CUdeviceptr, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::io::Write;

const LAUNCHES: usize = 64;
const ROUNDS: usize = 18;

pub(super) struct Times {
    pub(super) median: u64,
    pub(super) lower: u64,
    pub(super) upper: u64,
}

// The two-way comparison alternates order. In three-way validation,
// rotate through all six permutations, also balancing carry-over.
fn position(round: usize, offset: usize, count: usize) -> usize {
    let reversed = count == 3 && round % 6 >= 3;
    (round + if reversed { count - offset } else { offset }) % count
}

fn build<'d>(
    driver: &'d CudaDriver,
    candidate: Candidate,
    entry: &str,
    addresses: [CUdeviceptr; 3],
    worlds: u32,
) -> Result<CudaGraph<'d>> {
    let [input, output, flags] = addresses;
    let arguments = [
        Arg::Address(input),
        Arg::Address(output),
        Arg::Address(flags),
        Arg::Unsigned(worlds),
    ];
    let function = driver.get_function(candidate.module, entry)?;
    let order: Vec<usize> = (0..LAUNCHES).collect();
    let stages: Vec<_> = (0..LAUNCHES)
        .map(|i| CudaKernelStage {
            function,
            grid: [worlds.div_ceil(super::BLOCK), 1, 1],
            block: [super::BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &arguments,
            predecessors: &order[i.saturating_sub(1)..i],
        })
        .collect();
    // SAFETY: same checked layout and buffers as the two correctness replays.
    // A chain orders all writes. measure() retains each allocation until
    // every graph has completed and been dropped.
    Ok(unsafe { driver.build_kernel_graph(&stages)? })
}

pub(super) fn measure(
    driver: &CudaDriver,
    candidates: &[Candidate],
    entry: &str,
    data: &[f32],
    worlds: u32,
    raw: &mut impl Write,
) -> Result<Vec<Times>> {
    let input = driver.alloc::<f32>(data.len())?;
    let output = driver.alloc::<f32>(data.len())?;
    let flags = driver.alloc_bytes(worlds as usize * 4)?;
    driver.copy_h2d(input, data)?;
    let addresses = [input, output, flags];
    let graphs = candidates
        .iter()
        .map(|&candidate| build(driver, candidate, entry, addresses, worlds))
        .collect::<Result<Vec<_>>>()?;
    let mut timer = driver.graph_timer()?;
    let mut samples = vec![Vec::new(); graphs.len()];
    for round in 0..ROUNDS + graphs.len() {
        for offset in 0..graphs.len() {
            let index = position(round, offset, graphs.len());
            // SAFETY: a single context, ordered writes to the same output.
            // The event pair synchronizes before the next graph runs.
            let time = unsafe { timer.measure(&graphs[index], CUstream::null())? };
            if round >= graphs.len() {
                let ns = u64::try_from(time.as_nanos())?;
                samples[index].push(ns);
                writeln!(
                    raw,
                    "{entry}\t{worlds}\t{}\t{offset}\t{index}\t{LAUNCHES}\t{ns}",
                    round - graphs.len()
                )?;
            }
        }
    }
    drop(graphs);
    for address in addresses {
        driver.free(address)?;
    }
    samples
        .iter_mut()
        .map(|sample| {
            sample.sort_unstable();
            let mid = ROUNDS / 2;
            let sum = sample[mid - 1]
                .checked_add(sample[mid])
                .ok_or("duration overflow")?;
            let ns = sum.div_ceil(2 * LAUNCHES as u64);
            if sample[0] == 0 {
                return Err("zero CUDA event time".into());
            }
            Ok(Times {
                median: ns,
                lower: sample[ROUNDS / 4].div_ceil(LAUNCHES as u64),
                upper: sample[ROUNDS - 1 - ROUNDS / 4].div_ceil(LAUNCHES as u64),
            })
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeSet;

    #[test]
    fn measurements_use_each_order_equally() {
        for (count, orders) in [(2, 2), (3, 6)] {
            let mut seen = BTreeSet::new();
            for round in 0..ROUNDS {
                let permutation: Vec<_> = (0..count).map(|i| position(round, i, count)).collect();
                assert_eq!(
                    permutation.iter().copied().collect::<BTreeSet<_>>().len(),
                    count
                );
                if round < orders {
                    assert!(seen.insert(permutation));
                } else {
                    assert!(seen.contains(&permutation));
                }
            }
            assert_eq!(ROUNDS % orders, 0);
        }
    }
}
