// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Contiguous FP32 reductions for the mean and sample deviation of GAE.

use super::super::{Buffer, Result, launch, normalization::reduction_blocks};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};

const THREADS: u32 = 512;

// ATen partitions the original element count, before vectorizing loads.
// Both reduction widths saturate at THREADS before a split is possible.
fn partitions(capacity: u32, count: u32) -> u32 {
    reduction_blocks(capacity, 1, count.div_ceil(THREADS))
}

pub(super) struct Standardize<'a> {
    finish: CUfunction,
    split: Option<Split<'a>>,
}

struct Split<'a> {
    collect: CUfunction,
    merge: CUfunction,
    partials: Buffer<'a>,
    blocks: u32,
}

impl<'a> Standardize<'a> {
    pub(super) fn new(driver: &'a CudaDriver, module: CUmodule, count: u32) -> Result<Self> {
        let blocks = partitions(driver.thread_capacity_blocks(THREADS)?, count);
        if blocks == 1 || driver.optional_global_u32(module, "MlpStandardizeV2")? != Some(1) {
            return Ok(Self {
                finish: driver.get_function(module, "mlp_standardize")?,
                split: None,
            });
        }
        if blocks > THREADS {
            return Err("advantage partials exceed the final reduction block".into());
        }
        Ok(Self {
            finish: driver.get_function(module, "mlp_standardize_apply")?,
            split: Some(Split {
                collect: driver.get_function(module, "mlp_standardize_partials")?,
                merge: driver.get_function(module, "mlp_standardize_merge")?,
                partials: Buffer::matrix(driver, blocks, 4)?,
                blocks,
            }),
        })
    }

    pub(super) fn apply(&self, raw: &Buffer<'_>, output: &Buffer<'_>) -> Result<()> {
        let count = u32::try_from(raw.count)?;
        let run = |kernel, grid, buffers: &[&Buffer<'_>], sizes: &[u32]| {
            launch(
                raw.driver,
                kernel,
                CUstream::null(),
                grid,
                THREADS,
                buffers,
                sizes,
            )
        };
        let Some(plan) = &self.split else {
            return run(self.finish, 1, &[raw, output], &[count]);
        };
        run(plan.collect, plan.blocks, &[raw, &plan.partials], &[count])?;
        run(plan.merge, 1, &[&plan.partials], &[count, plan.blocks])?;
        run(
            self.finish,
            count.div_ceil(THREADS),
            &[raw, &plan.partials, output],
            &[count],
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn split_only_after_the_contiguous_reduction_saturates() {
        let capacity = 82 * (1536 / THREADS);
        assert_eq!(partitions(capacity, 6144), 1);
        assert_eq!(partitions(capacity, 130_560), 1);
        assert_eq!(partitions(capacity, 130_584), 16);
        assert_eq!(partitions(capacity, 196_608), 24);
        assert_eq!(partitions(8, 196_608), 8);
    }
}
