// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Per-feature ATen Reduce.cuh partitions for the two observation streams.

use super::{
    Buffer, CUfunction, CUmodule, CUstream, CudaDriver, Layout, Result, launch, reduction_blocks,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Partition {
    width: u32,
    workers: u32,
    threads: u32,
}

impl Partition {
    fn new(rows: u32, width: u32, capacity: impl FnOnce(u32) -> Result<u32>) -> Result<Self> {
        if !(1..=8192).contains(&rows) || !(2..128).contains(&width) {
            return Err("invalid per-step observation shape".into());
        }
        let vector = super::column_vector(width);
        let x = (1 << (width / vector).ilog2()).min(32);
        let y = (1 << rows.ilog2()).min(512 / (vector * x));
        let (workers, groups) = if rows < (y * 16).min(256) {
            (1, 1)
        } else {
            let grid = (width / vector).div_ceil(x);
            (
                y,
                reduction_blocks(capacity(x * y)?, grid, rows.div_ceil(y)),
            )
        };
        let threads = workers * groups;
        if threads > 512 {
            return Err("normalization exceeds the compiled per-feature workspace".into());
        }
        Ok(Self {
            width,
            workers,
            threads,
        })
    }
}

struct Split<'d> {
    collect: CUfunction,
    finish: CUfunction,
    buffer: Buffer<'d>,
}

pub(super) struct Columns<'d> {
    rows: u32,
    plans: [Partition; 2],
    split: Option<Split<'d>>,
}

impl<'d> Columns<'d> {
    pub(super) fn new(
        driver: &'d CudaDriver,
        module: CUmodule,
        rows: u32,
        layout: Layout,
    ) -> Result<Self> {
        let plan = |width| {
            Partition::new(rows, width, |block| {
                Ok(driver.thread_capacity_blocks(block)?)
            })
        };
        let plans = [plan(layout.actor)?, plan(layout.critic)?];
        let split = if plans.iter().any(|p| p.threads > 1) {
            Some(Split {
                collect: driver.get_function(module, "mlp_step_partials")?,
                finish: driver.get_function(module, "mlp_finish_step_statistics")?,
                buffer: Buffer::matrix(driver, 4, layout.actor.max(layout.critic))?,
            })
        } else {
            None
        };
        Ok(Self { rows, plans, split })
    }

    pub(super) fn collect<'b>(
        &'b self,
        observations: &'b Buffer<'d>,
        rows: u32,
        width: u32,
        direct: CUfunction,
    ) -> Result<(CUfunction, &'b Buffer<'d>)> {
        let plan = self
            .plans
            .iter()
            .find(|p| p.width == width)
            .ok_or("unplanned normalization width")?;
        if rows != self.rows || observations.count != (width * rows) as usize {
            return Err("invalid per-step normalization extent".into());
        }
        if plan.threads == 1 {
            return Ok((direct, observations));
        }
        let split = self
            .split
            .as_ref()
            .ok_or("missing normalization workspace")?;
        launch(
            observations.driver,
            split.collect,
            CUstream::null(),
            width,
            plan.threads,
            &[observations, &split.buffer],
            &[rows, plan.workers],
        )?;
        Ok((split.finish, &split.buffer))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn two_live_widths_cross_different_aten_thresholds() -> Result<()> {
        let plan = |n, w| Partition::new(n, w, |b| Ok(82 * (1536 / b)));
        assert_eq!(plan(16, 65)?.threads, 1);
        assert_eq!(plan(128, 65)?.workers, 1);
        assert_eq!(plan(128, 80)?.workers, 8);
        assert_eq!(
            plan(6144, 65)?,
            Partition {
                width: 65,
                workers: 16,
                threads: 384
            }
        );
        assert_eq!(
            plan(6144, 80)?,
            Partition {
                width: 80,
                workers: 8,
                threads: 384
            }
        );
        assert!(plan(8193, 65).is_err());
        for width in 2..128 {
            for rows in [1, 127, 128, 255, 256, 1023, 4095, 8192] {
                let p = plan(rows, width)?;
                assert!(p.workers.is_power_of_two() && p.threads.is_multiple_of(p.workers));
                assert!(p.threads <= 512);
            }
        }
        Ok(())
    }
}
