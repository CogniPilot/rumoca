// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Each network owns its running statistics. RSL-RL updates them only
//! after the final minibatch, using the unshuffled rollout observations.

use super::{Buffer, INPUTS, Result, launch};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};
use std::{fs, path::Path};

// Match the reduction partition in ATen's setReduceConfig. The parenthesization
// of the FP32 sums depends on both the tensor layout and the device capacity.
pub(super) fn reduction_blocks(capacity: u32, grid: u32, values_per_thread: u32) -> u32 {
    if values_per_thread < 256 || grid > capacity {
        return 1;
    }
    capacity.div_ceil(grid).clamp(
        values_per_thread.div_ceil(256),
        values_per_thread.div_ceil(16),
    )
}

pub(super) struct Statistics<'a> {
    finish: CUfunction,
    partials: Option<(CUfunction, Buffer<'a>, u32)>,
}

impl<'a> Statistics<'a> {
    pub(super) fn new(driver: &'a CudaDriver, module: CUmodule, rows: u32) -> Result<Self> {
        // Each of the 128 reference threads loads four adjacent channels.
        // All 32 channels fit in one output tile with 16 row groups.
        let blocks = reduction_blocks(driver.thread_capacity_blocks(128)?, 1, rows.div_ceil(16));
        let split = blocks > 1 && driver.optional_global_u32(module, "MlpStatisticsV2")? == Some(1);
        let (finish, partials) = if split {
            let kernel = driver.get_function(module, "mlp_statistics_partials")?;
            let buffer = Buffer::matrix(driver, blocks, INPUTS[0] * 4)?;
            ("mlp_merge_statistics", Some((kernel, buffer, blocks)))
        } else {
            ("mlp_update_statistics", None)
        };
        Ok(Self {
            finish: driver.get_function(module, finish)?,
            partials,
        })
    }

    pub(super) fn collect<'b>(&'b self, x: &'b Buffer<'a>, rows: u32) -> Result<&'b Buffer<'a>> {
        if let Some((kernel, buffer, blocks)) = &self.partials {
            launch(
                x.driver,
                *kernel,
                CUstream::null(),
                *blocks,
                512,
                &[x, buffer],
                &[rows],
            )?;
            Ok(buffer)
        } else {
            Ok(x)
        }
    }
}

pub(super) struct Normalizer<'a> {
    pub(super) mean: Buffer<'a>,
    pub(super) deviation: Buffer<'a>,
    variance: Buffer<'a>,
    count: Buffer<'a>,
}

impl<'a> Normalizer<'a> {
    pub(super) fn initial(driver: &'a CudaDriver, width: u32) -> Result<Self> {
        let feature = || Buffer::matrix(driver, 1, width);
        let result = Self {
            mean: feature()?,
            deviation: feature()?,
            variance: feature()?,
            count: Buffer::matrix(driver, 1, 2)?,
        };
        result.reset()?;
        Ok(result)
    }

    pub(super) fn reset(&self) -> Result<()> {
        let driver = self.mean.driver;
        for (tensor, value) in [
            (&self.mean, 0.0f32),
            (&self.deviation, 1.0),
            (&self.variance, 1.0),
        ] {
            driver.copy_h2d(tensor.data, &vec![value; tensor.count])?;
        }
        driver.copy_bytes_h2d(self.count.data, &0i64.to_le_bytes())?;
        Ok(())
    }

    pub(super) fn update(
        &self,
        stats: &Statistics<'_>,
        observations: &Buffer<'_>,
        rows: u32,
    ) -> Result<()> {
        let sizes = [rows, stats.partials.as_ref().map_or(0, |p| p.2)];
        launch(
            self.mean.driver,
            stats.finish,
            CUstream::null(),
            1,
            512,
            &[
                observations,
                &self.mean,
                &self.variance,
                &self.deviation,
                &self.count,
            ],
            &sizes[..if stats.partials.is_some() { 2 } else { 1 }],
        )
    }

    pub(super) fn audit(&self, rows: u32) -> Result<()> {
        let mut count = [0u8; 8];
        self.count
            .driver
            .copy_bytes_d2h(&mut count, self.count.data)?;
        if i64::from_le_bytes(count) != i64::from(rows) {
            return Err("incomplete observation update".into());
        }
        for field in [&self.mean, &self.deviation, &self.variance] {
            let mut values = vec![0.0f32; field.count];
            field.driver.copy_d2h(&mut values, field.data)?;
            if values
                .iter()
                .any(|&v| !v.is_finite() || (field.data != self.mean.data && v < 0.0))
            {
                return Err("invalid observation statistics".into());
            }
        }
        Ok(())
    }

    pub(super) fn verify(&self, dir: &Path, network: &str, rows: u32) -> Result<()> {
        self.mean.verify(dir, &format!("{network}_mean"))?;
        self.variance.verify(dir, &format!("{network}_var"))?;
        self.deviation.verify(dir, &format!("{network}_std"))?;
        let path = dir.join(format!("{network}_count.bin"));
        let expected = fs::read(&path)?;
        let mut actual = [0u8; 8];
        self.count
            .driver
            .copy_bytes_d2h(&mut actual, self.count.data)?;
        if expected != actual || i64::from_le_bytes(actual) != i64::from(rows) {
            return Err(format!("{}: expected {rows} observations", path.display()).into());
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::reduction_blocks;

    #[test]
    fn scalar_and_column_reductions_use_the_reference_partition() {
        assert_eq!(reduction_blocks(984, 1, 768 / 16), 1);
        assert_eq!(reduction_blocks(984, 1, 255), 1);
        assert_eq!(reduction_blocks(984, 1, 256), 16);
        assert_eq!(reduction_blocks(984, 1, 6144 / 16), 24);
        assert_eq!(reduction_blocks(984, 1, 196608 / 16), 768);
        assert_eq!(reduction_blocks(246, 1, 196608 / 512), 24);
        assert_eq!(reduction_blocks(246, 512, 512), 1);
        assert_eq!(reduction_blocks(246, 4, 49152 / 4), 62);
    }
}
