// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Each network owns its running statistics. RSL-RL updates them only
//! after the final minibatch, using the unshuffled rollout observations.

use super::{Buffer, INPUTS, Result, launch};
use rumoca_exec_cuda::{CUfunction, CUstream, CudaDriver};
use std::{fs, path::Path};

pub(super) struct Normalizer<'a> {
    pub(super) mean: Buffer<'a>,
    pub(super) deviation: Buffer<'a>,
    variance: Buffer<'a>,
    count: Buffer<'a>,
}

impl<'a> Normalizer<'a> {
    pub(super) fn initial(driver: &'a CudaDriver) -> Result<Self> {
        let feature = |initial: f32| -> Result<Buffer<'a>> {
            let tensor = Buffer::matrix(driver, 1, INPUTS[0])?;
            driver.copy_h2d(tensor.data, &[initial; INPUTS[0] as usize])?;
            Ok(tensor)
        };
        let count = Buffer::matrix(driver, 1, 2)?;
        driver.copy_bytes_h2d(count.data, &0i64.to_le_bytes())?;
        Ok(Self {
            mean: feature(0.0)?,
            deviation: feature(1.0)?,
            variance: feature(1.0)?,
            count,
        })
    }

    pub(super) fn update(
        &self,
        kernel: CUfunction,
        observations: &Buffer<'_>,
        rows: u32,
    ) -> Result<()> {
        launch(
            self.mean.driver,
            kernel,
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
            &[rows],
        )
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
