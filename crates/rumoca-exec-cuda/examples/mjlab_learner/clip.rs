// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay one network's gradient clipping with persistent reduction storage.

use super::{Buffer, Result, launch};
use rumoca_exec_cuda::{CUfunction, CUmodule, CUstream, CudaDriver};

const CHUNK: u32 = 65_536;
const BLOCK: u32 = 512;
const MAX_PARAMS: usize = 9;

pub(super) struct Clip<'a> {
    driver: &'a CudaDriver,
    sizes: Vec<u32>,
    stride: u32,
    partials: Buffer<'a>,
    norms: Buffer<'a>,
    total: Buffer<'a>,
    chunks: CUfunction,
    reduce: CUfunction,
    finish: CUfunction,
    scale: CUfunction,
}

impl<'a> Clip<'a> {
    pub(super) fn new(
        driver: &'a CudaDriver,
        module: CUmodule,
        params: &[&Buffer<'_>],
    ) -> Result<Self> {
        let n = params.len();
        if !(8..=MAX_PARAMS).contains(&n) || params.iter().any(|p| p.count == 0) {
            return Err("expected eight critic or nine actor gradient tensors".into());
        }
        let sizes = params
            .iter()
            .map(|p| u32::try_from(p.count))
            .collect::<std::result::Result<Vec<_>, _>>()?;
        let stride = sizes
            .iter()
            .copied()
            .max()
            .unwrap_or_default()
            .div_ceil(CHUNK);
        if stride > BLOCK {
            return Err("too many chunks for one gradient reduction block".into());
        }
        Ok(Self {
            driver,
            sizes,
            stride,
            partials: Buffer::matrix(driver, n.try_into()?, stride)?,
            norms: Buffer::matrix(driver, 1, n.try_into()?)?,
            total: Buffer::matrix(driver, 1, 1)?,
            chunks: driver.get_function(module, &format!("mlp_norm_chunks_{n}"))?,
            reduce: driver.get_function(module, "mlp_norm_tensors")?,
            finish: driver.get_function(module, "mlp_norm_total")?,
            scale: driver.get_function(module, &format!("mlp_clip_scale_{n}"))?,
        })
    }

    pub(super) fn run(
        &self,
        stream: CUstream,
        gradients: &[&Buffer<'_>],
        clipped: &[&Buffer<'_>],
    ) -> Result<()> {
        let n = self.sizes.len();
        for tensors in [gradients, clipped] {
            if tensors.len() != n
                || tensors
                    .iter()
                    .zip(&self.sizes)
                    .any(|(t, &size)| t.count != size as usize)
            {
                return Err("gradient clipping layout differs from its parameters".into());
            }
        }
        let mut args = [&self.partials; 2 * MAX_PARAMS + 1];
        args[..n].copy_from_slice(gradients);
        let count = u32::try_from(n)?;
        let blocks = count * self.stride;
        launch(
            self.driver,
            self.chunks,
            stream,
            blocks,
            BLOCK,
            &args[..=n],
            &self.sizes,
        )?;
        launch(
            self.driver,
            self.reduce,
            stream,
            count,
            BLOCK,
            &[&self.partials, &self.norms],
            &[self.stride],
        )?;
        launch(
            self.driver,
            self.finish,
            stream,
            1,
            32,
            &[&self.norms, &self.total],
            &[count],
        )?;
        args[n..2 * n].copy_from_slice(clipped);
        args[2 * n] = &self.total;
        launch(
            self.driver,
            self.scale,
            stream,
            blocks,
            BLOCK,
            &args[..=2 * n],
            &self.sizes,
        )
    }
}
