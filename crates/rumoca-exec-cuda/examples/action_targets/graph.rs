// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind a device-resident policy and its action gradient to checked targets.

use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CUmodule, CudaDriver, CudaGraph,
    CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U},
    CudaKernelStage,
};
use std::error::Error;

type Result<T> = std::result::Result<T, Box<dyn Error>>;
pub(crate) const BLOCK: u32 = 256;
// Five 32-bit counters followed by the clipping limit and projection gain.
pub(crate) const PROJECTION: usize = 7 * size_of::<u32>();
pub(crate) const PARTIAL: u32 = 1024;

pub(crate) struct Batch {
    pub(crate) rows: u32,
    pub(crate) loss: Ptr,
    pub(crate) scale: Ptr,
    pub(crate) action: Ptr,
    pub(crate) weight: Ptr,
    pub(crate) target: Ptr,
    pub(crate) norms: Ptr,
    pub(crate) state: Ptr,
    pub(crate) partial: Ptr,
}

impl Batch {
    pub(crate) fn graph<'d>(
        &self,
        driver: &'d CudaDriver,
        module: CUmodule,
        coordinates: u32,
        radius: f32,
    ) -> Result<CudaGraph<'d>> {
        if !radius.is_finite() || radius <= 0. {
            return Err("invalid action target radius".into());
        }
        let (addr, bytes) = driver.module_global(module, "rmc_projection_layout")?;
        let mut layout = [0_u8; 12];
        if bytes != layout.len() {
            return Err("invalid projection metadata".into());
        }
        driver.copy_bytes_d2h(&mut layout, addr)?;
        let expected = [1_u32, coordinates, PROJECTION as u32].map(u32::to_le_bytes);
        if layout != expected.as_flattened() {
            return Err("projection layout mismatch".into());
        }
        let cells = self
            .rows
            .checked_mul(coordinates)
            .filter(|&n| n > 0)
            .ok_or("invalid projection shape")?;
        let s = self.state;
        let tiles = PARTIAL.min(cells.div_ceil(BLOCK));
        let calls = [
            (
                "target_lengths",
                self.rows.div_ceil(BLOCK),
                BLOCK,
                vec![A(self.loss), A(self.norms), U(self.rows), A(s)],
            ),
            (
                "target_middle",
                2,
                512,
                vec![A(self.norms), U(self.rows), A(s)],
            ),
            ("target_limit", 1, 1, vec![A(s), F(3.)]),
            (
                "target_energy",
                tiles,
                BLOCK,
                vec![
                    A(self.loss),
                    A(self.scale),
                    A(self.norms),
                    U(cells),
                    A(s),
                    A(self.partial),
                ],
            ),
            (
                "target_gain",
                1,
                BLOCK,
                vec![A(self.partial), U(tiles), A(s), F(radius)],
            ),
            (
                "target_apply",
                cells.div_ceil(BLOCK),
                BLOCK,
                vec![
                    A(self.loss),
                    A(self.scale),
                    A(self.norms),
                    A(self.action),
                    U(cells),
                    A(s),
                    A(self.target),
                    A(self.weight),
                ],
            ),
        ];
        let order: Vec<_> = (0..calls.len()).collect();
        let mut stages = Vec::with_capacity(calls.len());
        for (i, (name, grid, block, args)) in calls.iter().enumerate() {
            stages.push(CudaKernelStage {
                function: driver.get_function(module, name)?,
                grid: [*grid, 1, 1],
                block: [*block, 1, 1],
                shared_bytes: 0,
                arguments: args,
                predecessors: &order[i.saturating_sub(1)..i],
            });
        }
        // SAFETY: The validated shapes match the generated operator ABI.
        // All scratch and outputs are allocated for this grid. Every stage
        // that consumes partials or summary data follows its producer.
        Ok(unsafe { driver.build_kernel_graph(&stages)? })
    }
}
