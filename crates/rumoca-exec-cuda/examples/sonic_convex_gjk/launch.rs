// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the convex queue grid and its Modelica call frames together.

use crate::Result;
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CudaDriver, CudaError, CudaFrameUse, CudaKernelArgument as Arg,
};

const FRAMED: &str = "SonicConvexPairContactsFramed";
pub(crate) const LEGACY: &str = "SonicConvexPairContacts";
const BLOCK: u32 = 64;

pub(crate) struct Launch {
    grid: (u32, u32),
    frames: Option<CUdeviceptr>,
}

impl Launch {
    pub(crate) fn bind(device: &CudaDriver, module: CUmodule, rows: u32) -> Result<Self> {
        const CUDA_ERROR_NOT_FOUND: i32 = 500;
        match device.get_function(module, FRAMED) {
            Ok(_) => {}
            Err(CudaError::ToolFailed {
                code: CUDA_ERROR_NOT_FOUND,
                ..
            }) => {
                device.get_function(module, LEGACY)?;
                return Ok(Self {
                    grid: (rows.div_ceil(BLOCK), BLOCK),
                    frames: None,
                });
            }
            Err(error) => return Err(error.into()),
        }
        let pool = device.bind_frames(
            module,
            "SonicConvexFrameBytes",
            rows,
            crate::resident_limits::frame_budget()?,
            CudaFrameUse::GridStride { threads: BLOCK },
        )?;
        Ok(Self {
            grid: pool.grid().ok_or("missing convex worker grid")?,
            frames: Some(pool.address()),
        })
    }

    pub(crate) fn entry(&self) -> &'static str {
        if self.frames.is_some() {
            FRAMED
        } else {
            LEGACY
        }
    }

    pub(crate) fn dimensions(&self) -> ([u32; 3], [u32; 3], u32) {
        ([self.grid.0, 1, 1], [self.grid.1, 1, 1], 0)
    }

    pub(crate) fn arguments(&self, base: &[Arg], (first, second): (i32, i32)) -> Vec<Arg> {
        let mut args = base.to_vec();
        args.extend([Arg::Unsigned(first as u32), Arg::Unsigned(second as u32)]);
        args.extend(self.frames.map(Arg::Address));
        args
    }
}
