// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the convex queue grid and its Modelica call frames together.

use crate::Result;
use rumoca_exec_cuda::{CUdeviceptr, CUmodule, CudaDriver, CudaError, CudaKernelArgument as Arg};

const FRAMED: &str = "SonicConvexPairContactsFramed";
const LEGACY: &str = "SonicConvexPairContacts";
const BLOCK: u32 = 64;

struct Layout {
    blocks: u32,
    bytes: usize,
}

impl Layout {
    fn fit(rows: u32, frame: usize, budget: usize) -> Result<Self> {
        if rows == 0 || frame == 0 || !frame.is_multiple_of(8) {
            return Err("invalid convex queue or Modelica frame stride".into());
        }
        let per_block = frame
            .checked_mul(BLOCK as usize)
            .ok_or("frame block overflow")?;
        let blocks = (rows.div_ceil(BLOCK) as usize).min(budget / per_block);
        let blocks = u32::try_from(blocks)?;
        if blocks == 0 {
            return Err(format!("no valid convex grid for {rows} rows, {frame} bytes per frame, {budget} bytes available").into());
        }
        let stride = blocks
            .checked_mul(BLOCK)
            .ok_or("convex grid stride overflow")?;
        (rows - 1)
            .checked_add(stride)
            .ok_or("convex queue index overflow")?;
        Ok(Self {
            blocks,
            bytes: blocks as usize * per_block,
        })
    }
}

fn budget_bytes() -> Result<usize> {
    let mib = match std::env::var("RUMOCA_SONIC_CONVEX_MIB") {
        Ok(value) => value.parse::<usize>()?,
        Err(std::env::VarError::NotPresent) => 2048,
        Err(error) => return Err(error.into()),
    };
    mib.checked_mul(1 << 20)
        .ok_or_else(|| "convex scratch budget overflow".into())
}

pub(super) struct Launch {
    blocks: u32,
    frames: Option<CUdeviceptr>,
}

impl Launch {
    pub(super) fn bind(device: &CudaDriver, module: CUmodule, rows: u32) -> Result<Self> {
        const CUDA_ERROR_NOT_FOUND: i32 = 500;
        match device.get_function(module, FRAMED) {
            Ok(_) => {}
            Err(CudaError::ToolFailed {
                code: CUDA_ERROR_NOT_FOUND,
                ..
            }) => {
                device.get_function(module, LEGACY)?;
                return Ok(Self {
                    blocks: rows.div_ceil(BLOCK),
                    frames: None,
                });
            }
            Err(error) => return Err(error.into()),
        }
        let (address, size) = device.module_global(module, "SonicConvexFrameBytes")?;
        let mut bytes = [0; 8];
        if size != bytes.len() {
            return Err("invalid convex frame size descriptor".into());
        }
        device.copy_bytes_d2h(&mut bytes, address)?;
        let stride = usize::try_from(u64::from_le_bytes(bytes))?;
        let layout = Layout::fit(rows, stride, budget_bytes()?)?;
        let frames = device.alloc_bytes(layout.bytes)?;
        println!(
            "Convex scratch: {} workers × {stride} bytes = {} bytes",
            layout.blocks * BLOCK,
            layout.bytes
        );
        Ok(Self {
            blocks: layout.blocks,
            frames: Some(frames),
        })
    }

    pub(super) fn entry(&self) -> &'static str {
        if self.frames.is_some() {
            FRAMED
        } else {
            LEGACY
        }
    }

    pub(super) fn dimensions(&self) -> ([u32; 3], [u32; 3], u32) {
        ([self.blocks, 1, 1], [BLOCK, 1, 1], 0)
    }

    pub(super) fn arguments(&self, base: &[Arg], (first, second): (i32, i32)) -> Vec<Arg> {
        let mut args = base.to_vec();
        args.extend([Arg::Unsigned(first as u32), Arg::Unsigned(second as u32)]);
        args.extend(self.frames.map(Arg::Address));
        args
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frame_grid_is_bounded_and_covers_queue_once() {
        for rows in [1, 63, 64, 65, 1024, 35_424] {
            for budget in [512, 1023, 1024, 32_768] {
                let layout = Layout::fit(rows, 8, budget).unwrap();
                let stride = (layout.blocks * BLOCK) as usize;
                assert_eq!(layout.bytes, stride * 8);
                assert!(layout.bytes <= budget);
                assert_eq!(
                    stride,
                    (rows.div_ceil(BLOCK) as usize).min(budget / 512) * 64
                );
                let mut visits = vec![0; rows as usize];
                for worker in 0..stride {
                    for row in (worker..visits.len()).step_by(stride) {
                        visits[row] += 1;
                    }
                }
                assert!(visits.iter().all(|&count| count == 1));
            }
        }
    }

    #[test]
    fn invalid_frame_grids_do_not_issue_a_launch() {
        for (rows, frame, budget) in [
            (1, 0, 512),
            (0, 8, 512),
            (1, 9, 1024),
            (1, 8, 511),
            (1, usize::MAX - 7, usize::MAX),
            (u32::MAX, 8, usize::MAX),
            (u32::MAX, 8, 512),
        ] {
            assert!(Layout::fit(rows, frame, budget).is_err());
        }
    }
}
