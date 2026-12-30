// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind scratch storage to the frame stride published by the loaded CUDA module.

use super::{CUdeviceptr, CUmodule, CudaDriver, CudaError};

/// A persistent frame belongs to one item for the entire graph. A grid-stride
/// kernel may instead reuse a worker's private frame on successive items.
#[derive(Clone, Copy)]
pub enum CudaFrameUse {
    PerItem,
    GridStride {
        threads: u32,
    },
    /// Independent grid-stride workers without warp collectives. Spread the
    /// available frames over up to one resident wave of single-warp blocks.
    Independent {
        resident_blocks: u32,
    },
}

struct Layout {
    count: u32,
    bytes: usize,
    grid: Option<(u32, u32)>,
}

fn invalid(message: impl Into<String>) -> CudaError {
    CudaError::InvalidInput {
        operation: "bind CUDA frame pool",
        message: message.into(),
    }
}

impl Layout {
    fn fit(
        items: u32,
        frame: usize,
        budget: usize,
        usage: CudaFrameUse,
    ) -> Result<Self, CudaError> {
        if items == 0 || frame == 0 || !frame.is_multiple_of(8) {
            return Err(invalid(
                "expected nonzero items and an 8-byte aligned frame stride",
            ));
        }
        let (count, grid) = match usage {
            CudaFrameUse::PerItem => (items, None),
            CudaFrameUse::GridStride { threads } => Self::workers(items, budget / frame, threads)?,
            CudaFrameUse::Independent { resident_blocks } => {
                if resident_blocks == 0 {
                    return Err(invalid("no resident CUDA blocks"));
                }
                let wave = resident_blocks as usize;
                let slots = (budget / frame).min(wave.saturating_mul(32));
                let lanes = (slots.min(items as usize) / wave).clamp(1, 32);
                Self::workers(items, slots, 1 << lanes.ilog2())?
            }
        };
        let bytes = frame
            .checked_mul(count as usize)
            .ok_or_else(|| invalid("frame pool size overflow"))?;
        if count == 0 || bytes > budget {
            return Err(invalid(format!(
                "cannot fit {items} items at {frame} bytes per frame in {budget} bytes"
            )));
        }
        Ok(Self { count, bytes, grid })
    }

    fn workers(
        items: u32,
        slots: usize,
        threads: u32,
    ) -> Result<(u32, Option<(u32, u32)>), CudaError> {
        if !(1..=1024).contains(&threads) {
            return Err(invalid("invalid one-dimensional CUDA block size"));
        }
        let capacity = slots / threads as usize;
        let blocks = capacity.min(items.div_ceil(threads) as usize) as u32;
        let stride = blocks
            .checked_mul(threads)
            .ok_or_else(|| invalid("grid stride overflow"))?;
        (items - 1)
            .checked_add(stride)
            .ok_or_else(|| invalid("grid index overflow"))?;
        Ok((stride, Some((blocks, threads))))
    }
}

/// A device allocation and the grid that may address it. Storage follows
/// the driver's context lifetime, as with other resident graph arguments.
pub struct CudaFramePool {
    address: CUdeviceptr,
    layout: Layout,
}

impl CudaFramePool {
    pub fn address(&self) -> CUdeviceptr {
        self.address
    }

    /// Returns the grid and block widths for grid-stride deployments.
    pub fn grid(&self) -> Option<(u32, u32)> {
        self.layout.grid
    }
}

impl CudaDriver {
    /// Read the compiled 64-bit stride before constructing the allocation.
    /// No host estimate or fallback is valid if the descriptor is absent.
    pub fn bind_frames(
        &self,
        module: CUmodule,
        symbol: &str,
        items: u32,
        budget: usize,
        usage: CudaFrameUse,
    ) -> Result<CudaFramePool, CudaError> {
        let (address, size) = self
            .module_global(module, symbol)
            .map_err(|err| invalid(format!("missing {symbol}, rebuild the cubin ({err})")))?;
        let mut bytes = [0; 8];
        if size != bytes.len() {
            return Err(invalid(format!("invalid {symbol} descriptor size {size}")));
        }
        self.copy_bytes_d2h(&mut bytes, address)?;
        let stride = usize::try_from(u64::from_le_bytes(bytes))
            .map_err(|_| invalid("frame stride overflow"))?;
        let layout = Layout::fit(items, stride, budget, usage)?;
        let address = self.alloc_bytes(layout.bytes)?;
        println!(
            "CUDA frames {symbol}: {} × {stride} bytes = {} bytes",
            layout.count, layout.bytes
        );
        Ok(CudaFramePool { address, layout })
    }
}

#[cfg(test)]
mod tests {
    use super::{CudaFrameUse::*, Layout};

    #[test]
    fn per_item_frames_never_share_storage() {
        for items in [1, 369, 8192] {
            let bytes = items as usize * 96;
            let layout = Layout::fit(items, 96, bytes, PerItem).unwrap();
            assert_eq!(layout.count, items);
            assert_eq!(layout.bytes, bytes);
            assert!(layout.grid.is_none());
            assert!(Layout::fit(items, 96, bytes - 1, PerItem).is_err());
        }
    }

    #[test]
    fn worker_pool_bounds_the_grid_and_covers_every_item_once() {
        for items in [1, 63, 64, 65, 1024, 35_424] {
            for budget in [512, 1023, 1024, 32_768] {
                let layout = Layout::fit(items, 8, budget, GridStride { threads: 64 }).unwrap();
                let (blocks, threads) = layout.grid.unwrap();
                let stride = (blocks * threads) as usize;
                assert_eq!(layout.bytes, stride * 8);
                assert!(layout.bytes <= budget);
                assert_eq!(
                    blocks as usize,
                    (items.div_ceil(64) as usize).min(budget / 512)
                );
                assert_full_coverage(stride, items as usize);
            }
        }
    }

    #[test]
    fn independent_workers_spread_limited_frames_and_reuse_each_slot() {
        let usage = Independent {
            resident_blocks: 96,
        };
        for items in [1, 63, 160, 1_027, 819_200] {
            for slots in [1, 96, 473, 20_000] {
                let layout = Layout::fit(items, 512, slots * 512, usage).unwrap();
                let (blocks, threads) = layout.grid.unwrap();
                assert!(threads.is_power_of_two() && threads <= 32);
                assert!(blocks >= 96.min(items).min(slots as u32));
                assert_eq!(layout.count, blocks * threads);
                assert!(layout.bytes <= slots.min(96 * 32) * 512);
                assert_full_coverage(layout.count as usize, items as usize);
            }
        }
        assert!(Layout::fit(100, 512, 511, usage).is_err());
        assert!(Layout::fit(100, 8, 800, Independent { resident_blocks: 0 }).is_err());
        assert!(Layout::fit(u32::MAX, 8, 8, usage).is_ok());
        assert!(Layout::fit(u32::MAX, 8, 16, usage).is_err());
    }

    fn assert_full_coverage(stride: usize, items: usize) {
        let mut visits = vec![0; items];
        for worker in 0..stride {
            for row in (worker..items).step_by(stride) {
                visits[row] += 1;
            }
        }
        assert!(visits.iter().all(|&count| count == 1));
    }

    #[test]
    fn invalid_frames_and_launch_arithmetic_fail_before_allocation() {
        for usage in [PerItem, GridStride { threads: 64 }] {
            for (items, frame) in [(1, 0), (0, 8), (1, 9), (2, usize::MAX - 7)] {
                assert!(Layout::fit(items, frame, usize::MAX, usage).is_err());
            }
        }
        for (items, budget, threads) in [
            (1, 512, 0),
            (1, usize::MAX, 1025),
            (1, 511, 64),
            (u32::MAX, usize::MAX, 64),
            (u32::MAX, 512, 64),
        ] {
            assert!(Layout::fit(items, 8, budget, GridStride { threads }).is_err());
        }
    }
}
