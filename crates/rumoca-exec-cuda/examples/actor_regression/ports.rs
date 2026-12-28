// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the device ABI before any transfer. All indices and signed
//! permutations come from the same reference task as the samples.

use super::{
    Ptr, Result,
    network::Network,
    storage::{Batch, Inputs, Schedule, Storage},
};
use rumoca_exec_cuda::{CUstream, CudaDriver};

pub(super) const REGIONS: usize = 19;
const INPUTS: usize = 15;

#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct Region {
    pub(super) address: Ptr,
    pub(super) bytes: usize,
}

pub(super) struct Workspace {
    pub(super) store: Storage,
    regions: [Region; REGIONS],
}

struct Interface<'d> {
    driver: &'d CudaDriver,
    regions: Vec<Region>,
}

impl Interface<'_> {
    fn bind(&mut self, address: Ptr, bytes: usize) -> Ptr {
        self.regions.push(Region { address, bytes });
        address
    }

    fn allocate(&mut self, bytes: usize) -> Result<Ptr> {
        Ok(self.bind(self.driver.alloc_bytes(bytes)?, bytes))
    }
}

impl Workspace {
    pub(super) fn new(
        driver: &CudaDriver,
        net: &Network,
        rows: u32,
        plan: Schedule,
    ) -> Result<Self> {
        let mut io = Interface {
            driver,
            regions: Vec::with_capacity(REGIONS),
        };
        let n = rows as usize;
        let h = net.history as usize;
        let g = net.goals as usize;
        let a = net.actions as usize;
        let steps = plan.steps as usize;
        let history = Inputs {
            pool: io.allocate(2 * n * h)?,
            map: io.allocate(4 * h)?,
        };
        let goals = Inputs {
            pool: io.allocate(2 * n * g)?,
            map: io.allocate(4 * g)?,
        };
        let data = Batch {
            reuse_pool: None,
            history,
            goals,
            ids: io.allocate(4 * steps * plan.batch as usize)?,
            rates: io.allocate(4 * steps)?,
            completed: io.allocate(4)?,
            weight: io.allocate(4 * n)?,
            paired: io.allocate(4 * n)?,
            target: io.allocate(4 * n * a)?,
            scale: io.allocate(4 * a)?,
            mirror: io.allocate(4 * a)?,
        };
        let store = Storage::allocate(driver, net, data, plan, None)?;
        driver.copy_bytes_h2d(store.state, &[0; 24])?;
        // In-place optimizer state in the graph, distinct inputs and
        // outputs for the foreign caller. Leave ownership with the caller.
        for _ in 0..2 {
            for address in [store.params, store.first, store.second] {
                io.bind(address, net.parameters as usize * 4);
            }
        }
        io.bind(store.losses, steps * 4);
        let regions = io.regions.try_into().map_err(|_| "bad actor port count")?;
        Ok(Self { store, regions })
    }

    pub(super) fn validate(&self, buffers: &[Region; REGIONS]) -> Result<()> {
        for (i, (&our, &their)) in self.regions.iter().zip(buffers).enumerate() {
            if their.address == 0
                || their.bytes != our.bytes
                || their.address.checked_add(their.bytes as u64).is_none()
            {
                return Err(format!(
                    "port {i} requires {} device bytes, got {their:?}",
                    our.bytes
                )
                .into());
            }
        }
        Ok(())
    }

    /// # Safety
    /// The owner keeps all regions live until the stream consumes them.
    /// The graph addresses the allocation layout created by this workspace.
    pub(super) unsafe fn enqueue(
        &self,
        driver: &CudaDriver,
        graph: &rumoca_exec_cuda::CudaGraph<'_>,
        stream: CUstream,
        buffers: &[Region; REGIONS],
    ) -> Result<()> {
        // SAFETY: the ABI has been checked before submission, inputs
        // precede graph consumption and outputs follow all reads.
        unsafe {
            for (dst, src) in self.regions.iter().zip(buffers).take(INPUTS) {
                driver.copy_external_async(dst.address, src.address, dst.bytes, stream)?;
            }
            graph.enqueue(stream)?;
            for (src, dst) in self.regions.iter().zip(buffers).skip(INPUTS) {
                driver.copy_external_async(dst.address, src.address, dst.bytes, stream)?;
            }
        }
        Ok(())
    }
}
