// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Dense producer prefix, with one linked list per scalar destination.

use super::initialize;
use crate::Result;
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraphStage};
use std::ptr;

const BLOCK: u32 = 128;

/// By-value arguments shared by the indexing and publication kernels.
#[derive(Clone, Copy)]
#[repr(C)]
struct Buffers {
    keys: CUdeviceptr,
    values: CUdeviceptr,
    count: CUdeviceptr,
    heads: CUdeviceptr,
    next: CUdeviceptr,
    runs: CUdeviceptr,
    active: CUdeviceptr,
    destination: CUdeviceptr,
    capacity: u32,
    destinations: u32,
}

pub(super) struct Direct {
    buffers: Buffers,
    index: (CUfunction, u32),
    publish: (CUfunction, u32),
}

impl Direct {
    pub(super) fn new(
        device: &CudaDriver,
        module: CUmodule,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        // Both the producer's atomic counter and its key index are signed.
        let capacity = i32::try_from(records)? as u32;
        let extent = i32::try_from(destinations)? as u32;
        if capacity == 0 || extent == 0 {
            return Err("direct scatter needs nonempty storage".into());
        }
        let bind = |name, items: u32| -> Result<(CUfunction, u32)> {
            let kernel = device.get_function(module, name)?;
            let resident = u32::try_from(device.resident_blocks(kernel, BLOCK)?)?;
            if resident == 0 {
                return Err(format!("no resident blocks for {name}").into());
            }
            Ok((kernel, items.div_ceil(BLOCK).min(resident)))
        };
        Ok(Self {
            index: bind("rumoca_binned_index", capacity)?,
            publish: bind("rumoca_binned_publish_direct", extent.min(capacity))?,
            buffers: Buffers {
                keys: device.alloc_bytes(records * 8)?,
                values: device.alloc_bytes(records * 4)?,
                count: initialize(device, 1, 4, 0)?,
                heads: initialize(device, destinations, 4, 0xff)?,
                next: device.alloc_bytes(records * 4)?,
                runs: initialize(device, 1, 4, 0)?,
                active: device.alloc_bytes(destinations.min(records) * 4)?,
                destination,
                capacity,
                destinations: extent,
            },
        })
    }

    pub(super) fn producer(&self) -> [u64; 4] {
        let b = self.buffers;
        [b.keys, b.values, b.count, b.capacity.into()]
    }

    pub(super) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        let b = self.buffers;
        [
            CudaGraphStage::Fill {
                destination: b.runs,
                byte: 0,
                bytes: 4,
                predecessors: &[],
            },
            CudaGraphStage::Fill {
                destination: b.count,
                byte: 0,
                bytes: 4,
                predecessors: &[],
            },
        ]
    }

    pub(super) fn enqueue(&self, device: &CudaDriver, stream: CUstream) -> Result<()> {
        let mut b = self.buffers;
        let mut args = [ptr::from_mut(&mut b).cast()];
        device.in_context(|| {
            for ((kernel, blocks), operation) in [
                (self.index, "index binned contributions"),
                (self.publish, "publish binned contributions"),
            ] {
                // The driver copies the descriptor at capture. Its device
                // buffers are owned by the replay through synchronization.
                unsafe {
                    device.enqueue_kernel(
                        kernel,
                        [blocks, 1, 1],
                        [BLOCK, 1, 1],
                        stream,
                        &mut args,
                        operation,
                    )?;
                }
            }
            Ok(())
        })
    }
}
