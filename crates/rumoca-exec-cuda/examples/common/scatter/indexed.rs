// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! List construction inside the producer, followed by one publication kernel.

use super::initialize;
use crate::Result;
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraphStage};
use std::ptr;

const BLOCK: u32 = 128;

pub(super) struct Indexed {
    producer: [u64; 4],
    destination: CUdeviceptr,
    publish: CUfunction,
    blocks: u32,
}

impl Indexed {
    pub(super) fn new(
        device: &CudaDriver,
        module: CUmodule,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let packed = pack_layout(records, destinations)?;
        let active = destinations.min(records);
        let publish = device.get_function(module, "rumoca_binned_publish_indexed")?;
        let resident = u32::try_from(device.resident_blocks(publish, BLOCK)?)?;
        if resident == 0 {
            return Err("no resident blocks for indexed scatter".into());
        }
        let nodes = device.alloc_bytes(records * 8)?;
        let heads = initialize(device, destinations + active, 4, 0xff)?;
        // The third counter is a sticky invalid-input flag. Only the
        // reservation and active counts reset between launches.
        let count = initialize(device, 3, 4, 0)?;
        Ok(Self {
            producer: [nodes, heads, count, packed],
            destination,
            publish,
            blocks: (active as u32).div_ceil(BLOCK).min(resident),
        })
    }

    pub(super) fn producer(&self) -> [u64; 4] {
        self.producer
    }

    pub(super) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        [0, 4].map(|offset| CudaGraphStage::Fill {
            destination: self.producer[2] + offset,
            byte: 0,
            bytes: 4,
            predecessors: &[],
        })
    }

    pub(super) fn enqueue(&self, device: &CudaDriver, stream: CUstream) -> Result<()> {
        let mut descriptor = self.producer;
        let mut out = self.destination;
        let mut args = [
            ptr::from_mut(&mut descriptor).cast(),
            ptr::from_mut(&mut out).cast(),
        ];
        device.in_context(|| {
            // Capture copies the descriptor. The graph retains all three
            // allocations and the destination until synchronization.
            unsafe {
                device.enqueue_kernel(
                    self.publish,
                    [self.blocks, 1, 1],
                    [BLOCK, 1, 1],
                    stream,
                    &mut args,
                    "publish indexed scatter",
                )
            }
        })?;
        Ok(())
    }
}

fn pack_layout(records: usize, destinations: usize) -> Result<u64> {
    if records == 0 || destinations == 0 {
        return Err("indexed scatter needs nonempty storage".into());
    }
    let capacity = i32::try_from(records)? as u64;
    let extent = i32::try_from(destinations)? as u64;
    Ok(capacity | (extent << 32))
}

#[cfg(test)]
mod tests {
    use super::pack_layout;

    #[test]
    fn indexed_layout_keeps_signed_slot_and_destination_limits() {
        assert_eq!(pack_layout(513, 61).unwrap(), (61_u64 << 32) | 513);
        for invalid in [0, i32::MAX as usize + 1] {
            assert!(pack_layout(invalid, 1).is_err());
            assert!(pack_layout(1, invalid).is_err());
        }
    }
}
