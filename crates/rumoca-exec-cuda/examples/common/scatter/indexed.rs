// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Indexed lists or unordered atomic accumulation directly in the producer.

use super::initialize;
use crate::Result;
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraphStage};
use std::ptr;

const BLOCK: u32 = 128;

pub(super) struct Indexed {
    producer: [u64; 4],
    publication: Option<Publication>,
}

struct Publication {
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
            publication: Some(Publication {
                destination,
                publish,
                blocks: (active as u32).div_ceil(BLOCK).min(resident),
            }),
        })
    }

    pub(super) fn atomic(
        device: &CudaDriver,
        module: CUmodule,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        if device.optional_global_u32(module, "RumocaIndexedScatterAtomicVersion")? != Some(1) {
            return Err("producer does not support atomic indexed scatter version 1".into());
        }
        let packed = atomic_layout(records, destination, destinations)?;
        // Keep the normal reset and sticky invalid flag. No list storage or
        // publication is needed when each producer adds directly to the seed.
        let count = initialize(device, 3, 4, 0)?;
        Ok(Self {
            producer: [destination, 0, count, packed],
            publication: None,
        })
    }

    pub(super) fn is_atomic(&self) -> bool {
        self.publication.is_none()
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
        let Some(publication) = &self.publication else {
            return Ok(());
        };
        let mut descriptor = self.producer;
        let mut out = publication.destination;
        let mut args = [
            ptr::from_mut(&mut descriptor).cast(),
            ptr::from_mut(&mut out).cast(),
        ];
        device.in_context(|| {
            // Capture copies the descriptor. The graph retains all three
            // allocations and the destination until synchronization.
            unsafe {
                device.enqueue_kernel(
                    publication.publish,
                    [publication.blocks, 1, 1],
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

fn atomic_layout(records: usize, destination: CUdeviceptr, destinations: usize) -> Result<u64> {
    if destination == 0 || !destination.is_multiple_of(8) {
        return Err("atomic scatter needs an aligned destination in the node field".into());
    }
    // Keep the validated destination extent. A zero low word selects atomics.
    Ok(pack_layout(records, destinations)? & !u64::from(u32::MAX))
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
    use super::{atomic_layout, pack_layout};

    #[test]
    fn atomic_layout_uses_zero_capacity_and_checked_output_extent() {
        assert_eq!(atomic_layout(513, 8, 61).unwrap(), 61_u64 << 32);
        assert!(atomic_layout(1, 0, 1).is_err());
        assert!(atomic_layout(1, 4, 1).is_err());
        assert!(atomic_layout(1, 8, 0).is_err());
        assert!(atomic_layout(1, 8, i32::MAX as usize + 1).is_err());
    }

    #[test]
    fn indexed_layout_keeps_signed_slot_and_destination_limits() {
        assert_eq!(pack_layout(513, 61).unwrap(), (61_u64 << 32) | 513);
        for invalid in [0, i32::MAX as usize + 1] {
            assert!(pack_layout(invalid, 1).is_err());
            assert!(pack_layout(1, invalid).is_err());
        }
    }
}
