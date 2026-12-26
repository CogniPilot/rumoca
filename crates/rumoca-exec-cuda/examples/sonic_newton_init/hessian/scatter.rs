// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the SONIC replay to the shared deterministic scatter and check producer records.

pub(crate) use crate::common::scatter::Scatter;
use crate::{CUdeviceptr, CUmodule, CudaDriver, Result, Source};
use std::path::Path;

impl Scatter {
    pub(crate) fn prepare_producer(
        source: &Source<'_>,
        producer: CUmodule,
        radix: &Path,
        binned: &Path,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        let indexed = source.root.join("fused_scatter").try_exists()?;
        let expected = indexed.then_some(size_of::<[u64; 4]>() as u32);
        if source
            .device
            .optional_global_u32(producer, "RumocaIndexedScatterBytes")?
            != expected
        {
            return Err("scatter producer layout does not match the requested deployment".into());
        }
        if indexed {
            if source.atomic_scatter {
                return Self::atomic(source.device, producer, records, destination, destinations);
            }
            let module = source
                .direct_scatter
                .ok_or("indexed scatter needs a direct publisher")?;
            return Self::indexed(source.device, module, records, destination, destinations);
        }
        Self::prepare(source, radix, binned, records, destination, destinations)
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        radix: &Path,
        binned: &Path,
        records: usize,
        destination: CUdeviceptr,
        destinations: usize,
    ) -> Result<Self> {
        if let Some(module) = source.direct_scatter {
            return Self::direct(source.device, module, records, destination, destinations);
        }
        Self::new(
            source.device,
            radix,
            binned,
            records,
            destination,
            destinations,
        )
    }

    pub(crate) fn descriptor(&self) -> super::Arg {
        super::Arg::Aggregate(Box::new(self.producer()))
    }

    pub(super) fn report_record_count(&self, device: &CudaDriver) -> Result<()> {
        let count = self.record_count(device)?;
        println!(
            "Hessian scatter emitted {count} records for {} slots",
            self.producer()[3] as u32
        );
        Ok(())
    }

    pub(crate) fn record_count(&self, device: &CudaDriver) -> Result<u32> {
        let [_, _, address, capacity] = self.producer();
        let mut count = [0; 4];
        device.copy_bytes_d2h(&mut count, address)?;
        let count = u32::from_le_bytes(count);
        let capacity = capacity as u32;
        if count > capacity {
            return Err(format!("Hessian produced {count} records for capacity {capacity}").into());
        }
        Ok(count)
    }

    fn records(&self, device: &CudaDriver) -> Result<Vec<(u64, u32)>> {
        let count = self.record_count(device)? as usize;
        let [key_address, value_address, _, _] = self.producer();
        // Only sorted scatter writes sentinel keys outside the dense prefix.
        let slots = self.diagnostic_slots(count)?;
        let mut keys = vec![0; slots * size_of::<u64>()];
        let mut values = vec![0; slots * size_of::<u32>()];
        device.copy_bytes_d2h(&mut keys, key_address)?;
        device.copy_bytes_d2h(&mut values, value_address)?;
        let mut records: Vec<_> = keys
            .as_chunks::<8>()
            .0
            .iter()
            .zip(values.as_chunks::<4>().0)
            .map(|(&key, &value)| (u64::from_le_bytes(key), u32::from_le_bytes(value)))
            .filter(|&(key, _)| key != u64::MAX)
            .collect();
        if records.len() != count {
            return Err(format!(
                "scatter counted {count} records and stored {}",
                records.len()
            )
            .into());
        }
        records.sort_by_key(|&(key, _)| key);
        Ok(records)
    }

    pub(crate) fn compare_records(
        &self,
        device: &CudaDriver,
        pinned: &Self,
        label: &str,
    ) -> Result<usize> {
        let candidate = self.records(device)?;
        let reference = pinned.records(device)?;
        if candidate.len() != reference.len() {
            return Err(format!(
                "{label} emitted {} records, pinned Warp emitted {}",
                candidate.len(),
                reference.len(),
            )
            .into());
        }
        if let Some((actual, expected)) = candidate.iter().zip(&reference).find(|(a, e)| a != e) {
            return Err(format!(
                "{label} record differs from pinned Warp: {actual:x?} versus {expected:x?}"
            )
            .into());
        }
        Ok(candidate.len())
    }
}
