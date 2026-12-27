// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Constrain the number of concurrent blocks without recompiling a kernel.
//! Ask the driver about the loaded binary. Its allocation granularity, register
//! use and shared-memory carveout can all differ from a planning estimate.

use crate::{CUfunction, CudaDriver, CudaError};

/// Find the first byte that drops occupancy below the next block threshold.
/// For a fixed kernel and block width, larger dynamic allocations cannot
/// increase the maximum number of simultaneously resident blocks.
fn reservation<E>(
    max_bytes: u32,
    ceiling: u64,
    mut occupancy: impl FnMut(u32) -> Result<u64, E>,
) -> Result<Option<u32>, E> {
    let mut lo = 0;
    let mut hi = max_bytes;
    while lo < hi {
        let mid = lo + (hi - lo) / 2;
        if occupancy(mid)? > ceiling {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    Ok((1..=ceiling).contains(&occupancy(lo)?).then_some(lo))
}

impl CudaDriver {
    /// The least dynamic shared memory that enforces an occupancy ceiling
    /// on a kernel with zero dynamic scratch. A zero ceiling requests the
    /// original launch. An unattainable ceiling returns None. The module's
    /// attributes are never changed.
    pub fn occupancy_reservation(
        &self,
        kernel: CUfunction,
        threads: u32,
        max_blocks_per_sm: u32,
    ) -> Result<Option<u32>, CudaError> {
        if max_blocks_per_sm == 0 {
            return Ok(Some(0));
        }
        let max_bytes = self.kernel_resources(kernel)?.max_dynamic_shared_bytes;
        self.in_context(|| {
            let limit = u64::from(self.multiprocessors()?) * u64::from(max_blocks_per_sm);
            reservation(max_bytes, limit, |bytes| {
                self.resident_map_blocks(kernel, threads, bytes)
            })
        })
    }
}

#[cfg(test)]
mod tests {
    use super::reservation;

    #[test]
    fn reservation_is_minimal_even_at_a_partition_or_allocation_cliff() {
        let occupancy = |bytes: u32| {
            let units = (bytes + 1024 + 7504).div_ceil(128);
            (800 / units).min(9) as u64
        };
        for limit in 1..=16 {
            for available in [0, 1, 1024, 11_555, 49_152] {
                let chosen = reservation(available, limit, |b| Ok::<_, ()>(occupancy(b))).unwrap();
                let oracle = (0..=available).find(|&b| (1..=limit).contains(&occupancy(b)));
                assert_eq!(chosen, oracle);
            }
        }
    }

    #[test]
    fn zero_capacity_is_never_an_occupancy_cap() {
        let step = |b| Ok::<u64, ()>(if b < 4096 { 5 } else { 0 });
        assert_eq!(reservation(8192, 4, step), Ok(None));
        assert_eq!(reservation(8192, 5, step), Ok(Some(0)));
        assert_eq!(reservation(8192, 4, |_| Err("query")), Err("query"));
        assert_eq!(
            reservation(u32::MAX, 2, |b| Ok::<_, ()>(if b == u32::MAX {
                2
            } else {
                3
            })),
            Ok(Some(u32::MAX))
        );
    }
}
