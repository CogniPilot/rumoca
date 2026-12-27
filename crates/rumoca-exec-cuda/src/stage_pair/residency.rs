// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Change only the launch reservation. The issued functions, block geometry,
//! exchange layout and dependencies remain fixed across the whole sweep.

use super::{CUfunction, CudaDriver, CudaError, CudaStagePair, invalid};

#[derive(Clone, Copy)]
pub(super) struct Reservation {
    limit: u32,
    bytes: u32,
}

impl Reservation {
    pub(super) fn bind(
        driver: &CudaDriver,
        kernel: CUfunction,
        threads: u32,
        limit: u32,
    ) -> Result<Option<Self>, CudaError> {
        let bytes = driver.occupancy_reservation(kernel, threads, limit)?;
        Ok(bytes.map(|bytes| Self { limit, bytes }))
    }

    pub(super) fn for_grid(self, blocks: u32) -> u32 {
        // Even if the entire grid runs on one SM the ceiling already holds.
        // Reserving memory here would only risk changing the L1 carveout.
        if blocks <= self.limit { 0 } else { self.bytes }
    }
}

impl CudaStagePair {
    /// Retain this exact binary and its world assignment. An experiment
    /// may further restrict residency but cannot relax an issued limit.
    pub fn with_residency_limits(
        mut self,
        driver: &CudaDriver,
        limits: [u32; 2],
    ) -> Result<Option<Self>, CudaError> {
        for (i, limit) in limits.into_iter().enumerate() {
            let current = self.reservations[i].limit;
            if limit == 0 || (current > 0 && current <= limit) {
                continue;
            }
            let Some(next) = Reservation::bind(driver, self.functions[i], self.threads[i], limit)?
            else {
                return Ok(None);
            };
            self.reservations[i] = next;
        }
        Ok(Some(self))
    }

    /// The driver limit for each stage when the grid is large enough for
    /// the configured reservation to bind.
    pub fn residency(self, driver: &CudaDriver) -> Result<[u32; 2], CudaError> {
        let sms = u64::from(driver.multiprocessor_count()?);
        let blocks = |i: usize| {
            let total = driver.resident_blocks_with_shared(
                self.functions[i],
                self.threads[i],
                self.reservations[i].bytes,
            )?;
            total
                .checked_div(sms)
                .and_then(|x| u32::try_from(x).ok())
                .filter(|&x| x > 0)
                .ok_or_else(|| invalid("no resident blocks"))
        };
        Ok([blocks(0)?, blocks(1)?])
    }

    /// Vary one stage at a time, visiting each reachable residency once.
    /// The original pair comes first. The reservation budget is per block.
    pub fn residency_variants(
        self,
        driver: &CudaDriver,
    ) -> Result<Vec<([u32; 2], Self)>, CudaError> {
        let unlimited = self.residency(driver)?;
        let mut result = vec![(unlimited, self)];
        for stage in 0..2 {
            self.add_limits(driver, unlimited, stage, &mut result)?;
        }
        Ok(result)
    }

    fn add_limits(
        self,
        driver: &CudaDriver,
        unlimited: [u32; 2],
        stage: usize,
        result: &mut Vec<([u32; 2], Self)>,
    ) -> Result<(), CudaError> {
        let mut next = unlimited[stage] - 1;
        while next > 0 {
            let mut bounds = [0; 2];
            bounds[stage] = next;
            let Some(pair) = self.with_residency_limits(driver, bounds)? else {
                break;
            };
            let resident = pair.residency(driver)?;
            if resident[stage] > next || resident[1 - stage] != unlimited[1 - stage] {
                return Err(invalid("inconsistent driver occupancy"));
            }
            result.push((resident, pair));
            next = resident[stage] - 1;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::Reservation;

    #[test]
    fn total_grid_size_is_an_upper_bound_on_occupancy_even_without_balancing() {
        for limit in 1..=32 {
            let bound = Reservation { limit, bytes: 3073 };
            for blocks in 1..=64 {
                assert_eq!(
                    bound.for_grid(blocks),
                    if blocks > limit { 3073 } else { 0 }
                );
            }
        }
    }
}
