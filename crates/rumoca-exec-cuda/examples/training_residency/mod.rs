// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Process-local device memory for a single-device benchmark.
//! Sampling runs outside the timed loop and requires no management bindings.

use crate::training_cost::MemoryBasis;
use rumoca_exec_cuda::CudaDriver;
use std::{error::Error, process};

fn parse(rows: &str, pid: u32) -> Option<usize> {
    let mut matching = rows.lines().filter_map(|line| {
        let (process, mib) = line.split_once(',')?;
        (process.trim().parse::<u32>().ok()? == pid).then_some(mib.trim())
    });
    let used = matching.next()?.parse::<usize>().ok()?;
    if used == 0 || matching.next().is_some() {
        return None;
    }
    used.checked_mul(1 << 20)
}

fn process_bytes() -> Option<usize> {
    let output = process::Command::new("nvidia-smi")
        .args([
            "--query-compute-apps=pid,used_gpu_memory",
            "--format=csv,noheader,nounits",
        ])
        .output()
        .ok()?;
    if !output.status.success() {
        return None;
    }
    parse(std::str::from_utf8(&output.stdout).ok()?, process::id())
}

#[derive(Default)]
pub(crate) struct Meter {
    initial_free: Option<usize>,
    basis: Option<MemoryBasis>,
    peak: usize,
}

impl Meter {
    pub(crate) fn with_basis(basis: MemoryBasis) -> Self {
        Self {
            basis: Some(basis),
            ..Self::default()
        }
    }

    pub(crate) fn observe(
        &mut self,
        driver: &CudaDriver,
        required: usize,
        budget: usize,
    ) -> Result<(), Box<dyn Error>> {
        let free = driver.free_device_bytes()?;
        let process = if self.basis == Some(MemoryBasis::DeviceDelta) {
            None
        } else {
            process_bytes()
        };
        let basis = *self.basis.get_or_insert(if process.is_some() {
            MemoryBasis::Process
        } else {
            eprintln!("process memory unavailable, recording device-wide free-memory changes");
            MemoryBasis::DeviceDelta
        });
        let already_allocated = process.unwrap_or(0);
        if self.initial_free.is_none() && required > free.saturating_add(already_allocated) {
            return Err("execution plan exceeds current free memory".into());
        }
        let initial = self.initial_free.get_or_insert(free);
        let bytes = match basis {
            MemoryBasis::Process => {
                process.ok_or("cannot sample this process on one NVIDIA device")?
            }
            MemoryBasis::DeviceDelta => initial.saturating_sub(free),
        };
        self.peak = self.peak.max(bytes);
        if self.peak > budget {
            return Err("observed training memory exceeds the execution plan budget".into());
        }
        Ok(())
    }

    pub(crate) fn basis(&self) -> MemoryBasis {
        self.basis.unwrap_or_default()
    }

    pub(crate) fn peak(&self) -> usize {
        self.peak
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ignore_other_clients_and_reject_ambiguous_device_ownership() {
        assert_eq!(parse("5, 9120\n18, 240\n6, 7", 18), Some(240 << 20));
        assert_eq!(parse("18, 240\n18, 320", 18), None);
        assert_eq!(parse("18, [N/A]", 18), None);
        assert_eq!(parse("17, 240", 18), None);
        assert_eq!(parse("18, 0", 18), None);
    }
}
