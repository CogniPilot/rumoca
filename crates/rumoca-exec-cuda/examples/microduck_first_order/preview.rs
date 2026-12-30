// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional Lab recording of accepted poses. The ordinary benchmark never opens
//! the stream. A reader may consume an update once its full extent is visible.
use crate::{
    Result,
    resident::HORIZON,
    runtime::{Q, SEED, STATE},
};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver};
use std::{fs::File, io::Write, path::Path};

// learner::World in network.cuh starts with State.q and ends in an integer age
// after the load cotangent, three window values and one following value.
const WORD: usize = size_of::<f32>();
const WORLD_BYTES: usize = (STATE + SEED + 4) * WORD + size_of::<i32>();

pub(super) struct Preview {
    file: File,
    world: Vec<u8>,
    frame: Vec<u8>,
    steps: usize,
}

fn append_world(frame: &mut Vec<u8>, row: &[u8; WORLD_BYTES]) -> Result<()> {
    for word in row[..Q * WORD].as_chunks::<WORD>().0 {
        let value = f32::from_ne_bytes(*word);
        if !value.is_finite() {
            return Err("nonfinite training pose".into());
        }
        frame.extend_from_slice(&value.to_le_bytes());
    }
    let age = i32::from_ne_bytes(row[WORLD_BYTES - 4..].try_into()?);
    if !(0..250).contains(&age) {
        return Err("invalid training episode age".into());
    }
    frame.extend_from_slice(&age.to_le_bytes());
    Ok(())
}

impl Preview {
    pub(super) fn new(out: &Path, n: usize, updates: usize, stride: i32) -> Result<Self> {
        if usize::try_from(stride)? != WORLD_BYTES {
            return Err("unsupported CUDA world layout for recording".into());
        }
        Self::create(out, n, updates, WORLD_BYTES * n)
    }

    pub(super) fn compact(out: &Path, n: usize, updates: usize) -> Result<Self> {
        Self::create(out, n, updates, 0)
    }

    fn create(out: &Path, n: usize, updates: usize, backing: usize) -> Result<Self> {
        let mut file = File::create_new(out.join("poses.bin"))?;
        file.write_all(b"RUMLAB01")?;
        for field in [n, HORIZON, updates, Q] {
            file.write_all(&u32::try_from(field)?.to_le_bytes())?;
        }
        Ok(Self {
            file,
            world: vec![0; backing],
            frame: Vec::with_capacity((HORIZON * n * (Q + 1) + 3) * WORD),
            steps: 0,
        })
    }

    pub(super) fn capture(&mut self, driver: &CudaDriver, pool: CUdeviceptr, t: i32) -> Result<()> {
        if usize::try_from(t)? != self.steps {
            return Err("out-of-order training pose".into());
        }
        driver.copy_bytes_d2h(&mut self.world, pool)?;
        for row in self.world.as_chunks::<WORLD_BYTES>().0 {
            append_world(&mut self.frame, row)?;
        }
        self.steps += 1;
        Ok(())
    }

    pub(super) fn capture_window(
        &mut self,
        driver: &CudaDriver,
        buffer: CUdeviceptr,
        worlds: usize,
    ) -> Result<()> {
        self.frame.resize(HORIZON * worlds * (Q + 1) * WORD, 0);
        driver.copy_bytes_d2h(&mut self.frame, buffer)?;
        self.steps = HORIZON;
        Ok(())
    }

    pub(super) fn publish(&mut self, elapsed: f32, reward: f32, falls: f32) -> Result<()> {
        if self.steps != HORIZON {
            return Err("incomplete training pose window".into());
        }
        for value in [elapsed, reward, falls] {
            self.frame.extend_from_slice(&value.to_le_bytes());
        }
        self.file.write_all(&self.frame)?;
        self.frame.clear();
        self.steps = 0;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recording_keeps_only_positions_and_the_exact_reset_marker() -> Result<()> {
        let mut row = [0u8; WORLD_BYTES];
        let mut frame = Vec::new();
        row[..4].copy_from_slice(&0.125f32.to_ne_bytes());
        row[Q * WORD..(Q + 1) * WORD].copy_from_slice(&(-5f32).to_ne_bytes());
        row[WORLD_BYTES - 4..].copy_from_slice(&249i32.to_ne_bytes());
        append_world(&mut frame, &row)?;
        assert_eq!(frame.len(), (Q + 1) * WORD);
        assert_eq!(&frame[..4], &0.125f32.to_le_bytes());
        assert_eq!(&frame[Q * WORD..], &249i32.to_le_bytes());
        row[WORLD_BYTES - 4..].fill(0);
        append_world(&mut frame, &row)?;
        assert_eq!(&frame[frame.len() - 4..], &[0; 4]);
        row[WORLD_BYTES - 4..].copy_from_slice(&250i32.to_ne_bytes());
        assert!(append_world(&mut frame, &row).is_err());
        Ok(())
    }
}
