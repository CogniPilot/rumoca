// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Timing at a different population size needs just the common reset state.

use super::{
    Addresses,
    witness::{Witness, first_nonfinite},
};
use crate::{
    CudaDriver, DOFS, Result, WORD,
    convergence::ITERATION_FLAGS,
    resident::{MOTORS, QPOS},
    world_count,
};
use std::{
    fs::{self, File},
    io::Read,
    path::Path,
};

pub(super) const FIELDS: [(&str, usize); 4] = [
    ("qpos", QPOS),
    ("qvel", DOFS),
    ("qacc_warmstart", DOFS),
    ("time", 1),
];

pub(super) enum Start {
    Verified(Box<Witness>),
    Live { pose: Vec<f32>, state: [Vec<u8>; 4] },
}

fn replicate(frame: &[u8], stride: usize, worlds: usize) -> Result<Vec<u8>> {
    let Some(first) = frame.get(..stride) else {
        return Err("missing initial MJLab state".into());
    };
    if first_nonfinite(frame).is_some() || frame.chunks(stride).any(|row| row != first) {
        return Err("expected one common, finite initial state across the MJLab capture".into());
    }
    Ok(first.repeat(worlds))
}

impl Start {
    pub(super) fn load(capture: &Path, live: Option<u32>) -> Result<Self> {
        let Some(worlds) = live else {
            return Ok(Self::Verified(Box::new(Witness::load(capture)?)));
        };
        let count = u32::from_le_bytes(
            fs::read(capture.join("worlds.bin"))?
                .try_into()
                .map_err(|_| "invalid reset population")?,
        );
        if !(4..=32).contains(&count) || worlds as usize != world_count() {
            return Err("invalid live MJLab reset dimensions".into());
        }
        let mut state = std::array::from_fn(|_| Vec::new());
        for ((name, width), dest) in FIELDS.iter().zip(&mut state) {
            let mut frame = vec![0; count as usize * width * WORD];
            File::open(capture.join("physics").join(format!("{name}.bin")))?
                .read_exact(&mut frame)?;
            *dest = replicate(&frame, width * WORD, world_count())?;
        }
        let pose = state[0][..QPOS * WORD]
            .as_chunks::<WORD>()
            .0
            .iter()
            .copied()
            .map(f32::from_le_bytes)
            .collect();
        Ok(Self::Live { pose, state })
    }

    pub(super) fn witness(&self) -> Result<&Witness> {
        match self {
            Self::Verified(witness) => Ok(witness),
            Self::Live { .. } => Err("live timing has no per-step truth data".into()),
        }
    }

    pub(super) fn initial_frames(&self) -> [&[u8]; 4] {
        match self {
            Self::Verified(witness) => witness.initial_frames(),
            Self::Live { state, .. } => state.each_ref().map(Vec::as_slice),
        }
    }

    pub(super) fn pose(&self) -> &[f32] {
        match self {
            Self::Verified(witness) => witness.pose(),
            Self::Live { pose, .. } => pose,
        }
    }

    pub(super) fn initialize(&self, driver: &CudaDriver, addresses: &Addresses) -> Result<()> {
        match self {
            Self::Verified(witness) => witness.initialize(driver, addresses),
            Self::Live { state, .. } => {
                for (bytes, ptr) in state.iter().zip(addresses.state()) {
                    driver.copy_bytes_h2d(ptr, bytes)?;
                }
                addresses.clear(driver)
            }
        }
    }

    pub(super) fn audit(
        &self,
        driver: &CudaDriver,
        addresses: &Addresses,
        atomic: bool,
    ) -> Result<usize> {
        if let Self::Verified(witness) = self {
            // A verified replay fails on any nonzero final status.
            witness.audit(driver, addresses, atomic)?;
            return Ok(0);
        }
        let fields = FIELDS.into_iter().chain([("ctrl", MOTORS)]);
        let pointers = addresses.state().into_iter().chain([addresses.controls]);
        for ((name, width), ptr) in fields.zip(pointers) {
            let mut buffer = vec![0; world_count() * width * WORD];
            driver.copy_bytes_d2h(&mut buffer, ptr)?;
            if let Some(index) = first_nonfinite(&buffer) {
                return Err(format!("nonfinite {name} in world {}", index / width).into());
            }
        }
        let mut limited_worlds = 0;
        for (stage, ptr) in addresses
            .statuses
            .into_iter()
            .chain([("overflow", addresses.overflow)])
        {
            let mut bytes = vec![0; world_count() * WORD];
            driver.copy_bytes_d2h(&mut bytes, ptr)?;
            let flags = bytes
                .as_chunks::<WORD>()
                .0
                .iter()
                .copied()
                .map(i32::from_le_bytes)
                .collect::<Vec<_>>();
            let limited = check_flags(stage, &flags)?;
            if limited > 0 {
                limited_worlds = limited;
                println!("Live {stage} iteration limit in {limited} worlds");
            }
        }
        Ok(limited_worlds)
    }
}

fn check_flags(stage: &str, flags: &[i32]) -> Result<usize> {
    let limit = match stage {
        "solver" => ITERATION_FLAGS,
        _ => 0,
    };
    if let Some((world, status)) = flags
        .iter()
        .enumerate()
        .find(|(_, status)| **status & !limit != 0)
    {
        return Err(format!("native {stage} status {status:#010x} in world {world}").into());
    }
    Ok(flags.iter().filter(|&&value| value != 0).count())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_common_finite_reset_states_scale() -> Result<()> {
        let entry = [1.0f32, -0.0].map(f32::to_le_bytes);
        let row = entry.as_flattened();
        let mut frame = row.repeat(4);
        assert_eq!(replicate(&frame, row.len(), 8192)?, row.repeat(8192));
        frame[9] ^= 1;
        assert!(replicate(&frame, row.len(), 8192).is_err());
        assert!(replicate(&f32::NAN.to_le_bytes(), WORD, 32).is_err());
        Ok(())
    }

    #[test]
    fn live_solver_iteration_limits_still_reject_other_errors() -> Result<()> {
        assert_eq!(check_flags("solver", &[1 << 9, 0, 1 << 10])?, 2);
        assert_eq!(check_flags("solver", &[ITERATION_FLAGS, 0])?, 1);
        assert!(check_flags("solver", &[ITERATION_FLAGS | 1]).is_err());
        assert!(check_flags("collision", &[1 << 9]).is_err());
        assert!(check_flags("overflow", &[ITERATION_FLAGS]).is_err());
        Ok(())
    }
}
