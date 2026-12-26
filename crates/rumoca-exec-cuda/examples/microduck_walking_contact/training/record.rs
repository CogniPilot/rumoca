// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Copy the live ports and final integration result after the last timed sample.

use super::{
    ACTIONS, ADVANCE, Buffers, CudaDriver, FEATURES, POSITION, Ports, Result, VELOCITY, read,
    state, transitions,
};
use std::{fs, path::Path};

pub(super) fn write(driver: &CudaDriver, batch: &Buffers, ports: &Ports, dir: &Path) -> Result<()> {
    fs::create_dir(dir)?;
    for (name, ptr, width) in [
        ("policy_observation", ports.observations, FEATURES),
        ("policy_action", ports.actions, ACTIONS),
        ("policy_reward", ports.rewards, 1),
        ("policy_terminal", ports.terminal, 1),
    ] {
        let mut bytes = vec![0_u8; transitions() * width * size_of::<f64>()];
        driver.copy_bytes_d2h(&mut bytes, ptr)?;
        fs::write(dir.join(format!("{name}.bin")), bytes)?;
    }
    let first = batch.samples - batch.worlds;
    let last = read(
        driver,
        state(batch.advanced, first * ADVANCE),
        batch.worlds * ADVANCE,
    )?;
    for (name, width, offset) in [
        ("qpos", 22, POSITION),
        ("qvel", 21, VELOCITY),
        ("qacc_warmstart", 21, 21),
    ] {
        let bytes: Vec<_> = last
            .as_chunks::<ADVANCE>()
            .0
            .iter()
            .flat_map(|row| &row[offset..][..width])
            .flat_map(|value| value.to_le_bytes())
            .collect();
        fs::write(dir.join(format!("{name}.bin")), bytes)?;
    }
    Ok(())
}
