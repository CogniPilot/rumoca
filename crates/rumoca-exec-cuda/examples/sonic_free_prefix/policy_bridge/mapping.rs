// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Resolve the policy's joint order from the deployed SONIC transmission.

use crate::{
    Result, WORD,
    resident::{DOFS, JOINTS, MOTORS, QPOS},
};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver};
use std::{fs, path::Path};

pub(super) const ACTIONS: usize = 29;

pub(super) struct Mapping {
    pub(super) position: Vec<usize>,
    pub(super) velocity: Vec<usize>,
    pub(super) motors: Vec<usize>,
}

impl Mapping {
    pub(super) fn from_archive(archive: &Path) -> Result<Self> {
        let trnid = indices(archive, "actuator_trnid", 2 * MOTORS)?;
        let qpos = indices(archive, "jnt_qposadr", JOINTS)?;
        let dof = indices(archive, "jnt_dofadr", JOINTS)?;
        let ctrl = indices(archive, "actuator_ctrladr", MOTORS)?;
        let mut map = Self {
            position: Vec::with_capacity(ACTIONS),
            velocity: Vec::with_capacity(ACTIONS),
            motors: Vec::with_capacity(ACTIONS),
        };
        // The released SONIC 089 task uses upper-body motors followed by leg motors.
        for motor in (12..ACTIONS).chain(0..12) {
            let joint = trnid[2 * motor];
            if joint >= JOINTS
                || qpos[joint] >= QPOS
                || dof[joint] >= DOFS
                || ctrl[motor] >= MOTORS
                || map.motors.contains(&ctrl[motor])
            {
                return Err("invalid SONIC 089 actuator coordinates".into());
            }
            map.position.push(qpos[joint]);
            map.velocity.push(dof[joint]);
            map.motors.push(ctrl[motor]);
        }
        Ok(map)
    }
}

fn indices(archive: &Path, name: &str, count: usize) -> Result<Vec<usize>> {
    let bytes = fs::read(archive.join(format!("{name}.bin")))?;
    let (words, tail) = bytes.as_chunks::<WORD>();
    if words.len() != count || !tail.is_empty() {
        return Err(format!("unexpected policy bridge archive layout for {name}").into());
    }
    Ok(words
        .iter()
        .map(|&word| u32::from_le_bytes(word) as usize)
        .collect())
}

pub(super) fn upload_indices(driver: &CudaDriver, ids: &[usize]) -> Result<CUdeviceptr> {
    let bytes: Vec<u8> = ids
        .iter()
        .flat_map(|&id| (id as u32).to_le_bytes())
        .collect();
    let address = driver.alloc_bytes(bytes.len())?;
    driver.copy_bytes_h2d(address, &bytes)?;
    Ok(address)
}
