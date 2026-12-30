// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Stream native physics in the untimed MJLab recording. The controller and
//! simulator still run independently of all recorded Warp states and commands.

use super::{Addresses, seed::FIELDS, witness::STAGES};
use crate::{
    Result, WORD, mjlab_learner::recording_path, resident::MOTORS, resident_limits::Config,
    world_count,
};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver};
use std::{
    fs::{self, OpenOptions},
    io::Write,
    path::PathBuf,
};

pub(super) struct PhysicsLog {
    root: PathBuf,
    current: PathBuf,
    ordered: u8,
    frame: Vec<u8>,
}

impl PhysicsLog {
    pub(super) fn new(config: &Config, atomic: bool) -> Result<Option<Self>> {
        if !config.mjlab_record_physics {
            return Ok(None);
        }
        let root = config
            .mjlab_record_live
            .as_deref()
            .ok_or("tick recording requires an untimed live recording")?;
        Ok(Some(Self {
            root: recording_path(root, atomic),
            current: PathBuf::new(),
            ordered: u8::from(!atomic),
            frame: Vec::new(),
        }))
    }

    fn append(
        &mut self,
        driver: &CudaDriver,
        (name, width): (&str, usize),
        address: CUdeviceptr,
    ) -> Result<()> {
        let size = width * world_count() * WORD;
        if self.frame.len() < size {
            self.frame.resize(size, 0);
        }
        let data = &mut self.frame[..size];
        driver.copy_bytes_d2h(data, address)?;
        OpenOptions::new()
            .create(true)
            .append(true)
            .open(self.current.join(format!("{name}.bin")))?
            .write_all(data)?;
        Ok(())
    }

    fn state(&mut self, driver: &CudaDriver, addresses: &Addresses) -> Result<()> {
        for (field, address) in FIELDS.into_iter().zip(addresses.state()) {
            self.append(driver, field, address)?;
        }
        Ok(())
    }

    pub(super) fn before(
        &mut self,
        driver: &CudaDriver,
        addresses: &Addresses,
        update: usize,
        tick: usize,
    ) -> Result<()> {
        driver.synchronize()?;
        if tick == 0 {
            self.current = self.root.join(format!("update-{:03}/physics", update + 1));
            fs::create_dir(&self.current)?;
            fs::write(self.current.join("deterministic.bin"), [self.ordered])?;
            self.state(driver, addresses)?;
        }
        self.append(driver, ("ctrl", MOTORS), addresses.controls)
    }

    pub(super) fn after(&mut self, driver: &CudaDriver, addresses: &Addresses) -> Result<()> {
        driver.synchronize()?;
        self.state(driver, addresses)?;
        for (field, address) in STAGES.into_iter().zip(addresses.stages) {
            self.append(driver, field, address)?;
        }
        self.append(driver, ("solver_niter", 1), addresses.iterations)?;
        self.append(driver, ("nefc", 1), addresses.nefc)?;
        // Warp's overflow field carries the sticky Newton and line-search flags.
        // The separate native Euler overflow word must stay zero.
        let (_, solver) = addresses
            .statuses
            .iter()
            .find(|(name, _)| *name == "solver")
            .ok_or("missing native solver status")?;
        self.append(driver, ("overflow", 1), *solver)
    }
}
