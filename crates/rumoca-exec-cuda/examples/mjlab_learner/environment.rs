// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exchange device pointers with the compiled Modelica task at 50 Hz.

use super::{
    INPUTS, Result, STEPS, launch_addresses,
    rollout::{ACTIONS, Rollout},
};
use rumoca_exec_cuda::{CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver};
use std::path::Path;

pub(crate) struct Ports {
    pub observation: CUdeviceptr,
    pub reward: CUdeviceptr,
    pub done: CUdeviceptr,
    pub action: CUdeviceptr,
    pub output_stride: u32,
    pub parameter_stride: u32,
    pub worlds: u32,
}

/// Both calls publish the current observation. Each advance reads the
/// held action and publishes one reward and termination flag.
pub(crate) trait Environment {
    fn start(&mut self) -> Result<Ports>;
    fn advance(&mut self, step: usize) -> Result<()>;
    fn reset(&mut self) -> Result<()>;
    fn resume(&mut self) -> Result<()>;
    fn check_rollout(&mut self, capture: &Path) -> Result<()>;
    fn check_final(&self, capture: &Path, dones: &[f32]) -> Result<()>;
    fn step(&mut self, step: usize) -> Result<()>;
    /// Check the final state and return the number of worlds with iteration flags set.
    fn audit(&mut self, atomic: bool) -> Result<usize>;
}

pub(super) struct Bridge<'e> {
    environment: &'e mut dyn Environment,
    ports: Ports,
    publish: CUfunction,
    collect: CUfunction,
}

impl<'e> Bridge<'e> {
    pub(super) fn start(
        environment: &'e mut dyn Environment,
        driver: &CudaDriver,
        module: CUmodule,
        rollout: &Rollout<'_>,
    ) -> Result<Self> {
        let ports = environment.start()?;
        if ports.worlds != rollout.worlds
            || ports.output_stride < INPUTS[0]
            || ports.parameter_stride < ACTIONS
        {
            return Err("policy and environment shape mismatch".into());
        }
        let bridge = Self {
            environment,
            ports,
            publish: driver.get_function(module, "mlp_publish_action")?,
            collect: driver.get_function(module, "mlp_collect_signals")?,
        };
        bridge.observe(rollout, 0)?;
        Ok(bridge)
    }

    fn observe(&self, rollout: &Rollout<'_>, step: u32) -> Result<()> {
        let p = &self.ports;
        launch_addresses(
            rollout.observations.driver,
            self.collect,
            CUstream::null(),
            rollout.worlds,
            INPUTS[0],
            &[
                p.observation,
                p.reward,
                p.done,
                rollout.observations.data,
                rollout.rewards.data,
                rollout.dones.data,
            ],
            &[p.output_stride, step],
        )
    }

    pub(super) fn reset(&mut self, rollout: &Rollout<'_>) -> Result<()> {
        self.environment.reset()?;
        self.observe(rollout, 0)
    }

    pub(super) fn audit(&mut self, atomic: bool) -> Result<usize> {
        self.environment.audit(atomic)
    }

    pub(super) fn resume(&mut self, rollout: &Rollout<'_>) -> Result<()> {
        self.environment.resume()?;
        self.observe(rollout, 0)
    }

    pub(super) fn check_rollout(&mut self, capture: &Path) -> Result<()> {
        self.environment.check_rollout(capture)
    }

    pub(super) fn check_final(&self, capture: &Path, dones: &[f32]) -> Result<()> {
        self.environment.check_final(capture, dones)
    }

    pub(super) fn advance(&mut self, rollout: &Rollout<'_>, step: usize) -> Result<()> {
        self.publish(rollout, step)?;
        self.environment.advance(step)?;
        self.observe(rollout, step as u32 + 1)
    }

    pub(super) fn step(&mut self, rollout: &Rollout<'_>, step: usize) -> Result<()> {
        self.publish(rollout, step)?;
        self.environment.step(step)?;
        self.observe(rollout, step as u32 + 1)
    }

    fn publish(&self, rollout: &Rollout<'_>, step: usize) -> Result<()> {
        if step >= STEPS {
            return Err("actor exceeded the recorded horizon".into());
        }
        let p = &self.ports;
        launch_addresses(
            rollout.actions.driver,
            self.publish,
            CUstream::null(),
            rollout.worlds,
            ACTIONS,
            &[rollout.actions.data, p.action],
            &[p.parameter_stride, step as u32],
        )
    }
}
