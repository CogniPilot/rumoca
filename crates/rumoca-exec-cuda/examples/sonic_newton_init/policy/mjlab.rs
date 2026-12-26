// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the RSL-RL policy and the Modelica drive on the same device. The
//! diagnostic mode supplies each pose. The integrated run supplies only
//! the reset state. Timed samples defer checks until the update completes.

use super::{Addresses, Drive, Graph, Signals, offset, witness::Witness};
use crate::{
    CudaGraph, Result, Source, WORD,
    learner::enqueue,
    mjlab_learner::{
        self,
        environment::{Environment, Ports},
    },
    resident_limits::config,
    rollout::{DECIMATION, ticks},
    world_count, worlds,
};
use rumoca_exec_cuda::CudaDriver;

struct Task<'a> {
    driver: &'a CudaDriver,
    addresses: Addresses,
    reference: Witness,
    physics: Option<&'a CudaGraph<'a>>,
    signals: Signals,
    initial_parameters: Vec<f64>,
    observations: Vec<Graph<'a>>,
    drive: Vec<Graph<'a>>,
    next: usize,
}

fn bindings(signals: &Signals) -> Result<Ports> {
    let layout = &signals.layout;
    Ok(Ports {
        observation: offset(signals.y, layout.observation),
        reward: offset(signals.y, layout.reward),
        done: offset(signals.y, layout.terminal),
        action: offset(signals.p, layout.action),
        output_stride: layout.y.try_into()?,
        parameter_stride: layout.p.try_into()?,
        worlds: worlds(),
    })
}

impl Task<'_> {
    fn check_complete(&self) -> Result<()> {
        if self.next * DECIMATION != ticks() {
            return Err("incomplete MJLab trajectory".into());
        }
        self.signals
            .check(self.driver, self.drive.len() + self.observations.len())
    }
}

impl Environment for Task<'_> {
    fn start(&mut self) -> Result<Ports> {
        self.reset()?;
        bindings(&self.signals)
    }

    fn reset(&mut self) -> Result<()> {
        self.next = 0;
        self.reference.initialize(self.driver, &self.addresses)?;
        // Restore the Modelica starts, including zero previous action. Mark
        // every refresh unwritten so a skipped launch cannot inherit success.
        self.driver
            .copy_h2d(self.signals.p, &self.initial_parameters)?;
        let count = self.drive.len() + self.observations.len();
        self.driver.copy_bytes_h2d(
            self.signals.status,
            &vec![0xff; count * world_count() * WORD],
        )?;
        self.observations[0].enqueue(false)?;
        self.driver.synchronize()?;
        Ok(())
    }

    fn step(&mut self, step: usize) -> Result<()> {
        let graph = self
            .physics
            .ok_or("cannot time MJLab with recorded physics")?;
        if step != self.next || step + 1 >= self.observations.len() {
            return Err("unexpected MJLab controller decision".into());
        }
        for tick in step * DECIMATION..(step + 1) * DECIMATION {
            self.drive[tick].enqueue(false)?;
            enqueue([graph])?;
        }
        self.next += 1;
        self.observations[self.next].enqueue(false)
    }

    fn audit(&mut self, atomic: bool) -> Result<()> {
        self.check_complete()?;
        self.reference.audit(self.driver, &self.addresses, atomic)
    }

    fn advance(&mut self, step: usize) -> Result<()> {
        if step != self.next || step + 1 >= self.observations.len() {
            return Err("unexpected MJLab controller decision".into());
        }
        for tick in step * DECIMATION..(step + 1) * DECIMATION {
            self.drive[tick].enqueue(false)?;
            self.driver.synchronize()?;
            self.reference
                .check_controls(self.driver, &self.addresses, tick)?;
            if let Some(graph) = self.physics {
                enqueue([graph])?;
                self.driver.synchronize()?;
            }
            self.reference.after_tick(
                self.driver,
                &self.addresses,
                tick,
                self.physics.is_none(),
            )?;
        }
        self.next += 1;
        self.observations[self.next].enqueue(false)
    }
}

pub(crate) fn verify_update(
    source: &Source<'_>,
    a: Addresses,
    physics: &CudaGraph<'_>,
) -> Result<()> {
    let options = config();
    let paths = &options.mjlab_update;
    let [_, capture, _] = paths.as_slice() else {
        return Err("missing MJLab update paths".into());
    };
    let reference = Witness::load(capture)?;
    let recorded = options.mjlab_recorded_physics;
    if recorded && options.mjlab_samples.is_some() {
        return Err("cannot time MJLab with recorded physics".into());
    }
    let Drive {
        signals,
        gather,
        held,
        ..
    } = Drive::new(
        source,
        a.position,
        a.velocity,
        a.time,
        a.controls,
        reference.pose(),
    )?;
    let mut drive = Vec::with_capacity(ticks());
    for tick in 0..ticks() {
        let refresh = signals.refresh(source, tick, 0)?;
        drive.push(Graph::plain(
            source,
            &[gather.stage(), refresh.stage(), held.stage()],
        )?);
    }
    let mut observations = Vec::new();
    for step in 0..=ticks() / DECIMATION {
        let refresh = signals.refresh(source, ticks() + step, 0)?;
        observations.push(Graph::plain(source, &[gather.stage(), refresh.stage()])?);
    }
    let mut initial_parameters = vec![0.0; world_count() * signals.layout.p];
    source.device.copy_d2h(&mut initial_parameters, signals.p)?;
    let mut task = Task {
        driver: source.device,
        addresses: a,
        reference,
        physics: (!recorded).then_some(physics),
        signals,
        initial_parameters,
        observations,
        drive,
        next: 0,
    };
    mjlab_learner::run(
        source.device,
        paths,
        Some(&mut task),
        options.mjlab_samples,
        source.atomic_scatter,
    )?;
    if options.mjlab_samples.is_some() {
        return Ok(());
    }
    task.check_complete()?;
    let mode = if recorded {
        "recorded poses, physics excluded"
    } else {
        "native Newton, every state checked"
    };
    println!(
        "MJLab policy: {} worlds × {} physics ticks, all motor commands exact ({mode})",
        worlds(),
        ticks()
    );
    Ok(())
}
