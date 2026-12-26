// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the RSL-RL policy and the Modelica drive on the same device. The
//! diagnostic mode supplies each pose, while the integrated run supplies
//! only the reset state and audits every subsequent tick.

use super::{Addresses, Drive, Graph, Signals, offset, witness::Witness};
use crate::{
    CudaGraph, Result, Source,
    learner::enqueue,
    mjlab_learner::{
        self,
        environment::{Environment, Ports},
    },
    resident_limits::config,
    rollout::{DECIMATION, ticks},
    worlds,
};
use rumoca_exec_cuda::CudaDriver;

struct Task<'a> {
    driver: &'a CudaDriver,
    addresses: Addresses,
    reference: Witness,
    physics: Option<&'a CudaGraph<'a>>,
    signals: Signals,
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

impl Environment for Task<'_> {
    fn start(&mut self) -> Result<Ports> {
        self.reference.initialize(self.driver, &self.addresses)?;
        self.observations[0].enqueue(false)?;
        bindings(&self.signals)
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
    let recorded = options.mjlab_recorded_physics;
    let mut task = Task {
        driver: source.device,
        addresses: a,
        reference,
        physics: (!recorded).then_some(physics),
        signals,
        observations,
        drive,
        next: 0,
    };
    mjlab_learner::verify(source.device, paths, Some(&mut task))?;
    if task.next * DECIMATION != ticks() {
        return Err("incomplete MJLab trajectory".into());
    }
    task.signals
        .check(source.device, ticks() + task.observations.len())?;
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
