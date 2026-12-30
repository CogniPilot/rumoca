// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the RSL-RL policy and the Modelica drive on the same device. The
//! diagnostic mode supplies each pose. The integrated run supplies only
//! the reset state. Timed samples defer checks until the update completes.

use super::{
    Addresses, BLOCK, Drive, Graph, Signals, offset, physics_log::PhysicsLog, seed::Start,
    witness::Witness,
};
use crate::{
    Arg::{Address, Unsigned},
    CUdeviceptr, CudaGraph, CudaGraphStage, DOFS, Result, Source, WORD,
    iteration::Kernel,
    learner::{copy, enqueue},
    mjlab_learner::{
        self,
        environment::{Environment, Ports},
    },
    resident::{MOTORS, QPOS},
    resident_limits::config,
    rollout::{DECIMATION, ticks},
    world_count, worlds,
};
use rumoca_exec_cuda::CudaDriver;
use std::path::Path;

struct Task<'a> {
    driver: &'a CudaDriver,
    addresses: Addresses,
    reference: Start,
    comparison: Option<Witness>,
    physics_log: Option<PhysicsLog>,
    physics: Option<&'a CudaGraph<'a>>,
    signals: Signals,
    initial_parameters: Vec<f64>,
    observations: Vec<Graph<'a>>,
    drive: Vec<Graph<'a>>,
    episode_start: Option<Graph<'a>>,
    boundaries: Vec<Graph<'a>>,
    update: usize,
    next: usize,
}

// Save the actual starts on the simulation stream, including the Modelica
// observation. On a fall, the next actor sees that observation immediately.
fn reset_graph<'d>(
    source: &Source<'d>,
    a: &Addresses,
    drive: &Drive,
) -> Result<(Graph<'d>, Kernel)> {
    let signals = &drive.signals;
    let mut args = vec![
        Address(signals.y),
        Address(signals.p),
        Address(a.position),
        Address(a.velocity),
        Address(a.warmstart),
        Address(a.time),
        Address(a.controls),
    ];
    let mut copies = Vec::new();
    for (buffer, stride) in [
        (signals.y, signals.layout.y * size_of::<f64>()),
        (a.position, QPOS * WORD),
        (a.velocity, DOFS * WORD),
        (a.warmstart, DOFS * WORD),
        (a.time, WORD),
    ] {
        let bytes = world_count() * stride;
        let saved = source.device.alloc_bytes(bytes)?;
        copies.push(copy(buffer, saved, bytes));
        args.push(Address(saved));
    }
    args.extend([QPOS, DOFS, MOTORS].map(|width| Unsigned(width as u32)));
    let kernel = Kernel::bind(
        source,
        drive.bridge,
        "sonic_policy_reset_done",
        ([worlds(), 1, 1], [BLOCK, 1, 1], 0),
        args,
        &[1],
    )?;
    Ok((Graph::plain(source, &copies)?, kernel))
}

// The same 96 drive graphs are replayed for each rollout. Save their status
// words before reuse so later successes cannot hide earlier failures.
fn boundaries<'d>(
    source: &Source<'d>,
    status: CUdeviceptr,
    rows: usize,
    updates: usize,
) -> Result<Vec<Graph<'d>>> {
    let row = world_count() * WORD;
    let bytes = rows * row;
    let invalidate = |start: usize, len: usize| CudaGraphStage::Fill {
        destination: status + (start * row) as u64,
        byte: 0xff,
        bytes: len * row,
        predecessors: &[0],
    };
    (1..updates)
        .map(|index| {
            // Row ticks() is the single initial refresh. Subsequent updates
            // carry the last observation and never recompute this row.
            Graph::plain(
                source,
                &[
                    copy(status, status + (index * bytes) as u64, bytes),
                    invalidate(0, ticks()),
                    invalidate(ticks() + 1, rows - ticks() - 1),
                ],
            )
        })
        .collect()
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
        let rows = self.drive.len() + self.observations.len();
        self.signals.check(self.driver, rows * (self.update + 1))
    }
}

impl Environment for Task<'_> {
    fn start(&mut self) -> Result<Ports> {
        self.reset()?;
        bindings(&self.signals)
    }

    fn reset(&mut self) -> Result<()> {
        self.comparison = None;
        self.update = 0;
        self.next = 0;
        self.reference.initialize(self.driver, &self.addresses)?;
        // Restore the Modelica starts, including zero previous action. Mark
        // every refresh unwritten so a skipped launch cannot inherit success.
        self.driver
            .copy_h2d(self.signals.p, &self.initial_parameters)?;
        let count = (self.drive.len() + self.observations.len()) * (self.boundaries.len() + 1);
        self.driver.copy_bytes_h2d(
            self.signals.status,
            &vec![0xff; count * world_count() * WORD],
        )?;
        self.observations[0].enqueue(false)?;
        if let Some(snapshot) = &self.episode_start {
            snapshot.enqueue(false)?;
        }
        self.driver.synchronize()?;
        Ok(())
    }

    fn resume(&mut self) -> Result<()> {
        if self.next * DECIMATION != ticks() {
            return Err("cannot resume an incomplete MJLab rollout".into());
        }
        self.boundaries
            .get(self.update)
            .ok_or("MJLab update horizon exhausted")?
            .enqueue(false)?;
        self.update += 1;
        self.next = 0;
        Ok(())
    }

    fn step(&mut self, step: usize) -> Result<()> {
        if self.comparison.is_some() {
            return self.advance(step);
        }
        let graph = self
            .physics
            .ok_or("cannot time MJLab with recorded physics")?;
        if step != self.next || step + 1 >= self.observations.len() {
            return Err("unexpected MJLab controller decision".into());
        }
        for tick in step * DECIMATION..(step + 1) * DECIMATION {
            self.drive[tick].enqueue(false)?;
            if let Some(log) = &mut self.physics_log {
                log.before(self.driver, &self.addresses, self.update, tick)?;
            }
            enqueue([graph])?;
            if let Some(log) = &mut self.physics_log {
                log.after(self.driver, &self.addresses)?;
            }
        }
        self.next += 1;
        self.observations[self.next].enqueue(false)
    }

    fn audit(&mut self, atomic: bool) -> Result<usize> {
        if atomic && self.update != self.boundaries.len() {
            return Err("incomplete live MJLab update sequence".into());
        }
        self.check_complete()?;
        self.reference.audit(self.driver, &self.addresses, atomic)
    }

    fn check_rollout(&mut self, capture: &Path) -> Result<()> {
        self.comparison = None;
        let reference = Witness::load(capture)?;
        reference.check_start(self.driver, &self.addresses)?;
        self.comparison = Some(reference);
        Ok(())
    }

    fn check_final(&self, capture: &Path, dones: &[f32]) -> Result<()> {
        Witness::check_boundary(
            capture,
            self.driver,
            &self.addresses,
            self.reference.initial_frames(),
            dones,
        )
    }

    fn advance(&mut self, step: usize) -> Result<()> {
        let reference = match &self.comparison {
            Some(comparison) => comparison,
            None => self.reference.witness()?,
        };
        if step != self.next || step + 1 >= self.observations.len() {
            return Err("unexpected MJLab controller decision".into());
        }
        for tick in step * DECIMATION..(step + 1) * DECIMATION {
            self.drive[tick].enqueue(false)?;
            self.driver.synchronize()?;
            reference.check_controls(self.driver, &self.addresses, tick)?;
            if let Some(graph) = self.physics {
                enqueue([graph])?;
                self.driver.synchronize()?;
            }
            reference.after_tick(self.driver, &self.addresses, tick, self.physics.is_none())?;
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
    let reference = Start::load(capture, options.mjlab_live_worlds)?;
    let recorded = options.mjlab_recorded_physics;
    if recorded && options.mjlab_samples.is_some() {
        return Err("cannot time MJLab with recorded physics".into());
    }
    let updates = options.mjlab_updates.unwrap_or(1) as usize;
    let rows = ticks() + ticks() / DECIMATION + 1;
    let controller = Drive::new(
        source,
        a.position,
        a.velocity,
        a.time,
        a.controls,
        reference.pose(),
        rows * updates,
    )?;
    let reset = options
        .mjlab_updates
        .map(|_| reset_graph(source, &a, &controller))
        .transpose()?;
    let Drive {
        signals,
        gather,
        held,
        ..
    } = controller;
    let boundaries = boundaries(source, signals.status, rows, updates)?;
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
        let mut stages = vec![gather.stage(), refresh.stage()];
        if step > 0
            && let Some((_, kernel)) = &reset
        {
            stages.push(kernel.stage());
        }
        observations.push(Graph::plain(source, &stages)?);
    }
    let mut initial_parameters = vec![0.0; world_count() * signals.layout.p];
    source.device.copy_d2h(&mut initial_parameters, signals.p)?;
    let mut task = Task {
        driver: source.device,
        addresses: a,
        reference,
        comparison: None,
        physics_log: PhysicsLog::new(options, source.atomic_scatter)?,
        physics: (!recorded).then_some(physics),
        signals,
        initial_parameters,
        observations,
        drive,
        episode_start: reset.map(|(snapshot, _)| snapshot),
        boundaries,
        update: 0,
        next: 0,
    };
    mjlab_learner::run(
        source.device,
        paths,
        Some(&mut task),
        options.mjlab_samples,
        (options.mjlab_updates, options.mjlab_live_worlds),
        mjlab_learner::Comparison {
            witness: options.mjlab_check_sampling.as_deref(),
            record_live: options.mjlab_record_live.as_deref(),
            ..Default::default()
        },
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
