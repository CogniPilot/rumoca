// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Six live decisions and one hosted PPO update over the walking integration graphs.

mod atomic;
mod record;

use crate::{
    Arg, Buffers, CUdeviceptr, CudaDriver, PhysicsStages, Result, Trace,
    episodes::Episodes,
    kernel,
    learner::{DECISIONS, Learner, clear, enqueue, transitions},
    read, upload, verify,
};
pub(crate) use atomic::require_baseline;
use rumoca_exec_cuda::{CUmodule, CudaGraph};
use std::{fs, path::Path, time::Instant};

const TICKS: usize = 4;
const FEATURES: usize = 32;
const ACTIONS: usize = 29;
const MOTORS: usize = 15;
const ADVANCE: usize = 193;
const POSITION: usize = 127;
const VELOCITY: usize = 149;

pub(crate) fn validate(episodes: &Episodes) -> Result<()> {
    let worlds = crate::worlds() as usize;
    if episodes.worlds != worlds
        || episodes.reset.len() != transitions() * TICKS
        || episodes.reset[worlds..].iter().any(|&reset| reset != 0)
    {
        return Err(format!(
            "the MicroDuck policy requires {worlds} worlds × {DECISIONS} decisions with no resets, found {} worlds over {} samples",
            episodes.worlds,
            episodes.reset.len()
        ).into());
    }
    Ok(())
}

#[test]
fn training_accepts_only_the_configured_live_batch() {
    let worlds = crate::worlds() as usize;
    assert_eq!((worlds, transitions()), (24, 144));
    let reset = |worlds: usize| {
        let mut flags = vec![0; worlds * DECISIONS * TICKS];
        flags[..worlds].fill(1);
        flags
    };
    let mut flags = reset(worlds);
    assert!(validate(&Episodes::new(flags.clone()).unwrap()).is_ok());
    assert!(validate(&Episodes::new(reset(worlds + 1)).unwrap()).is_err());
    flags[worlds * TICKS] = 1;
    assert!(validate(&Episodes::new(flags).unwrap()).is_err());
}

fn port(base: CUdeviceptr, index: usize) -> CUdeviceptr {
    base + (index * size_of::<f64>()) as u64
}

fn state(base: CUdeviceptr, index: usize) -> CUdeviceptr {
    base + (index * size_of::<f32>()) as u64
}

fn inputs(trace: &Trace, name: &str, rows: usize, stride: usize, active: usize) -> Result<Vec<u8>> {
    let bytes = trace.words(name)?;
    let (values, tail) = bytes.as_chunks::<8>();
    if values.len() != rows * stride || !tail.is_empty() {
        return Err(format!("wrong shape for {name}").into());
    }
    for (index, &word) in values.iter().enumerate() {
        let value = f64::from_le_bytes(word);
        if !value.is_finite() || (index % stride >= active && value != 0.0) {
            return Err(
                format!("expected finite {name} with zero action padding at {index}").into(),
            );
        }
    }
    Ok(bytes)
}

struct Ports {
    weights: CUdeviceptr,
    noise: CUdeviceptr,
    observations: CUdeviceptr,
    actions: CUdeviceptr,
    rewards: CUdeviceptr,
    terminal: CUdeviceptr,
    target: CUdeviceptr,
}

impl Ports {
    fn new(driver: &CudaDriver, trace: &Trace, batch: &Buffers) -> Result<Self> {
        let servo = batch
            .actuation
            .servo
            .as_ref()
            .ok_or("policy requires BAM actuation")?;
        // The learner owns the frozen copy and resets the actor and critic before every run.
        inputs(
            trace,
            "policy_weights",
            1,
            ACTIONS * FEATURES,
            MOTORS * FEATURES,
        )?;
        let transitions = transitions();
        let noise = inputs(trace, "policy_noise", transitions, ACTIONS, MOTORS)?;
        Ok(Self {
            weights: driver.alloc::<f64>((ACTIONS + 1) * FEATURES)?,
            noise: upload(driver, &noise)?,
            observations: driver.alloc::<f64>(transitions * FEATURES)?,
            actions: driver.alloc::<f64>(transitions * ACTIONS)?,
            rewards: driver.alloc::<f64>(transitions)?,
            terminal: driver.alloc::<f64>(transitions)?,
            target: servo.target,
        })
    }

    fn check(&self, driver: &CudaDriver, trace: &Trace) -> Result<()> {
        let transitions = transitions();
        let mut words = 0;
        for (name, output, width) in [
            ("policy_observation", self.observations, FEATURES),
            ("policy_action", self.actions, ACTIONS),
            ("policy_reward", self.rewards, 1),
            ("policy_terminal", self.terminal, 1),
        ] {
            let expected = trace.words(name)?;
            let mut actual = vec![0.0f64; transitions * width];
            if expected.len() != actual.len() * size_of::<f64>() {
                return Err(format!("wrong shape for {name}").into());
            }
            driver.copy_d2h(&mut actual, output)?;
            check_values(name, width, &actual, &expected)?;
            words += actual.len();
        }
        println!("MicroDuck task and actor: {words} bitwise values over {transitions} transitions");
        Ok(())
    }
}

fn check_values(name: &str, width: usize, actual: &[f64], expected: &[u8]) -> Result<()> {
    let worlds = crate::worlds() as usize;
    for (i, (&value, &word)) in actual.iter().zip(expected.as_chunks::<8>().0).enumerate() {
        if !value.is_finite() || value.to_le_bytes() != word {
            return Err(format!(
                "{name} decision {}, lane {}, slot {}: got {value:?}, expected {:?}",
                i / width / worlds,
                (i / width) % worlds,
                i % width,
                f64::from_le_bytes(word)
            )
            .into());
        }
        if name == "policy_terminal" && value != 0.0 {
            return Err("MicroDuck comparison needs six uninterrupted decisions".into());
        }
    }

    Ok(())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Phase {
    Hold,
    Kinematics,
    Forces,
    Forward,
    Decide,
    Servo,
    Integrate,
    Reward,
}

fn schedule(tick: usize) -> Vec<Phase> {
    use Phase::*;
    // Forward refreshes loads without advancing qpos or the history cursor.
    // The servo changes friction and damping, so both force stages must rerun.
    let mut phases = match tick {
        0 => vec![Decide, Servo, Kinematics],
        t if t.is_multiple_of(TICKS) => vec![Hold, Kinematics, Forces, Forward, Decide, Servo],
        _ => vec![Servo, Kinematics],
    };
    phases.extend([Forces, Integrate]);
    if (tick + 1).is_multiple_of(TICKS) {
        phases.push(Reward);
    }
    phases
}

fn shared_physics(trace: &Trace) -> Result<bool> {
    if !trace.0.join("warp_submissions.bin").try_exists()? {
        // Legacy recordings lack graph boundaries. Keep their original 24 + 1 schedule.
        return Ok(false);
    }
    let bytes = trace.words("warp_submissions")?;
    let submissions = u32::from_le_bytes(
        bytes
            .try_into()
            .map_err(|_| "expected one submission count")?,
    );
    match submissions as usize {
        n if n == DECISIONS * TICKS + 1 => Ok(false),
        n if n == 2 * DECISIONS * (TICKS + 1) => Ok(true),
        _ => Err(format!("unsupported Warp submission count {submissions}").into()),
    }
}

fn graph_sections(phases: &[Phase], shared: bool) -> impl Iterator<Item = &[Phase]> {
    // MJLab's reusable graph sequence has a separate refresh, drive, step
    // and reward. Splitting at the same boundaries leaves every kernel in place.
    phases.split_inclusive(move |p| {
        shared && matches!(p, Phase::Forward | Phase::Servo | Phase::Integrate)
    })
}

struct Decision<'d> {
    graphs: Vec<CudaGraph<'d>>,
}

impl<'d> Decision<'d> {
    fn build(
        driver: &'d CudaDriver,
        modules: (CUmodule, CUmodule),
        batch: &Buffers,
        physics: &PhysicsStages<'_>,
        ports: &Ports,
        index: usize,
        shared: bool,
    ) -> Result<Self> {
        use Arg::{Address as Ptr, Unsigned as Size};
        let (task, actor) = modules;
        let worlds = batch.worlds;
        let sample = index * worlds;
        let start = sample * TICKS;
        let final_state = (start + (TICKS - 1) * worlds) * ADVANCE;
        let observations = port(ports.observations, sample * FEATURES);
        let actions = port(ports.actions, sample * ACTIONS);
        let held = index
            .checked_sub(1)
            .map_or(0, |prior| port(ports.actions, prior * worlds * ACTIONS));
        let observe = [
            Ptr(state(batch.qpos, start * 22)),
            Ptr(state(batch.velocity, start * 21)),
            Ptr(observations),
            Size(worlds as u32),
        ];
        let predict = [
            Ptr(ports.weights),
            Ptr(observations),
            Ptr(port(ports.noise, sample * ACTIONS)),
            Ptr(actions),
            Size(worlds as u32),
            Size(ACTIONS as u32),
            Size(1),
            Size(FEATURES as u32),
            Size(ACTIONS as u32),
        ];
        let target = [
            Ptr(held),
            Ptr(state(ports.target, start * MOTORS)),
            Size(ACTIONS as u32),
            Size(worlds as u32),
            Size(TICKS as u32),
        ];
        let reward = [
            Ptr(state(batch.advanced, final_state + POSITION)),
            Ptr(state(batch.advanced, final_state + VELOCITY)),
            Ptr(actions),
            Ptr(held),
            Ptr(port(ports.rewards, sample)),
            Ptr(port(ports.terminal, sample)),
            Size(ADVANCE as u32),
            Size(ADVANCE as u32),
            Size(ACTIONS as u32),
            Size(worlds as u32),
        ];
        let sense = driver.get_function(task, "microduck_observe")?;
        let evaluate = driver.get_function(actor, "hosted_policy_actor")?;
        let delay = driver.get_function(task, "microduck_target")?;
        let outcome = driver.get_function(task, "microduck_reward")?;
        let decide = [
            kernel(sense, worlds, 128, &observe, &[]),
            kernel(evaluate, worlds * ACTIONS, 128, &predict, &[0]),
            kernel(delay, worlds, 128, &target, &[1]),
        ];
        let score = [kernel(outcome, worlds, 128, &reward, &[])];
        let mut graphs = Vec::new();
        for substep in 0..TICKS {
            let phases = schedule(index * TICKS + substep);
            for group in graph_sections(&phases, shared) {
                let sections: Vec<_> = group
                    .iter()
                    .map(|phase| match phase {
                        Phase::Hold => physics.held,
                        Phase::Kinematics => physics.prefix,
                        Phase::Forces => physics.forces,
                        Phase::Forward => physics.forward,
                        Phase::Decide => &decide,
                        Phase::Servo => physics.motor,
                        Phase::Integrate => physics.integration,
                        Phase::Reward => &score,
                    })
                    .collect();
                // Sections order all producers before their readers. Graph creation
                // captures the argument values, all pointed-to buffers stay resident.
                graphs.push(unsafe { driver.build_graph_sections(&sections)? });
            }
        }
        Ok(Self { graphs })
    }
}

struct Training<'d> {
    ports: Ports,
    decisions: Vec<Decision<'d>>,
    reset: CudaGraph<'d>,
    learner: Learner<'d>,
    atomic: Option<atomic::Audit<'d>>,
}

impl<'d> Training<'d> {
    fn new(
        driver: &'d CudaDriver,
        trace: &Trace<'d>,
        batch: &Buffers,
        physics: &PhysicsStages<'_>,
        build: &Path,
    ) -> Result<Self> {
        let task = driver.load_cubin(&build.join("microduck_policy.cubin"))?;
        let actor = driver.load_cubin(&build.join("policy_actor.cubin"))?;
        let ports = Ports::new(driver, trace, batch)?;
        let shared = shared_physics(trace)?;
        let decisions = (0..DECISIONS)
            .map(|i| Decision::build(driver, (task, actor), batch, physics, &ports, i, shared))
            .collect::<Result<_>>()?;
        let learner = Learner::new_schedule(
            driver,
            trace.0,
            ports.weights,
            (ports.observations, ports.rewards),
            1,
        )?;
        let atomic = crate::resident_limits::config()
            .atomic_scatter
            .then(|| atomic::Audit::new(driver, trace, task, actor, &ports))
            .transpose()?;
        // The first pose, warm start and BAM history are immutable input slots.
        // Every subsequent slot is overwritten by the preceding integration.
        let reset =
            unsafe { driver.build_graph(&[clear(batch.cursor, 4), clear(batch.status, 4)])? };
        Ok(Self {
            ports,
            decisions,
            reset,
            learner,
            atomic,
        })
    }

    fn reset(&self) -> Result<()> {
        enqueue([&self.reset])?;
        self.learner.reset()
    }

    fn update(&self) -> Result<()> {
        for decision in &self.decisions {
            for graph in &decision.graphs {
                enqueue([graph])?;
            }
        }
        self.learner.train_at(0)
    }

    fn sample(&self, driver: &CudaDriver, batch: &Buffers) -> Result<u64> {
        self.reset()?;
        driver.synchronize()?;
        let start = Instant::now();
        self.update()?;
        driver.synchronize()?;
        let elapsed = start.elapsed();
        batch.check_execution(driver)?;
        Ok(elapsed.as_nanos().try_into()?)
    }

    fn check(
        &self,
        driver: &CudaDriver,
        trace: &Trace,
        batch: &Buffers,
        warmup: bool,
        record: Option<&Path>,
    ) -> Result<()> {
        if let Some(audit) = &self.atomic {
            audit.check(driver, trace, batch, &self.ports, warmup)?;
            if let Some(dir) = record {
                record::write(driver, batch, &self.ports, dir)?;
            }
            return self.learner.check_atomic_update(warmup, record);
        }
        if warmup {
            self.ports.check(driver, trace)?;
            crate::compare(driver, trace, batch)?;
        } else {
            check_final(driver, trace, batch)?;
        }
        self.learner.check_at(0, warmup)
    }
}

fn check_final(driver: &CudaDriver, trace: &Trace, batch: &Buffers) -> Result<()> {
    let first = batch.samples - batch.worlds;
    let advanced = read(
        driver,
        state(batch.advanced, first * ADVANCE),
        batch.worlds * ADVANCE,
    )?;
    for (name, width, offset) in [
        ("next_qpos", 22, POSITION),
        ("next_qvel", 21, VELOCITY),
        ("next_qacc_warmstart", 21, 21),
    ] {
        let expected = trace.real_range(
            name,
            batch.samples * width,
            first * width..batch.samples * width,
        )?;
        for (lane, row) in advanced.as_chunks::<ADVANCE>().0.iter().enumerate() {
            let index = lane * width;
            verify::same(
                name,
                lane,
                &expected[index..][..width],
                &row[offset..][..width],
            )?;
        }
    }
    Ok(())
}

pub(crate) fn run(
    driver: &CudaDriver,
    trace: &Trace,
    batch: &Buffers,
    physics: &PhysicsStages<'_>,
    build: &Path,
    samples: u32,
) -> Result<()> {
    let training = Training::new(driver, trace, batch, physics, build)?;
    training.sample(driver, batch)?;
    training.check(driver, trace, batch, true, None)?;
    if samples == 0 {
        return Ok(());
    }
    crate::estimate::predict(driver, 1, || training.reset(), || training.update())?;
    let (output, message) = if training.atomic.is_some() {
        (
            "atomic_ns.bin",
            "atomic gradient norm, controls and numerical checks passed",
        )
    } else {
        ("native_ns.bin", "final state and PPO verified")
    };
    let mut times = Vec::new();
    for sample in 1..=samples {
        let ns = training.sample(driver, batch)?;
        let capture = crate::resident_limits::config()
            .walking_record_live
            .as_deref()
            .filter(|_| sample == samples);
        training.check(driver, trace, batch, false, capture)?;
        times.extend_from_slice(&ns.to_le_bytes());
        println!(
            "MicroDuck training sample {sample}: {:.6} ms, {message}",
            ns as f64 / 1e6
        );
    }
    fs::write(trace.0.join(output), &times)?;
    // Keep the existing binary samples and the log in the same order. Read
    // the exact epoch count used by the learner, including archived replays.
    let epochs = i64::from_le_bytes(
        trace
            .words("ppo_epochs")?
            .try_into()
            .map_err(|_| "expected one PPO epoch count")?,
    );
    let (mode, check) = if training.atomic.is_some() {
        ("atomic_gradient_norm", "trajectory_and_ppo_sanity")
    } else {
        ("ordered", "bitwise_final_state_and_ppo")
    };
    let submissions = training
        .decisions
        .iter()
        .map(|d| d.graphs.len())
        .sum::<usize>()
        + 1;
    for (index, &word) in times.as_chunks::<8>().0.iter().enumerate() {
        let ns = u64::from_le_bytes(word);
        if ns == 0 {
            return Err("zero duration for MicroDuck training".into());
        }
        println!(
            "microduck_sample_v1\tengine=rumoca\tmode={mode}\tworlds={}\tdecisions={DECISIONS}\
             \tticks_per_decision={TICKS}\tppo_epochs={epochs}\tsample={}\telapsed_ns={ns}\
             \tscope=submit_to_sync\tsubmissions={submissions}\tcheck={check}\tgradient_threads={}",
            batch.worlds,
            index + 1,
            crate::resident_limits::config().gradient_threads
        );
    }
    Ok(())
}

#[test]
fn policy_ticks_match_forward_drive_step_reward_order() {
    use Phase::*;
    let ticks: Vec<_> = (0..DECISIONS * TICKS).map(schedule).collect();
    assert_eq!(ticks[0], [Decide, Servo, Kinematics, Forces, Integrate]);
    let boundary = [
        Hold, Kinematics, Forces, Forward, Decide, Servo, Forces, Integrate,
    ];
    for (i, decision) in ticks.chunks_exact(TICKS).enumerate() {
        if i != 0 {
            assert_eq!(decision[0], boundary);
        }
        assert_eq!(decision[1], [Servo, Kinematics, Forces, Integrate]);
        assert_eq!(decision[2], decision[1]);
        assert_eq!(decision[3], [Servo, Kinematics, Forces, Integrate, Reward]);
    }
    assert_eq!(ticks.len(), 24);
    for (shared, expected) in [(false, 25), (true, 60)] {
        let groups: Vec<_> = ticks
            .iter()
            .flat_map(|t| graph_sections(t, shared))
            .collect();
        assert_eq!(groups.len() + 1, expected);
        assert!(groups.into_iter().flatten().eq(ticks.iter().flatten()));
    }
    for tick in &ticks {
        assert_eq!(tick.iter().filter(|&&phase| phase == Kinematics).count(), 1);
    }
}
