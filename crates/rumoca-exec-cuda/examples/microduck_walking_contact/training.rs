// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Six live decisions and one hosted PPO update over the walking integration graphs.

use super::{
    Arg, Buffers, CUdeviceptr, CudaDriver, PhysicsStages, Result, Trace,
    episodes::Episodes,
    kernel,
    learner::{Learner, clear, enqueue},
    read, upload, verify,
};
use rumoca_exec_cuda::{CUmodule, CudaGraph};
use std::{fs, path::Path, time::Instant};

const WORLDS: usize = super::WORLDS as usize;
const DECISIONS: usize = 6;
const TICKS: usize = 4;
const SAMPLES: usize = WORLDS * TICKS * DECISIONS;
const TRANSITIONS: usize = WORLDS * DECISIONS;
const FEATURES: usize = 32;
const ACTIONS: usize = 29;
const MOTORS: usize = 15;
const ADVANCE: usize = 193;
const POSITION: usize = 127;
const VELOCITY: usize = 149;

pub(super) fn validate(episodes: &Episodes) -> Result<()> {
    if episodes.worlds != WORLDS
        || episodes.reset.len() != SAMPLES
        || episodes.reset[WORLDS..].iter().any(|&reset| reset != 0)
    {
        return Err(format!(
            "the MicroDuck policy requires {WORLDS} worlds × {DECISIONS} decisions with no resets, found {} worlds over {} samples",
            episodes.worlds,
            episodes.reset.len()
        ).into());
    }
    Ok(())
}

#[test]
fn training_accepts_only_the_specialized_live_batch() {
    let reset = |worlds: usize| {
        let mut flags = vec![0; worlds * DECISIONS * TICKS];
        flags[..worlds].fill(1);
        flags
    };
    let mut flags = reset(WORLDS);
    assert!(validate(&Episodes::new(flags.clone()).unwrap()).is_ok());
    assert!(validate(&Episodes::new(reset(WORLDS + 1)).unwrap()).is_err());
    flags[WORLDS * TICKS] = 1;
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
        let noise = inputs(trace, "policy_noise", TRANSITIONS, ACTIONS, MOTORS)?;
        Ok(Self {
            weights: driver.alloc::<f64>((ACTIONS + 1) * FEATURES)?,
            noise: upload(driver, &noise)?,
            observations: driver.alloc::<f64>(TRANSITIONS * FEATURES)?,
            actions: driver.alloc::<f64>(TRANSITIONS * ACTIONS)?,
            rewards: driver.alloc::<f64>(TRANSITIONS)?,
            terminal: driver.alloc::<f64>(TRANSITIONS)?,
            target: servo.target,
        })
    }

    fn check(&self, driver: &CudaDriver, trace: &Trace) -> Result<()> {
        let mut words = 0;
        for (name, output, width) in [
            ("policy_observation", self.observations, FEATURES),
            ("policy_action", self.actions, ACTIONS),
            ("policy_reward", self.rewards, 1),
            ("policy_terminal", self.terminal, 1),
        ] {
            let expected = trace.words(name)?;
            let mut actual = vec![0.0f64; TRANSITIONS * width];
            if expected.len() != actual.len() * size_of::<f64>() {
                return Err(format!("wrong shape for {name}").into());
            }
            driver.copy_d2h(&mut actual, output)?;
            check_values(name, width, &actual, &expected)?;
            words += actual.len();
        }
        println!("MicroDuck task and actor: {words} bitwise values over {TRANSITIONS} transitions");
        Ok(())
    }
}

fn check_values(name: &str, width: usize, actual: &[f64], expected: &[u8]) -> Result<()> {
    for (i, (&value, &word)) in actual.iter().zip(expected.as_chunks::<8>().0).enumerate() {
        if !value.is_finite() || value.to_le_bytes() != word {
            return Err(format!(
                "{name} decision {}, lane {}, slot {}: got {value:?}, expected {:?}",
                i / width / WORLDS,
                (i / width) % WORLDS,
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
    let mut phases = Vec::new();
    if tick.is_multiple_of(TICKS) {
        // The reference's forward() refreshes gearbox loads before observing
        // the state. Its subsequent step() repeats the kinematic pass.
        if tick != 0 {
            phases.extend([Hold, Kinematics, Forces, Forward]);
        }
        phases.push(Decide);
    }
    phases.extend([Servo, Kinematics, Forces, Integrate]);
    if (tick + 1).is_multiple_of(TICKS) {
        phases.push(Reward);
    }
    phases
}

struct Decision<'d> {
    ticks: Vec<CudaGraph<'d>>,
}

impl<'d> Decision<'d> {
    fn build(
        driver: &'d CudaDriver,
        task: CUmodule,
        actor: CUmodule,
        batch: &Buffers,
        physics: &PhysicsStages<'_>,
        ports: &Ports,
        index: usize,
    ) -> Result<Self> {
        use Arg::{Address as Ptr, Unsigned as Size};
        let sample = index * WORLDS;
        let start = sample * TICKS;
        let final_state = (start + (TICKS - 1) * WORLDS) * ADVANCE;
        let observations = port(ports.observations, sample * FEATURES);
        let actions = port(ports.actions, sample * ACTIONS);
        let held = index
            .checked_sub(1)
            .map_or(0, |prior| port(ports.actions, prior * WORLDS * ACTIONS));
        let observe = [
            Ptr(state(batch.qpos, start * 22)),
            Ptr(state(batch.velocity, start * 21)),
            Ptr(observations),
            Size(WORLDS as u32),
        ];
        let predict = [
            Ptr(ports.weights),
            Ptr(observations),
            Ptr(port(ports.noise, sample * ACTIONS)),
            Ptr(actions),
            Size(WORLDS as u32),
            Size(ACTIONS as u32),
            Size(1),
            Size(FEATURES as u32),
            Size(ACTIONS as u32),
        ];
        let target = [
            Ptr(held),
            Ptr(state(ports.target, start * MOTORS)),
            Size(ACTIONS as u32),
            Size(WORLDS as u32),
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
            Size(WORLDS as u32),
        ];
        let sense = driver.get_function(task, "microduck_observe")?;
        let evaluate = driver.get_function(actor, "hosted_policy_actor")?;
        let delay = driver.get_function(task, "microduck_target")?;
        let outcome = driver.get_function(task, "microduck_reward")?;
        let decide = [
            kernel(sense, WORLDS, 128, &observe, &[]),
            kernel(evaluate, WORLDS * ACTIONS, 128, &predict, &[0]),
            kernel(delay, WORLDS, 128, &target, &[1]),
        ];
        let score = [kernel(outcome, WORLDS, 128, &reward, &[])];
        let mut ticks = Vec::with_capacity(TICKS);
        for substep in 0..TICKS {
            let sections: Vec<_> = schedule(index * TICKS + substep)
                .into_iter()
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
            ticks.push(unsafe { driver.build_graph_sections(&sections)? });
        }
        Ok(Self { ticks })
    }
}

struct Training<'d> {
    ports: Ports,
    decisions: Vec<Decision<'d>>,
    reset: CudaGraph<'d>,
    learner: Learner<'d>,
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
        let decisions = (0..DECISIONS)
            .map(|i| Decision::build(driver, task, actor, batch, physics, &ports, i))
            .collect::<Result<_>>()?;
        let learner = Learner::new_schedule(
            driver,
            trace.0,
            ports.weights,
            (ports.observations, ports.rewards),
            1,
        )?;
        // The first pose, warm start and BAM history are immutable input slots.
        // Every subsequent slot is overwritten by the preceding integration.
        let reset =
            unsafe { driver.build_graph(&[clear(batch.cursor, 4), clear(batch.status, 4)])? };
        Ok(Self {
            ports,
            decisions,
            reset,
            learner,
        })
    }

    fn sample(&self, driver: &CudaDriver, batch: &Buffers) -> Result<u64> {
        enqueue([&self.reset])?;
        self.learner.reset()?;
        driver.synchronize()?;
        let start = Instant::now();
        for decision in &self.decisions {
            for tick in &decision.ticks {
                enqueue([tick])?;
            }
        }
        self.learner.train_at(0)?;
        driver.synchronize()?;
        let elapsed = start.elapsed();
        batch.check_execution(driver)?;
        Ok(elapsed.as_nanos().try_into()?)
    }
}

fn check_final(driver: &CudaDriver, trace: &Trace, batch: &Buffers) -> Result<()> {
    let start = (SAMPLES - WORLDS) * ADVANCE;
    let advanced = read(driver, state(batch.advanced, start), WORLDS * ADVANCE)?;
    for (name, width, offset) in [
        ("next_qpos", 22, POSITION),
        ("next_qvel", 21, VELOCITY),
        ("next_qacc_warmstart", 21, 21),
    ] {
        let expected = trace.real_range(
            name,
            SAMPLES * width,
            (SAMPLES - WORLDS) * width..SAMPLES * width,
        )?;
        for (lane, row) in advanced.chunks_exact(ADVANCE).enumerate() {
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

pub(super) fn run(
    driver: &CudaDriver,
    trace: &Trace,
    batch: &Buffers,
    physics: &PhysicsStages<'_>,
    build: &Path,
    samples: u32,
) -> Result<()> {
    let training = Training::new(driver, trace, batch, physics, build)?;
    training.sample(driver, batch)?;
    training.ports.check(driver, trace)?;
    super::compare(driver, trace, batch)?;
    training.learner.check_at(0, true)?;
    if samples == 0 {
        return Ok(());
    }
    let mut times = Vec::new();
    for sample in 1..=samples {
        let ns = training.sample(driver, batch)?;
        check_final(driver, trace, batch)?;
        training.learner.check_at(0, false)?;
        times.extend_from_slice(&ns.to_le_bytes());
        println!(
            "MicroDuck training sample {sample}: {:.6} ms, final state and PPO verified",
            ns as f64 / 1e6
        );
    }
    fs::write(trace.0.join("native_ns.bin"), times)?;
    Ok(())
}

#[test]
fn policy_ticks_match_forward_drive_step_reward_order() {
    use Phase::*;
    let ticks: Vec<_> = (0..DECISIONS * TICKS).map(schedule).collect();
    assert_eq!(ticks[0], [Decide, Servo, Kinematics, Forces, Integrate]);
    let boundary = [
        Hold, Kinematics, Forces, Forward, Decide, Servo, Kinematics, Forces, Integrate,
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
}
