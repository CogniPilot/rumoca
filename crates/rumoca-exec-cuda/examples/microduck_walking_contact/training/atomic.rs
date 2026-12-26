// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Untimed checks for trajectories using unordered FP32 gradient-norm additions.

use super::{ACTIONS, ADVANCE, FEATURES, MOTORS, POSITION, Ports, TICKS, VELOCITY, inputs, state};
use crate::{
    Arg::{Address, Unsigned},
    Buffers, CUdeviceptr, CudaDriver, Result, Trace, kernel,
    learner::{enqueue, transitions},
    read, upload, verify,
};
use rumoca_exec_cuda::{CUmodule, CudaGraph};

pub(crate) fn require_baseline(trace: &Trace, samples: u32) -> Result<()> {
    let bytes = trace.words("native_ns")?;
    let (times, tail) = bytes.as_chunks::<8>();
    if samples == 0
        || times.len() != samples as usize
        || !tail.is_empty()
        || times.contains(&[0; 8])
    {
        return Err("atomic comparison requires completed deterministic training samples".into());
    }
    Ok(())
}

pub(super) struct Audit<'d> {
    replay: CudaGraph<'d>,
    actions: CUdeviceptr,
    targets: CUdeviceptr,
}

impl<'d> Audit<'d> {
    // Independently evaluate the generated actor on the actual observations
    // using the original weights and noise. Recompute one target per decision
    // to check the one-decision delay and the four-tick hold.
    pub(super) fn new(
        driver: &'d CudaDriver,
        trace: &Trace,
        task: CUmodule,
        actor: CUmodule,
        ports: &Ports,
    ) -> Result<Self> {
        let n = transitions();
        let worlds = crate::worlds();
        let actions = driver.alloc::<f64>(n * ACTIONS)?;
        let targets = driver.alloc::<f32>(n * MOTORS)?;
        let weights = inputs(
            trace,
            "policy_weights",
            1,
            ACTIONS * FEATURES,
            MOTORS * FEATURES,
        )?;
        let noise = inputs(trace, "policy_noise", n, ACTIONS, MOTORS)?;
        let predict = [
            Address(upload(driver, &weights)?),
            Address(ports.observations),
            Address(upload(driver, &noise)?),
            Address(actions),
            Unsigned(n as u32),
            Unsigned(ACTIONS as u32),
            Unsigned(1),
            Unsigned(FEATURES as u32),
            Unsigned(ACTIONS as u32),
        ];
        let target = |src, dst, count| {
            [
                Address(src),
                Address(dst),
                Unsigned(ACTIONS as u32),
                Unsigned(count),
                Unsigned(1),
            ]
        };
        let first = target(0, targets, worlds);
        let rest = n - worlds as usize;
        let held = target(
            actions,
            state(targets, worlds as usize * MOTORS),
            rest as u32,
        );
        let evaluate = driver.get_function(actor, "hosted_policy_actor")?;
        let delay = driver.get_function(task, "microduck_target")?;
        let nodes = [
            kernel(evaluate, n * ACTIONS, 128, &predict, &[]),
            kernel(delay, worlds as usize, 128, &first, &[]),
            kernel(delay, rest, 128, &held, &[0]),
        ];
        // All buffers live on the driver; independent output slices are disjoint.
        let replay = unsafe { driver.build_graph(&nodes)? };
        Ok(Self {
            replay,
            actions,
            targets,
        })
    }

    pub(super) fn check(
        &self,
        driver: &CudaDriver,
        trace: &Trace,
        batch: &Buffers,
        ports: &Ports,
        warmup: bool,
    ) -> Result<()> {
        enqueue([&self.replay])?;
        driver.synchronize()?;
        let n = transitions();
        let mut actions = vec![0.0_f64; n * ACTIONS];
        driver.copy_d2h(&mut actions, self.actions)?;
        for (name, address, width) in [
            ("policy_observation", ports.observations, FEATURES),
            ("policy_action", ports.actions, ACTIONS),
            ("policy_reward", ports.rewards, 1),
            ("policy_terminal", ports.terminal, 1),
        ] {
            let mut actual = vec![0.0_f64; n * width];
            driver.copy_d2h(&mut actual, address)?;
            check_policy(name, &actual, &actions)?;
            if warmup && matches!(name, "policy_observation" | "policy_action") {
                let expected = inputs(trace, name, n, width, width)?;
                super::check_values(name, width, &actual[..batch.worlds * width], &expected)?;
            }
        }
        let targets = read(driver, self.targets, n * MOTORS)?;
        let held = read(driver, ports.target, batch.samples * MOTORS)?;
        check_targets(&targets, &held, batch.worlds)?;
        batch.actuation.check_atomic(driver, trace, batch, warmup)?;
        check_trajectory(driver, trace, batch, warmup)
    }
}

fn check_policy(name: &str, values: &[f64], actions: &[f64]) -> Result<()> {
    for (i, &v) in values.iter().enumerate() {
        let invalid = match name {
            "policy_terminal" => v != 0.0,
            "policy_observation" => i % FEATURES == 0 && v != 1.0,
            "policy_action" => {
                v.to_bits() != actions[i].to_bits() || (i % ACTIONS >= MOTORS && v != 0.0)
            }
            "policy_reward" => false,
            _ => return Err("unknown policy field".into()),
        };
        if invalid || !v.is_finite() {
            return Err(format!("invalid atomic {name}[{i}] = {v}").into());
        }
    }
    Ok(())
}

fn check_targets(expected: &[f32], held: &[f32], worlds: usize) -> Result<()> {
    let width = worlds * MOTORS;
    for (tick, target) in held.chunks_exact(width).enumerate() {
        let start = tick / TICKS * width;
        if target.iter().any(|v| !v.is_finite()) {
            return Err(format!("nonfinite BAM target on tick {tick}").into());
        }
        for (lane, row) in target.as_chunks::<MOTORS>().0.iter().enumerate() {
            let offset = start + lane * MOTORS;
            verify::same(
                "delayed BAM target",
                tick * worlds + lane,
                &expected[offset..][..MOTORS],
                row,
            )?;
        }
    }
    Ok(())
}

fn check_sample(row: &[f32], sample: usize) -> Result<()> {
    let iterations = row[191];
    let constraints = row[192];
    if row.iter().any(|v| !v.is_finite())
        || !(1.0..=10.0).contains(&iterations)
        || iterations.fract() != 0.0
        || !(15.0..=64.0).contains(&constraints)
        || constraints.fract() != 0.0
    {
        return Err(format!(
            "invalid atomic physics sample {sample}, {iterations} iterations, {constraints} rows"
        )
        .into());
    }
    Ok(())
}

fn check_trajectory(
    driver: &CudaDriver,
    trace: &Trace,
    batch: &Buffers,
    warmup: bool,
) -> Result<()> {
    let n = batch.samples;
    let advanced = read(driver, batch.advanced, n * ADVANCE)?;
    for (i, row) in advanced.as_chunks::<ADVANCE>().0.iter().enumerate() {
        check_sample(row, i)?;
    }
    for (name, width, start, ptr) in [
        ("next_qpos", 22, POSITION, batch.qpos),
        ("next_qvel", 21, VELOCITY, batch.velocity),
        ("next_qacc_warmstart", 21, 21, batch.warm),
    ] {
        let states = read(driver, ptr, n * width)?;
        let expected = warmup.then(|| trace.reals(name, n * width)).transpose()?;
        let mut peak = 0_f32;
        for (i, row) in advanced.as_chunks::<ADVANCE>().0.iter().enumerate() {
            let actual = &row[start..][..width];
            let next = (i + batch.worlds) * width;
            if next < states.len() {
                verify::same(name, i, actual, &states[next..][..width])?;
            }
            if let Some(values) = &expected {
                let previous = &values[i * width..][..width];
                peak = actual
                    .iter()
                    .zip(previous)
                    .map(|(x, y)| (x - y).abs())
                    .fold(peak, f32::max);
            }
        }
        if warmup {
            println!("MicroDuck atomic {name} max absolute drift from ordered Warp {peak:e}");
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::super::DECISIONS;
    use super::*;

    #[test]
    fn checks_atomic_outputs_against_their_own_actions_and_trajectory() {
        let expected = vec![1.0; DECISIONS * MOTORS];
        let mut held = vec![1.0; TICKS * expected.len()];
        assert!(check_targets(&expected, &held, 1).is_ok());
        held[TICKS * MOTORS + 1] = 0.0;
        assert!(check_targets(&expected, &held, 1).is_err());
        assert!(check_policy("policy_action", &[1.0], &[0.0]).is_err());
        assert!(check_policy("policy_terminal", &[1.0], &[]).is_err());
        let mut row = [0_f32; ADVANCE];
        row[191] = 10.0;
        row[192] = 64.0;
        assert!(check_sample(&row, 0).is_ok());
        row[192] = 65.0;
        assert!(check_sample(&row, 0).is_err());
        row[192] = 15.0;
        row[44] = f32::NAN;
        assert!(check_sample(&row, 0).is_err());
    }
}
