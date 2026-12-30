// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay one external ∇PO update or train from the same initial policy.
//! Draws are supplied only to the replay. Fresh training samples on device.
use crate::{
    Result, Run,
    resident::{self, EPOCHS, HIDDEN, HORIZON, MODEL, REPORT, TRACE},
    runtime::{Device, JOINTS, OBS, Q, V, Walker},
    validation::Report,
};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{fs, path::PathBuf};

#[derive(clap::Args)]
pub(crate) struct Train {
    #[command(flatten)]
    run: Run,
    #[arg(long)]
    initial: PathBuf,
    #[arg(long)]
    updates: usize,
    #[arg(long)]
    verify_one: Option<PathBuf>,
    /// Use the first N episode ages from a wider initial state for native draws.
    #[arg(long, conflicts_with = "verify_one")]
    worlds: Option<usize>,
    /// Record every CUDA world after each decision for Lab. Includes readback in timing.
    #[arg(long, conflicts_with = "verify_one")]
    record_poses: bool,
    /// Restore the actor and its observation statistics for a live run.
    #[arg(long, requires = "record_poses")]
    warm_start: Option<PathBuf>,
}

type Layers = Vec<(Vec<Vec<f32>>, Vec<f32>)>;

#[derive(Deserialize)]
struct Policy {
    net: Layers,
    obs_norm: (Vec<f32>, Vec<f32>),
}

#[derive(Deserialize)]
struct Checkpoint {
    actor: Policy,
    count: Option<f32>,
}

#[derive(Deserialize)]
struct Initial {
    seed: u32,
    worlds: usize,
    q0: Vec<f32>,
    act0: Vec<f32>,
    ages: Vec<usize>,
    actor: Policy,
    critic: Layers,
    norm: (Vec<f32>, Vec<f32>, f32),
    noise: Vec<Vec<[f32; JOINTS]>>,
    actor_indices: Vec<Vec<usize>>,
    critic_indices: Vec<usize>,
}

fn pack(w: &Layers, width: usize, io: &mut Vec<f32>) -> Result<()> {
    if w.len() != 3 {
        return Err("expected two hidden layers".into());
    }
    let shapes = [(OBS, HIDDEN), (HIDDEN, HIDDEN), (HIDDEN, width)];
    for ((matrix, bias), (n, m)) in w.iter().zip(shapes) {
        if matrix.len() != n || !matrix.iter().all(|x| x.len() == m) || bias.len() != m {
            return Err(format!("expected [{n},{m}] weights and {m} biases").into());
        }
        io.extend(matrix.iter().flatten());
        io.extend(bias);
    }
    Ok(())
}

fn take<'a>(x: &mut &'a [f32], n: usize) -> &'a [f32] {
    let (head, rest) = x.split_at(n);
    *x = rest;
    head
}

fn network(x: &mut &[f32], width: usize) -> Layers {
    let shapes = [(OBS, HIDDEN), (HIDDEN, HIDDEN), (HIDDEN, width)];
    shapes
        .into_iter()
        .map(|(n, m)| {
            let w = take(x, n * m)
                .chunks_exact(m)
                .map(<[f32]>::to_vec)
                .collect();
            (w, take(x, m).to_vec())
        })
        .collect()
}

impl Initial {
    fn replay(&self, io: &mut Vec<f32>) -> Result<()> {
        let n = self.worlds;
        let rows = n.checked_mul(HORIZON).ok_or("sample extent overflow")?;
        let valid = |x: &Vec<usize>| x.len() == rows && x.iter().all(|&i| i < rows);
        if self.noise.len() != HORIZON
            || !self.noise.iter().all(|r| r.len() == n)
            || self.actor_indices.len() != EPOCHS
            || !self.actor_indices.iter().all(valid)
            || !valid(&self.critic_indices)
            || rows > 1 << 24
        {
            return Err("invalid first-order draw shape or index".into());
        }
        let mut order = self.critic_indices.clone();
        order.sort_unstable();
        if !order.iter().copied().eq(0..rows) {
            return Err("critic permutation has duplicates".into());
        }
        io.extend(self.noise.iter().flatten().flatten());
        io.extend(
            self.actor_indices
                .iter()
                .flatten()
                .chain(&self.critic_indices)
                .map(|&x| x as f32),
        );
        Ok(())
    }

    fn encode(&self, w: &mut Walker, replay: bool) -> Result<Vec<f32>> {
        if self.worlds == 0
            || self.worlds != self.ages.len()
            || self.ages.iter().any(|&age| age >= 250)
        {
            return Err("invalid world count or initial ages".into());
        }
        let state = w.initial()?;
        if state[..Q] != self.q0 || state[Q + 2 * V..Q + 4 * V + 2] != self.act0 {
            return Err("reset state disagrees with compiled model".into());
        }
        if self.norm.0.len() != OBS
            || self.norm.1.len() != OBS
            || self.norm.2 <= 0.
            || self.norm.1.iter().any(|&x| x < 0.)
            || self.actor.obs_norm.0 != self.norm.0
            || self.actor.obs_norm.1 != self.norm.1
        {
            return Err("inconsistent initial observation statistics".into());
        }
        let mut io = Vec::new();
        pack(&self.actor.net, JOINTS, &mut io)?;
        pack(&self.critic, 1, &mut io)?;
        io.extend(&self.norm.0);
        io.extend(&self.norm.1);
        io.push(self.norm.2);
        io.extend(self.ages.iter().map(|&x| x as f32));
        if replay {
            self.replay(&mut io)?;
        }
        if !io.iter().all(|x| x.is_finite()) {
            return Err("nonfinite model or draw".into());
        }
        Ok(io)
    }
}

fn check_row(
    report: &mut Report,
    mut row: &[f32],
    source: &Value,
    t: usize,
    i: usize,
) -> Result<()> {
    let r = &source["rows"];
    let pi = &source["policy"];
    report.check("pre_obs", take(&mut row, OBS), &r["cobs_pre"][t][i], 1e-5)?;
    report.check("next_obs", take(&mut row, OBS), &r["cobs"][t][i], 1e-5)?;
    report.check("action", take(&mut row, JOINTS), &r["a_pi"][t][i], 1e-6)?;
    let flags = take(&mut row, 4);
    report.check("reward", flags[0], &r["r"][t][i], 1e-6)?;
    report.check("next_value", flags[1], &r["v2"][t][i], 1e-6)?;
    if r["term"][t][i] != (flags[2] != 0.) || r["done"][t][i] != (flags[3] != 0.) {
        return Err(format!("termination mismatch {t}/{i}").into());
    }
    report.check(
        "action_gradient",
        take(&mut row, JOINTS),
        &pi["action_loss_gradient"][t][i],
        2e-6,
    )?;
    report.check(
        "targets",
        take(&mut row, JOINTS),
        &pi["targets"][t][i],
        2e-4,
    )?;
    report.check(
        "value_target",
        row[1],
        &source["value"]["targets"][t][i],
        2e-5,
    )?;
    if pi["weights"][t][i].as_f64() != Some(f64::from(row[0])) {
        return Err(format!("regression mask mismatch {t}/{i}").into());
    }
    Ok(())
}

fn verify(source: &Value, io: &[f32], n: usize) -> Result<Value> {
    let mut report = Report::default();
    let mut rest = &io[REPORT..];
    let pi = &source["policy"];
    report.check(
        "actor",
        network(&mut rest, JOINTS),
        &source["actor"]["net"],
        2e-5,
    )?;
    report.check("critic", network(&mut rest, 1), &source["critic"], 2e-6)?;
    let norm = (
        take(&mut rest, OBS),
        take(&mut rest, OBS),
        take(&mut rest, 1)[0],
    );
    report.check("norm", norm, &source["cnorm"], 1e-5)?;
    report.check("age", take(&mut rest, n), &pi["age"], 0.)?;
    for (i, row) in rest.as_chunks::<TRACE>().0.iter().enumerate() {
        check_row(&mut report, row, source, i / n, i % n)?;
    }
    report.check("loss", io[3], &pi["loss"], 1e-5)?;
    report.check("policy_loss", io[4], &pi["regression_loss"], 1e-5)?;
    report.check("value_loss", io[5], &source["value"]["loss"], 1e-5)?;
    Ok(report.finish())
}

impl Train {
    fn save_policy(&self, initial: &Initial, update: usize, mut packed: &[f32]) -> Result<()> {
        if packed.len() != MODEL || !packed.iter().all(|value| value.is_finite()) {
            return Err("invalid policy export".into());
        }
        let net = network(&mut packed, JOINTS);
        let _ = network(&mut packed, 1);
        let norm = [take(&mut packed, OBS), take(&mut packed, OBS)];
        let policy = json!({"seed":initial.seed,"worlds":initial.worlds,"update":update,
            "actor":{"net":net,"obs_norm":norm},"count":packed[0]});
        let folder = if update == self.updates {
            self.run.out.clone()
        } else {
            self.run.out.join(format!("ckpt/actor_{update:06}"))
        };
        fs::create_dir_all(&folder)?;
        let temp = folder.join("policy.tmp");
        fs::write(&temp, serde_json::to_vec(&policy)?)?;
        fs::rename(temp, folder.join("policy.json"))?;
        Ok(())
    }

    pub(crate) fn train(&self) -> Result<()> {
        let mut initial: Initial = serde_json::from_slice(&fs::read(&self.initial)?)?;
        if let Some(path) = &self.warm_start {
            let saved: Checkpoint = serde_json::from_slice(&fs::read(path)?)?;
            initial.actor = saved.actor;
            initial.norm.0.clone_from(&initial.actor.obs_norm.0);
            initial.norm.1.clone_from(&initial.actor.obs_norm.1);
            if let Some(count) = saved.count {
                initial.norm.2 = count;
            }
        }
        let n = self.worlds.unwrap_or(initial.worlds);
        if n == 0 || n > initial.worlds || initial.worlds != initial.ages.len() {
            return Err("expected between one and the supplied number of episode ages".into());
        }
        initial.worlds = n;
        initial.ages.truncate(n);
        let replay = self.verify_one.is_some();
        let mut host = Walker::open(&self.run.bundle, Device::Cpu)?;
        let mut io = initial.encode(&mut host, replay)?;
        fs::create_dir_all(&self.run.out)?;
        let mut checkpoints = Vec::new();
        let mode = match (self.run.device, self.record_poses, replay) {
            (Device::Cpu, true, _) => return Err("pose recording requires --device cuda".into()),
            (Device::Cuda, true, _) => resident::Training::Record,
            (_, _, true) => resident::Training::Replay,
            _ => resident::Training::Standard,
        };
        let clock = resident::execute(
            &self.run,
            n,
            self.updates,
            initial.seed,
            mode,
            &mut io,
            |update, packed| {
                self.save_policy(&initial, update, packed)?;
                checkpoints.push(update);
                Ok(())
            },
        )?;
        let verification = if let Some(path) = &self.verify_one {
            let source = serde_json::from_slice(&fs::read(path)?)?;
            Some(verify(&source, &io, n)?)
        } else {
            None
        };
        let transitions = n
            .checked_mul(HORIZON)
            .and_then(|v| v.checked_mul(self.updates))
            .ok_or("transition count overflow")?;
        let elapsed_s = clock.elapsed_s;
        let warm_steps_per_second = clock
            .first_update_s
            .filter(|t| self.updates > 1 && elapsed_s > *t)
            .map(|t| (transitions - n * HORIZON) as f64 / (elapsed_s - t));
        let mut metrics = json!({"seed":initial.seed,"worlds":n,"updates":self.updates,"horizon":HORIZON,
            "device":self.run.device,"learner":self.run.device,"elapsed_s":elapsed_s,"setup_s":clock.setup_s,
            "checkpoints":checkpoints,"first_update_s":clock.first_update_s,"warm_steps_per_second":warm_steps_per_second,
            "first_mean_reward":clock.first_mean_reward,"warm_update_ns":clock.warm_update_ns,
            "steps_per_second":transitions as f64/elapsed_s,"mean_reward":io[1],"terminations":io[2] as u64,
            "draws":if replay{"upstream replay"}else{"native counter draws"},"verification":verification});
        if self.record_poses {
            metrics["recorded_poses"] = json!(true);
            metrics["warm_start"] = json!(self.warm_start.is_some());
        }
        fs::write(
            self.run.out.join("result.json"),
            serde_json::to_vec_pretty(&metrics)?,
        )?;
        println!("{metrics}");
        if verification.is_some_and(|v| v["passed"] != true) {
            return Err("first update exceeded tolerances".into());
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn actor_and_critic_weights_roundtrip_in_input_major_order() -> Result<()> {
        for width in [1, JOINTS] {
            let mut id = 0;
            let mut value = || {
                id += 1;
                id as f32
            };
            let mut layers = Vec::new();
            for (n, m) in [(OBS, HIDDEN), (HIDDEN, HIDDEN), (HIDDEN, width)] {
                let mut row = || (0..m).map(|_| value()).collect::<Vec<_>>();
                layers.push(((0..n).map(|_| row()).collect(), row()));
            }
            let mut flat = vec![];
            pack(&layers, width, &mut flat)?;
            assert!(flat.iter().copied().eq((1..=id).map(|k| k as f32)));
            let mut bytes = &flat[..];
            assert_eq!(network(&mut bytes, width), layers);
            assert!(bytes.is_empty());
            layers[0].0[0].pop();
            assert!(pack(&layers, width, &mut flat).is_err());
        }
        Ok(())
    }

    #[test]
    fn replay_rejects_bad_permutations_and_out_of_range_samples() {
        let samples = vec![0; HORIZON];
        let mut input = Initial {
            worlds: 1,
            seed: 0,
            q0: vec![],
            act0: vec![],
            ages: vec![0],
            actor: Policy {
                net: vec![],
                obs_norm: (vec![], vec![]),
            },
            critic: vec![],
            norm: (vec![], vec![], 1.),
            noise: vec![vec![[0.; JOINTS]]; HORIZON],
            actor_indices: vec![samples.clone(); EPOCHS],
            critic_indices: (0..HORIZON).rev().collect(),
        };
        let mut io = vec![];
        assert!(input.replay(&mut io).is_ok());
        assert_eq!(io.len(), (JOINTS + EPOCHS + 1) * HORIZON);
        input.actor_indices[0][0] = HORIZON;
        assert!(input.replay(&mut io).is_err());
        input.actor_indices[0][0] = 0;
        input.critic_indices = samples;
        assert!(input.replay(&mut io).is_err());
    }
}
