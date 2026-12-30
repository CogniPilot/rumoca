// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare both the local map and its independently integrated horizon to the
//! pinned external probes. No external next state is fed to a rollout step.
mod difference;

use crate::{
    Result,
    runtime::{
        self, ACTION, BAR, Input, JOINTS, LOAD, Mode, OBS, Q, RAW_BAR, SCORE, SEED, STATE, State,
        V, Walker,
    },
};
use serde::Serialize;
use serde_json::{Value, json};
use std::collections::BTreeMap;

const QV: usize = Q + V;
const END: usize = SEED - JOINTS;

fn number(v: &Value) -> Result<f32> {
    let x = v.as_f64().ok_or("expected number")? as f32;
    if !x.is_finite() {
        return Err("nonfinite reference".into());
    }
    Ok(x)
}

fn vector<const N: usize>(v: &Value) -> Result<[f32; N]> {
    let values = v
        .as_array()
        .filter(|x| x.len() == N)
        .ok_or_else(|| format!("expected {N} scalars"))?;
    let mut out = [0.; N];
    for (slot, entry) in out.iter_mut().zip(values) {
        *slot = number(entry)?;
    }
    Ok(out)
}

fn state(v: &Value, i: usize) -> Result<State> {
    let mut x = [0.; STATE];
    x[..Q].copy_from_slice(&vector::<Q>(&v["qpos"][i])?);
    x[Q..QV].copy_from_slice(&vector::<V>(&v["qvel"][i])?);
    x[QV..QV + V].copy_from_slice(&vector::<V>(&v["warm"][i])?);
    x[QV + V..STATE - JOINTS].copy_from_slice(&vector::<{ 2 * V + 2 }>(&v["act"][i])?);
    x[STATE - JOINTS..].copy_from_slice(&vector::<JOINTS>(&v["previous"][i])?);
    Ok(x)
}

fn seed(v: &Value, i: usize) -> Result<[f32; SEED]> {
    let x = state(v, i)?;
    if x[QV..QV + V].iter().any(|&k| k != 0.) {
        return Err("warm starts carry no derivative".into());
    }
    let mut bar = [0.; SEED];
    bar[..QV].copy_from_slice(&x[..QV]);
    bar[QV..].copy_from_slice(&x[QV + V..]);
    Ok(bar)
}

#[derive(Default, Serialize)]
struct Error {
    rows: usize,
    max_abs: f64,
    max_normalized_l2: f64,
}

#[derive(Default)]
struct Report {
    errors: BTreeMap<&'static str, Error>,
    probes: difference::Probes,
}

impl Report {
    fn compare(
        &mut self,
        group: &'static str,
        actual: &[f32],
        expected: &[f32],
        abs: f64,
        rel: f64,
    ) {
        assert_eq!(actual.len(), expected.len());
        let e = self.errors.entry(group).or_default();
        e.rows += 1;
        let (mut residual, mut norm) = (0., 0.);
        for (&x, &y) in actual.iter().zip(expected) {
            let d = f64::from(x) - f64::from(y);
            residual += d * d;
            norm += f64::from(y).powi(2);
            e.max_abs = e.max_abs.max(d.abs());
        }
        e.max_normalized_l2 = e
            .max_normalized_l2
            .max(residual.sqrt() / (abs + rel * norm.sqrt()));
    }

    fn local(
        &mut self,
        v: &Value,
        i: usize,
        row: &runtime::Output,
        bar: &runtime::Output,
    ) -> Result<()> {
        let next = state(&v["next"], i)?;
        self.compare("position", &row[..Q], &next[..Q], 1e-6, 2e-6);
        self.compare("velocity", &row[Q..QV], &next[Q..QV], 1e-5, 2e-5);
        self.compare("warm", &row[QV..QV + V], &next[QV..QV + V], 2e-3, 2e-5);
        self.compare("feedback", &row[QV + V..STATE], &next[QV + V..], 1e-5, 2e-5);
        self.compare(
            "observation",
            &row[STATE..SCORE],
            &vector::<OBS>(&v["obs"][i])?,
            1e-6,
            1e-6,
        );
        self.compare(
            "reward",
            &row[SCORE..SCORE + 1],
            &[number(&v["reward"][i])?],
            1e-6,
            1e-6,
        );
        self.compare(
            "action",
            &row[ACTION..ACTION + JOINTS],
            &vector::<JOINTS>(&v["action"][i])?,
            1e-6,
            1e-6,
        );
        self.compare(
            "control",
            &row[ACTION + JOINTS..BAR],
            &vector::<JOINTS>(&v["ctrl"][i])?,
            1e-6,
            1e-6,
        );
        for (key, y) in [("vjp", row), ("act_only_vjp", bar)] {
            let ds = seed(&v[key], i)?;
            let da = vector::<JOINTS>(&v[key]["raw"][i])?;
            self.compare(key, &y[BAR..RAW_BAR], &ds, 1e-5, 2e-4);
            self.compare(
                "recurrent_vjp",
                &y[BAR + QV..RAW_BAR],
                &ds[QV..],
                2e-6,
                2e-4,
            );
            self.compare("raw_vjp", &y[RAW_BAR..RAW_BAR + JOINTS], &da, 4e-6, 2e-4);
        }
        Ok(())
    }
}

fn set_load(x: &mut Input, state: &[f32], obs: &Value, reward: &Value) -> Result<()> {
    x[LOAD..LOAD + SEED].copy_from_slice(state);
    x[LOAD + SEED..LOAD + SEED + OBS].copy_from_slice(&vector::<OBS>(obs)?);
    x[LOAD + SEED + OBS] = number(reward)?;
    Ok(())
}

fn local(
    w: &mut Walker,
    v: &Value,
    commands: &[f32],
    worlds: usize,
    report: &mut Report,
) -> Result<Vec<Input>> {
    let mut batch = Vec::new();
    for i in 0..worlds {
        let mut x = runtime::input(
            &state(&v["state"], i)?,
            &vector::<JOINTS>(&v["raw"][i])?,
            commands,
        );
        let r = &v["seed"];
        set_load(&mut x, &seed(r, i)?, &r["obs"][i], &r["reward"][i])?;
        batch.push(x);
    }
    let mut active = batch.clone();
    for x in &mut active {
        x[LOAD..LOAD + QV].fill(0.);
        x[LOAD + END..].fill(0.);
    }
    let observed = w.run(Mode::Observe, &batch)?;
    let full = w.run(Mode::Pullback, &batch)?;
    let recurrent = w.run(Mode::Pullback, &active)?;
    report.probes.sample(w, &batch, &full)?;
    for i in 0..worlds {
        if full[i][STATE..SCORE] != observed[i][STATE..SCORE] {
            return Err("policy observation mismatch".into());
        }
        if full[i][..BAR] != recurrent[i][..BAR] {
            return Err("seeds changed primal".into());
        }
        report.local(v, i, &full[i], &recurrent[i])?;
    }
    Ok(batch)
}

struct Tape {
    samples: Vec<Input>,
    done: Vec<bool>,
}

fn reverse(w: &mut Walker, tape: &mut [Tape], roll: &Value, report: &mut Report) -> Result<()> {
    let n = tape[0].samples.len();
    let v = &roll["vjp"];
    let r = &roll["seed"];
    let mut carry = (0..n).map(|i| seed(r, i)).collect::<Result<Vec<_>>>()?;
    for (t, frame) in tape.iter_mut().enumerate().rev() {
        for (i, x) in frame.samples.iter_mut().enumerate() {
            // Reset severs only the future state. The terminating reward and
            // observation still belong to this decision.
            if frame.done[i] {
                carry[i].fill(0.);
            }
            set_load(x, &carry[i], &r["obs"][t][i], &r["reward"][t][i])?;
        }
        for (i, row) in w.run(Mode::Pullback, &frame.samples)?.iter().enumerate() {
            carry[i].copy_from_slice(&row[BAR..RAW_BAR]);
            let raw = vector::<JOINTS>(&v["raw"][t][i])?;
            report.compare(
                "rollout_raw_vjp",
                &row[RAW_BAR..RAW_BAR + JOINTS],
                &raw,
                5e-5,
                2e-3,
            );
        }
    }
    for (i, x) in carry.iter().enumerate() {
        report.compare("rollout_state_vjp", x, &seed(v, i)?, 1e-4, 2e-3);
    }
    Ok(())
}

pub(crate) fn project(w: &mut Walker, doc: &[u8]) -> Result<Value> {
    let root: Value = serde_json::from_slice(doc)?;
    let frames = root["frames"]
        .as_array()
        .filter(|v| !v.is_empty())
        .ok_or("missing frames")?;
    let cmd = vector::<3>(&root["command"])?;
    let mut ages: Vec<usize> = serde_json::from_value(frames[0]["age"].clone())?;
    let worlds = ages.len();
    let mut x = (0..worlds)
        .map(|i| state(&frames[0]["state"], i))
        .collect::<Result<Vec<_>>>()?;
    let time_limit = root["time_limit"].as_u64().ok_or("missing time_limit")? as usize;
    let initial = w.initial()?;
    let mut report = Report::default();
    let mut tape = vec![];
    let (mut falls, mut timeouts) = (0, 0);
    for (t, v) in frames.iter().enumerate() {
        if v["age"] != json!(ages) {
            return Err(format!("age divergence at {t}").into());
        }
        let mut samples = local(w, v, &cmd, worlds, &mut report)?;
        for (row, s) in samples.iter_mut().zip(&x) {
            row[..STATE].copy_from_slice(s);
        }
        let mut done = Vec::new();
        for (i, row) in w.run(Mode::Forward, &samples)?.iter().enumerate() {
            let fallen = row[SCORE + 1] != 0.;
            ages[i] += 1;
            let end = fallen || ages[i] >= time_limit;
            if v["done"][i] != end || v["fallen"][i] != fallen {
                return Err(format!("reset divergence at {t}/{i}").into());
            }
            let next = state(&v["next"], i)?;
            report.compare("rollout_pose", &row[..Q], &next[..Q], 1e-5, 5e-5);
            report.compare("rollout_velocity", &row[Q..QV], &next[Q..QV], 1e-4, 1e-3);
            report.compare(
                "rollout_reward",
                &row[SCORE..SCORE + 1],
                &[number(&v["reward"][i])?],
                1e-5,
                1e-4,
            );
            x[i].copy_from_slice(&row[..STATE]);
            if end {
                x[i] = initial;
                ages[i] = 0;
                falls += usize::from(fallen);
                timeouts += usize::from(!fallen);
            }
            done.push(end);
        }
        tape.push(Tape { samples, done });
    }
    reverse(w, &mut tape, &root["rollout"], &mut report)?;
    let passed =
        falls > 0 && timeouts > 0 && report.errors.values().all(|v| v.max_normalized_l2 <= 1.);
    Ok(
        json!({"worlds":worlds,"decisions":frames.len(),"falls":falls,"timeouts":timeouts,"errors":report.errors,"directional_raw":report.probes.report(worlds)?,"passed":passed}),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn derivative_state_omits_only_the_warm_start_slot() -> Result<()> {
        let mut x = json!({
            "qpos":[vec![1.;Q]],"qvel":[vec![2.;V]],"warm":[vec![0.;V]],
            "act":[vec![3.;2*V+2]],"previous":[vec![4.;JOINTS]]
        });
        let bar = seed(&x, 0)?;
        assert_eq!(bar[..Q], [1.; Q]);
        assert_eq!(bar[Q..QV], [2.; V]);
        assert_eq!(bar[QV..END], [3.; 2 * V + 2]);
        assert_eq!(bar[END..], [4.; JOINTS]);
        x["warm"][0][0] = json!(1.);
        assert!(seed(&x, 0).is_err());
        Ok(())
    }
}
