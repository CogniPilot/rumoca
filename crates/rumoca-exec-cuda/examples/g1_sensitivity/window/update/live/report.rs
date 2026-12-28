// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Measure the training clock across updates, including sampling and telemetry.
//! The policy export happens after the last timing boundary.
use super::super::super::METRICS;
use super::super::MINIBATCHES;
use super::{ACTOR_STEPS, CudaDriver, EPOCHS, HORIZON, Learner, Policy, Ptr, Result, Window};
use std::{
    fs::File,
    io::{BufWriter, Write},
    path::Path,
    time::{Duration, Instant},
};

const WARMUP: u32 = 2;

pub(super) struct Log {
    file: File,
    since: Option<Instant>,
    steps: u64,
    elapsed: Duration,
    worlds: u32,
}

impl Log {
    pub(super) fn new(out: &Path, seed: u32, n: u32) -> Result<Self> {
        let mut file = File::create_new(out.join("train.tsv"))?;
        writeln!(
            file,
            "update\tworlds\treplay_rows\telapsed_ns\traw_reward\tresets\tactor_loss\tregression_loss\tcritic_loss"
        )?;
        println!(
            "Live first-order training worlds={n} horizon={HORIZON} seed={seed} warmup={WARMUP}"
        );
        Ok(Self {
            file,
            since: None,
            steps: 0,
            elapsed: Duration::ZERO,
            worlds: n,
        })
    }

    pub(super) fn update(
        &mut self,
        start: Instant,
        w: &Window<'_>,
        l: &Learner,
        it: u32,
        rows: u32,
    ) -> Result<()> {
        let driver = w.pool.driver();
        let actor = w.actor_loss()?;
        let fit = mean_loss(driver, l.actor.losses, ACTOR_STEPS)?;
        let critic = mean_loss(driver, l.critic.losses, EPOCHS * MINIBATCHES)?;
        let values = w.fetch(w.metrics, METRICS * HORIZON as usize)?;
        if !values.iter().all(|x| x.is_finite()) {
            return Err("nonfinite live transition".into());
        }
        let mut reward = 0.0;
        let mut resets = 0;
        for row in values.as_chunks::<METRICS>().0 {
            reward += f64::from(row[0]);
            resets += u32::from(row[2] != 0.);
        }
        reward /= f64::from(l.projection.rows);
        let elapsed = start.elapsed().as_nanos();
        let update = it + 1;
        writeln!(
            self.file,
            "{update}\t{}\t{rows}\t{elapsed}\t{reward}\t{resets}\t{actor}\t{fit}\t{critic}",
            self.worlds
        )?;
        println!(
            "update={update} elapsed_ns={elapsed} reward={reward:.7} resets={resets} actor_loss={actor:.7} regression_loss={fit:.7} critic_loss={critic:.7}"
        );
        if update == WARMUP {
            self.since = Some(Instant::now());
        } else if let Some(clock) = self.since {
            self.elapsed = clock.elapsed();
            self.steps += u64::from(l.projection.rows);
        }
        Ok(())
    }

    pub(super) fn mean_ns(&self, updates: u32) -> Result<u64> {
        let count = u128::from(updates.checked_sub(WARMUP).ok_or("missing warmup")?);
        if count == 0 || self.steps as u128 != count * u128::from(self.worlds) * u128::from(HORIZON)
        {
            return Err("incomplete learner timing".into());
        }
        Ok(u64::try_from(
            (self.elapsed.as_nanos() + count / 2) / count,
        )?)
    }

    pub(super) fn finish(&self, out: &Path, w: &Window<'_>, p: &Policy, l: &Learner) -> Result<()> {
        let driver = w.pool.driver();
        for (key, ptr, n) in [
            ("actor_average", l.average, p.actor.count()),
            ("actor_after", p.actor.params, p.actor.count()),
            ("critic_after", p.critic.params, p.critic.count()),
            ("norm_after", p.norm, super::CRITIC * 2),
        ] {
            export(driver, out, key, ptr, n)?;
        }
        let rate = self.steps as f64 / self.elapsed.as_secs_f64();
        let summary = format!(
            "steps={} elapsed_ns={} steps_per_second={rate:.3}",
            self.steps,
            self.elapsed.as_nanos()
        );
        println!("native training {summary}");
        writeln!(File::create_new(out.join("throughput.txt"))?, "{summary}")?;
        Ok(())
    }
}

fn export(driver: &CudaDriver, out: &Path, key: &str, ptr: Ptr, n: usize) -> Result<()> {
    let mut values = vec![0_f32; n];
    driver.copy_d2h(&mut values, ptr)?;
    if values.iter().any(|v| !v.is_finite()) {
        return Err(format!("nonfinite {key}").into());
    }
    let mut output = BufWriter::new(File::create_new(out.join(format!("{key}.bin")))?);
    for v in values {
        output.write_all(&v.to_le_bytes())?;
    }
    output.flush()?;
    Ok(())
}

fn mean_loss(driver: &CudaDriver, src: Ptr, count: u32) -> Result<f64> {
    let mut values = vec![0_f32; count as usize];
    driver.copy_d2h(&mut values, src)?;
    let mean = values.into_iter().map(f64::from).sum::<f64>() / f64::from(count);
    if !mean.is_finite() {
        return Err("nonfinite learner loss".into());
    }
    Ok(mean)
}
