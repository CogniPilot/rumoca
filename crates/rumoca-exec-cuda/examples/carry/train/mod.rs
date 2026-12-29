// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! End-to-end native learner for a single screened, coupled motion clip.
mod fit;
mod preview;
mod rollout;
mod tape;
mod worlds;

use super::{CUmodule, CUstream, CudaDriver, PathBuf, Result, fs};
use crate::{
    actor_regression::{
        blas::Blas,
        graph::Plan,
        network::Network,
        normalized::{Optimizer, Pass, Weights},
    },
    g1_plant::{Interval, Pool, Scene},
};
use clap::Parser;
use rollout::Session;
use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CudaGraph,
    CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U},
};
use std::{ffi::OsString, io::Write, time::Instant};
use tape::Tape;
const H: u32 = 64;

#[derive(Parser)]
struct Args {
    output: PathBuf,
    task: PathBuf,
    fit: PathBuf,
    targets: PathBuf,
    cublas: PathBuf,
    #[arg(value_parser=clap::value_parser!(u32).range(1..=4096))]
    worlds: u32,
    #[arg(value_parser=clap::value_parser!(u32).range(1..=600))]
    updates: u32,
    #[arg(value_parser=clap::value_parser!(u32).range(1..=32768))]
    batch: u32,
    seed: u32,
    /// Time a short run with the full replay allocation. Do not save weights.
    #[arg(long, value_parser=clap::value_parser!(u32).range(2..=32), conflicts_with="preview_checkpoint")]
    probe_updates: Option<u32>,
    /// Stream this many sampled training worlds to poses.bin (off by default).
    #[arg(long, default_value_t=0, value_parser=clap::value_parser!(u32).range(0..=4096))]
    preview_worlds: u32,
    /// Warm start policy and its moving average. Critic, optimizer and replay are fresh.
    #[arg(long, conflicts_with = "preview_checkpoint")]
    initial_policy: Option<PathBuf>,
    /// Replay the policy and a sampled learner window without training.
    #[arg(long, requires = "preview_worlds")]
    preview_checkpoint: Option<PathBuf>,
}

#[derive(Clone, Copy)]
struct Modules {
    task: CUmodule,
    fit: CUmodule,
    targets: CUmodule,
}

fn enqueue(graph: &CudaGraph<'_>) -> Result<()> {
    // SAFETY: the run owns the pools, libraries and modules until the stream drains.
    unsafe {
        graph.enqueue(CUstream::null())?;
    }
    Ok(())
}

struct Rng {
    state: u64,
    spare: Option<f32>,
}
impl Rng {
    fn next(&mut self) -> u32 {
        let x = self.state;
        self.state = x
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        ((((x >> 18) ^ x) >> 27) as u32).rotate_right((x >> 59) as u32)
    }
    fn below(&mut self, n: u32) -> u32 {
        loop {
            let x = self.next();
            if x >= n.wrapping_neg() % n {
                return x % n;
            }
        }
    }
    fn normal(&mut self) -> f32 {
        if let Some(v) = self.spare.take() {
            return v;
        }
        loop {
            let x = self.next() as f64 / 2147483648. - 1.;
            let y = self.next() as f64 / 2147483648. - 1.;
            let r = x * x + y * y;
            if r > 0. && r < 1. {
                let f = (-2. * r.ln() / r).sqrt();
                self.spare = Some((y * f) as f32);
                return (x * f) as f32;
            }
        }
    }
}

fn parse(args: impl Iterator<Item = OsString>) -> Result<Args> {
    let args = Args::try_parse_from(std::iter::once(OsString::from("carry-train")).chain(args))?;
    if args.probe_updates.is_some_and(|count| count > args.updates) {
        return Err("probe length exceeds learner schedule".into());
    }
    if args.preview_worlds > args.worlds
        || (args.preview_checkpoint.is_some() && args.preview_worlds == 0)
    {
        return Err("expected 1..=min(worlds,4096) preview worlds for replay".into());
    }
    Ok(args)
}

pub(crate) fn run(
    driver: &CudaDriver,
    physics: CUmodule,
    args: impl Iterator<Item = OsString>,
) -> Result<()> {
    let args = parse(args)?;
    fs::create_dir(&args.output)?;
    let start = Instant::now();
    let m = Modules {
        task: driver.load_cubin(&args.task.join("task.cubin"))?,
        fit: driver.load_cubin(&args.fit)?,
        targets: driver.load_cubin(&args.targets)?,
    };
    let blas = Blas::open(driver, &args.cublas, true)?;
    let mut rng = Rng {
        state: 0x9e3779b97f4a7c15 ^ u64::from(args.seed),
        spare: None,
    };
    rng.next();
    let n = args.worlds as usize;
    let mut pool = Pool::new(driver, n);
    let mut physics = Interval::for_scene(driver, physics, Scene::new(true), n, 4)?;
    let words = physics.bind_variable_checkpoint(Default::default())?;
    let t = Tape::new(&mut pool, &args)?;
    let actor = Weights::new(
        &mut pool,
        Network::new(
            &[786, 2048, 1024, 512, 256, 32],
            &[989, 2048, 1024, 512, 256, 29],
        )?,
        || rng.normal(),
    )?;
    let critic = Weights::new(&mut pool, Network::value(&[918, 256, 128, 1])?, || {
        rng.normal()
    })?;
    let stats = super::starts::upload(&mut pool, &[[0f32; 918], [1f32; 918]].concat())?;
    let session = Session {
        driver,
        m,
        blas: &blas,
        t: &t,
        physics: &physics,
        actor: &actor,
        critic: &critic,
        stats,
    };
    println!(
        "Native carry, {n} worlds x {H}, {} actor parameters, {} critic parameters, {} replay slots",
        actor.len(),
        critic.len(),
        t.capacity
    );
    let rollout = session.capture(&mut pool, words)?;
    let fit = if args.preview_checkpoint.is_some() {
        None
    } else {
        Some(session.fit(&mut pool, args.batch)?)
    };
    if let Some(path) = args
        .preview_checkpoint
        .as_ref()
        .or(args.initial_policy.as_ref())
    {
        preview::restore(driver, &actor, path)?;
    }
    let mut init = Plan::new(driver, m.fit);
    actor.pack(&mut init, false)?;
    critic.pack(&mut init, false)?;
    let pack = init.capture(&blas)?;
    let table = t.init(driver, m, &blas)?;
    enqueue(&pack)?;
    enqueue(&table)?;
    t.begin(driver, m, 0, 0, 0, &mut rng)?;
    driver.synchronize()?;
    session.check()?;
    println!(
        "Modules, weights, replay and graphs ready after {:.3} s",
        start.elapsed().as_secs_f64()
    );
    if args.preview_checkpoint.is_some() {
        t.begin(driver, m, 2, 0, 1, &mut rng)?;
        rollout.forward(H, false)?;
        driver.synchronize()?;
        session.check()?;
        let mut metrics = vec![0f32; 8 * (H * t.n) as usize];
        driver.copy_d2h(&mut metrics, t.metrics)?;
        preview::publish(&args, &t, driver, 0, &metrics)?;
        return preview::clip(&args, &session, &rollout, &mut rng, false);
    }
    session.learn(&args, &rollout, &fit.ok_or("missing optimizer")?, &mut rng)?;
    if args.probe_updates.is_some() {
        return Ok(());
    }
    for (name, net, addr) in [
        ("actor", &actor, actor.values),
        ("ema", &actor, actor.average),
        ("critic", &critic, critic.values),
    ] {
        save(driver, net, addr, args.output.join(format!("{name}.f32")))?;
    }
    if args.preview_worlds > 0 {
        preview::clip(&args, &session, &rollout, &mut rng, true)?;
    }
    Ok(())
}

fn save(driver: &CudaDriver, net: &Weights, addr: Ptr, path: PathBuf) -> Result<()> {
    let mut data = vec![0f32; net.len() as usize];
    driver.copy_d2h(&mut data, addr)?;
    if !data.iter().all(|x| x.is_finite()) {
        return Err(format!("nonfinite {}", path.display()).into());
    }
    let file = path.with_extension("tmp");
    let mut out = std::io::BufWriter::new(fs::File::create(&file)?);
    for v in data {
        out.write_all(&v.to_le_bytes())?;
    }
    out.flush()?;
    fs::rename(file, path)?;
    Ok(())
}

impl Session<'_, '_> {
    fn check(&self) -> Result<()> {
        for (stage, ptr) in [
            ("task", self.t.error),
            ("actor", self.actor.state + 20),
            ("critic", self.critic.state + 20),
        ] {
            let mut b = [0; 4];
            self.driver.copy_bytes_d2h(&mut b, ptr)?;
            let code = u32::from_le_bytes(b);
            if code != 0 {
                return Err(format!("{stage} error {code}").into());
            }
        }
        Ok(())
    }

    fn learn(
        &self,
        args: &Args,
        rollout: &rollout::Rollout<'_>,
        fit: &fit::Fit<'_>,
        rng: &mut Rng,
    ) -> Result<()> {
        let t = self.t;
        let mut file = fs::File::create(args.output.join("updates.tsv"))?;
        writeln!(
            file,
            "update\tseconds\tsteps_per_s\treward\tterminations\tactive\tpolicy_loss\tcritic_loss"
        )?;
        let mut metrics = vec![0f32; 8 * (H * t.n) as usize];
        let mut slot = 0;
        let mut filled = 1;
        let mut total = 0.;
        let updates = args.probe_updates.unwrap_or(args.updates);
        for it in 0..updates {
            let start = Instant::now();
            let k = 2 + it % 2;
            t.begin(self.driver, self.m, 1, slot, filled, rng)?;
            rollout.forward(k, false)?;
            slot = (slot + k) % t.capacity;
            filled = t.capacity.min(filled + k);
            t.begin(self.driver, self.m, 2, slot, filled, rng)?;
            rollout.forward(H, false)?;
            rollout.reverse()?;
            fit.update(self.driver, it, rng)?;
            self.driver.synchronize()?;
            self.check()?;
            let (active, pl, vl) = fit.report(self.driver)?;
            self.driver.copy_d2h(&mut metrics, t.metrics)?;
            if args.preview_worlds > 0 {
                preview::publish(args, t, self.driver, it + 1, &metrics)?;
            }
            let elapsed = start.elapsed().as_secs_f64();
            total += elapsed;
            let rows = (H * t.n) as f64;
            let reward = metrics
                .as_chunks::<8>()
                .0
                .iter()
                .map(|x| f64::from(x[0]))
                .sum::<f64>()
                / rows;
            let term = metrics
                .as_chunks::<8>()
                .0
                .iter()
                .filter(|x| x[1] != 0.)
                .count();
            let rate = rows / elapsed;
            writeln!(
                file,
                "{}\t{elapsed}\t{rate}\t{reward}\t{term}\t{active}\t{pl}\t{vl}",
                it + 1
            )?;
            if (it + 1) % 100 == 0 {
                save(
                    self.driver,
                    self.actor,
                    self.actor.average,
                    args.output.join(format!("ema-{:04}.f32", it + 1)),
                )?;
            }
            if it < 5 || (it + 1) % 10 == 0 {
                println!(
                    "update {} in {elapsed:.3}s, {rate:.0} transitions/s, reward {reward:.5}, {term} terminations, {active} active, losses {pl:.5e} {vl:.5e}",
                    it + 1
                );
            }
        }
        println!(
            "{} updates in {total:.3} s, {:.0} learner transitions/s",
            updates,
            f64::from(t.n * H * updates) / total
        );
        Ok(())
    }
}
