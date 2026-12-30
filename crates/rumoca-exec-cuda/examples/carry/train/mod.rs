// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! End-to-end native learner for a single screened, coupled motion clip.
mod calibration;
mod fit;
mod policy;
mod preview;
mod rollout;
mod tape;
mod workspace;

use super::{CUmodule, CUstream, CudaDriver, PathBuf, Result, fs};
use crate::{
    actor_regression::{
        blas::Blas,
        graph::Plan,
        network::Network,
        normalized::{Optimizer, Pass, Weights},
        region::{Search, SliceId},
    },
    g1_plant::{Interval, Pool, Scene, checkpoint::ReverseLaunch},
};
use clap::Parser;
use rollout::Session;
use rumoca_exec_cuda::{
    CUdeviceptr as Ptr, CudaGraph,
    CudaKernelArgument::{Address as A, Float32 as F, Unsigned as U},
};
use std::{ffi::OsString, io::Write, time::Instant};
use tape::Tape;
use workspace::Checkpoints;
const H: u32 = 64;
// The longest flat unsigned learner row is the per-decision history.
// The module-specific physics record byte stride is checked at allocation.
const HISTORY: u32 = crate::training_cost::actor::Ports::carry().history;
// carry_shift reads only the observation between the motion clip and its contact labels.
const GOALS: u32 = crate::training_cost::actor::Ports::carry().goals;
const LIVE_GOALS: std::ops::Range<u32> = 10 * 68..GOALS - 5 * 11;
const MAX_WORLDS: u32 = u32::MAX / H / HISTORY;

#[derive(Parser)]
struct Args {
    output: PathBuf,
    task: PathBuf,
    fit: PathBuf,
    targets: PathBuf,
    cublas: PathBuf,
    #[arg(value_parser=clap::value_parser!(u32).range(1..=i64::from(MAX_WORLDS)))]
    worlds: u32,
    #[arg(value_parser=clap::value_parser!(u32).range(1..=600))]
    updates: u32,
    #[arg(value_parser=clap::value_parser!(u32).range(1..=32768))]
    batch: u32,
    seed: u32,
    #[command(flatten)]
    actor: policy::Shape,
    /// Time a short run with the full replay allocation. Do not save weights.
    #[arg(long, value_parser=clap::value_parser!(u32).range(2..=32), conflicts_with="preview_checkpoint")]
    probe_updates: Option<u32>,
    #[arg(long, requires = "execution_id", conflicts_with = "preview_checkpoint")]
    execution_plan: Option<PathBuf>,
    #[arg(long, requires = "physics_id", conflicts_with = "initial_policy")]
    execution_id: Option<String>,
    #[arg(long, requires = "execution_id")]
    physics_id: Option<String>,
    #[arg(long, conflicts_with_all = ["execution_plan", "preview_checkpoint"])]
    cache_products: bool,
    /// Pin replay in host memory, or permit a measured plan to do so.
    #[arg(long, conflicts_with = "preview_checkpoint")]
    mapped_replay: bool,
    /// Bit i recomputes hidden layer i of the frozen actor during the input pullback.
    #[arg(long, requires = "cache_products", default_value_t = 0)]
    recompute_mask: u64,
    #[arg(long, conflicts_with_all = ["execution_plan", "preview_checkpoint"])]
    checked_input_slice: bool,
    #[arg(long, conflicts_with = "execution_plan")]
    serial_sampling: bool,
    #[arg(long, default_value_t = 32, value_parser=clap::value_parser!(u32).range(1..=32))]
    task_worlds_per_block: u32,
    #[arg(long, value_parser=clap::value_parser!(u32).range(0..=4))]
    checkpoint_span: Option<u32>,
    #[arg(long, default_value_t = 0)]
    checkpoint_blocks_per_sm: u32,
    /// Stream this many sampled training worlds to poses.bin (off by default).
    #[arg(long, default_value_t=0, value_parser=clap::value_parser!(u32).range(0..=i64::from(preview::MAX_LANES)))]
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

impl Modules {
    fn load(driver: &CudaDriver, args: &Args) -> Result<Self> {
        Ok(Self {
            task: driver.load_cubin(&args.task.join("task.cubin"))?,
            fit: driver.load_cubin(&args.fit)?,
            targets: driver.load_cubin(&args.targets)?,
        })
    }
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
    fn seeded(seed: u32) -> Self {
        let mut rng = Self {
            state: 0x9e3779b97f4a7c15 ^ u64::from(seed),
            spare: None,
        };
        rng.next();
        rng
    }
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

fn parse_args(args: impl Iterator<Item = OsString>) -> Result<Args> {
    let args = Args::try_parse_from(std::iter::once(OsString::from("carry-train")).chain(args))?;
    if args.probe_updates.is_some_and(|count| count > args.updates) {
        return Err("probe length exceeds learner schedule".into());
    }
    Ok(args)
}

fn prepare_output(args: &Args) -> Result<Network> {
    if args.preview_worlds > args.worlds
        || (args.preview_checkpoint.is_some() && args.preview_worlds == 0)
    {
        return Err("preview requires at least one world and at most the deployment count".into());
    }
    let actor = args.actor.network(args.worlds.max(args.batch))?;
    let checkpoint = args
        .preview_checkpoint
        .as_deref()
        .or(args.initial_policy.as_deref());
    args.actor.validate(checkpoint)?;
    fs::create_dir(&args.output)?;
    args.actor.save(&args.output)?;
    Ok(actor)
}

pub(crate) fn run(
    driver: &CudaDriver,
    physics: CUmodule,
    args: impl Iterator<Item = OsString>,
) -> Result<()> {
    let mut args = parse_args(args)?;
    let mut budget = calibration::Budget::apply(driver, &mut args)?;
    let actor_network = prepare_output(&args)?;
    let mut recording = calibration::Recording::start(driver, &args)?;
    let launch = ReverseLaunch::new(
        args.checkpoint_span.map(|v| v as usize),
        args.checkpoint_blocks_per_sm,
    )?;
    let start = Instant::now();
    let m = Modules::load(driver, &args)?;
    let blas = Blas::open(driver, &args.cublas, true)?;
    let selected = budget.as_ref().and_then(|b| b.slice);
    let search = Search::request(
        &args.cublas,
        selected,
        args.checked_input_slice,
        args.worlds,
        GOALS,
    )?;
    let mut rng = Rng::seeded(args.seed);
    let n = args.worlds as usize;
    let mut pool = Pool::new(driver, n);
    let mut physics = Interval::for_scene(driver, physics, Scene::new(true), n, 4)?;
    let words = physics.bind_variable_checkpoint(launch)?;
    let t = Tape::new(&mut pool, &args, m)?;
    let actor = Weights::new(&mut pool, actor_network, || rng.normal())?;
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
        t.replay.capacity()
    );
    let checkpoints = Checkpoints::new(&mut pool, words, physics.frames.len())?;
    let rollout = session.capture(
        &mut pool,
        &checkpoints,
        args.cache_products,
        args.recompute_mask,
        search.as_ref(),
    )?;
    let fit = if args.preview_checkpoint.is_some() {
        None
    } else {
        Some(session.fit(&mut pool, args.batch, &checkpoints)?)
    };
    session.initialize(&args, &mut rng)?;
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
    let fit = fit.ok_or("missing optimizer")?;
    if let Some(check) = &mut budget {
        check.verify(driver)?;
    }
    if let Some(recording) = &mut recording {
        recording.observe(driver)?;
    }
    let since_start = Instant::now();
    let warmed = session.learn(&args, &rollout, &fit, &mut rng, since_start)?;
    if let Some(recording) = &mut recording {
        recording.finish(driver, &args, warmed, rollout.slice)?;
    }
    if let Some(check) = &mut budget {
        check.verify(driver)?;
    }
    // Both samples must include the learner graphs, even after the final update.
    drop(fit);
    if args.probe_updates.is_some() {
        return Ok(());
    }
    session.export(&args, since_start)?;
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
    fn save_average(&self, args: &Args, update: u32) -> Result<()> {
        save(
            self.driver,
            self.actor,
            self.actor.average,
            args.output.join(format!("ema-{update:04}.f32")),
        )
    }

    fn export(&self, args: &Args, since_start: Instant) -> Result<()> {
        for (name, net, addr) in [
            ("actor", self.actor, self.actor.values),
            ("ema", self.actor, self.actor.average),
            ("critic", self.critic, self.critic.values),
        ] {
            save(
                self.driver,
                net,
                addr,
                args.output.join(format!("{name}.f32")),
            )?;
        }
        let wall = since_start.elapsed().as_secs_f64();
        // Close the clock after the final export, before writing its measurement.
        let mut summary = fs::File::create(args.output.join("training.tsv"))?;
        writeln!(summary, "worlds\thorizon\tupdates\tbatch\tseed\tseconds")?;
        writeln!(
            summary,
            "{}\t{H}\t{}\t{}\t{}\t{wall}",
            self.t.n, args.updates, args.batch, args.seed
        )?;
        println!(
            "training and final exports in {wall:.3} s, {:.0} learner transitions/s",
            f64::from(args.updates) * f64::from(H * self.t.n) / wall
        );
        Ok(())
    }

    fn initialize(&self, args: &Args, rng: &mut Rng) -> Result<()> {
        let driver = self.driver;
        if let Some(path) = args
            .preview_checkpoint
            .as_ref()
            .or(args.initial_policy.as_ref())
        {
            preview::restore(driver, self.actor, path)?;
        }
        let mut init = Plan::new(driver, self.m.fit);
        self.actor.pack(&mut init, false)?;
        self.critic.pack(&mut init, false)?;
        let pack = init.capture(self.blas)?;
        let table = self.t.init(driver, self.m, self.blas)?;
        enqueue(&pack)?;
        enqueue(&table)?;
        self.t.begin(driver, self.m, 0, 0, 0, rng)?;
        driver.synchronize()?;
        self.check()
    }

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
        since_start: Instant,
    ) -> Result<std::time::Duration> {
        let t = self.t;
        if args.probe_updates.is_none() {
            self.save_average(args, 0)?;
        }
        let mut file = fs::File::create(args.output.join("updates.tsv"))?;
        writeln!(
            file,
            "update\tseconds\tsteps_per_s\treward\tterminations\tactive\tpolicy_loss\tcritic_loss"
        )?;
        let mut metrics = vec![0f32; 8 * (H * t.n) as usize];
        let mut pending = None;
        let mut total = 0.;
        let mut warmed = std::time::Duration::ZERO;
        let updates = args.probe_updates.unwrap_or(args.updates);
        for it in 0..updates {
            let start = Instant::now();
            let window = pending.take().unwrap_or_else(|| t.window(it, false, rng));
            window.forward(self, rollout, rng)?;
            rollout.reverse()?;
            fit.update(self.driver, it, rng)?;
            // The optimizer has consumed all its random numbers and is now queued.
            if !args.serial_sampling && it + 1 < updates {
                pending = Some(t.window(it + 1, true, rng));
            }
            self.driver.synchronize()?;
            self.check()?;
            let (active, pl, vl) = fit.report(self.driver)?;
            self.driver.copy_d2h(&mut metrics, t.metrics)?;
            if args.preview_worlds > 0 {
                preview::publish(args, t, self.driver, it + 1, &metrics)?;
            }
            let duration = start.elapsed();
            if it > 0 {
                warmed += duration;
            }
            let elapsed = duration.as_secs_f64();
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
            if it == 0 && args.probe_updates.is_none() {
                let first = since_start.elapsed().as_secs_f64();
                fs::write(
                    args.output.join("first-update.tsv"),
                    format!("seconds\n{first}\n"),
                )?;
            }
            if (it + 1) % 100 == 0 {
                self.save_average(args, it + 1)?;
                let wall = since_start.elapsed().as_secs_f64();
                println!(
                    "checkpoint {} after {wall:.3} s including logging and weights, {:.0} learner transitions/s",
                    it + 1,
                    rows * f64::from(it + 1) / wall
                );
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
        Ok(warmed)
    }
}
