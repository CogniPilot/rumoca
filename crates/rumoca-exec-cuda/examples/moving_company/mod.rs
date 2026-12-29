// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

mod device;
mod lift;
mod verify;

use clap::Parser;
use device::Training;
use rumoca_exec_cuda::CudaDriver;
use std::{
    error::Error,
    fs,
    path::{Path, PathBuf},
    thread,
    time::{Duration, Instant},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const PARAMETERS: usize = 75;
const HORIZON: usize = 18;
const STATE_WORDS: usize = 9 * (HORIZON + 1);
const PASSES: usize = 6;

#[derive(Parser)]
struct Args {
    /// Directory of the compiler-generated CUDA modules.
    operators: PathBuf,
    /// With zero iterations only perform the device gradient checks.
    #[arg(long, default_value_t = 0)]
    updates: usize,
    #[arg(long, default_value_t = 4096)]
    worlds: usize,
    #[arg(long, default_value_t = 58429)]
    seed: u32,
    /// Publish snapshots for the local preview.
    #[arg(long)]
    publish: Option<PathBuf>,
    /// Minimum presentation interval per update. Included in wall throughput.
    #[arg(long, default_value_t = 0)]
    pace_ms: u64,
}

fn next(seed: &mut u32) -> f32 {
    *seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
    (*seed >> 8) as f32 / 16777216.
}

fn layouts(mut seed: u32, count: usize) -> Vec<f32> {
    let mut inputs = Vec::with_capacity(count * 4);
    for _ in 0..count {
        inputs.extend([
            5. + (8. * next(&mut seed)).floor(),
            0.30 + 0.07 * next(&mut seed),
            0.11 + 0.07 * next(&mut seed),
            1.35,
        ]);
    }
    inputs
}

struct Scores {
    steps: usize,
    success: usize,
    reward: f64,
    trips: usize,
}

fn scores(data: &[f32]) -> Scores {
    let mut score = Scores {
        steps: 0,
        success: 0,
        reward: 0.,
        trips: 0,
    };
    for lane in data.as_chunks::<STATE_WORDS>().0 {
        let end = &lane[STATE_WORDS - 9..];
        score.steps += end[0] as usize;
        score.reward += end[5] as f64;
        score.success += usize::from(end[6] > 0.);
        score.trips += usize::from(end[6] == -1.);
    }
    score
}

fn binary(dir: &Path, name: &str, data: &[f32]) -> Result<()> {
    let tmp = dir.join(format!("{name}.part"));
    let mut bytes = Vec::with_capacity(data.len() * 4);
    for x in data {
        bytes.extend(x.to_le_bytes());
    }
    fs::write(&tmp, bytes)?;
    fs::rename(tmp, dir.join(name))?;
    Ok(())
}

fn publish(args: &Args, lanes: &[f32], trainer: &Training<'_>, meta: [f32; 8]) -> Result<()> {
    let Some(dir) = args.publish.as_deref() else {
        return Ok(());
    };
    let mut data = Vec::with_capacity(lanes.len() + trainer.trace.len() + 16);
    data.extend([
        32026.,
        1.,
        args.worlds as f32,
        HORIZON as f32,
        0.38,
        PASSES as f32,
        args.pace_ms as f32,
        args.updates as f32,
    ]);
    data.extend(meta);
    data.extend_from_slice(lanes);
    data.extend_from_slice(&trainer.trace);
    binary(dir, "ascent.bin", &data)
}

fn run_reduced(d: &CudaDriver, args: Args) -> Result<()> {
    let module = d.load_cubin(&args.operators.join("v32/ascent.cubin"))?;
    let mut seed = args.seed;
    let initial: Vec<_> = (0..PARAMETERS)
        .map(|_| (next(&mut seed) - 0.5) * 0.17)
        .collect();
    let mut trainer = Training::new(d, module, args.worlds, &initial)?;
    let held = layouts(seed ^ 0xcafe1234, args.worlds);
    let lanes = layouts(seed, args.worlds);
    trainer.rollout(&held, 0)?;
    let baseline = scores(&trainer.trace);
    println!(
        "Initial held-out ascent {}/{}   mean return {:.6}",
        baseline.success,
        args.worlds,
        baseline.reward / args.worlds as f64
    );
    if args.updates == 0 {
        if trainer.policy()? != initial {
            return Err("the diagnostic changed the policy".into());
        }
        println!("Reduced stride diagnostic only. No policy updates.");
        return Ok(());
    }
    let start = Instant::now();
    let mut total = 0;
    let mut last = 0;
    let mut elapsed = Duration::ZERO;
    let mut last_frame = None;
    for u in 1..=args.updates {
        let tick = Instant::now();
        trainer.rollout(&lanes, PASSES)?;
        let s = scores(&trainer.trace);
        total += s.steps;
        let min_time = Duration::from_millis(args.pace_ms);
        if !min_time.is_zero() {
            thread::sleep(min_time.saturating_sub(tick.elapsed()));
        }
        let final_run = u == args.updates;
        let now = start.elapsed();
        if u <= 3 || u.is_multiple_of(20) || final_run {
            println!(
                "update {u}  complete {}/{}  trip {}  mean return {:.5}   {:.0} strides/s",
                s.success,
                args.worlds,
                s.trips,
                s.reward / args.worlds as f64,
                total as f64 / now.as_secs_f64()
            );
        }
        if args.publish.is_some()
            && (last_frame.is_none() || now - elapsed >= Duration::from_millis(350) || final_run)
        {
            let rate = (total - last) as f32 / (now - elapsed).as_secs_f32();
            publish(
                &args,
                &lanes,
                &trainer,
                [
                    u as f32,
                    s.success as f32,
                    s.trips as f32,
                    s.reward as f32 / args.worlds as f32,
                    rate,
                    total as f32,
                    now.as_secs_f32(),
                    f32::from(final_run),
                ],
            )?;
            last = total;
            elapsed = now;
            last_frame = Some(u);
        }
    }
    let seconds = start.elapsed().as_secs_f64();
    let policy = trainer.policy()?;
    if let Some(dir) = &args.publish {
        binary(dir, "ascent-policy.f32", &policy)?;
    }
    trainer.rollout(&held, 0)?;
    let end = scores(&trainer.trace);
    println!(
        "Final held-out ascent {}/{}   mean return {:.6}",
        end.success,
        args.worlds,
        end.reward / args.worlds as f64
    );
    println!(
        "{total} active decisions in {seconds:.5}s including {} regression passes per update, {:.0} strides/s",
        PASSES,
        total as f64 / seconds
    );
    Ok(())
}

pub(super) fn run() -> Result<()> {
    let args = Args::parse();
    let driver = CudaDriver::new()?;
    driver.in_context(|| {
        verify::run(&driver, &args.operators)?;
        run_reduced(&driver, args)
    })
}
