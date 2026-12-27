// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Only the forward graph and the format of its result change between arms.

mod backend;
mod intervals;
mod nabla;
mod ports;

use crate::mjlab_learner;
use backend::Physics;
use ports::Task;
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver};
use std::{
    error::Error,
    fs,
    path::{Path, PathBuf},
};

pub(super) type Result<T> = std::result::Result<T, Box<dyn Error>>;
const INPUTS: [(&str, usize); 6] = [
    ("q", 36),
    ("v", 35),
    ("w", 35),
    ("u", 29),
    ("friction", 1),
    ("com", 3),
];
const INTERVAL: usize = 4;
const STATE: usize = 109;

#[derive(clap::Parser)]
pub(super) struct Args {
    #[arg(long)]
    reference: PathBuf,
    #[arg(long)]
    task: PathBuf,
    #[arg(long, group = "engine", required_unless_present = "nabla")]
    rumoca: Option<PathBuf>,
    #[arg(long, group = "engine", required_unless_present = "rumoca")]
    nabla: Option<PathBuf>,
    #[arg(long)]
    policy: PathBuf,
    #[arg(long)]
    initial: PathBuf,
    #[arg(long)]
    cublaslt: PathBuf,
    #[arg(long)]
    worlds: u32,
    #[arg(long, value_delimiter = ',')]
    cases: Vec<String>,
    #[arg(long)]
    samples: u32,
    #[arg(long)]
    seed: u32,
    #[arg(long)]
    updates: u32,
    #[arg(long)]
    capture: Option<PathBuf>,
    /// Save evenly spaced whole batches from an untimed external rollout for scheduler calibration.
    #[arg(long, requires_all=["nabla", "capture"], value_parser=clap::value_parser!(u32).range(1..=32))]
    calibration_steps: Option<u32>,
}

fn read(path: &Path, count: usize) -> Result<Vec<f32>> {
    let raw = fs::read(path)?;
    if raw.len() != count * 4 {
        return Err(format!("unexpected G1 shape in {}", path.display()).into());
    }
    let data = raw
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect::<Vec<_>>();
    if data.iter().any(|v| !v.is_finite()) {
        return Err(format!("nonfinite G1 input in {}", path.display()).into());
    }
    Ok(data)
}

fn download(driver: &CudaDriver, addr: CUdeviceptr, n: usize) -> Result<Vec<f32>> {
    let mut words = vec![0.0f32; n];
    driver.copy_d2h(&mut words, addr)?;
    Ok(words)
}

fn check(actual: &[f32], expected: &[f32]) -> Result<()> {
    if actual.len() != expected.len() || actual.is_empty() {
        return Err("G1 replay dimension mismatch".into());
    }
    if let Some((i, (a, b))) = actual
        .iter()
        .zip(expected)
        .enumerate()
        .find(|(_, (a, b))| !a.is_finite() || a.to_bits() != b.to_bits())
    {
        return Err(format!(
            "G1 replay diverged in world {}, field {}: {a} vs {b}",
            i / STATE,
            i % STATE
        )
        .into());
    }
    Ok(())
}

pub(super) fn train(args: Args) -> Result<()> {
    if !matches!(args.worlds, 1 | 4096) || args.cases.len() != 3 || args.cases[0] != "free" {
        return Err("expected the pinned G1 three-case corpus".into());
    }
    let driver = CudaDriver::new()?;
    driver.in_context(|| {
        let physics = Physics::new(&driver, &args)?;
        for name in &args.cases {
            physics.verify(&driver, &args.reference.join(name))?;
            println!("G1 PPO checked {name} on {} worlds", args.worlds);
        }
        println!(
            "g1_live backend={} seed={} worlds={} steps=24 updates={}",
            if physics.packed { "rumoca" } else { "nabla" },
            args.seed,
            args.worlds,
            args.updates
        );
        let mut task = Task::new(&driver, physics, &args)?;
        mjlab_learner::run(
            &driver,
            &[args.policy, args.initial, args.cublaslt],
            Some(&mut task),
            Some(if args.capture.is_some() {
                1
            } else {
                args.samples
            }),
            (Some(args.updates), Some(args.worlds)),
            mjlab_learner::Comparison {
                witness: None,
                record_live: args.capture.as_deref(),
                stream_seed: Some(args.seed),
            },
            false,
        )?;
        task.finish()
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn identical_finite_words_are_required() {
        let mut expected = vec![0.0; STATE * 2];
        assert!(check(&expected, &expected).is_ok());
        let mut observed = expected.clone();
        observed[STATE + 13] = -0.0;
        assert!(
            check(&observed, &expected)
                .unwrap_err()
                .to_string()
                .contains("world 1, field 13")
        );
        expected[0] = f32::NAN;
        assert!(check(&expected, &expected).is_err());
        assert!(check(&[], &[]).is_err());
    }
}
