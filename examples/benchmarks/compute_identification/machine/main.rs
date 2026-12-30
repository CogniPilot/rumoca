// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

mod cache_curve;
mod cache_features;
mod cases;
mod curve;
mod data;
mod deployment;
#[cfg(with_cuda)]
mod device;
mod features;
mod fit_link;
mod fit_step;
mod graph;
mod initialize_fit;
mod learn;
mod map;
mod map_features;
mod measure;
mod placement;
mod predict_step;
mod probe;
mod regression;
#[allow(dead_code)]
mod round_trip;
mod score;
mod topology;
mod transfer_features;
#[cfg(with_cuda)]
mod verify;
mod walk;
mod workload;
use probe as chain_probe;

use std::{env, path::PathBuf};
type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn fit(args: impl Iterator<Item = String>) -> Result<()> {
    let mut test = false;
    let mut details = false;
    let mut dirs = Vec::new();
    for arg in args {
        match arg.as_str() {
            "--test" => test = true,
            "--diagnostics" => details = true,
            _ => dirs.push(PathBuf::from(arg)),
        }
    }
    let dir = dirs.first().ok_or("expected a calibration path")?;
    let first = data::Data::read(dir)?;
    let models = learn::Models::train(&first)?;
    score::run(&first, &models, 0, test, details)?;
    placement::decisions(&first, &models, test)?;
    deployment::request(&first, &models)?;
    curve::report(&first, &first, 0, test)?;
    for (i, path) in dirs.iter().enumerate().skip(1) {
        let next = data::Data::read(path)?;
        score::check_hardware(&first, &next, dir, path)?;
        score::run(&next, &models, i, test, details)?;
        curve::report(&first, &next, i, test)?;
    }
    Ok(())
}

fn main() -> Result<()> {
    let mut args = env::args().skip(1);
    match args.next().as_deref() {
        Some("measure") => {
            let rounds = args.next().ok_or("expected repetition count")?.parse()?;
            let cpus = args.next();
            if args.next().is_some() {
                return Err("unexpected argument".into());
            }
            measure::run(cpus.as_deref(), rounds)
        }
        Some("fit") => fit(args),
        #[cfg(with_cuda)]
        Some("verify") => {
            let input = PathBuf::from(args.next().ok_or("expected input")?);
            let rounds = args.next().ok_or("expected repetitions")?.parse()?;
            let test = args.next().ok_or("expected test switch")?.parse()?;
            verify::run(
                &input,
                std::path::Path::new("cuda/probe.cubin"),
                rounds,
                test,
            )
        }
        _ => Err("expected measure or fit".into()),
    }
}
