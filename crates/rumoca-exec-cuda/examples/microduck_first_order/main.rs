// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Experimental matched MicroDuck BAM step, pullback and first-order learner.
mod build;
mod check;
mod ppo;
mod preview;
mod resident;
mod runtime;
mod train;
mod validation;

use clap::{Args, Parser};
use runtime::{Device, Walker};
use std::{fs, path::PathBuf};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

#[derive(Parser)]
enum Command {
    Build(build::Build),
    Train(train::Train),
    /// Train the same flat-ground plant with the Modelica PPO learner.
    Ppo(ppo::Train),
    Check {
        #[command(flatten)]
        run: Run,
        #[arg(long)]
        projection: PathBuf,
    },
}

#[derive(Args)]
struct Run {
    #[arg(long)]
    bundle: PathBuf,
    #[arg(long,value_enum,default_value_t=Device::Cpu)]
    device: Device,
    #[arg(long)]
    out: PathBuf,
}

fn main() -> Result<()> {
    match Command::parse() {
        Command::Ppo(spec) => spec.train(),
        Command::Train(spec) => spec.train(),
        Command::Build(spec) => spec.build(),
        Command::Check { run, projection } => {
            let doc = fs::read(&projection)?;
            let mut engine = Walker::open(&run.bundle, run.device)?;
            let report = check::project(&mut engine, &doc)?;
            let status = report["passed"] == true;
            println!("{report}");
            fs::write(run.out, serde_json::to_vec_pretty(&report)?)?;
            if !status {
                return Err("projection exceeded tolerances".into());
            }
            Ok(())
        }
    }
}
