// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the generated learner against one recorded MJLab rollout.

mod mjlab_learner;

use clap::Parser;
use rumoca_exec_cuda::CudaDriver;
use std::{error::Error, path::PathBuf};

#[derive(Parser)]
struct Options {
    /// Directory of generated modules.
    build: PathBuf,
    /// Recorded MJLab rollout.
    capture: PathBuf,
    /// cuBLASLt library.
    library: PathBuf,
    /// Drive the recording through the resident learner of a native plant.
    #[arg(long)]
    resident: bool,
    /// Save the updated resident learner here and check the restored copy.
    #[arg(long, value_name = "DIR", requires = "resident")]
    save: Option<PathBuf>,
}

fn main() -> Result<(), Box<dyn Error>> {
    let Options {
        build,
        capture,
        library,
        resident,
        save,
    } = Options::parse();
    if resident {
        return mjlab_learner::resident::replay::first_update(build, capture, library, save);
    }
    mjlab_learner::run(
        &CudaDriver::new()?,
        &[build, capture, library],
        None,
        None,
        (None, None),
        mjlab_learner::Comparison::default(),
        false,
    )
}
