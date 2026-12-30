// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the compiled Backlash geometry cache on a CUDA device.

mod backlash;
mod backlash_checks {
    pub(super) mod cache;
}
mod packed;

use backlash::Result;
use clap::Parser;
use std::path::PathBuf;

#[derive(Parser)]
struct Options {
    /// Compiled broadphase module.
    broadphase: PathBuf,
}

fn main() -> Result<()> {
    backlash_checks::cache::check(&Options::parse().broadphase)?;
    println!("Geometry cache matched every change");
    Ok(())
}
