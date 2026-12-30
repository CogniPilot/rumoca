// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! On-device 15-motor Pollen flat walking. Tests can capture every solver stage.

mod audit;
pub(crate) mod collision;
mod drive;
#[allow(
    dead_code,
    reason = "Only the training driver attaches the sensor readout"
)]
pub(crate) mod sensors;

use crate::{
    Buffers, CudaDriver, Path, Result, Trace, episodes::Episodes, resident_limits, with_stages,
};
use clap::{Parser, Subcommand};
use std::{ffi::OsString, path::PathBuf};

// 15 friction + up to 15 limit rows and 6 pairs × 4 points × 4 friction edges.
const ROWS: usize = 128;

#[derive(Parser)]
struct Options {
    /// Directory of Modelica-generated physics cubins.
    physics: PathBuf,
    /// Common startup state, disjoint from the reference rollout.
    initial: PathBuf,
    #[command(subcommand)]
    operation: Operation,
}

#[derive(Subcommand)]
enum Operation {
    /// Evaluate a frozen external actor with its own sensor feedback. No resets.
    Drive {
        #[arg(long)]
        steps: usize,
    },
    /// Untimed comparison using stock commands and optional per-tick state anchors.
    Audit {
        oracle: PathBuf,
        output: PathBuf,
        #[arg(long, default_value_t = 1)]
        ticks: usize,
        #[arg(long)]
        anchor: bool,
    },
}

pub(crate) fn run(args: &[OsString]) -> Result<()> {
    let opts = Options::try_parse_from(args)?;
    let driver = resident_limits::driver()?;
    launch(&driver, &opts)
}

fn launch(driver: &CudaDriver, opts: &Options) -> Result<()> {
    with_plant(
        driver,
        &opts.physics,
        &opts.initial,
        crate::worlds() as usize,
        |batch, stages, contacts| match &opts.operation {
            Operation::Drive { steps } => drive::run(driver, batch, &stages, contacts, *steps),
            Operation::Audit {
                oracle,
                output,
                ticks,
                anchor,
            } => audit::run(
                driver,
                batch,
                &stages,
                contacts,
                audit::Replay {
                    oracle,
                    output,
                    ticks: *ticks,
                    anchor: *anchor,
                },
            ),
        },
    )
}

pub(crate) fn with_plant(
    driver: &CudaDriver,
    physics: &Path,
    initial: &Path,
    worlds: usize,
    run: impl FnOnce(&Buffers, crate::PhysicsStages<'_>, &collision::SelfContact) -> Result<()>,
) -> Result<()> {
    let trace = Trace(initial);
    let batch = Buffers::allocate(
        driver,
        &trace,
        None,
        false,
        Episodes::initial(worlds)?,
        ROWS,
    )?;
    let contact = driver.load_cubin(&physics.join("walking-contact.cubin"))?;
    let newton = driver.load_cubin(&physics.join("newton/walking-newton.cubin"))?;
    for (module, symbol) in [
        (contact, "RmcPollenContactRows"),
        (newton, "RmcPollenNewtonRows"),
    ] {
        let (addr, bytes) = driver.module_global(module, symbol)?;
        let mut value = [0; 4];
        if bytes != value.len() {
            return Err(format!("invalid size for {symbol}").into());
        }
        driver.copy_bytes_d2h(&mut value, addr)?;
        if u32::from_ne_bytes(value) as usize != ROWS {
            return Err(format!("incompatible {symbol}, rebuild with --pollen-physics").into());
        }
    }
    let mean = trace.reals("meaninertia", 1)?;
    let (addr, bytes) = driver.module_global(newton, "RmcPollenMeanInertia")?;
    if bytes != size_of::<f32>() || !mean[0].is_finite() || mean[0] <= 0.0 {
        return Err("invalid Pollen model inertia".into());
    }
    driver.copy_h2d(addr, &mean)?;
    let contacts = collision::SelfContact::new(driver, &trace, physics, &batch)?;
    with_stages(driver, contact, newton, &batch, &trace, |stages| {
        run(&batch, stages, &contacts)
    })
}

pub(crate) fn check(driver: &CudaDriver, batch: &Buffers, path: &Path) -> Result<()> {
    let mut status = [0; 4];
    driver.copy_bytes_d2h(&mut status, batch.status)?;
    let status = u32::from_ne_bytes(status);
    if status != 0 {
        return Err(format!("{}: CUDA status {status:#x}", path.display()).into());
    }
    Ok(())
}
