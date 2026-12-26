// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Put per-family costs into the launch policy already consumed by CUDA codegen.

use super::{
    Result,
    data::{Layout, Work},
    graph::{MAPS, WORLDS},
    model::{Machine, Method, Predictors},
};
use std::{
    fs::{self, File},
    io::{BufWriter, Write},
};

fn price(
    family: u32,
    work: Work,
    machine: &Machine,
    model: &Predictors,
    method: Method,
    layouts: &[Layout],
    output: &mut impl Write,
) -> Result<()> {
    if work.groups > 8192 || work.points > 256 {
        eprintln!(
            "warning: map {family} outside calibration range, validate its timing before use"
        );
    }
    for (idx, &layout) in layouts.iter().enumerate() {
        let predictor = match method {
            Method::Fixed if idx != model.fixed => continue,
            Method::Fixed => Method::Parametric,
            other => other,
        };
        let inputs = machine.describe(work, layout)?;
        let ns = model.estimate(predictor, &inputs)?.round().max(1.);
        if ns > i64::MAX as f64 {
            return Err("predicted duration outside TOML range".into());
        }
        writeln!(
            output,
            "  {{ family = {family}, points = {}, block_threads = {}, workers_per_world = {}, duration_ns = {} }},",
            work.points, layout.threads, layout.lanes, ns as u64
        )?;
    }
    Ok(())
}

pub fn emit(
    machine: &Machine,
    model: &Predictors,
    method: Method,
    layouts: &[Layout],
) -> Result<()> {
    if MAPS.is_empty() {
        return Ok(());
    }
    let mut output = BufWriter::new(File::create_new("cuda_maps.tmp")?);
    let baseline = if method == Method::Fixed {
        layouts[model.fixed].threads
    } else {
        128
    };
    writeln!(
        output,
        "# {method:?} chain-probe estimates. Verify the mapped kernels before deployment."
    )?;
    writeln!(
        output,
        "[cuda_maps]\nblock_threads = {baseline}\noccupancy_waves = 0\ntimings = ["
    )?;
    for map in MAPS {
        let family = map.family;
        let groups = WORLDS;
        let points = map.points;
        let depth = map.probe_depth()?;
        writeln!(
            output,
            "  # {groups} worlds, {points} points, chain depth {depth}"
        )?;
        price(
            family,
            Work {
                groups,
                points,
                depth,
            },
            machine,
            model,
            method,
            layouts,
            &mut output,
        )?;
    }
    writeln!(output, "]")?;
    output.flush()?;
    fs::rename("cuda_maps.tmp", "cuda_maps.toml")?;
    Ok(())
}
