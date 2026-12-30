// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Put per-family costs into the launch policy already consumed by CUDA codegen.

use super::{
    Result,
    data::{Layout, Work},
    graph::{MAPS, WORLDS},
    model::{Machine, Method, Predictors},
    sensitivity::shortlist,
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
    limit: Option<usize>,
    output: &mut impl Write,
) -> Result<()> {
    if work.groups > 8192 || work.points > 256 {
        eprintln!(
            "warning: map {family} outside calibration range, validate its timing before use"
        );
    }
    let priced = if method == Method::Fixed {
        let x = machine.describe(work, layouts[model.fixed])?;
        vec![(model.fixed, model.estimate(Method::Parametric, &x)?)]
    } else {
        let points = layouts
            .iter()
            .map(|&layout| machine.sample(work, layout))
            .collect::<Result<Vec<_>>>()?;
        let k = limit.unwrap_or(layouts.len());
        if method == Method::Raw && k < layouts.len() {
            return Err("raw grid times lack a fitted pullback, omit --map-shortlist".into());
        }
        shortlist(model, method, &points, k)?
    };
    for (i, value) in priced {
        let layout = layouts[i];
        let ns = value.round().max(1.);
        if !(value > 0. && ns < (1u64 << 63) as f64) {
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
    limit: Option<usize>,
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
            limit,
            &mut output,
        )?;
    }
    writeln!(output, "]")?;
    output.flush()?;
    fs::rename("cuda_maps.tmp", "cuda_maps.toml")?;
    Ok(())
}
