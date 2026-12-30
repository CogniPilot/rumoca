// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One quality convention for both sides of the unmodified 256-lane protocol.

use super::super::curve::{Curve, Point};
use super::{EVAL, UPDATES};
use anyhow::{Context as _, Result, ensure};
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

const HEADER: &str = "weights\tsuccess\tupright\treturn\tmean_error_m\tmean_peak_deg";
const TRIALS: u32 = 256;

#[derive(Deserialize)]
struct Evaluation {
    protocol: serde_json::Value,
    results: Curve,
}

pub(super) fn reference(run: &Path, updates: u32) -> Result<(f64, Curve)> {
    // verify nabla hoi already checked the clip, recipe, cadence and final export.
    let eval: Evaluation = serde_json::from_slice(&fs::read(run.join(EVAL))?)?;
    let p = eval.protocol;
    ensure!(
        p["name"] == "hoi_box_nominal"
            && p["envs"] == TRIALS
            && p["seed"] == 1
            && p["physics"] == "engine"
            && p["solver_iterations"] == 5
            && p["precision"] == "fp32"
            && p["starts"] == "clip_starts"
            && p["reset_noise"] == true,
        "wrong HOI evaluation protocol"
    );
    Ok((eval.results.validate(updates)?, eval.results))
}

pub(super) fn checkpoints(run: &Path, smoke: bool) -> Result<BTreeMap<u32, PathBuf>> {
    if smoke {
        let ema = run.join("ema.f32").canonicalize()?;
        ensure!(
            ema.is_file() && ema.metadata()?.len() > 0,
            "missing final EMA"
        );
        return Ok(BTreeMap::from([(super::SMOKE, ema)]));
    }
    (100..=UPDATES)
        .step_by(100)
        .map(|k| {
            let path = run.join(format!("ema-{k:04}.f32"));
            ensure!(
                path.is_file() && path.metadata()?.len() > 0,
                "missing EMA {k}"
            );
            Ok((k, path.canonicalize()?))
        })
        .collect()
}

fn fraction(text: &str) -> Result<f64> {
    let count = text.parse::<u32>()?;
    ensure!(count <= TRIALS, "invalid full-clip trial count");
    Ok(f64::from(count) / f64::from(TRIALS))
}

pub(super) fn native(
    log: &str,
    actors: &BTreeMap<u32, PathBuf>,
    clock: impl Fn(u32) -> Result<f64>,
) -> Result<Curve> {
    let mut lines = log.lines();
    lines
        .find(|&s| s == HEADER)
        .context("missing score-native header")?;
    let mut rows = lines.filter(|s| s.contains('\t'));
    let mut scores = BTreeMap::new();
    for (&k, path) in actors {
        let line = rows.next().context("missing score-native checkpoint")?;
        let fields = line.split('\t').collect::<Vec<_>>();
        ensure!(
            fields.len() == 6 && Path::new(fields[0]) == path,
            "expected EMA {k}"
        );
        let point = Point {
            success: fraction(fields[1])?,
            no_fall: fraction(fields[2])?,
            tracking_return: fields[3].parse()?,
            object_err: fields[4].parse()?,
            ori_max_deg: fields[5].parse()?,
            wall_s: clock(k)?,
        };
        scores.insert(k, point);
    }
    ensure!(rows.next().is_none(), "unexpected extra score-native row");
    let curve = Curve(scores);
    curve.validate(*actors.keys().next_back().context("no actor checkpoints")?)?;
    Ok(curve)
}
