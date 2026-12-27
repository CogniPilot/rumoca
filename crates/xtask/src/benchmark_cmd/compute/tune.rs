// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Search checked pairs of resident kernels. The harness owns measurement
//! and correctness checks. A separate, reusable Modelica evaluator ranks
//! legal schedules and produces the next trial without access to holdouts.

pub(crate) mod replay;
mod residency;

use super::fit;
use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{fs, path::Path, process::Command};
use toml::{Table, Value};

/// Only a baseline can calibrate an occupancy model. Verification always
/// replays a measured binary with a stricter launch reservation.
pub(crate) enum Sample<'a> {
    Compile { target: &'a Path, calibrate: bool },
    Replay { build: &'a Path, limits: [u32; 2] },
}

const MODELS: &[(&str, &str)] = &[
    ("ChainGrid", "grid"),
    ("InitializeFit", "initialize_fit"),
    ("FitStep", "fit_step"),
    ("PredictStep", "predict_step"),
    ("StageDesign", "stage_design"),
    ("StageTraffic", "stage_traffic"),
    ("StageContrast", "stage_contrast"),
    ("StageAttribution", "stage_attribution"),
    ("ResidencyContrast", "residency_contrast"),
    ("StageStorage", "stage_storage"),
    ("StageRegisters", "stage_registers"),
    ("ExplorationRadius", "exploration_radius"),
];

pub(crate) struct Request<'a> {
    pub(crate) root: &'a Path,
    pub(crate) output: &'a Path,
    pub(crate) count: u32,
    pub(crate) compiler: &'a Path,
    pub(crate) baseline: &'a Path,
    pub(crate) device: Option<&'a Path>,
}

fn number(value: &Value) -> Result<u32> {
    Ok(u32::try_from(
        value
            .as_integer()
            .context("expected nonnegative policy integer")?,
    )?)
}

const PRODUCTS: [&str; 3] = ["packed", "sparse_panels", "cached_panels"];

fn product(pair: &Value) -> Result<u32> {
    let Some(value) = pair.get("mass_product") else {
        return Ok(0);
    };
    PRODUCTS
        .iter()
        .position(|&name| value.as_str() == Some(name))
        .map(|index| index as u32)
        .context("unknown mass product layout")
}

type Plan = [u32; 15];

fn bit(pair: &Value, name: &str) -> Result<u32> {
    match pair.get(name) {
        Some(value) => value
            .as_bool()
            .map(u32::from)
            .with_context(|| format!("expected a boolean for {name}")),
        None => Ok(0),
    }
}

fn read(policy: &Table) -> Result<Plan> {
    let pair = policy
        .get("cuda_maps")
        .and_then(|v| v.get("pair"))
        .context("expected [cuda_maps.pair]")?;
    let field = |key: &str| {
        pair.get(key)
            .with_context(|| format!("set {key} explicitly for tuning"))
    };
    let both = |name: &str| -> Result<[u32; 2]> {
        let values = field(name)?
            .as_array()
            .context("expected pair of integers")?;
        ensure!(values.len() == 2, "expected two {name} values");
        Ok([number(&values[0])?, number(&values[1])?])
    };
    ensure!(
        both("threads")? == [32, 32] && both("workers_per_world")? == [32, 32],
        "expected one cooperative warp per stage"
    );
    let [left, right] = both("min_blocks_per_sm")?;
    let band = number(field("pivot_band")?)?;
    let unroll = number(field("pivot_unroll")?)?;
    let [first, inner] = if pair.get("producer_pivots").is_some() {
        both("producer_pivots")?
    } else {
        [band, unroll]
    };
    let batches = pair
        .get("queue_batches")
        .map(number)
        .transpose()?
        .unwrap_or(1);
    let rows = number(field("triangle_rows")?)?;
    let (buckets, width) = if let Some(order) = pair.get("order") {
        (
            number(order.get("buckets").context("missing buckets")?)?,
            number(order.get("width").context("missing width")?)?,
        )
    } else {
        (0, 0)
    };
    Ok([
        first,
        inner,
        left,
        batches,
        band,
        unroll,
        right,
        rows,
        buckets,
        width,
        product(pair)?,
        pair.get("jacobian_groups")
            .map(number)
            .transpose()?
            .unwrap_or(0),
        bit(pair, "uniform_control")?,
        bit(pair, "fuse_update_fold")?,
        pair.get("jacobian_store_width")
            .map(number)
            .transpose()?
            .unwrap_or(1),
    ])
}

fn assign(base: &Table, p: Plan) -> Result<Table> {
    let mut policy = base.clone();
    let pair = policy
        .get_mut("cuda_maps")
        .and_then(|v| v.get_mut("pair"))
        .and_then(Value::as_table_mut)
        .context("expected pair table")?;
    let [
        first,
        inner,
        left,
        batches,
        band,
        unroll,
        right,
        rows,
        buckets,
        width,
        layout,
        groups,
        vote,
        fold,
        packet,
    ] = p;
    ensure!(matches!(packet, 1 | 2 | 4), "invalid compact store width");
    ensure!(fold <= 1, "invalid fold fusion option");
    pair.insert("fuse_update_fold".into(), Value::Boolean(fold == 1));
    ensure!(vote <= 1, "invalid cooperative control option");
    pair.insert("uniform_control".into(), Value::Boolean(vote == 1));
    ensure!(groups <= 32, "contact cache needs at most 32 groups");
    let product = PRODUCTS
        .get(layout as usize)
        .context("invalid mass product layout")?;
    pair.insert("mass_product".into(), Value::String((*product).into()));
    for (key, value) in [
        ("producer_pivots", [first, inner]),
        ("min_blocks_per_sm", [left, right]),
    ] {
        pair.insert(key.into(), Value::Array(value.map(Value::from).to_vec()));
    }
    for (key, value) in [
        ("queue_batches", batches),
        ("pivot_band", band),
        ("pivot_unroll", unroll),
        ("triangle_rows", rows),
        ("jacobian_groups", groups),
        ("jacobian_store_width", packet),
    ] {
        pair.insert(key.into(), Value::from(value));
    }
    pair.remove("order");
    if buckets > 0 {
        let mut order = Table::new();
        order.insert("buckets".into(), Value::from(buckets));
        order.insert("width".into(), Value::from(width));
        pair.insert("order".into(), Value::Table(order));
    }
    ensure!(read(&policy)? == p, "inconsistent deployment request");
    Ok(policy)
}

fn prepare(root: &Path, output: &Path, compiler: &Path) -> Result<()> {
    fs::create_dir(output).context("expected a fresh tuning directory")?;
    fit::stage(root, output, "pairs")?;
    fit::compile(compiler, output, MODELS)?;
    run_status(fit::compiler(root, output)?)
}

fn rank(output: &Path, input: &Path, done: u32, count: u32) -> Result<String> {
    let mut cmd = Command::new(output.canonicalize()?.join("estimator"));
    cmd.current_dir(output)
        .arg(done.to_string())
        .arg(count.to_string())
        .arg(input.canonicalize()?);
    run_status(cmd)?;
    Ok(fs::read_to_string(output.join("choice.tsv"))?)
}

impl Request<'_> {
    fn prepare(&self) -> Result<()> {
        prepare(self.root, self.output, self.compiler)?;
        let mut profile = String::new();
        if let Some(path) = self.device {
            for (name, value) in fs::read_to_string(path)?.parse::<Table>()? {
                ensure!(!name.contains(['\t', '\n', '\r']), "invalid parameter name");
                profile.push_str(&format!("{name}\t{}\n", number(&value)?));
            }
        }
        fs::write(self.output.join("device-overrides.tsv"), profile)?;
        Ok(())
    }

    pub(crate) fn search(
        &self,
        mut measure: impl FnMut(&Path, Sample<'_>) -> Result<()>,
    ) -> Result<()> {
        let base = fs::read_to_string(self.baseline)?.parse::<Table>()?;
        let mut knobs = read(&base)?;
        self.prepare()?;
        for trial in 0..self.count {
            let dir = self.output.join(format!("trial-{trial:03}"));
            fs::create_dir(&dir)?;
            let target = dir.join("deployment.toml");
            fs::write(&target, toml::to_string(&assign(&base, knobs)?)?)?;
            let record = knobs.map(|x| x.to_string()).join("\t");
            fs::write(dir.join("knobs.tsv"), format!("{record}\n"))?;
            println!("Trial {trial} of {} with {knobs:?}", self.count);
            measure(
                &dir,
                Sample::Compile {
                    target: &target,
                    calibrate: trial == 0,
                },
            )?;
            let choice = rank(self.output, self.output, trial + 1, self.count)?;
            knobs = choice
                .split_whitespace()
                .map(str::parse)
                .collect::<Result<Vec<_>, _>>()?
                .try_into()
                .map_err(|_| anyhow::anyhow!("wrong number of schedule values"))?;
        }
        let best = self.check_residency(assign(&base, knobs)?, measure)?;
        fs::write(self.output.join("deployment.toml"), toml::to_string(&best)?)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn search_preserves_unrelated_deployment_fields_and_can_remove_ordering() {
        let base:Table="[cuda_maps]\nmin_points=700\n[cuda_maps.pair]\ninline_calls=true\nthreads=[32,32]\nworkers_per_world=[32,32]".parse().unwrap();
        let first = [8, 2, 10, 1, 16, 4, 12, 3, 64, 2, 1, 12, 1, 1, 2];
        let second = [16, 4, 0, 0, 8, 1, 10, 0, 0, 0, 2, 0, 0, 0, 4];
        let ordered = assign(&base, first).unwrap();
        assert_eq!(read(&ordered).unwrap(), first);
        let result = assign(&ordered, second).unwrap();
        assert_eq!(read(&result).unwrap(), second);
        assert!(result["cuda_maps"]["pair"].get("order").is_none());
        assert_eq!(result["cuda_maps"]["min_points"].as_integer(), Some(700));
        assert_eq!(
            result["cuda_maps"]["pair"]["inline_calls"].as_bool(),
            Some(true)
        );
    }
    #[test]
    fn mass_product_is_optional_but_an_unknown_layout_is_an_error() {
        let mut target: Table = r#"
            [cuda_maps.pair]
            threads=[32,32]
            workers_per_world=[32,32]
            min_blocks_per_sm=[8,8]
            pivot_band=8
            pivot_unroll=1
            triangle_rows=3
        "#
        .parse()
        .unwrap();
        let mut plan = read(&target).unwrap();
        assert_eq!(plan[10..], [0, 0, 0, 0, 1]);
        for width in [0, 3, 8] {
            plan[14] = width;
            assert!(assign(&target, plan).is_err());
        }
        plan[14] = 1;
        plan[13] = 2;
        assert!(assign(&target, plan).is_err());
        plan[13] = 0;
        plan[12] = 2;
        assert!(assign(&target, plan).is_err());
        plan[12] = 0;
        plan[11] = 33;
        assert!(assign(&target, plan).is_err());
        plan[11] = 32;
        for (layout, name) in PRODUCTS.iter().enumerate() {
            plan[10] = layout as u32;
            let choice = assign(&target, plan).unwrap();
            assert_eq!(
                choice["cuda_maps"]["pair"]["mass_product"].as_str(),
                Some(*name)
            );
            assert_eq!(read(&choice).unwrap(), plan);
        }
        plan[10] = PRODUCTS.len() as u32;
        assert!(assign(&target, plan).is_err());
        target["cuda_maps"]["pair"]
            .as_table_mut()
            .unwrap()
            .insert("mass_product".into(), "unknown".into());
        assert!(read(&target).is_err());
    }
}
