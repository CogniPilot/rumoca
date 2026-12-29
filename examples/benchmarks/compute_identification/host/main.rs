// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Offline experiment driver built by cargo xtask compute.

mod comparison;
mod composition;
mod contrast_batch;
mod data;
mod design;
mod diagnostics;
mod features;
mod fit_step;
mod graph;
#[allow(dead_code)]
mod grid;
mod initialize_fit;
mod model;
mod predict_step;
mod pricing;
mod probe;
mod regression;
mod residual_batch;
mod scores;
mod sensitivity;
mod shortlist;
#[cfg(test)]
mod tests;
mod validation;
#[allow(dead_code)]
mod workload;

use model::{Machine, Predictors};
use std::{env, error::Error, fs::File, io::Write, path::PathBuf};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

fn main() -> Result<()> {
    let mut args = env::args_os().skip(1).peekable();
    let test = match args.next().as_deref().and_then(|x| x.to_str()) {
        Some("validate") => false,
        Some("test") => true,
        _ => return Err("expected validate or test".into()),
    };
    let diagnostics = args.next_if(|s| s == "--diagnostics").is_some();
    let limit = if args.next_if(|s| s == "--map-shortlist").is_some() {
        let n = args
            .next()
            .ok_or("missing shortlist size")?
            .into_string()
            .map_err(|_| "invalid shortlist size")?;
        Some(n.parse::<usize>()?)
    } else {
        None
    };
    let training = PathBuf::from(args.next().ok_or("expected acquisition")?);
    let device = Machine::read(&training)?;
    let first = model::cases(&device, &training, false)?;
    let (model, elapsed) = Predictors::train(&first, scores::fixed(&first))?;
    println!(
        "Host fit times for parametric, neural and hybrid (including parametric): {elapsed:?}"
    );
    if diagnostics {
        validation::run(&first)?;
        diagnostics::run(&device, &first)?;
        sensitivity::validate(
            &device,
            &model,
            &first,
            data::Split::Validation,
            "sensitivity.tsv",
        )?;
        composition::report(&device, &model, &first[0].layouts)?;
    }
    let mut report = scores::Report::start()?;
    let selected = report.scores(0, &model, &first)?;
    let mut out = File::create_new("model.toml")?;
    writeln!(out, "version = 1\nmethod = \"{selected:?}\"")?;
    let layout = first[0].layouts[model.fixed];
    writeln!(
        out,
        "fixed_lanes = {}\nfixed_threads = {}",
        layout.lanes, layout.threads
    )?;
    model.save(&mut out)?;
    pricing::emit(&device, &model, selected, &first[0].layouts, limit)?;
    println!("Selected {selected:?} on validation. Fixed schedule: {layout:?}");
    let mut paired = File::create_new("paired.tsv")?;
    writeln!(paired, "{}", comparison::HEADER)?;
    if test {
        let cases = model::cases(&device, &training, true)?;
        if diagnostics {
            sensitivity::validate(
                &device,
                &model,
                &cases,
                data::Split::Test,
                "sensitivity-test.tsv",
            )?;
        }
        report.scores(1, &model, &cases)?;
        comparison::paired(1, &model, &cases, &mut paired)?;
    }
    let compare = diagnostics && args.len() >= 2;
    let mut study: Option<shortlist::Study> = None;
    for (i, path) in args.map(PathBuf::from).enumerate() {
        let next = Machine::read(&path)?;
        if device.hardware != next.hardware {
            return Err("hardware or kernel resources changed".into());
        }
        let cases = model::cases(&next, &path, test)?;
        if first[0].layouts != cases[0].layouts {
            return Err("candidate set changed".into());
        }
        if compare {
            if let Some(study) = &mut study {
                study.score(i + 2, &model, &cases)?;
            } else {
                study = Some(shortlist::Study::start(&cases)?);
            }
        }
        report.scores(i + 2, &model, &cases)?;
        if test {
            comparison::paired(i + 2, &model, &cases, &mut paired)?;
        }
    }
    Ok(())
}
