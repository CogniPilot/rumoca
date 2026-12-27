// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fit on verified, measured stages. Pick the final target by complete
//! graph time on the tuning workload. Independent evaluation remains separate.

mod data;
mod estimator;
mod exploration_radius;
mod fit_step;
#[allow(dead_code)]
mod grid;
mod holdout;
mod initialize_fit;
mod interleaved;
mod paired;
mod predict_step;
mod regression;
mod residency;
mod residency_contrast;
mod search;
mod stage_attribution;
mod stage_contrast;
mod stage_design;
mod stage_registers;
mod stage_storage;
mod stage_traffic;
mod storage;
mod tiles;
mod traffic;

use data::{Plan, Trial};
use std::{env, fs, io::Write, path::PathBuf};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn report(trials: &[Trial]) -> Result<Plan> {
    let first = &trials[0];
    let mut file = fs::File::create("measured.tsv")?;
    writeln!(
        file,
        "trial\tduration_ratio\tworst_ratio\tproducer_ratio\tconsumer_ratio\tproducer_registers\tproducer_shared\tproducer_local\tproducer_resident\tconsumer_registers\tconsumer_shared\tconsumer_local\tconsumer_resident"
    )?;
    let mut best = (1., first.plan);
    for (i, trial) in trials.iter().enumerate() {
        trial.check(first)?;
        let (ratio, worst) = trial.ratio(first, None);
        let producer = trial.ratio(first, Some(0)).0;
        let consumer = trial.ratio(first, Some(1)).0;
        write!(file, "{i}\t{ratio}\t{worst}\t{producer}\t{consumer}")?;
        for x in trial.used.iter().flatten() {
            write!(file, "\t{x}")?;
        }
        writeln!(file)?;
        // Do not nominate a measured regression in any supplied workload.
        if worst <= 1. && ratio < best.0 {
            best = (ratio, trial.plan);
        }
        if i + 1 == trials.len() {
            println!(
                "Observed {i}, intact graph time {ratio:.4}x, worst {worst:.4}x, incumbent {:.4}x",
                best.0
            );
        }
    }
    Ok(best.1)
}

fn main() -> Result<()> {
    let mut args = env::args().skip(1);
    let done = args.next().ok_or("missing trial count")?.parse::<u32>()?;
    let total = args.next().ok_or("missing total")?.parse::<u32>()?;
    if done < 1 || done > total {
        return Err("invalid trial count".into());
    }
    let input = args
        .next()
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from("."));
    let trials = (0..done)
        .map(|i| Trial::read(&input, i))
        .collect::<Result<Vec<_>>>()?;
    if let Some(mode) = args.next() {
        if args.next().is_some() {
            return Err("unexpected arguments".into());
        }
        return match mode.as_str() {
            "--score-remaining" => {
                holdout::run(&input, &trials, total)?;
                residency::holdout(&input, &trials[0], done..total)
            }
            "--verify-residency" => paired::verify(&input, &trials),
            _ => Err("unknown scoring mode".into()),
        };
    }
    let best = report(&trials)?;
    residency::propose(&input, &trials, best)?;
    let plan = if done == total {
        println!("Measured choice {best:?}");
        best
    } else {
        let proposal = search::next(&trials, total as usize, best)?;
        let mut record = String::from(
            "stage\tduration_fraction\tleverage\tregisters\tshared_bytes\tlocal_bytes\tresident_blocks\n",
        );
        for (i, p) in proposal.estimate.iter().enumerate() {
            let used = p.allocation.map(|x| x.to_string()).join("\t");
            record.push_str(&format!("{i}\t{}\t{}\t{used}\n", p.fraction, p.leverage));
        }
        fs::write(format!("prediction-{done:03}.tsv"), record)?;
        println!(
            "Scored {} stage variants for {} combinations",
            proposal.scored, proposal.pairs
        );
        proposal.plan
    };
    fs::write(
        "choice.tsv",
        format!("{}\n", plan.map(|x| x.to_string()).join("\t")),
    )?;
    Ok(())
}
