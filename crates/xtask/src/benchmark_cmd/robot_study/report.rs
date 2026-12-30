// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reduce within seed and launch order before comparing like-for-like training workloads.

use super::{
    Args, Engine, Method, Robot,
    capture::{self, Manifest, Recorded},
};
use crate::benchmark_cmd::training_samples::study::{interval, mean};
use anyhow::{Result, ensure};
use std::{collections::BTreeMap, fmt::Write, fs, path::Path};

type Key = (Robot, Method, usize);
type Rates = BTreeMap<Engine, BTreeMap<u64, Vec<f64>>>;

#[derive(Default)]
struct Table {
    markdown: String,
    summary: String,
    samples: String,
    quality: String,
    checkpoints: String,
}

fn display(v: Option<f64>, digits: usize) -> String {
    v.map(|x| format!("{x:.digits$}")).unwrap_or_default()
}

fn geometric(rates: &Rates, engine: Engine) -> Option<f64> {
    let seeds = rates.get(&engine)?;
    let logs = seeds
        .values()
        .map(|values| mean(values))
        .collect::<Vec<_>>();
    Some(mean(&logs).exp())
}

fn paired(rates: &Rates) -> (usize, Option<f64>, Option<[f64; 2]>) {
    let Some(native) = rates.get(&Engine::Rumoca) else {
        return (0, None, None);
    };
    let Some(reference) = rates
        .get(&Engine::Warp)
        .or_else(|| rates.get(&Engine::Nabla))
    else {
        return (0, None, None);
    };
    if native.is_empty() || native.keys().ne(reference.keys()) {
        return (0, None, None);
    }
    let logs = native
        .iter()
        .map(|(k, ms)| mean(ms) - mean(&reference[k]))
        .collect::<Vec<_>>();
    (
        logs.len(),
        Some(mean(&logs).exp()),
        (logs.len() >= 4).then(|| interval(&logs)),
    )
}

impl Table {
    fn new() -> Self {
        Self {
            markdown: String::from("# Robot training measurements\n\n"),
            summary:"run\tgpu\trobot\tmethod\tworlds\trumoca_steps_s\twarp_steps_s\tnabla_steps_s\tpaired_seeds\tratio\tbootstrap_p025\tbootstrap_p975\n".into(),
            samples:"run\tcell\tengine\tseed\torder\ttransitions\tseconds\tsteps_s\tevidence\n".into(),
            quality: "run\tcell\tengine\tseed\torder\tmetric\tvalue\n".into(),
            checkpoints: "run\tcell\tengine\tseed\tworlds\tupdate\ttrain_s\tsuccess_fraction\tupright_fraction\ttracking_return\ttranslation_mm\trotation_deg\n".into(),
        }
    }

    fn add(&mut self, id: usize, data: &Manifest, records: &[Recorded]) -> Result<()> {
        let gpu = data.machine["name"].as_str().unwrap_or("unknown");
        let mark = if data.plan.smoke {
            "Smoke check"
        } else {
            "Study"
        };
        writeln!(self.markdown, "## {mark} {id} · {gpu}\n")?;
        if data.plan.carry_resets == super::plan::CarryResets::UniformValidFrames {
            writeln!(
                self.markdown,
                "Both humanoid carry trainers sample valid reset frames uniformly. This overrides the NablaPO adaptive sampler.\n"
            )?;
        }
        writeln!(
            self.markdown,
            "Revision `{}` · {} of {} cases complete.\n",
            data.revision,
            records.len(),
            data.plan.cases.len()
        )?;
        if data.plan.mapped_replay {
            writeln!(
                self.markdown,
                "**Capacity trial with mapped host replay.**\n"
            )?;
        }
        if data
            .plan
            .cases
            .iter()
            .any(|c| c.robot == Robot::Agibot && c.method == Method::NablaPo)
        {
            writeln!(
                self.markdown,
                "AgiBot ∇PO uses the G1 box task adapted to the A3 rig. Its reference is an external port of NablaPO.\n"
            )?;
        }
        if data.edits.is_some() {
            writeln!(
                self.markdown,
                "**Local edits present. Treat these results as exploratory.**\n"
            )?;
        }
        if data.plan.smoke {
            writeln!(
                self.markdown,
                "**For installation checks only.** Startup costs dominate short runs, so speed ratios and confidence intervals are omitted.\n"
            )?;
        }
        let mut groups = BTreeMap::<Key, Rates>::new();
        for record in records {
            let c = &record.case;
            let rates = groups.entry((c.robot, c.method, c.worlds)).or_default();
            self.record(id, record, rates)?;
        }
        self.markdown.push_str("| Robot | Method | Worlds | Rumoca | MuJoCo Warp | NablaEngine | Paired seeds | Ratio | 95% interval |\n|---|---|---:|---:|---:|---:|---:|---:|---:|\n");
        for (key, rates) in groups {
            self.row(id, gpu, key, &rates, data.plan.smoke)?;
        }
        self.goals(records)?;
        writeln!(self.markdown, "\n### Coverage\n")?;
        for gap in &data.plan.gaps {
            writeln!(
                self.markdown,
                "- {} · {} · {}. {}",
                gap.robot.label(),
                gap.method.label(),
                gap.engine.label(),
                gap.reason
            )?;
        }
        writeln!(self.markdown)?;
        Ok(())
    }

    fn record(&mut self, id: usize, record: &Recorded, rates: &mut Rates) -> Result<()> {
        let case = record.case.id();
        for s in &record.samples {
            let engine = s.engine.label();
            let rate = s.transitions as f64 / s.seconds;
            rates
                .entry(s.engine)
                .or_default()
                .entry(s.seed)
                .or_default()
                .push(rate.ln());
            writeln!(
                self.samples,
                "{id}\t{case}\t{engine}\t{}\t{}\t{}\t{}\t{rate}\t{case}/{}",
                s.seed,
                s.block,
                s.transitions,
                s.seconds,
                s.evidence.display()
            )?;
            s.curve.append(
                &mut self.checkpoints,
                &format!("{id}\t{case}\t{engine}\t{}\t{}", s.seed, record.case.worlds),
            )?;
            for (metric, v) in &s.quality {
                writeln!(
                    self.quality,
                    "{id}\t{case}\t{engine}\t{}\t{}\t{metric}\t{v}",
                    s.seed, s.block
                )?;
            }
        }
        Ok(())
    }

    fn row(
        &mut self,
        id: usize,
        gpu: &str,
        (robot, method, n): Key,
        rates: &Rates,
        smoke: bool,
    ) -> Result<()> {
        let [r, w, b] = [Engine::Rumoca, Engine::Warp, Engine::Nabla].map(|e| geometric(rates, e));
        ensure!(
            w.is_none() || b.is_none(),
            "reference engines cannot be pooled"
        );
        let (count, ratio, ci) = paired(rates);
        let (ratio, ci) = if smoke { (None, None) } else { (ratio, ci) };
        let reference = robot.label();
        let name = method.label();
        let interval = ci
            .map(|[a, b]| format!("{a:.3}–{b:.3}"))
            .unwrap_or_default();
        writeln!(
            self.markdown,
            "| {reference} | {name} | {n} | {} | {} | {} | {count} | {} | {interval} |",
            display(r, 1),
            display(w, 1),
            display(b, 1),
            ratio.map(|x| format!("{x:.3}×")).unwrap_or_default()
        )?;
        writeln!(
            self.summary,
            "{id}\t{gpu}\t{reference}\t{name}\t{n}\t{}\t{}\t{}\t{count}\t{}\t{}\t{}",
            display(r, 6),
            display(w, 6),
            display(b, 6),
            display(ratio, 6),
            display(ci.map(|x| x[0]), 6),
            display(ci.map(|x| x[1]), 6)
        )?;
        Ok(())
    }

    fn goals(&mut self, records: &[Recorded]) -> Result<()> {
        let mut heading = false;
        let rows = records
            .iter()
            .flat_map(|r| r.samples.iter().map(move |s| (r, s)));
        for (r, s) in rows {
            let Some(success) = s.quality.get("success_fraction") else {
                continue;
            };
            if !heading {
                self.markdown.push_str("\n### Full-clip evaluation\n\n| Robot | Engine | Worlds | Seed | Train s | Success | Upright | Return | First ≥90% at s |\n|---|---|---:|---:|---:|---:|---:|---:|---:|\n");
                heading = true;
            }
            let get = |name, precision| display(s.quality.get(name).copied(), precision);
            writeln!(
                self.markdown,
                "| {} | {} | {} | {} | {:.3} | {:.2}% | {} | {} | {} |",
                r.case.robot.label(),
                s.engine.label(),
                r.case.worlds,
                s.seed,
                s.seconds,
                success * 100.,
                get("upright_fraction", 4),
                get("tracking_return", 4),
                get("time_to_90_s", 3)
            )?;
        }
        Ok(())
    }

    fn save(mut self, dir: &Path) -> Result<()> {
        self.markdown.push_str("## Reading the table\n\nRates count learner environment transitions per second. The ratio divides Rumoca by the measured reference in the same row. Empty entries have no matched measurement. PPO times short training windows with optimizer updates. Each seed contributes the geometric mean of both process orders after the median of five repeats in each order. ∇PO times training through weight export, retaining any in-loop JIT and checkpoint costs. Build time and independent evaluation are separate. It counts 64 decisions per learner world and update for box carry and 8 for the experimental MicroDuck walk. Its speed and yaw probes are exploratory. The two methods use different tasks and budgets.\n\nRates and ratios are geometric means across seeds. Where at least four paired seeds are available, the interval resamples paired seeds. It does not cover differences between machines. First success times use the first saved checkpoint at or above 90%. A missing time means the threshold was not observed. See `samples.tsv` for each measurement, `checkpoints.tsv` for the carry learning curves and `quality.tsv` for diagnostics.\n");
        fs::write(dir.join("report.md"), self.markdown)?;
        fs::write(dir.join("results.tsv"), self.summary)?;
        fs::write(dir.join("samples.tsv"), self.samples)?;
        fs::write(dir.join("quality.tsv"), self.quality)?;
        fs::write(dir.join("checkpoints.tsv"), self.checkpoints)?;
        Ok(())
    }
}

pub(super) fn write(dir: &Path, data: &Manifest, records: &[Recorded]) -> Result<()> {
    let mut table = Table::new();
    table.add(1, data, records)?;
    table.save(dir)
}

pub(super) fn compare(args: &Args, base: &Path) -> Result<()> {
    let mut table = Table::new();
    let mut baseline = None;
    let mut sources = Vec::new();
    for (i, path) in args.report.iter().enumerate() {
        let (data, records) = capture::load(path)?;
        let key = (data.plan.clone(), data.revision.clone(), data.edits.clone());
        ensure!(
            baseline.get_or_insert_with(|| key.clone()) == &key,
            "different revisions or study protocols. Report each run separately"
        );
        table.add(i + 1, &data, &records)?;
        sources.push(data);
    }
    let path = args.output.clone().unwrap_or_else(|| {
        base.join("reports").join(
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap_or_default()
                .as_millis()
                .to_string(),
        )
    });
    let dir = capture::directory(&path, false)?;
    fs::write(dir.join("runs.json"), serde_json::to_vec_pretty(&sources)?)?;
    print!("{}", table.summary);
    table.save(&dir)?;
    println!("Verified report at {}", dir.join("report.md").display());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn paired_uncertainty_counts_independent_seeds() {
        let mut rates = Rates::new();
        for seed in 1..=4 {
            rates
                .entry(Engine::Rumoca)
                .or_default()
                .insert(seed, vec![2_f64.ln(), 8_f64.ln()]);
            assert_eq!(paired(&rates), (0, None, None));
            rates
                .entry(Engine::Nabla)
                .or_default()
                .insert(seed, vec![0., 4_f64.ln()]);
            let (n, ratio, interval) = paired(&rates);
            assert_eq!(n, seed as usize);
            assert!((ratio.unwrap() - 2.).abs() < 1e-9);
            assert_eq!(interval.is_some(), n >= 4);
        }
    }
}
