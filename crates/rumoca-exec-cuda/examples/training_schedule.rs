// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fit and validate complete-update timing curves from independent runs.
//! This example only reads profiles. Device execution is separate.

mod training_cost;
mod training_host;
mod training_layout;

use clap::{CommandFactory, FromArgMatches, Parser};
use rumoca_phase_schedule::batch::{Choice, Estimate, Objective, Profile, Source, Trial};
use serde::Serialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    error::Error,
    fs,
    io::Write,
    num::{NonZeroU32, NonZeroU64},
    path::{Path, PathBuf},
};
use training_cost::{Measurement, MemoryBasis, SAMPLE};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
type Key = BTreeMap<String, u64>;
type Worlds = NonZeroU32;

#[derive(Parser)]
struct Request {
    #[arg(long)]
    input: PathBuf,
    #[arg(long)]
    output: PathBuf,
    #[arg(long)]
    worlds: String,
    #[arg(long)]
    memory_mib: u32,
    #[arg(long)]
    reserve_mib: u32,
    #[arg(long)]
    mapped_replay: bool,
    #[arg(long, requires = "mapped_replay")]
    host_memory_mib: Option<NonZeroU32>,
    #[arg(long)]
    candidates: Vec<Worlds>,
    #[arg(long)]
    measured_only: bool,
    #[arg(long)]
    pair_caches: bool,
    #[arg(long)]
    fixed_update_ns: Option<NonZeroU64>,
    #[arg(long)]
    cache_bytes_per_world: Option<NonZeroU64>,
    #[arg(long)]
    validate: Option<PathBuf>,
    #[arg(long, conflicts_with = "measured_only")]
    activation_costs: Vec<PathBuf>,
    #[arg(long, default_value_t = 100_000)]
    layout_budget: usize,
}

struct Experiment {
    deployment: String,
    memory_basis: MemoryBasis,
    horizon: NonZeroU32,
    sizes: BTreeSet<Worlds>,
    model: Profile<Key>,
    controls: BTreeMap<(u32, Key), Vec<PathBuf>>,
}

impl Experiment {
    fn load(root: &Path) -> Result<Self> {
        let mut runs = Vec::new();
        let mut controls = BTreeMap::<_, Vec<_>>::new();
        for entry in fs::read_dir(root)? {
            let dir = entry?.path();
            let path = dir.join(SAMPLE);
            let text = fs::read_to_string(&path).map_err(|e| format!("{}: {e}", path.display()))?;
            let sample = toml::from_str::<Measurement>(&text)?;
            if sample.schedule.get("cache_products") == Some(&1)
                && !sample.schedule.contains_key("recompute_low")
            {
                controls
                    .entry((sample.worlds, sample.schedule.clone()))
                    .or_default()
                    .push(dir);
            }
            runs.push(sample);
        }
        let mut profile = Self::fit(runs)?;
        profile.controls = controls;
        Ok(profile)
    }

    fn pair_caches(&mut self, fixed: Option<NonZeroU64>, bytes: Option<NonZeroU64>) -> Result<()> {
        let extended: Vec<_> = self
            .model
            .schedules()
            .filter(|k| {
                k.get("cache_products") == Some(&1)
                    && !k.contains_key("recompute_low")
                    && !k.contains_key("recompute_high")
            })
            .cloned()
            .collect();
        let mut count = 0;
        for key in extended {
            let mut base = key.clone();
            base.remove("cache_products");
            count += usize::from(self.model.pair(&base, &key, fixed, bytes)?);
        }
        if count == 0 {
            return Err("expected a matched cache toggle at a common count or both --cache-bytes-per-world and --fixed-update-ns for disjoint counts".into());
        }
        Ok(())
    }

    fn fit(runs: Vec<Measurement>) -> Result<Self> {
        let first = runs.first().ok_or("no complete training runs")?;
        let deployment = first.deployment.clone();
        let memory_basis = first.memory_basis;
        let horizon = NonZeroU32::new(first.horizon).ok_or("empty horizon")?;
        let mut sizes = BTreeSet::new();
        let mut trials = Vec::with_capacity(runs.len());
        for m in runs {
            if deployment.is_empty() || deployment != m.deployment || m.horizon != horizon.get() {
                return Err("different deployment or update horizon in training profile".into());
            }
            if memory_basis != m.memory_basis {
                return Err("cannot mix process memory with device-wide deltas".into());
            }
            sizes.insert(Worlds::new(m.worlds).ok_or("zero worlds")?);
            trials.push(Trial {
                schedule: m.schedule,
                worlds: m.worlds,
                elapsed_ns: m.elapsed_ns,
                resident_bytes: m.resident_bytes,
            });
        }
        Ok(Self {
            deployment,
            memory_basis,
            horizon,
            sizes,
            model: Profile::fit(trials)?,
            controls: BTreeMap::new(),
        })
    }
}

struct Search {
    objective: Objective,
    sizes: BTreeSet<Worlds>,
    budget: u64,
    host_budget: Option<u64>,
    measured_only: bool,
}

impl Search {
    fn new(req: &Request, profile: &Experiment) -> Result<Self> {
        let budget = req
            .memory_mib
            .checked_sub(req.reserve_mib)
            .filter(|&m| m > 0)
            .ok_or("memory budget must exceed reserve")?;
        let (objective, sizes) = if req.worlds == "auto" {
            let sizes = if req.candidates.is_empty() {
                profile.sizes.clone()
            } else {
                req.candidates.iter().copied().collect()
            };
            (Objective::MaxThroughput, sizes)
        } else {
            if !req.candidates.is_empty() {
                return Err("--candidates only applies to --worlds auto".into());
            }
            let n = req.worlds.parse::<Worlds>()?;
            (Objective::Fixed(n), BTreeSet::from([n]))
        };
        Ok(Self {
            objective,
            sizes,
            budget: u64::from(budget) << 20,
            host_budget: req.mapped_replay.then(|| {
                let live = training_host::budget().unwrap_or_else(|e| {
                    eprintln!("Disabling host replay because headroom is unknown ({e})");
                    0
                });
                req.host_memory_mib
                    .map_or(live, |cap| live.min(u64::from(cap.get()) << 20))
            }),
            measured_only: req.measured_only,
        })
    }

    fn host_cost(&self, n: Worlds, key: &Key) -> (Option<u64>, Option<&'static str>) {
        // A placement flag without an exact byte stride cannot establish fit.
        if key.contains_key("mapped_replay") {
            return (None, Some("invalid_host_allocation"));
        }
        let Some(&stride) = key.get(training_host::STRIDE) else {
            return (None, None);
        };
        let Some(bytes) = training_host::allocation(stride, u64::from(n.get())) else {
            return (None, Some("invalid_host_allocation"));
        };
        let status = match self.host_budget {
            None => Some("host_replay_disabled"),
            Some(budget) if bytes > budget => Some("over_host_budget"),
            Some(_) => None,
        };
        (Some(bytes), status)
    }

    fn pairs<'a>(&'a self, profile: &'a Experiment) -> impl Iterator<Item = (Worlds, &'a Key)> {
        self.sizes
            .iter()
            .flat_map(|&n| profile.model.schedules().map(move |key| (n, key)))
    }

    fn select<'a>(&'a self, profile: &'a Experiment) -> Result<Choice<'a, Key>> {
        let admitted = self
            .pairs(profile)
            .filter(|&(n, key)| self.host_cost(n, key).1.is_none())
            .filter(|&(n, k)| !self.measured_only || measured(&profile.model, k, n).is_some());
        profile
            .model
            .select(self.objective, admitted, self.budget)
            .ok_or_else(|| {
                "no calibrated schedule fits the requested count and memory budget".into()
            })
    }

    fn table<'a>(&'a self, fit: &'a Experiment) -> Vec<Candidate<'a>> {
        self.pairs(fit)
            .map(|(worlds, schedule)| {
                let price = fit.model.estimate(schedule, worlds);
                let (host_bytes, reason) = self.host_cost(worlds, schedule);
                let status =
                    reason.unwrap_or(match price {
                        None => "unpriced",
                        Some(Estimate {
                            source:
                                Source::Interpolated { .. }
                                | Source::Paired { .. }
                                | Source::Layout { .. },
                            ..
                        }) if self.measured_only => "unmeasured",
                        Some(p) if p.resident_bytes > self.budget => "over_budget",
                        Some(p) if !p.fits(self.budget) => "within_memory_allowance",
                        Some(_) => "eligible",
                    });
                Candidate {
                    worlds,
                    schedule,
                    status,
                    host_bytes,
                    ns_per_step: price.map(|estimate| {
                        Choice {
                            worlds,
                            schedule,
                            estimate,
                        }
                        .ns_per_step(fit.horizon)
                    }),
                    cost: price.map(Cost::from),
                }
            })
            .collect()
    }
}

fn measured(model: &Profile<Key>, key: &Key, n: Worlds) -> Option<Estimate> {
    model
        .estimate(key, n)
        .filter(|p| matches!(p.source, Source::Measured { .. }))
}

#[derive(Serialize)]
struct Cost {
    elapsed_ns: u64,
    resident_bytes: u64,
    allowance_bytes: u64,
    measured_runs: usize,
    layout_evaluations: Option<usize>,
    interpolated_between: Option<[u32; 2]>,
    paired: Option<Paired>,
}

#[derive(Serialize)]
struct Paired {
    common_memory_between: [u32; 2],
    timing_worlds: u32,
    cache_bytes_per_world: u64,
    timing_basis: &'static str,
    fixed_update_ns: Option<u64>,
}

impl From<Estimate> for Cost {
    fn from(value: Estimate) -> Self {
        let (measured_runs, interpolated_between, paired) = match value.source {
            Source::Measured { runs } => (runs, None, None),
            Source::Layout { .. } => (0, None, None),
            Source::Interpolated { lower, upper } => (0, Some([lower, upper]), None),
            Source::Paired {
                lower,
                upper,
                anchor,
                extra_bytes_per_world,
                fixed_update_ns,
            } => (
                0,
                None,
                Some(Paired {
                    common_memory_between: [lower, upper],
                    timing_worlds: anchor,
                    cache_bytes_per_world: extra_bytes_per_world,
                    timing_basis: if fixed_update_ns.is_some() {
                        "fixed_update"
                    } else {
                        "paired_toggle"
                    },
                    fixed_update_ns,
                }),
            ),
        };
        Self {
            elapsed_ns: value.elapsed_ns,
            resident_bytes: value.resident_bytes,
            allowance_bytes: value.allowance_bytes,
            measured_runs,
            layout_evaluations: if let Source::Layout { evaluations } = value.source {
                Some(evaluations)
            } else {
                None
            },
            interpolated_between,
            paired,
        }
    }
}

#[derive(Serialize)]
struct Candidate<'a> {
    worlds: Worlds,
    schedule: &'a Key,
    status: &'static str,
    host_bytes: Option<u64>,
    ns_per_step: Option<f64>,
    cost: Option<Cost>,
}

#[derive(Serialize)]
struct Winner {
    worlds: Worlds,
    ns_per_step: f64,
    steps_per_second: f64,
    schedule: Key,
    cost: Cost,
}

impl Winner {
    fn new(choice: &Choice<'_, Key>, horizon: NonZeroU32) -> Self {
        let ns_per_step = choice.ns_per_step(horizon);
        Self {
            worlds: choice.worlds,
            ns_per_step,
            steps_per_second: 1e9 / ns_per_step,
            schedule: choice.schedule.clone(),
            cost: choice.estimate.into(),
        }
    }
}

#[derive(Serialize)]
struct Validation {
    matched: usize,
    time_mape_pct: f64,
    memory_mape_pct: f64,
    false_fits: usize,
    false_exclusions: usize,
    chosen_actual: Winner,
    fastest_measured: Option<Winner>,
    extra_time_pct: Option<f64>,
}

fn error_pct(estimate: u64, actual: u64) -> f64 {
    100. * estimate.abs_diff(actual) as f64 / actual as f64
}

fn validate(
    search: &Search,
    fit: &Experiment,
    chosen: &Winner,
    test: &Experiment,
) -> Result<Validation> {
    if fit.memory_basis != test.memory_basis {
        return Err("validation requires the same memory measurement method".into());
    }
    if fit.deployment != test.deployment || fit.horizon != test.horizon {
        return Err("validation deployment or horizon differs from training".into());
    }
    let mut time = 0.;
    let mut memory = 0.;
    let mut false_fits = 0;
    let mut false_exclusions = 0;
    let mut actual = Vec::new();
    for (n, k) in search.pairs(fit) {
        if search.host_cost(n, k).1.is_some() {
            continue;
        }
        let Some(expected) = fit.model.estimate(k, n) else {
            continue;
        };
        if search.measured_only && !matches!(expected.source, Source::Measured { .. }) {
            continue;
        }
        let truth = measured(&test.model, k, n)
            .ok_or("missing validation measurement for a priced pair")?;
        time += error_pct(expected.elapsed_ns, truth.elapsed_ns);
        memory += error_pct(expected.resident_bytes, truth.resident_bytes);
        let predicted_fit = expected.fits(search.budget);
        let fits = truth.resident_bytes <= search.budget;
        false_fits += usize::from(predicted_fit && !fits);
        false_exclusions += usize::from(!predicted_fit && fits);
        actual.push((n, k));
    }
    let matched = actual.len();
    let best = test
        .model
        .select(search.objective, actual, search.budget)
        .map(|c| Winner::new(&c, test.horizon));
    let chosen_actual = Winner::new(
        &Choice {
            worlds: chosen.worlds,
            schedule: &chosen.schedule,
            estimate: measured(&test.model, &chosen.schedule, chosen.worlds)
                .ok_or("winner was not measured")?,
        },
        test.horizon,
    );
    let extra_time_pct = best
        .as_ref()
        .filter(|_| chosen_actual.cost.resident_bytes <= search.budget)
        .map(|b| 100. * (chosen_actual.ns_per_step / b.ns_per_step - 1.));
    Ok(Validation {
        matched,
        time_mape_pct: time / matched as f64,
        memory_mape_pct: memory / matched as f64,
        false_fits,
        false_exclusions,
        chosen_actual,
        fastest_measured: best,
        extra_time_pct,
    })
}

#[derive(Serialize)]
struct Report<'a> {
    deployment: &'a str,
    memory_basis: MemoryBasis,
    horizon: NonZeroU32,
    requested_worlds: &'a str,
    budget_bytes: u64,
    host_budget_bytes: Option<u64>,
    selected: Winner,
    candidates: Vec<Candidate<'a>>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    activation_choices: Vec<training_layout::Forecast>,
    validation: Option<Validation>,
}

fn main() -> Result<()> {
    let mut matches = Request::command()
        .subcommand(training_layout::Capture::command())
        .subcommand_negates_reqs(true)
        .args_conflicts_with_subcommands(true)
        .get_matches();
    if let Some((_, args)) = matches.remove_subcommand() {
        return training_layout::Capture::from_arg_matches(&args)?.run();
    }
    let req = Request::from_arg_matches(&matches)?;
    if let Some(test) = &req.validate
        && test.canonicalize()? == req.input.canonicalize()?
    {
        return Err("validation requires separate measurements".into());
    }
    let mut fit = Experiment::load(&req.input)?;
    if req.pair_caches || req.fixed_update_ns.is_some() || req.cache_bytes_per_world.is_some() {
        fit.pair_caches(req.fixed_update_ns, req.cache_bytes_per_world)?;
    }
    let search = Search::new(&req, &fit)?;
    let mut activation_choices = Vec::new();
    for path in &req.activation_costs {
        if let Some(forecast) = training_layout::offer(&mut fit, &search, path, req.layout_budget)?
        {
            activation_choices.push(forecast);
        }
    }
    let selected = Winner::new(&search.select(&fit)?, fit.horizon);
    let validation = req
        .validate
        .as_deref()
        .map(|root| validate(&search, &fit, &selected, &Experiment::load(root)?))
        .transpose()?;
    let report = Report {
        deployment: &fit.deployment,
        memory_basis: fit.memory_basis,
        horizon: fit.horizon,
        requested_worlds: &req.worlds,
        budget_bytes: search.budget,
        host_budget_bytes: search.host_budget,
        selected,
        candidates: search.table(&fit),
        activation_choices,
        validation,
    };
    let text = toml::to_string(&report)?;
    fs::File::create_new(&req.output)?.write_all(text.as_bytes())?;
    let best = report.selected;
    println!(
        "Worlds={}, {:.3} ms/update, {:.2} ns/step, {:.1} aggregate steps/s, {:.1} MiB plus {:.1} MiB allowance, {} direct runs",
        best.worlds,
        best.cost.elapsed_ns as f64 / 1e6,
        best.ns_per_step,
        best.steps_per_second,
        best.cost.resident_bytes as f64 / 1048576.,
        best.cost.allowance_bytes as f64 / 1048576.,
        best.cost.measured_runs
    );
    println!("Schedule {:?}", best.schedule);
    if let Some(v) = report.validation {
        let extra = v
            .extra_time_pct
            .map_or_else(|| "unavailable".to_owned(), |p| format!("{p:.2}%"));
        println!(
            "{} validation points, time MAPE {:.2}%, memory MAPE {:.2}%, false fits {}, false exclusions {}, extra time vs best fitting measurement {extra}",
            v.matched, v.time_mape_pct, v.memory_mape_pct, v.false_fits, v.false_exclusions
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(worlds: u32, ns: u64, memory_mib: u64) -> Measurement {
        Measurement {
            deployment: "device".to_owned(),
            memory_basis: MemoryBasis::Process,
            horizon: 4,
            worlds,
            elapsed_ns: ns,
            resident_bytes: memory_mib << 20,
            schedule: Key::new(),
        }
    }

    fn request(worlds: &str) -> Request {
        Request::parse_from([
            "schedule",
            "--input",
            "a",
            "--output",
            "b",
            "--memory-mib",
            "6",
            "--reserve-mib",
            "1",
            "--worlds",
            worlds,
        ])
    }

    #[test]
    fn mixed_probes_respect_consent_and_both_memory_limits() -> Result<()> {
        let device = row(4, 40, 4);
        let mut host = row(4, 20, 2);
        host.schedule.insert(training_host::STRIDE.into(), 1024);
        let fit = Experiment::fit(vec![device, host])?;
        let mut search = Search::new(&request("4"), &fit)?;
        assert!(search.select(&fit)?.schedule.is_empty());
        assert!(
            search
                .table(&fit)
                .iter()
                .any(|c| c.status == "host_replay_disabled")
        );
        search.host_budget = Some(4095);
        assert!(search.select(&fit)?.schedule.is_empty());
        assert!(
            search
                .table(&fit)
                .iter()
                .any(|c| c.status == "over_host_budget")
        );
        search.host_budget = Some(4096);
        assert_eq!(search.select(&fit)?.schedule[training_host::STRIDE], 1024);
        search.budget = 1 << 20;
        assert!(search.select(&fit).is_err());
        Ok(())
    }

    #[test]
    fn interpolated_replay_counts_every_world_and_overflow_never_fits() -> Result<()> {
        let mut a = row(2, 100, 1);
        let mut b = row(6, 200, 2);
        for sample in [&mut a, &mut b] {
            sample.schedule.insert(training_host::STRIDE.into(), 1024);
        }
        let fit = Experiment::fit(vec![a, b])?;
        let mut search = Search::new(&request("3"), &fit)?;
        search.host_budget = Some(3071);
        assert!(search.select(&fit).is_err());
        search.host_budget = Some(3072);
        assert_eq!(search.select(&fit)?.worlds.get(), 3);
        let stale = Key::from([("mapped_replay".into(), 1)]);
        let invalid = search.host_cost(Worlds::new(2).unwrap(), &stale);
        assert_eq!(invalid.1, Some("invalid_host_allocation"));
        for stride in [0, 1 << 62, u64::MAX] {
            let invalid = Key::from([(training_host::STRIDE.into(), stride)]);
            let (_, reason) = search.host_cost(Worlds::new(2).unwrap(), &invalid);
            assert_eq!(reason, Some("invalid_host_allocation"));
        }
        Ok(())
    }

    #[test]
    fn validation_reports_a_false_fit_without_changing_the_prediction() -> Result<()> {
        let fit = Experiment::fit(vec![row(1, 12, 1), row(5, 28, 5)])?;
        let test = Experiment::fit(vec![row(2, 16, 2), row(4, 27, 6)])?;
        let mut req = request("auto");
        req.candidates = test.sizes.iter().copied().collect();
        let search = Search::new(&req, &fit)?;
        let pick = Winner::new(&search.select(&fit)?, fit.horizon);
        assert_eq!(pick.worlds.get(), 4);
        assert_eq!(pick.cost.elapsed_ns, 24);
        let v = validate(&search, &fit, &pick, &test)?;
        assert_eq!(v.false_fits, 1);
        assert_eq!(v.extra_time_pct, None);
        assert_eq!(v.fastest_measured.unwrap().worlds.get(), 2);
        let partial = Experiment::fit(vec![row(4, 24, 4)])?;
        assert!(validate(&search, &fit, &pick, &partial).is_err());
        Ok(())
    }

    #[test]
    fn compare_normalized_execution_time_and_report_regret() -> Result<()> {
        let fit = Experiment::fit(vec![row(1, 10, 1), row(5, 30, 5)])?;
        let test = Experiment::fit(vec![row(2, 16, 2), row(4, 40, 4)])?;
        let mut req = request("auto");
        req.candidates = test.sizes.iter().copied().collect();
        let search = Search::new(&req, &fit)?;
        let pick = Winner::new(&search.select(&fit)?, fit.horizon);
        let v = validate(&search, &fit, &pick, &test)?;
        assert_eq!(v.chosen_actual.ns_per_step, 2.5);
        assert_eq!(v.extra_time_pct, Some(25.));
        Ok(())
    }

    #[test]
    fn reject_mixed_profiles_and_missing_fixed_measurements() -> Result<()> {
        let mut bad = row(1, 12, 1);
        bad.deployment = "different".to_owned();
        assert!(Experiment::fit(vec![row(1, 12, 1), bad]).is_err());
        let mut bad = row(2, 12, 1);
        bad.memory_basis = MemoryBasis::DeviceDelta;
        assert!(Experiment::fit(vec![row(1, 12, 1), bad]).is_err());
        let mut bad = row(2, 12, 1);
        bad.horizon = 1;
        assert!(Experiment::fit(vec![row(1, 12, 1), bad]).is_err());
        let fit = Experiment::fit(vec![row(1, 12, 1), row(5, 28, 5)])?;
        let mut req = request("2");
        req.measured_only = true;
        let search = Search::new(&req, &fit)?;
        assert!(search.select(&fit).is_err());
        req.reserve_mib = req.memory_mib;
        assert!(Search::new(&req, &fit).is_err());
        Ok(())
    }

    #[test]
    fn paired_cache_validation_keeps_unrelated_launches_out() -> Result<()> {
        let cached = |n, time, mem| {
            let mut sample = row(n, time, mem);
            sample.schedule.insert("cache_products".into(), 1);
            sample
        };
        let mut unrelated = cached(4, 11, 3);
        unrelated.schedule.insert("block".into(), 32);
        let fixed = NonZeroU64::new(10);
        let mut fit = Experiment::fit(vec![row(4, 50, 4), cached(2, 20, 4), unrelated])?;
        assert!(fit.pair_caches(fixed, None).is_err());
        fit.pair_caches(fixed, NonZeroU64::new(1 << 20))?;
        let mut req = request("3");
        req.memory_mib = 7;
        let search = Search::new(&req, &fit)?;
        let pick = Winner::new(&search.select(&fit)?, fit.horizon);
        assert_eq!(pick.cost.elapsed_ns, 25);
        assert_eq!(pick.cost.paired.as_ref().unwrap().timing_worlds, 2);
        let test = Experiment::fit(vec![row(3, 40, 3), cached(3, 25, 6)])?;
        let score = validate(&search, &fit, &pick, &test)?;
        assert_eq!(score.matched, 2);
        assert_eq!(score.extra_time_pct, Some(0.));
        req.measured_only = true;
        assert!(Search::new(&req, &fit)?.select(&fit).is_err());
        Ok(())
    }
}
