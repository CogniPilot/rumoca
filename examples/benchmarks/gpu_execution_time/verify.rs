// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exercise the compiled hardware equations, then score unseen gradient batches.
//! Compare a fixed first fit with a rolling fit that sees only earlier probes.

#[allow(non_snake_case, dead_code)]
mod ProbeGrid_ode;
#[allow(non_snake_case, dead_code)]
mod Rumoca_Hardware_Rtx3090_ode;
mod grid;

use Rumoca_Hardware_Rtx3090_ode as model;
use std::{
    collections::BTreeMap,
    env,
    error::Error,
    fs::File,
    io::{BufRead, BufReader},
    path::Path,
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
type Profile = BTreeMap<(u32, u32), f64>;

const WIDTHS: [u32; 3] = [128, 64, 32];
const FIT: [u32; 3] = [64, 512, 4096];
const TEST: [u32; 6] = [256, 369, 1024, 2048, 6144, 8192];
const PARAMETERS: u32 = 30 * 32;
const BYTES_PER_WORLD: f64 = 6.0 * (30.0 + 32.0) * 8.0;

struct Estimate([f64; model::Y_LEN]);

impl Estimate {
    fn read(&self, name: &str) -> f64 {
        self.0[model::y_slot(name).expect("compiled hardware output")]
    }
}

fn evaluate(inputs: &[(&str, f64)]) -> Estimate {
    let mut p = model::DEFAULT_P;
    for (name, value) in inputs {
        p[model::p_slot(name).expect("compiled hardware input")] = *value;
    }
    model::init_params(&mut p).expect("hardware initialization");
    assert!(p.iter().all(|v| v.is_finite()));
    let mut y = [0.0; model::Y_LEN];
    model::refresh_algebraics(0., &mut y, &p).expect("hardware equations");
    assert!(y.iter().all(|v| v.is_finite()));
    Estimate(y)
}

fn check_equations() {
    let probe = |blocks, threads, limit, fp32, fp64, bytes, size| {
        evaluate(&[
            ("blocks", blocks),
            ("threads", threads),
            ("residentLimit", limit),
            ("iterations", 1.),
            ("fp32", fp32),
            ("fp64", fp64),
            ("dramBytes", bytes),
            ("wavePassNs", 10.),
            ("streamingPassNs", 30.),
            ("footprintBytes", size),
            ("dispatchNs", 5.),
        ])
    };
    let test = |b, t, l, s| probe(b, t, l, 0., 0., 0., s);
    let cache = 6. * 1024. * 1024.;
    assert_eq!(test(1., 32., 48., 0.).read("resident"), 16.);
    assert_eq!(test(1., 97., 16., 0.).read("resident"), 12.);
    assert_eq!(test(164., 33., 2., cache).read("estimatedNs"), 15.);
    assert_eq!(test(165., 33., 2., cache).read("estimatedNs"), 25.);
    assert_eq!(test(1., 32., 1., 1.5 * cache).read("estimatedNs"), 25.);
    assert_eq!(test(1., 32., 1., 3. * cache).read("estimatedNs"), 35.);
    let compute = probe(1., 32., 1., 35580., 556., 0., 0.);
    assert_eq!(compute.read("estimatedNs"), 5. + 32. * 82. * 2.);
    let memory = probe(82., 32., 1., 1., 1., 936., 0.);
    assert_eq!(memory.read("estimatedNs"), 5. + 32. * 82.);
    println!(
        "Compiled RTX 3090 equations passed residency, waves, cache, compute and memory checks"
    );
}

enum Measurements {
    Gradient(Profile),
    Replays(Vec<Replay>),
}

struct Replay {
    build: String,
    warm_ns: f64,
    median_ns: f64,
}

fn parse(profile: impl BufRead) -> Result<Measurements> {
    let mut rows = Profile::new();
    let mut replays = Vec::new();
    for line in profile.lines() {
        let line = line?;
        if let Some(record) = line.strip_prefix("Replay profile ") {
            let fields: Vec<_> = record.split_whitespace().collect();
            let [build, estimate, times @ ..] = fields.as_slice() else {
                return Err(format!("invalid replay row {record}").into());
            };
            let estimate: u64 = estimate.parse()?;
            let mut samples = times
                .iter()
                .map(|s| s.parse::<u64>())
                .collect::<std::result::Result<Vec<_>, _>>()?;
            if estimate == 0 || samples.len() != 5 || samples.contains(&0) {
                return Err(
                    format!("expected estimate and five positive durations: {record}").into(),
                );
            }
            samples.sort_unstable();
            replays.push(Replay {
                build: build.to_string(),
                warm_ns: estimate as f64,
                median_ns: samples[2] as f64,
            });
            continue;
        }
        let Some(record) = line.strip_prefix("Gradient profile ") else {
            continue;
        };
        let fields: Vec<_> = record.split_whitespace().collect();
        let [worlds, width, ns] = fields.as_slice() else {
            return Err(format!("invalid timing row {record}").into());
        };
        let key = (worlds.parse()?, width.parse()?);
        let ns: u64 = ns.parse()?;
        if ns == 0 || rows.insert(key, ns as f64).is_some() {
            return Err(format!("zero or duplicate measurement {record}").into());
        }
    }
    if !replays.is_empty() {
        if !rows.is_empty() || replays.len() < 2 {
            return Err("provide at least two replay rows in a separate profile".into());
        }
        return Ok(Measurements::Replays(replays));
    }
    for n in FIT.into_iter().chain(TEST) {
        for w in WIDTHS {
            if !rows.contains_key(&(n, w)) {
                return Err(format!("missing {n} worlds, {w} threads").into());
            }
        }
    }
    Ok(Measurements::Gradient(rows))
}

#[derive(Default, Clone, Copy)]
struct Calibration {
    dispatch: f64,
    cached: f64,
    streaming: f64,
}

impl Calibration {
    fn fit(profile: &Profile, width: u32) -> Result<Self> {
        let [small, large, overflow] = FIT;
        let [a, b, c] = FIT.map(|n| profile[&(n, width)]);
        let slope = (b - a) / f64::from(large - small);
        let dispatch = (a - slope * f64::from(small)).max(0.);
        let cached = (b - dispatch) / f64::from(large);
        let measured = (c - dispatch) / f64::from(overflow);
        // The overflow point can fall inside the transition. Recover the
        // saturated slope using the compiled model's own mixing fraction.
        let fraction = Self::default()
            .predict(overflow, width)
            .read("streamingFraction");
        let streaming = cached + (measured - cached) / fraction;
        if !(cached > 0. && streaming > 0. && streaming.is_finite()) {
            return Err(format!("invalid calibration for width {width}").into());
        }
        Ok(Self {
            dispatch,
            cached,
            streaming,
        })
    }

    fn predict(self, worlds: u32, width: u32) -> Estimate {
        // One lane per coefficient, six FP64 products and six additions per
        // world. Count compulsory reads once across the 30 x 32 coefficients.
        let blocks = PARAMETERS.div_ceil(width);
        evaluate(&[
            ("blocks", blocks.into()),
            ("threads", width.into()),
            ("residentLimit", 1.),
            ("iterations", worlds.into()),
            ("fp32", 0.),
            ("fp64", 12.),
            ("dramBytes", BYTES_PER_WORLD / f64::from(blocks * width)),
            ("footprintBytes", BYTES_PER_WORLD * f64::from(worlds)),
            ("wavePassNs", self.cached),
            ("streamingPassNs", self.streaming),
            ("dispatchNs", self.dispatch),
        ])
    }
}

#[derive(Default)]
struct Errors {
    sum: f64,
    worst: f64,
    count: usize,
}

impl Errors {
    fn add(&mut self, predicted: f64, actual: f64) {
        let error = (predicted / actual - 1.).abs();
        self.sum += error;
        self.worst = self.worst.max(error);
        self.count += 1;
    }

    fn mean(&self) -> f64 {
        self.sum / self.count as f64
    }
}

fn median(mut data: Vec<f64>) -> f64 {
    data.sort_by(f64::total_cmp);
    (data[(data.len() - 1) / 2] + data[data.len() / 2]) / 2.
}

// Never include held-out sizes, even after their profile has been scored.
fn fit_history(history: &[Profile]) -> Result<[Calibration; 3]> {
    let mut centers = Profile::new();
    for n in FIT {
        for width in WIDTHS {
            let key = (n, width);
            centers.insert(key, median(history.iter().map(|p| p[&key]).collect()));
        }
    }
    let [a, b, c] = WIDTHS.map(|w| Calibration::fit(&centers, w));
    Ok([a?, b?, c?])
}

#[derive(Default)]
struct Score {
    times: Errors,
    widths: Errors,
    log_speedups: [f64; WIDTHS.len()],
    choices: [usize; WIDTHS.len()],
}

impl Score {
    fn record_width(&mut self, times: [f64; WIDTHS.len()], chosen: usize, fastest: usize) {
        self.widths.add(times[chosen], times[fastest]);
        self.choices[chosen] += 1;
        // Give each held-out batch the same weight regardless of its duration.
        for (sum, baseline) in self.log_speedups.iter_mut().zip(times) {
            *sum += (baseline / times[chosen]).ln();
        }
    }

    fn report(&self, label: &str) {
        println!(
            "{label}, {} timings, mean error {:.2}%, worst {:.2}%, width penalty mean {:.2}%, worst {:.2}%",
            self.times.count,
            self.times.mean() * 100.,
            self.times.worst * 100.,
            self.widths.mean() * 100.,
            self.widths.worst * 100.
        );
        for (i, width) in WIDTHS.into_iter().enumerate() {
            let ratio = (self.log_speedups[i] / self.widths.count as f64).exp();
            println!(
                "{label}, selected vs fixed {width} threads, geometric mean {ratio:.4}x over {} choices, selected {width} {} times",
                self.widths.count, self.choices[i]
            );
        }
    }
}

fn compare(fit: &[Calibration; 3], test: &Profile, score: &mut Score, verbose: bool) -> bool {
    let mut errors = Errors::default();
    let mut peak = Errors::default();
    let mut linear = Errors::default();
    let mut regret = Errors::default();
    for worlds in TEST {
        let measurements = WIDTHS.map(|w| test[&(worlds, w)]);
        let predictions: [f64; 3] = std::array::from_fn(|i| {
            let width = WIDTHS[i];
            let cost = |c: Calibration| c.predict(worlds, width).read("estimatedNs");
            let predicted = cost(fit[i]);
            let actual = measurements[i];
            errors.add(predicted, actual);
            score.times.add(predicted, actual);
            if !verbose {
                return predicted;
            }
            peak.add(cost(Calibration::default()), actual);
            linear.add(
                cost(Calibration {
                    streaming: fit[i].cached,
                    ..fit[i]
                }),
                actual,
            );
            println!(
                "{worlds:4} worlds {width:3} threads predicted {:8.2} us measured {:8.2} us error {:+6.2}%",
                predicted / 1e3,
                actual / 1e3,
                100. * (predicted / actual - 1.)
            );
            predicted
        });
        let best = |values: [f64; 3]| {
            (0..3)
                .min_by(|&a, &b| values[a].total_cmp(&values[b]))
                .unwrap()
        };
        let chosen = best(predictions);
        let fastest = best(measurements);
        regret.add(measurements[chosen], measurements[fastest]);
        score.record_width(measurements, chosen, fastest);
        if !verbose {
            continue;
        }
        println!(
            "  predicted width {}, observed best {}, time penalty {:.2}%",
            WIDTHS[chosen],
            WIDTHS[fastest],
            100. * (measurements[chosen] / measurements[fastest] - 1.)
        );
    }
    if verbose {
        println!(
            "{} held-out timings. Mean absolute percentage error {:.2}%, worst {:.2}%, peak-only {:.2}%, single-slope {:.2}%. Width penalty mean {:.2}%, worst {:.2}%.",
            errors.count,
            100. * errors.mean(),
            100. * errors.worst,
            100. * peak.mean(),
            100. * linear.mean(),
            100. * regret.mean(),
            100. * regret.worst
        );
    }
    errors.mean() <= 0.15 && errors.worst <= 0.30 && regret.worst <= 0.10
}

fn compare_replays(replays: &[Replay]) {
    let mut ratios = Vec::new();
    let mut original = Errors::default();
    let mut adjusted = Errors::default();
    for replay in replays {
        if !ratios.is_empty() {
            let forecast = replay.warm_ns * median(ratios.clone());
            original.add(replay.warm_ns, replay.median_ns);
            adjusted.add(forecast, replay.median_ns);
            println!(
                "{} warm {:.3} ms, prior correction {:.3} ms, measured {:.3} ms",
                replay.build,
                replay.warm_ns / 1e6,
                forecast / 1e6,
                replay.median_ns / 1e6
            );
        }
        ratios.push(replay.median_ns / replay.warm_ns);
    }
    println!(
        "{} later replays, warm mean error {:.2}%, worst {:.2}%, corrected mean error {:.2}%, worst {:.2}%",
        original.count,
        original.mean() * 100.,
        original.worst * 100.,
        adjusted.mean() * 100.,
        adjusted.worst * 100.
    );
}

fn main() -> Result<()> {
    check_equations();
    grid::check();
    let mut history = Vec::new();
    let mut fixed = Score::default();
    let mut rolling = Score::default();
    let mut passed = true;
    for path in env::args_os().skip(1) {
        println!("Testing {}", Path::new(&path).display());
        let profile = match parse(BufReader::new(File::open(path)?))? {
            Measurements::Gradient(profile) => profile,
            Measurements::Replays(rows) => {
                compare_replays(&rows);
                continue;
            }
        };
        if history.is_empty() {
            let fit = fit_history(std::slice::from_ref(&profile))?;
            println!("Fitted once on {FIT:?} worlds");
            passed &= compare(&fit, &profile, &mut Score::default(), true);
        } else {
            passed &= compare(&fit_history(&history[..1])?, &profile, &mut fixed, true);
            passed &= compare(&fit_history(&history)?, &profile, &mut rolling, false);
        }
        history.push(profile);
    }
    if history.len() > 1 {
        fixed.report("First fit on later profiles");
        rolling.report("Rolling fit on later profiles");
    }
    if !passed {
        return Err(
            "validation failed (mean error >15%, worst >30%, or width penalty >10%)".into(),
        );
    }
    Ok(())
}
