use anyhow::{Context, Result, bail, ensure};
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path};

use super::corpus_pin::split_csv_record;

#[derive(Deserialize)]
struct ReferenceCases {
    sionna_rt: String,
    cases: Vec<Case>,
}

#[derive(Deserialize)]
struct Case {
    scene: String,
    kind: String,
    analytic: Option<Observation>,
    reference: Option<Observation>,
}

#[derive(Deserialize)]
struct Observation {
    delay_s: f64,
    doppler_hz: f64,
    power_gain: f64,
    cir_at_zero: [f64; 2],
}

type Row = BTreeMap<String, String>;

pub(super) fn run(root: &Path, trace: &Path) -> Result<()> {
    let reference =
        root.join("examples/benchmarks/rf-propagation/rf-reference-v2.2.1/reference.json");
    let reference: ReferenceCases = serde_json::from_str(&fs::read_to_string(&reference)?)?;
    ensure!(
        reference.sionna_rt == "2.2.1" && reference.cases.len() == 24,
        "unexpected reference inventory"
    );
    let csv = fs::read_to_string(trace).with_context(|| format!("read {}", trace.display()))?;
    let mut records = csv.lines().filter(|line| !line.trim().is_empty());
    let headers = split_csv_record(records.next().context("missing CSV header")?);
    let rows = records
        .map(|record| {
            let values = split_csv_record(record);
            ensure!(
                values.len() == headers.len(),
                "CSV row width differs from header"
            );
            let row: Row = headers.iter().cloned().zip(values).collect();
            Ok((number(&row, "time")?, row))
        })
        .collect::<Result<Vec<_>>>()?;
    let mut errors = [0.0_f64; 4];
    let mut count = 0;
    for (time, sample, wall_y, scene) in [
        (0.02, 0.0, 20.0, "empty"),
        (0.07, 0.0, 0.0, "empty"),
        (0.12, 0.1, 0.0, "wall"),
        (0.17, 0.1, 20.0, "wall"),
        (0.22, 0.2, 20.0, "empty"),
    ] {
        let (actual_time, row) = rows
            .iter()
            .min_by(|a, b| (a.0 - time).abs().total_cmp(&(b.0 - time).abs()))
            .context("missing trace samples")?;
        ensure!(
            (actual_time - time).abs() < 1e-9
                && (number(row, "radio.sampleTime")? - sample).abs() < 1e-9,
            "sample timestamp mismatch at {time}"
        );
        ensure!(
            number(row, "render.pose[6,2]")? == wall_y,
            "wall pose mismatch at {time}"
        );
        let cases: Vec<_> = reference
            .cases
            .iter()
            .filter(|case| case.scene == scene)
            .collect();
        ensure!(cases.len() == 12, "expected 12 cases for {scene}");
        for (index, case) in cases.into_iter().enumerate() {
            let path = index + 1;
            check_path(row, path, case, &mut errors)
                .with_context(|| format!("path {path} at {time} s"))?;
            count += 1;
        }
    }
    ensure!(
        errors[0..3].iter().all(|value| *value < 2e-5) && errors[3] < 0.004,
        "Sionna RT reference tolerance exceeded: {errors:?}"
    );
    println!(
        "{}",
        serde_json::json!({
            "observations": count,
            "upstream_relative_error": {
                "delay": errors[0], "doppler": errors[1], "power": errors[2], "complex_gain": errors[3]
            }
        })
    );
    Ok(())
}

fn check_path(row: &Row, path: usize, case: &Case, errors: &mut [f64; 4]) -> Result<()> {
    let valid = match row.get(&format!("radio.valid[{path}]")).map(String::as_str) {
        Some("true" | "1") => true,
        Some("false" | "0") => false,
        value => bail!("invalid path flag {value:?}"),
    };
    let delay = number(row, &format!("radio.delay[{path}]"))?;
    let doppler = number(row, &format!("radio.doppler[{path}]"))?;
    let gain = vector::<2>(row, "gain", path)?;
    let departure = vector::<3>(row, "departure", path)?;
    let arrival = vector::<3>(row, "arrival", path)?;
    match (&case.analytic, &case.reference) {
        (Some(analytic), Some(upstream)) => {
            let arrival_x = if case.kind == "monostatic_point_reflector" {
                1.0
            } else {
                -1.0
            };
            ensure!(
                valid && departure == [1.0, 0.0, 0.0] && arrival == [arrival_x, 0.0, 0.0],
                "visibility or path directions differ"
            );
            let power = gain[0] * gain[0] + gain[1] * gain[1];
            for (index, (actual, expected, measured)) in [
                (delay, analytic.delay_s, upstream.delay_s),
                (doppler, analytic.doppler_hz, upstream.doppler_hz),
                (power, analytic.power_gain, upstream.power_gain),
            ]
            .into_iter()
            .enumerate()
            {
                ensure!(
                    (actual - expected).abs() <= 2e-12 * expected.abs(),
                    "analytic mismatch at metric {index}"
                );
                errors[index] = errors[index].max((actual - measured).abs() / actual.abs());
            }
            let amplitude = power.sqrt();
            ensure!(
                distance(gain, analytic.cir_at_zero) <= 2e-11 * amplitude,
                "analytic complex gain mismatch"
            );
            errors[3] = errors[3].max(distance(gain, upstream.cir_at_zero) / amplitude);
        }
        (None, None) => {
            ensure!(
                !valid
                    && delay == 0.0
                    && doppler == 0.0
                    && gain == [0.0; 2]
                    && departure == [0.0; 3]
                    && arrival == [0.0; 3],
                "blocked path retained values"
            );
        }
        _ => bail!("reference visibility disagrees with analytic result"),
    }
    for (index, offset) in [-30000.0, 0.0, 30000.0].into_iter().enumerate() {
        let tone = index + 1;
        let actual = [
            number(row, &format!("response[{path},{tone},1]"))?,
            number(row, &format!("response[{path},{tone},2]"))?,
        ];
        let (sine, cosine) =
            (std::f64::consts::TAU * (doppler * 0.00025 - offset * delay)).sin_cos();
        let expected = [
            gain[0] * cosine - gain[1] * sine,
            gain[0] * sine + gain[1] * cosine,
        ];
        ensure!(
            distance(actual, expected) <= 2e-12 * gain[0].hypot(gain[1]),
            "subcarrier {tone} differs"
        );
    }
    Ok(())
}

fn number(row: &Row, field: &str) -> Result<f64> {
    let value: f64 = row
        .get(field)
        .with_context(|| format!("missing {field}"))?
        .parse()?;
    ensure!(value.is_finite(), "non-finite {field}");
    Ok(value)
}

fn vector<const N: usize>(row: &Row, name: &str, path: usize) -> Result<[f64; N]> {
    let mut result = [0.0; N];
    for (index, value) in result.iter_mut().enumerate() {
        *value = number(row, &format!("radio.{name}[{path},{}]", index + 1))?;
    }
    Ok(result)
}

fn distance(a: [f64; 2], b: [f64; 2]) -> f64 {
    (a[0] - b[0]).hypot(a[1] - b[1])
}
