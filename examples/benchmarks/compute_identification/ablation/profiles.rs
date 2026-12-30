// SPDX-License-Identifier: Apache-2.0
use super::{Result, Rows};
use rumoca_lab::timing::{probes::Observation, processor::Sample};
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::PathBuf,
};

#[derive(Deserialize)]
struct Profile {
    host: serde_json::Value,
    #[serde(default)]
    processor: Vec<Sample>,
    #[serde(default)]
    device: Vec<Observation>,
}

type Series = BTreeMap<(String, String), BTreeMap<usize, Vec<f64>>>;

fn device_layout(row: &Observation) -> ((String, String), usize) {
    let (width, depth) = (row.threads, row.iterations);
    match row.kind.as_str() {
        "upload" | "readback" => ((row.kind.clone(), "copy".into()), row.bytes),
        "compute"
            if row.stride == 1 && row.precision == 32 && depth > 0 && row.lanes == row.points =>
        {
            let label = format!("width_{width}_depth_{depth}_lanes_{}", row.lanes);
            (
                ("gpu".into(), label),
                row.groups as usize * row.points as usize,
            )
        }
        "matmul" => {
            let label = format!("matmul_f{}_tile_{}_width_{width}", row.precision, row.tile);
            (("gpu".into(), label), row.side as usize)
        }
        _ => {
            let label = format!(
                "{}_f{}_width_{width}_depth_{depth}_lanes_{}_stride_{}",
                row.kind, row.precision, row.lanes, row.stride
            );
            (("gpu".into(), label), row.bytes)
        }
    }
}

fn series(profile: Profile) -> Series {
    let mut data = Series::new();
    for s in profile.processor {
        let (layout, count) = if s.kind == "map" && s.precision == 64 {
            (format!("depth_{}", s.depth), s.accesses)
        } else {
            (
                format!(
                    "{}_f{}_depth_{}_tile_{}",
                    s.kind, s.precision, s.depth, s.tile
                ),
                s.bytes,
            )
        };
        let ms = s.ns * s.accesses as f64 / 1e6;
        data.entry(("cpu".into(), layout))
            .or_default()
            .entry(count)
            .or_default()
            .push(ms);
    }
    for s in profile.device {
        let (layout, count) = device_layout(&s);
        data.entry(layout)
            .or_default()
            .entry(count)
            .or_default()
            .push(s.ready_ms);
    }
    data
}

fn split(training: Series, repeats: &[Series]) -> Result<Rows> {
    let mut rows = Rows::new();
    let mut sparse = 0;
    for (key, sizes) in training {
        if sizes.len() < 6 {
            sparse += 1;
            continue;
        }
        let mut phases = [Vec::new(), Vec::new()];
        let n = sizes.len();
        for (i, (size, timings)) in sizes.into_iter().enumerate() {
            // Keep both endpoints and at least five distinct training sizes.
            if i % 3 == 1 && i + 1 < n && i / 3 < n - 5 {
                for repeat in repeats {
                    let test = repeat
                        .get(&key)
                        .and_then(|m| m.get(&size))
                        .ok_or_else(|| format!("missing held-out {:?} size {size}", key))?;
                    for &ms in test {
                        phases[1].extend([size as f64, ms]);
                    }
                }
            } else {
                for ms in timings {
                    phases[0].extend([size as f64, ms]);
                }
            }
        }
        rows.insert(key, phases);
    }
    eprintln!("Skipped {sparse} layouts with fewer than six sizes");
    Ok(rows)
}

pub(super) fn read(paths: &[PathBuf]) -> Result<Rows> {
    let mut files = BTreeSet::new();
    let mut host = None;
    let mut acquired = Vec::new();
    for path in paths {
        if !files.insert(path.canonicalize()?) {
            return Err("repeated path, expected independent captures".into());
        }
        let p: Profile = serde_json::from_slice(&fs::read(path)?)?;
        if p.host.is_null() || host.get_or_insert_with(|| p.host.clone()) != &p.host {
            return Err("hardware profile host missing or changed".into());
        }
        acquired.push(series(p));
    }
    if acquired.len() < 2 {
        return Err("provide two or more independent profiles".into());
    }
    split(acquired.remove(0), &acquired)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn later_captures_contribute_only_disjoint_test_sizes() {
        let key = ("cpu".to_string(), "depth_8".to_string());
        let run = |ms| Series::from([(key.clone(), (1..=6).map(|n| (n, vec![ms])).collect())]);
        let rows = split(run(1.), &[run(2.), run(3.)]).unwrap();
        let [train, test] = &rows[&key];
        assert_eq!(train, &[1., 1., 3., 1., 4., 1., 5., 1., 6., 1.]);
        assert_eq!(test, &[2., 2., 2., 3.]);
    }
}
