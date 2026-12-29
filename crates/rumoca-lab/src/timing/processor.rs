//! Portable elementwise, reduction, dense matrix and memory measurements. The browser runs these on a worker.
//! A working set is an experiment size, never an assertion about cache capacity.
mod operations;
use super::identification::HardwareFit;
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, hint::black_box};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[derive(Debug, Default, Clone, PartialEq, Serialize, Deserialize)]
pub struct Sample {
    pub kind: String,
    pub bytes: usize,
    pub depth: usize,
    /// Work items per complete sweep. Older stored rows only have the per-item cost.
    #[serde(default)]
    pub accesses: usize,
    /// Median nanoseconds per read, mapped or reduced element, or matrix MAC.
    pub ns: f64,
    #[serde(default)]
    pub p95_ns: f64,
    /// Number of independent timing windows. Zero denotes a legacy profile.
    #[serde(default)]
    pub windows: usize,
    /// IEEE floating-point width in bits. Integral memory reads use zero.
    #[serde(default)]
    pub precision: u32,
    /// Square matrix dimension and block size (0 = unblocked).
    #[serde(default)]
    pub side: usize,
    #[serde(default)]
    pub tile: usize,
}

#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(js_namespace = performance, js_name=now)]
    fn now_ms() -> f64;
}

fn duration(batch: &mut impl FnMut(), n: usize) -> f64 {
    #[cfg(target_arch = "wasm32")]
    let start = now_ms();
    #[cfg(not(target_arch = "wasm32"))]
    let start = std::time::Instant::now();
    for _ in 0..n {
        batch();
    }
    #[cfg(target_arch = "wasm32")]
    return (now_ms() - start) * 1e6;
    #[cfg(not(target_arch = "wasm32"))]
    return start.elapsed().as_secs_f64() * 1e9;
}

fn sample(
    kind: &str,
    bytes: usize,
    depth: usize,
    accesses: usize,
    mut batch: impl FnMut(),
) -> Sample {
    batch();
    let mut count = 1;
    let threshold = if cfg!(target_arch = "wasm32") {
        400_000.
    } else {
        120_000.
    };
    let mut elapsed = duration(&mut batch, count);
    while elapsed < threshold && count < 131072 {
        count *= 2;
        elapsed = duration(&mut batch, count);
    }
    // Keep long dependent-memory and large matrix sweeps bounded. Report the
    // actual number of windows alongside each nearest-rank tail statistic.
    let windows = if elapsed > 2e6 { 5 } else { 21 };
    let mut times = [0.; 21];
    let samples = &mut times[..windows];
    for time in samples.iter_mut() {
        *time = duration(&mut batch, count);
    }
    samples.sort_unstable_by(f64::total_cmp);
    Sample {
        kind: kind.into(),
        bytes,
        depth,
        accesses,
        ns: samples[windows / 2] / (count * accesses) as f64,
        p95_ns: samples[(95 * windows).div_ceil(100) - 1] / (count * accesses) as f64,
        windows,
        ..Default::default()
    }
}

const STEP: usize = 64 / size_of::<u32>();

/// One deterministic, shuffled cycle touches every 64-byte block once.
fn chain(bytes: usize) -> Vec<u32> {
    let mut words = vec![0u32; bytes / size_of::<u32>()];
    let mut seed = 97u32;
    for n in 1..bytes / 64 {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let prior = STEP * (seed as usize % n);
        words[n * STEP] = words[prior];
        words[prior] = (n * STEP) as u32;
    }
    words
}

fn memory(bytes: usize, results: &mut Vec<Sample>) {
    let words = chain(bytes);
    let blocks = words.len().div_ceil(STEP);
    results.push(sample("stream", bytes, 0, words.len(), || {
        black_box(
            black_box(&words)
                .iter()
                .copied()
                .fold(0u32, u32::wrapping_add),
        );
    }));
    results.push(sample("stride", bytes, 0, blocks, || {
        black_box(
            black_box(&words)
                .iter()
                .step_by(STEP)
                .copied()
                .fold(0u32, u32::wrapping_add),
        );
    }));
    results.push(sample("chase", bytes, 0, blocks, || {
        let mut at = black_box(0);
        for _ in 0..blocks {
            at = words[at] as usize;
        }
        black_box(at);
    }));
}

fn arithmetic(bytes: usize, depth: usize) -> Sample {
    use super::identification::map;
    let input = map::inputs(bytes / 8);
    let mut output = vec![0.; input.len()];
    let mut row = sample("map", bytes, depth, input.len(), || {
        map::cpu_map(black_box(&input), black_box(&mut output), depth).expect("valid map");
        black_box(&output);
    });
    row.precision = 64;
    row
}

/// A single warmed, contiguous binary64 map using the same timer and
/// measurement windows as the processor profile.
pub fn measure_map(points: usize, depth: usize) -> Option<Sample> {
    if !(1..=65536).contains(&points) || !(1..=128).contains(&depth) {
        return None;
    }
    Some(arithmetic(points * size_of::<f64>(), depth))
}

pub fn measure() -> Vec<Sample> {
    let mut rows = Vec::new();
    for exp in 2..=24 {
        memory(1 << exp, &mut rows);
    }
    for exp in [3, 5, 7, 9, 12, 14, 16, 17, 19] {
        for depth in [1, 8, 32, 128] {
            rows.push(arithmetic(1 << exp, depth));
            rows.push(operations::arithmetic32(1 << (exp - 3), depth));
        }
    }
    operations::append(&mut rows);
    rows
}

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
#[wasm_bindgen(js_name=measureProcessor)]
pub fn browser() -> Result<JsValue, JsValue> {
    serde_wasm_bindgen::to_value(&measure()).map_err(Into::into)
}

#[derive(Serialize)]
pub struct Estimate {
    pub bytes: usize,
    pub sweep_ms: f64,
}

#[derive(Serialize)]
pub struct Curve {
    pub kind: String,
    pub precision: u32,
    pub tile: usize,
    pub depth: usize,
    pub method: String,
    pub error_percent: Option<f64>,
    pub estimates: Vec<Estimate>,
}

/// Fit completed sweep time over the observed byte range for each distinct probe.
pub fn curves(samples: &[Sample]) -> Vec<Curve> {
    let mut groups = BTreeMap::new();
    for s in samples {
        if s.bytes > 0 && s.accesses != 0 && s.ns > 0. && s.ns.is_finite() {
            groups
                .entry((&s.kind, s.depth, s.precision, s.tile))
                .or_insert_with(Vec::new)
                .push(s);
        }
    }
    groups
        .into_iter()
        .map(|((kind, depth, precision, tile), mut rows)| {
            rows.sort_by_key(|s| s.bytes);
            let points: Vec<_> = rows
                .iter()
                .flat_map(|s| [s.bytes as f64, s.ns * s.accesses as f64 / 1e6])
                .collect();
            let model = HardwareFit::new(&points);
            rows.dedup_by_key(|s| s.bytes);
            let estimates = rows
                .windows(2)
                .filter_map(|pair| {
                    let bytes = pair[0].bytes.midpoint(pair[1].bytes);
                    let sweep_ms = model.estimate(bytes as f64)?;
                    Some(Estimate { bytes, sweep_ms })
                })
                .collect();
            Curve {
                kind: kind.clone(),
                depth,
                precision,
                tile,
                method: model.method(),
                error_percent: model.error_percent(),
                estimates,
            }
        })
        .collect()
}

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
#[wasm_bindgen(js_name = processorCurves)]
pub fn browser_curves(rows: JsValue) -> Result<JsValue, JsValue> {
    let samples: Vec<Sample> = serde_wasm_bindgen::from_value(rows)?;
    serde_wasm_bindgen::to_value(&curves(&samples)).map_err(Into::into)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn chase_is_a_single_cycle_at_each_size() {
        for exp in 2..=24 {
            let data = chain(1 << exp);
            let mut pos = 0;
            for i in 0..data.len().div_ceil(STEP) {
                assert_eq!(pos == 0, i == 0);
                assert_eq!(pos % STEP, 0);
                pos = data[pos] as usize;
            }
            assert_eq!(pos, 0);
        }
    }

    #[test]
    fn estimated_times_use_whole_sweeps_and_keep_separate_chain_lengths() {
        let sample = |depth: usize, bytes: usize| Sample {
            kind: "map".into(),
            bytes,
            depth,
            accesses: bytes / 8,
            ns: depth as f64 * 2.,
            ..Default::default()
        };
        let rows = [
            sample(8, 8192),
            sample(1, 8192),
            sample(8, 4096),
            sample(1, 4096),
        ];
        let curves = curves(&rows);
        assert_eq!(curves.len(), 2);
        let estimate = &curves[0].estimates[0];
        assert_eq!(estimate.bytes, 6144);
        assert_eq!(estimate.sweep_ms, 1536. / 1e6);
        assert_eq!(curves[1].estimates[0].sweep_ms, estimate.sweep_ms * 8.);
        assert_eq!(curves[1].error_percent, None);
    }
}
