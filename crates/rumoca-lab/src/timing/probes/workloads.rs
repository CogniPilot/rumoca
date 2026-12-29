//! Portable dispatches and paired host/ready statistics for each device.
use super::{Observation, SHAPES, TRANSFERS};
use serde::Serialize;
use std::sync::OnceLock;
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::*;

#[derive(Debug, Clone, Serialize)]
pub struct Dispatch {
    pub row: Observation,
    pub entry: &'static str,
    pub width: u32,
    pub x: u32,
    pub y: u32,
    pub outputs: u32,
    pub settings: [u32; 8],
}

fn transfer(kind: &str, bytes: u32) -> Dispatch {
    Dispatch {
        row: Observation {
            kind: kind.into(),
            bytes: bytes as usize,
            ..Default::default()
        },
        entry: "",
        width: 0,
        x: 0,
        y: 0,
        outputs: 0,
        settings: [0; 8],
    }
}

fn map([groups, points, lanes, threads, stride, iterations]: [u32; 6]) -> Dispatch {
    Dispatch {
        row: Observation {
            kind: "compute".into(),
            bytes: (groups * points * 4) as usize,
            groups,
            points,
            lanes,
            threads,
            stride,
            iterations,
            precision: 32,
            ..Default::default()
        },
        entry: "identify",
        width: threads,
        x: groups.div_ceil(threads / lanes),
        y: 1,
        outputs: groups * points,
        settings: [
            groups,
            points,
            lanes,
            stride,
            0.5f32.to_bits(),
            0.25f32.to_bits(),
            (iterations as f32).to_bits(),
            0,
        ],
    }
}

fn arithmetic(rows: &mut Vec<Dispatch>) {
    for (kind, entry) in [
        ("stream", "point_stream"),
        ("min", "point_min"),
        ("max", "point_max"),
        ("abs", "point_abs"),
        ("compare", "point_compare"),
        ("select", "point_select"),
        ("not", "point_not"),
        ("guarded_integer_equal", "point_guarded_integer_equal"),
        ("add", "point_add"),
        ("multiply", "point_multiply"),
        ("divide", "point_divide"),
        ("sqrt", "point_sqrt"),
        ("sin", "point_sin"),
        ("exp", "point_exp"),
        ("fma", "point_fma"),
    ] {
        for n in [1_u32, 4, 16, 64, 256, 4096, 65536] {
            let mut job = map([n.div_ceil(64), n.min(64), 64, 64, 1, 1]);
            job.row.kind = kind.into();
            if kind == "stream" {
                job.row.precision = 0;
            }
            job.entry = entry;
            job.settings[4] = 0.9999f32.to_bits();
            job.settings[5] = 0.0002f32.to_bits();
            rows.push(job);
        }
    }
}

fn sum(elements: u32, threads: u32, atomic: bool) -> Dispatch {
    let groups = elements / threads;
    let mut job = map([groups, threads, threads, threads, 1, 1]);
    job.row.kind = if atomic { "atomic" } else { "reduce" }.into();
    job.entry = if atomic { "sum_atomic" } else { "sum_fixed" };
    job.outputs = groups;
    job
}

fn matrix(side: u32, width: u32, precision: u32, tiled: bool) -> Dispatch {
    let mut job = map([side, side, width, width * width, 1, side]);
    job.row.kind = "matmul".into();
    job.row.tile = if tiled { width } else { 0 };
    job.row.precision = precision;
    // The shader widens the output only, for a common f32 validator.
    job.row.bytes = (side * side * (2 * (precision / 8) + 4)) as usize;
    job.entry = if tiled {
        "matmul_tiled"
    } else {
        "matmul_direct"
    };
    job.width = width;
    job.x = side / width;
    job.y = side / width;
    job.row.side = side;
    job
}

pub fn cases() -> &'static [Dispatch] {
    static CASES: OnceLock<Vec<Dispatch>> = OnceLock::new();
    CASES.get_or_init(|| {
        let mut rows: Vec<_> = TRANSFERS
            .iter()
            .flat_map(|&bytes| [transfer("upload", bytes), transfer("readback", bytes)])
            .collect();
        rows.extend(SHAPES.iter().copied().map(map));
        arithmetic(&mut rows);
        for n in [64, 256, 1024, 4096, 65536, 262144] {
            for threads in [64, 256] {
                if threads > n {
                    continue;
                }
                rows.extend([sum(n, threads, false), sum(n, threads, true)]);
            }
        }
        for side in [8, 16, 32, 64, 128, 256] {
            for precision in [32, 16] {
                for width in [8, 16] {
                    if width > side {
                        continue;
                    }
                    rows.extend([
                        matrix(side, width, precision, false),
                        matrix(side, width, precision, true),
                    ]);
                }
            }
        }
        rows
    })
}

impl Dispatch {
    pub fn measured(&self, times: &[[f64; 2]], error: f64) -> Option<Observation> {
        if times.is_empty()
            || !error.is_finite()
            || error < 0.
            || times.iter().any(|&[host, ready]| {
                !host.is_finite() || !ready.is_finite() || host < 0. || ready <= 0. || host > ready
            })
        {
            return None;
        }
        let mut host: Vec<_> = times.iter().map(|t| t[0]).collect();
        let mut ready: Vec<_> = times.iter().map(|t| t[1]).collect();
        host.sort_unstable_by(f64::total_cmp);
        ready.sort_unstable_by(f64::total_cmp);
        let mut row = self.row.clone();
        row.host_ms = host[times.len() / 2];
        row.ready_ms = ready[times.len() / 2];
        row.p95_ms = ready[(times.len() * 95).div_ceil(100) - 1];
        row.error = error;
        let items = if row.groups > 0 {
            row.groups * row.points * row.side.max(1)
        } else {
            row.bytes as u32
        };
        row.ns = row.ready_ms * 1e6 / f64::from(items);
        Some(row)
    }
}

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
#[wasm_bindgen(js_name = deviceCases)]
pub fn device_cases() -> Result<JsValue, JsValue> {
    serde_wasm_bindgen::to_value(cases()).map_err(Into::into)
}

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
#[wasm_bindgen(js_name = deviceObservation)]
pub fn observation(index: usize, times: &[f64], error: f64) -> Result<JsValue, JsValue> {
    let (values, extra) = times.as_chunks::<2>();
    if !extra.is_empty() {
        return Err("Invalid paired GPU times".into());
    }
    let row = cases()
        .get(index)
        .and_then(|job| job.measured(values, error));
    serde_wasm_bindgen::to_value(&row).map_err(Into::into)
}
