//! Bounded, paired layouts of the Compute.Identification strided map.
use serde::{Deserialize, Serialize};
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::*;

mod results;
mod workloads;
pub use results::{input, validate};
pub use workloads::{Dispatch, cases};

/// Timings are wall milliseconds for one submission. Host and ready are
/// medians. Throughput is normalized per input point, multiply-add or byte.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct Observation {
    pub kind: String,
    pub bytes: usize,
    pub groups: u32,
    pub points: u32,
    pub lanes: u32,
    pub threads: u32,
    pub stride: u32,
    pub iterations: u32,
    pub side: u32,
    pub tile: u32,
    pub precision: u32,
    pub ns: f64,
    pub host_ms: f64,
    pub ready_ms: f64,
    pub p95_ms: f64,
    pub error: f64,
}

/// Groups, points per group, lanes per group, threads per block, read stride,
/// then arithmetic chain length. Odd strides permute the power-of-two inputs.
pub const SHAPES: &[[u32; 6]] = &[
    [1, 1, 1, 64, 1, 1],
    [1, 2, 2, 64, 1, 1],
    [1, 8, 8, 64, 1, 1],
    [1, 32, 32, 64, 1, 1],
    [1, 64, 64, 64, 1, 1],
    [2, 64, 64, 64, 1, 1],
    [16, 64, 64, 64, 1, 1],
    [1, 64, 64, 64, 1, 0],
    [64, 16, 16, 64, 1, 1],
    [1024, 64, 64, 64, 1, 1],
    [1024, 64, 64, 128, 1, 1],
    [1024, 64, 64, 256, 1, 1],
    [1024, 64, 8, 128, 1, 1],
    [1024, 64, 32, 128, 1, 1],
    [1024, 64, 64, 128, 1, 16],
    [1024, 64, 64, 128, 1, 128],
    [1024, 64, 64, 128, 17, 1],
    [1024, 64, 64, 128, 257, 1],
    [64, 64, 64, 64, 1, 1],
    [64, 64, 64, 128, 1, 1],
    [64, 64, 64, 256, 1, 1],
    [16384, 64, 64, 64, 1, 1],
    [16384, 64, 64, 128, 1, 1],
    [16384, 64, 64, 256, 1, 1],
    [16384, 64, 64, 128, 257, 1],
    [64, 64, 64, 64, 1, 128],
    [64, 64, 64, 128, 1, 128],
    [64, 64, 64, 256, 1, 128],
    [1024, 64, 64, 64, 1, 128],
    [1024, 64, 64, 256, 1, 128],
    [4096, 64, 64, 64, 1, 128],
    [4096, 64, 64, 128, 1, 128],
    [4096, 64, 64, 256, 1, 128],
];
pub const TRANSFERS: &[u32] = &[
    4, 8, 32, 128, 256, 512, 4096, 16384, 65536, 131072, 262144, 524288, 4194304,
];

#[cfg_attr(all(target_arch = "wasm32", feature = "scene"), wasm_bindgen)]
pub fn calibration_bytes() -> Vec<u32> {
    TRANSFERS.to_vec()
}

/// Each factor is a power of two. This input family makes binary32 results
/// reproducible across fused and separate multiply-add implementations.
pub fn reference(iterations: u32) -> Option<[[u8; 4]; 256]> {
    let mut table = [[0; 4]; 256];
    for (i, value) in table.iter_mut().enumerate() {
        let y = super::identification::probe(i as f64 / 256., 0.5, 0.25, f64::from(iterations))?;
        *value = (y as f32).to_le_bytes();
    }
    Some(table)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn native_and_browser_validators_reject_missing_or_misplaced_results() {
        let i = cases().iter().position(|job| job.row.stride == 17).unwrap();
        let job = &cases()[i];
        let lookup = reference(job.row.iterations).unwrap();
        let mut data: Vec<_> = (0..job.outputs)
            .map(|k| f32::from_le_bytes(lookup[(k * job.row.stride % 256) as usize]))
            .collect();
        assert_eq!(validate(i, data.iter().copied()), Some(0.));
        assert_eq!(validate(i, data[1..].iter().copied()), None);
        data.swap(5, 10);
        assert_eq!(validate(i, data.iter().copied()), None);
    }

    #[test]
    fn timings_exclude_invalid_pairs_and_normalize_matmul_per_multiply_add() {
        let case = cases().iter().find(|case| case.row.side == 8).unwrap();
        let times: Vec<_> = (1..=21).rev().map(|k| [0., f64::from(k)]).collect();
        let row = case.measured(&times, 0.).unwrap();
        assert_eq!(row.ready_ms, 11.);
        assert_eq!(row.p95_ms, 20.);
        assert_eq!(row.ns, 11e6 / 512.);
        for pair in [
            [0., 0.],
            [1., 0.1],
            [f64::NAN, 1.],
            [1., f64::INFINITY],
            [-1., 1.],
        ] {
            assert!(case.measured(&[pair], 0.).is_none());
        }
    }

    #[test]
    fn each_shape_has_independent_outputs_in_a_portable_dispatch() {
        for &[groups, points, lanes, threads, stride, depth] in SHAPES {
            let n = groups * points;
            assert!(n.is_power_of_two() && stride % 2 == 1);
            assert!(n <= TRANSFERS.last().unwrap() / 4 && n.checked_mul(stride).is_some());
            assert!(lanes > 0 && threads.is_multiple_of(lanes) && threads <= 256);
            assert!(groups.div_ceil(threads / lanes) <= 65535 && depth <= 128);
        }
    }
}
