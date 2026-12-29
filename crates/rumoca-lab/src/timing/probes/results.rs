//! Exact products and reduction error compared with an independent f64 sum.
use super::{Observation, cases, reference};
#[cfg(all(target_arch = "wasm32", feature = "scene"))]
use wasm_bindgen::prelude::*;

fn left(row: u32, k: u32) -> i32 {
    ((row * 7 + k * 3 + row * k) % 5) as i32 - 2
}

fn right(k: u32, col: u32) -> i32 {
    ((k * 5 + col * 3 + k * col) % 7) as i32 - 3
}

/// Small signed integer factors have exact encodings in binary16 and binary32.
/// Even the largest absolute partial sum is at most 6 * 256 = 1536.
#[cfg_attr(all(target_arch="wasm32",feature="scene"),wasm_bindgen(js_name=matrixInput))]
pub fn input(index: usize) -> Option<Vec<u8>> {
    let row = &cases().get(index)?.row;
    let side = row.side;
    if side == 0 {
        return None;
    }
    let mut data = Vec::with_capacity(row.bytes - (side * side * 4) as usize);
    for factor in [left, right] {
        for i in 0..side * side {
            let x = factor(i / side, i % side);
            if row.precision == 16 {
                let magnitude = [0_u16, 0x3c00, 0x4000, 0x4200][x.unsigned_abs() as usize];
                let sign = if x < 0 { 0x8000 } else { 0 };
                data.extend((magnitude | sign).to_le_bytes());
            } else {
                data.extend((x as f32).to_le_bytes());
            }
        }
    }
    Some(data)
}

fn product(n: u32, values: impl Iterator<Item = f32>) -> Option<f64> {
    // The factors repeat every five rows and seven columns, so every exact
    // reference result is available in a single small block.
    let mut expected = [[0.; 7]; 5];
    for (i, row) in expected.iter_mut().enumerate() {
        for (j, value) in row.iter_mut().enumerate() {
            *value = (0..n)
                .map(|k| left(i as u32, k) * right(k, j as u32))
                .sum::<i32>() as f32;
        }
    }
    let side = n as usize;
    values
        .enumerate()
        .all(|(i, x)| x == expected[(i / side) % 5][(i % side) % 7])
        .then_some(0.)
}

fn reduction(row: &Observation, values: impl Iterator<Item = f32>) -> Option<f64> {
    let width = row.threads as usize;
    let mut table = [0.; 4];
    for i in 0..256 {
        let x = i as f64 / 256.;
        table[i / width] += x / (1. + x);
    }
    let mut error = 0f64;
    for (i, y) in values.enumerate() {
        if !y.is_finite() {
            return None;
        }
        let target = table[(i * width % 256) / width];
        error = error.max((f64::from(y) / target - 1.).abs());
    }
    let depth = if row.kind == "atomic" {
        row.threads
    } else {
        row.threads.ilog2()
    };
    (error <= f64::from(depth + 2) * f64::from(f32::EPSILON)).then_some(error)
}

fn arithmetic(kind: &str, settings: [u32; 8], values: impl Iterator<Item = f32>) -> Option<f64> {
    let a = f32::from_bits(settings[4]);
    let b = f32::from_bits(settings[5]);
    let mut reference = [0.; 256];
    for (i, y) in reference.iter_mut().enumerate() {
        let x = i as f32 / 256.;
        *y = match kind {
            "stream" => x,
            "min" => x.min(0.5),
            "max" => x.max(0.5),
            "abs" => x.abs(),
            "compare" => u8::from(x < 0.5) as f32,
            "select" => {
                if x < 0.5 {
                    a
                } else {
                    b
                }
            }
            "not" => u8::from(x == 0.) as f32,
            "guarded_integer_equal" => {
                if x < 0.5 {
                    u8::from((x * 5.) as i32 == 1) as f32
                } else {
                    b
                }
            }
            "add" => x + b,
            "multiply" => x * a,
            "divide" => x / a,
            "sqrt" => x.sqrt(),
            "sin" => x.sin(),
            "exp" => x.exp(),
            "fma" => x.mul_add(a, b),
            _ => return None,
        };
    }
    let mut error = 0f64;
    for (i, x) in values.enumerate() {
        if !x.is_finite() {
            return None;
        }
        error = error.max(f64::from((x - reference[i & 255]).abs()));
    }
    let limit = if kind == "sin" {
        1. / 2048.
    } else {
        8. * f64::from(f32::EPSILON)
    };
    (error <= limit).then_some(error)
}

pub fn validate(index: usize, values: impl ExactSizeIterator<Item = f32>) -> Option<f64> {
    let job = cases().get(index)?;
    if values.len() != job.outputs as usize {
        return None;
    }
    let row = &job.row;
    match row.kind.as_str() {
        "matmul" => product(row.side, values),
        "atomic" | "reduce" => reduction(row, values),
        "compute" => {
            let table = reference(row.iterations)?;
            let count = values.len();
            values
                .enumerate()
                .all(|(i, y)| y.to_le_bytes() == table[(i * row.stride as usize % count) & 255])
                .then_some(0.)
        }
        kind => arithmetic(kind, job.settings, values),
    }
}

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
#[wasm_bindgen(js_name = deviceError)]
pub fn device_error(index: usize, values: &[f32]) -> Option<f64> {
    validate(index, values.iter().copied())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn strided_indices_and_all_buffer_lengths_are_bounded() {
        let capacity = *super::super::TRANSFERS.last().unwrap();
        for (index, c) in cases().iter().enumerate() {
            assert!(c.row.bytes <= capacity as usize);
            assert!(c.outputs * 4 <= capacity);
            assert!(c.width <= 256 && c.x <= 65535 && c.y <= 65535);
            if c.entry.is_empty() {
                continue;
            }
            if c.row.kind == "matmul" {
                assert_eq!(c.x * c.width, c.row.side);
                assert_eq!(c.y * c.width, c.row.side);
                assert_eq!(
                    input(index).unwrap().len() + 4 * c.outputs as usize,
                    c.row.bytes
                );
            }
            assert!(validate(index, std::iter::empty()).is_none());
            assert!(validate(index, std::iter::repeat_n(f32::NAN, c.outputs as usize)).is_none());
        }
    }

    #[test]
    fn every_precision_and_tiling_agrees_on_the_product() {
        let side = 8u32;
        let mut expected: Vec<f32> = (0..side * side)
            .map(|i| {
                (0..side)
                    .map(|k| left(i / side, k) as f32 * right(k, i % side) as f32)
                    .sum()
            })
            .collect();
        for (index, c) in cases()
            .iter()
            .enumerate()
            .filter(|(_, c)| c.row.side == side)
        {
            assert_eq!(validate(index, expected.iter().copied()), Some(0.));
            expected[3] += 1.;
            assert_eq!(validate(index, expected.iter().copied()), None);
            expected[3] -= 1.;
            let terms = side * side * 2;
            assert_eq!(
                input(index).unwrap().len(),
                (terms * c.row.precision / 8) as usize
            );
        }
    }

    #[test]
    fn sum_checker_rejects_dropped_terms_and_retains_roundoff() {
        for kind in ["reduce", "atomic"] {
            let index = cases()
                .iter()
                .position(|c| c.row.kind == kind && c.row.threads == 64 && c.row.groups == 1)
                .unwrap();
            let term = |i: u32| i as f32 / (256. + i as f32);
            let sum = (0..64).map(term).sum::<f32>();
            let relative = validate(index, [sum].into_iter()).unwrap();
            assert!(relative > 0. && relative < 1e-5);
            assert!(validate(index, [sum - term(63)].into_iter()).is_none());
        }
    }
}
