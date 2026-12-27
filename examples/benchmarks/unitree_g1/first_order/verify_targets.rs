// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay the first-order policy target with compiled Modelica operators.
//! The external engine reports derivatives of the loss, hence the sign change.

mod operators;

use operators::{SolveError, coordinate, norm_limit, physical_rms, row_norm, step_gain};
use std::{env, fs, path::Path};

const WIDTH: usize = 29;
const DELTA: f64 = 0.03;
const CLIP: f64 = 3.;
type Result<T> = std::result::Result<T, String>;

fn checked<T>(v: std::result::Result<T, SolveError>) -> Result<T> {
    v.map_err(|e| format!("target operator evaluation failed {e:?}"))
}

fn read(dir: &Path, name: &str, n: usize) -> Result<Vec<f32>> {
    let path = dir.join(format!("{name}.f32"));
    let bytes = fs::read(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    if bytes.len() != n * 4 {
        return Err(format!("expected {n} values for {name}"));
    }
    let values: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    if !values.iter().all(|x| x.is_finite()) {
        return Err(format!("nonfinite {name}"));
    }
    Ok(values)
}

fn middle(a: &mut [f64]) -> f64 {
    if a.is_empty() {
        return 0.;
    }
    let n = a.len();
    let (below, high, _) = a.select_nth_unstable_by(n / 2, f64::total_cmp);
    if n % 2 == 1 {
        *high
    } else {
        let low = below.iter().copied().fold(0., f64::max);
        low + (*high - low) * 0.5
    }
}

struct Reduction {
    lengths: Vec<f64>,
    live: usize,
    ceiling: f64,
    gain: f64,
}

impl Reduction {
    fn compute(gradients: &[f32], scale: &[f32; WIDTH]) -> Result<Self> {
        let mut lengths = Vec::with_capacity(gradients.len() / WIDTH);
        for row in gradients.chunks_exact(WIDTH) {
            let x = std::array::from_fn(|j| f64::from(row[j]));
            lengths.push(checked(row_norm(&x))?);
        }
        let mut active: Vec<_> = lengths.iter().copied().filter(|&x| x > 0.).collect();
        let live = active.len();
        let largest = active.iter().copied().fold(0., f64::max);
        let ceiling = checked(norm_limit(largest, middle(&mut active), CLIP))?;
        // Finite binary32 input scales and bounded coordinates fit after
        // squaring in binary64. This permits a single sum with unit peak.
        let mut squares = 0.;
        for (g, &length) in gradients.chunks_exact(WIDTH).zip(&lengths) {
            for j in 0..WIDTH {
                let [displacement, _] = checked(coordinate(
                    -f64::from(g[j]),
                    length,
                    ceiling,
                    f64::from(scale[j]),
                    0.,
                    1.,
                ))?;
                squares += displacement * displacement;
            }
        }
        let rms = checked(physical_rms(1., squares, live as i64, WIDTH as i64))?;
        let gain = checked(step_gain(DELTA, rms))?;
        Ok(Self {
            lengths,
            live,
            ceiling,
            gain,
        })
    }

    fn verify(&self, data: &Sample) -> Result<()> {
        let mut max_error = 0.0_f64;
        let mut squares = 0.;
        for (i, &length) in self.lengths.iter().enumerate() {
            if data.weights[i] != if length > 0. { 1. } else { 0. } {
                return Err(format!("fit mask differs in row {i}"));
            }
            for j in 0..WIDTH {
                let k = i * WIDTH + j;
                let base = f64::from(data.action[k]);
                let scale = f64::from(data.scale[j]);
                let [_, target] = checked(coordinate(
                    -f64::from(data.gradient[k]),
                    length,
                    self.ceiling,
                    scale,
                    base,
                    self.gain,
                ))?;
                let expected = f64::from(data.target[k]);
                let diff = (target - expected).abs();
                if !target.is_finite() || diff > 2e-6 * (1. + expected.abs()) {
                    return Err(format!(
                        "action target {i}/{j} differs: {target} vs {expected}"
                    ));
                }
                max_error = max_error.max(diff);
                squares += ((target - base) * scale).powi(2);
            }
        }
        let rms = (squares / (self.live.max(1) * WIDTH) as f64).sqrt();
        let desired = if self.live > 0 { DELTA } else { 0. };
        if !rms.is_finite() || (rms - desired).abs() > 1e-10 {
            return Err(format!("unexpected physical RMS {rms}"));
        }
        println!(
            "{} target coordinates, {} active rows, RMS {rms:.8}, maximum absolute error {max_error:.3e}",
            data.action.len(),
            self.live
        );
        Ok(())
    }
}

struct Sample {
    gradient: Vec<f32>,
    action: Vec<f32>,
    scale: [f32; WIDTH],
    target: Vec<f32>,
    weights: Vec<f32>,
}

fn main() -> Result<()> {
    let args: Vec<_> = env::args().collect();
    let [_, dir, rows] = args.as_slice() else {
        return Err("usage: verify-targets DIRECTORY ROWS".into());
    };
    let rows = rows.parse::<u32>().map_err(|e| e.to_string())? as usize;
    let dir = Path::new(dir);
    let scale: [f32; WIDTH] = read(dir, "scale", WIDTH)?
        .try_into()
        .map_err(|_| "wrong action dimension")?;
    if rows == 0 || scale.iter().any(|&s| s <= 0.) {
        return Err("expected nonempty samples and positive scales".into());
    }
    let sample = Sample {
        gradient: read(dir, "loss_gradient", rows * WIDTH)?,
        action: read(dir, "action", rows * WIDTH)?,
        scale,
        target: read(dir, "target", rows * WIDTH)?,
        weights: read(dir, "weights", rows)?,
    };
    Reduction::compute(&sample.gradient, &sample.scale)?.verify(&sample)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn both_middle_ranks() {
        assert_eq!(middle(&mut []), 0.);
        assert_eq!(middle(&mut [8., 1., 4.]), 4.);
        assert_eq!(middle(&mut [6., 1., 3., 8.]), 4.5);
    }

    #[test]
    fn clip_only_live_rows_and_ignore_padding() {
        let gradients = [0., 2., 100., 1.].map(|x| [x; WIDTH]).concat();
        let p = Reduction::compute(&gradients, &[2.; WIDTH]).unwrap();
        assert_eq!(p.live, 3);
        assert_eq!(p.ceiling, CLIP * 2. * (WIDTH as f64).sqrt());
        assert_eq!(p.lengths[0], 0.);
        let inactive = Reduction::compute(&[0.; WIDTH], &[1.; WIDTH]).unwrap();
        assert_eq!(inactive.gain, 0.);
        assert_eq!(inactive.ceiling, 0.);
    }
}
