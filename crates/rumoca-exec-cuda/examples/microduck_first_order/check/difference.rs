// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Independent directional checks of the deployed forward map. Every probe
//! stays in the report, including branch changes where the implicit accepted
//! set derivative need not equal a central difference.

use super::{Input, JOINTS, LOAD, Mode, QV, RAW_BAR, Result, STATE, V, Walker};
use crate::runtime::Output;
use serde_json::{Value, json};

const RADII: [f32; 2] = [1. / 2048., 1. / 4096.];

fn signs(index: usize) -> [f32; JOINTS] {
    std::array::from_fn(|j| {
        if (index * 17 + j * 19) % 23 < 11 {
            1.
        } else {
            -1.
        }
    })
}

fn perturb(mut x: Input, index: usize, h: f32) -> Input {
    for (raw, sign) in x[STATE..STATE + JOINTS].iter_mut().zip(signs(index)) {
        *raw += h * sign;
    }
    x
}

fn projection(x: &Input, plus: &Output, minus: &Output, h: f32) -> f64 {
    x[LOAD..]
        .iter()
        .enumerate()
        .map(|(i, &load)| {
            // Warm accelerations are solver hints without a mathematical seed.
            let k = if i < QV { i } else { i + V };
            f64::from(load) * (f64::from(plus[k]) - f64::from(minus[k]))
        })
        .sum::<f64>()
        / (2. * f64::from(h))
}

#[derive(Default)]
pub(super) struct Probes {
    errors: [Vec<f64>; RADII.len()],
}
impl Probes {
    pub(super) fn sample(&mut self, w: &mut Walker, rows: &[Input], vjp: &[Output]) -> Result<()> {
        for (errors, h) in self.errors.iter_mut().zip(RADII) {
            let inputs = rows
                .iter()
                .enumerate()
                .flat_map(|(i, &x)| {
                    let index = errors.len() + i;
                    [perturb(x, index, h), perturb(x, index, -h)]
                })
                .collect::<Vec<_>>();
            let y = w.run(Mode::Forward, &inputs)?;
            for ((x, bar), pair) in rows.iter().zip(vjp).zip(y.as_chunks::<2>().0) {
                let direct = projection(x, &pair[0], &pair[1], h);
                let analytic = bar[RAW_BAR..RAW_BAR + JOINTS]
                    .iter()
                    .zip(signs(errors.len()))
                    .map(|(g, s)| f64::from(g * s))
                    .sum::<f64>();
                errors.push((direct - analytic).abs());
            }
        }
        Ok(())
    }

    pub(super) fn report(self, worlds: usize) -> Result<Vec<Value>> {
        self.errors
            .into_iter()
            .zip(RADII)
            .map(|(mut errors, h)| {
                let worst = errors
                    .iter()
                    .enumerate()
                    .max_by(|a, b| a.1.total_cmp(b.1))
                    .ok_or("empty difference set")?
                    .0;
                errors.sort_by(f64::total_cmp);
                let n = errors.len();
                let median = (errors[(n - 1) / 2] + errors[n / 2]) * 0.5;
                Ok(json!({"directions":n,"radius":h,"median_abs":median,
                "p90_abs":errors[(9*n).div_ceil(10)-1],"max_abs":errors[n-1],
                "worst_decision":worst/worlds,"worst_world":worst%worlds}))
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::{OBS, SCORE, SEED};

    #[test]
    fn projection_excludes_warm_start_and_preserves_every_other_seed() {
        let mut x: Input = std::array::from_fn(|_| 0.);
        x[LOAD..].fill(1.);
        let mut y: Output = std::array::from_fn(|_| 0.);
        y[..=SCORE].fill(1.);
        y[QV..QV + V].fill(f32::NAN);
        let zero: Output = std::array::from_fn(|_| 0.);
        assert_eq!(projection(&x, &y, &zero, 0.5), (SEED + OBS + 1) as f64);
    }
}
