//! Geometry-only log-linear baseline and a small residual. The Modelica
//! function defines the forward model, loss and all weight derivatives.
use crate::{
    kernel,
    observations::{Observation, quantile},
};
use anyhow::{Context, Result, ensure};
use nalgebra::{SMatrix, SVector};
use serde::Serialize;

pub use crate::inference::Model;
use crate::inference::{Features, WEIGHTS, check_kernel};

impl Model {
    fn sample(&self, x: Features, target: [f64; 2]) -> Result<[f64; 147]> {
        let mut p = self.parameters(x, true);
        p[168..].copy_from_slice(&target);
        let mut out = [0.; kernel::Y_LEN];
        kernel::refresh_algebraics(0., &mut out, &p).map_err(|e| anyhow::anyhow!("{e:?}"))?;
        ensure!(out.iter().all(|v| v.is_finite()), "Non-finite roof result");
        Ok(out)
    }

    fn regress(&mut self, rows: &[(Features, [f64; 2])]) -> Result<()> {
        let mut normal = SMatrix::<f64, 4, 4>::zeros();
        let mut rhs = SMatrix::<f64, 4, 2>::zeros();
        for &(raw, [hi, lo]) in rows {
            let x = SVector::<f64, 4>::from_row_slice(&self.normalize(raw)[..4]);
            let slope = ((hi - lo) / 0.35 - 1.).clamp(-0.95, 0.95).atanh();
            normal += x * x.transpose();
            rhs += x * SMatrix::<f64, 1, 2>::new(hi, slope);
        }
        let solution = normal
            .lu()
            .solve(&rhs)
            .context("Singular footprint regression")?;
        self.baseline.copy_from_slice(solution.as_slice());
        Ok(())
    }

    fn gradient(&self, rows: &[(Features, [f64; 2])]) -> Result<[f64; WEIGHTS]> {
        let mut gradient = [0.; WEIGHTS];
        for &(x, target) in rows {
            let out = self.sample(x, target)?;
            for (sum, dy) in gradient.iter_mut().zip(&out[3..]) {
                *sum += dy;
            }
        }
        Ok(gradient)
    }

    /// Fixed full-batch Adam steps without holdout-dependent stopping.
    fn optimize(&mut self, rows: &[(Features, [f64; 2])]) -> Result<()> {
        let mut first = [0.; WEIGHTS];
        let mut second = [0.; WEIGHTS];
        for epoch in 1..=100 {
            let gradient = self.gradient(rows)?;
            let step = 0.02 * (1. - 0.999_f64.powi(epoch)).sqrt() / (1. - 0.9_f64.powi(epoch));
            for (i, w) in self.weights.iter_mut().enumerate() {
                let g = gradient[i] / rows.len() as f64 + 0.001 * *w;
                first[i] = 0.9 * first[i] + 0.1 * g;
                second[i] = 0.999 * second[i] + 0.001 * g * g;
                *w -= step * first[i] / (second[i].sqrt() + 1e-8);
            }
        }
        Ok(())
    }
}

pub fn train(data: &[Option<Observation>]) -> Result<Model> {
    check_kernel()?;
    let rows: Vec<_> = data
        .iter()
        .flatten()
        .filter_map(|row| Some((row.input, row.reference?.map(f64::ln))))
        .collect();
    ensure!(rows.len() >= WEIGHTS, "Not enough usable roofs");
    let n = rows.len() as f64;
    let mut mean = [0.; 16];
    let mut scale = [1.; 16];
    for i in 1..16 {
        mean[i] = rows.iter().map(|(x, _)| x[i]).sum::<f64>() / n;
        let std = (rows
            .iter()
            .map(|(x, _)| (x[i] - mean[i]).powi(2))
            .sum::<f64>()
            / n)
            .sqrt();
        if std > 1e-8 {
            scale[i] = std;
        }
    }
    let mut seed = 1729_u64;
    let weights = (0..WEIGHTS)
        .map(|_| {
            seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
            ((seed >> 32) as f64 / u32::MAX as f64 - 0.5) * 0.32
        })
        .collect();
    let mut model = Model {
        mean,
        scale,
        weights,
        baseline: [0.; 8],
    };
    model.regress(&rows)?;
    model.optimize(&rows)?;
    Ok(model)
}

#[derive(Serialize)]
pub struct Stats {
    mae_m: f64,
    median_m: f64,
    p95_m: f64,
}

fn stats(mut errors: Vec<f64>) -> Stats {
    errors.sort_unstable_by(f64::total_cmp);
    Stats {
        mae_m: errors.iter().sum::<f64>() / errors.len() as f64,
        median_m: quantile(&errors, 0.5),
        p95_m: quantile(&errors, 0.95),
    }
}

pub fn scores(model: &Model, data: &[Option<Observation>], correct: bool) -> Result<[Stats; 2]> {
    let mut upper = Vec::new();
    let mut lower = Vec::new();
    for obs in data.iter().flatten() {
        let Some([high, low]) = obs.reference else {
            continue;
        };
        let [a, b] = model.heights(obs.input, correct)?;
        upper.push((a - high).abs());
        lower.push((b - low).abs());
    }
    ensure!(!upper.is_empty(), "No reference samples");
    Ok([stats(upper), stats(lower)])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn all_weight_derivatives_match_central_differences() -> Result<()> {
        let mut model = Model {
            mean: [0.; 16],
            scale: [1.; 16],
            baseline: [0.25; 8],
            weights: (0..WEIGHTS).map(|i| (i as f64 - 70.) / 600.).collect(),
        };
        let x = std::array::from_fn(|i| 1. - i as f64 / 10.);
        let run = |m: &Model| m.sample(x, [1.2, 0.8]);
        let y = run(&model)?;
        assert_eq!(model.heights(x, true)?, y[..2]);
        assert!(y[0] >= y[1] && y[1] > 0.);
        for i in 0..WEIGHTS {
            let v = model.weights[i];
            model.weights[i] = v + 1e-6;
            let plus = run(&model)?[2];
            model.weights[i] = v - 1e-6;
            let minus = run(&model)?[2];
            model.weights[i] = v;
            assert!(
                ((plus - minus) / 2e-6 - y[i + 3]).abs() < 1e-7,
                "weight {i}"
            );
        }
        Ok(())
    }
}
