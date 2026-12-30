// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Result, fit_step, initialize_fit, predict_step};

#[derive(Default, Clone)]
pub struct Fit {
    pub weights: [f64; 32],
}

pub(crate) struct Update {
    pub(crate) estimate: Fit,
    pub(crate) covariance: Box<[f64; 1024]>,
}

impl Update {
    pub(crate) fn new(penalty: f64) -> Result<Self> {
        let (_, matrix) = initialize_fit::apply(penalty).map_err(|e| format!("prior {e:?}"))?;
        let covariance = matrix
            .into_boxed_slice()
            .try_into()
            .map_err(|_| "wrong prior shape")?;
        Ok(Self {
            estimate: Fit::default(),
            covariance,
        })
    }

    pub(crate) fn observe(&mut self, x: &[f64; 32], ns: f64, base: f64) -> Result<()> {
        let (weights, covariance, accepted) =
            fit_step::apply(x, ns, base, &self.estimate.weights, &self.covariance)
                .map_err(|e| format!("fit step {e:?}"))?;
        if !accepted || !weights.iter().chain(&covariance).all(|x| x.is_finite()) {
            return Err("invalid recursive least squares update".into());
        }
        self.estimate.weights = weights;
        self.covariance.copy_from_slice(&covariance);
        Ok(())
    }
}

impl Fit {
    pub(crate) fn predict(&self, x: &[f64; 32], base: f64) -> Result<f64> {
        let (ns,) =
            predict_step::apply(x, &self.weights, base).map_err(|e| format!("predict {e:?}"))?;
        if ns > 0. && ns.is_finite() {
            Ok(ns)
        } else {
            Err("invalid time estimate".into())
        }
    }
}

/// The primal duration and derivatives of the caller's scalar objective.
/// The seed has units of objective per unit of the predictor's result.
#[derive(Clone, Debug)]
pub struct DurationPullback {
    pub value: f64,
    pub features: [f64; 32],
    pub weights: [f64; 32],
    pub base: f64,
}

impl Fit {
    /// Pull back one duration through the exact Modelica `predict` owner.
    pub fn duration_vjp(&self, x: &[f64; 32], base: f64, seed: f64) -> Result<DurationPullback> {
        if !(base > 0. && base.is_finite() && seed.is_finite())
            || !x.iter().chain(&self.weights).all(|v| v.is_finite())
        {
            return Err("invalid duration or cotangent".into());
        }
        let (value, features, weights, base) =
            predict_step::reverse::apply(x, &self.weights, base, seed)
                .map_err(|e| format!("duration pullback {e:?}"))?;
        if !(value > 0. && value.is_finite() && base.is_finite())
            || !features.iter().chain(&weights).all(|v| v.is_finite())
        {
            return Err("non-finite duration or cotangent".into());
        }
        Ok(DurationPullback {
            value,
            features,
            weights,
            base,
        })
    }
}

#[cfg(test)]
#[test]
fn prediction_vjp_matches_every_centered_difference() {
    let fit = Fit {
        weights: std::array::from_fn(|i| (i as f64).sin() * 0.05),
    };
    let x = std::array::from_fn(|i| (0.31 * i as f64).cos());
    let base = 1300.;
    let seed = -0.75;
    let pb = fit.duration_vjp(&x, base, seed).unwrap();
    assert_eq!(pb.value.to_bits(), fit.predict(&x, base).unwrap().to_bits());
    let check = |adjoint: f64, f: &dyn Fn(f64) -> f64| {
        let h = 1e-5;
        let fd = seed * (f(h) - f(-h)) / (2. * h);
        assert!((fd - adjoint).abs() <= 1e-7 * adjoint.abs().max(1.));
    };
    for i in 0..32 {
        check(pb.features[i], &|h| {
            let mut y = x;
            y[i] += h;
            fit.predict(&y, base).unwrap()
        });
        check(pb.weights[i], &|h| {
            let mut shifted = fit.clone();
            shifted.weights[i] += h;
            shifted.predict(&x, base).unwrap()
        });
    }
    check(pb.base, &|h| fit.predict(&x, base + h).unwrap());
    let zero = fit.duration_vjp(&x, base, 0.).unwrap();
    assert_eq!(
        (zero.base, zero.features, zero.weights),
        (0., [0.; 32], [0.; 32])
    );
    assert!(fit.duration_vjp(&x, base, f64::NAN).is_err());
    assert!(fit.duration_vjp(&x, -base, seed).is_err());
    assert!(fit.duration_vjp(&x, base, f64::MAX).is_err());
}
