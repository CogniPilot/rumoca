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
