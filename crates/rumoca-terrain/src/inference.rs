//! Shared executable roof model for offline and streaming generation.
use crate::kernel;
use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};
// SPEC_0021: Exception - only compiler-generated Rust is included; template complexity is governed at its emitter.
#[allow(
    dead_code,
    unexpected_cfgs,
    non_snake_case,
    clippy::all,
    clippy::too_many_lines,
    clippy::excessive_nesting
)]
mod predict {
    include!(concat!(env!("OUT_DIR"), "/predict.rs"));
}

pub(crate) const WEIGHTS: usize = 144;
pub(crate) type Features = [f64; 16];

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Model {
    pub(crate) mean: Features,
    pub(crate) scale: Features,
    pub(crate) baseline: [f64; 8],
    pub(crate) weights: Vec<f64>,
}

impl Model {
    pub fn decode(bytes: &[u8]) -> Result<Self> {
        check_kernel()?;
        let m: Self = serde_json::from_slice(bytes)?;
        ensure!(
            m.weights.len() == WEIGHTS && m.scale.iter().all(|s| *s > 0.),
            "Invalid roof model dimensions or scale"
        );
        Ok(m)
    }

    pub(crate) fn normalize(&self, x: Features) -> Features {
        std::array::from_fn(|i| ((x[i] - self.mean[i]) / self.scale[i]).clamp(-5., 5.))
    }

    pub(crate) fn parameters(&self, x: Features, correct: bool) -> [f64; kernel::P_LEN] {
        let mut p = [0.; kernel::P_LEN];
        p[..16].copy_from_slice(&self.normalize(x));
        p[16..24].copy_from_slice(&self.baseline);
        if correct {
            p[24..168].copy_from_slice(&self.weights);
        }
        p
    }

    pub fn heights(&self, input: Features, correct: bool) -> Result<[f64; 2]> {
        let p = self.parameters(input, correct);
        let mut heights = [0.; predict::Y_LEN];
        predict::refresh_algebraics(0., &mut heights, &p[..predict::P_LEN])
            .map_err(|e| anyhow::anyhow!("{e:?}"))?;
        ensure!(
            heights.iter().all(|h| h.is_finite() && *h > 0.),
            "Invalid predicted height"
        );
        Ok(heights)
    }
}
pub(crate) fn check_kernel() -> Result<()> {
    for (key, offset) in [
        ("x", 0),
        ("baseline", 16),
        ("encoder", 24),
        ("decoder", 152),
    ] {
        ensure!(
            kernel::p_slot(key) == Some(offset) && predict::p_slot(key) == Some(offset),
            "Unexpected {key} slot"
        );
    }
    ensure!(
        kernel::y_slot("result") == Some(0)
            && predict::y_slot("result") == Some(0)
            && kernel::p_slot("target") == Some(predict::P_LEN),
        "Unexpected output slot"
    );
    Ok(())
}
