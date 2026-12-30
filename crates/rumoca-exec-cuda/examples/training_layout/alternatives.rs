// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Explain a forecast with discrete interventions. The alternative at one
//! layer may change several others to fit the same storage budget.

use super::{Key, Result, Worlds, graph::Layer, layout::ResidentAnalysis};
use serde::Serialize;

#[derive(Serialize)]
pub(crate) struct Forecast {
    pub(super) worlds: Worlds,
    pub(super) control: Key,
    pub(super) evaluations: usize,
    pub(super) allowance_bytes: u64,
    pub(super) optimum_ns: u64,
    pub(super) recomputed: Vec<usize>,
    pub(super) alternatives: Vec<Alternative>,
}

#[derive(Serialize)]
pub(super) struct Alternative {
    pub(super) layer: usize,
    pub(super) force_recompute: bool,
    pub(super) feasible: bool,
    pub(super) plan: Option<Plan>,
}

#[derive(Serialize)]
pub(super) struct Plan {
    /// Time saved on this variant or its downstream work to break even.
    pub(super) extra_ns: u64,
    pub(super) resident_bytes: u64,
    pub(super) recomputed: Vec<usize>,
}

pub(super) fn replay(layers: &[Layer], choices: &[usize]) -> Vec<usize> {
    layers
        .iter()
        .zip(&choices[1..])
        .filter_map(|(layer, &choice)| (choice == 1).then_some(layer.index))
        .collect()
}

impl Forecast {
    pub(super) fn explain(
        &mut self,
        analysis: &ResidentAnalysis,
        layers: &[Layer],
        fixed: u64,
    ) -> Result<()> {
        let optimum = &analysis.best.plan.selection;
        for (i, layer) in layers.iter().enumerate() {
            let region = i + 1;
            let other = 1 - optimum.choices[region];
            let plan = if let Some(cost) = analysis.conditional(region, other) {
                let choices = analysis
                    .choices_for(region, other)
                    .ok_or("missing conditional layout witness")?;
                Some(Plan {
                    extra_ns: u64::try_from(cost.duration_ns)?
                        .checked_sub(optimum.duration_ns)
                        .ok_or("invalid conditional optimum")?,
                    resident_bytes: fixed
                        .checked_add(cost.resident_bytes)
                        .ok_or("layout memory overflow")?,
                    recomputed: replay(layers, &choices),
                })
            } else {
                None
            };
            self.alternatives.push(Alternative {
                layer: layer.index,
                force_recompute: other == 1,
                feasible: plan.is_some(),
                plan,
            });
        }
        Ok(())
    }
}
