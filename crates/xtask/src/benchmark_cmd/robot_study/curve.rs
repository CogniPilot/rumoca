// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep checkpoint time and task quality paired within each learner trajectory.

use anyhow::{Context as _, Result, ensure};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, fmt::Write};

#[derive(Clone, Debug, Serialize, Deserialize)]
pub(super) struct Point {
    pub success: f64,
    pub no_fall: f64,
    #[serde(rename = "return")]
    pub tracking_return: f64,
    pub object_err: f64,
    pub ori_max_deg: f64,
    pub wall_s: f64,
}

#[derive(Clone, Debug, Default, Serialize, Deserialize)]
#[serde(transparent)]
pub(super) struct Curve(pub BTreeMap<u32, Point>);

impl Curve {
    pub(super) fn validate(&self, updates: u32) -> Result<f64> {
        let expected = (100..updates).step_by(100).chain([updates]);
        ensure!(
            self.0.keys().copied().eq(expected),
            "incomplete HOI evaluation cadence"
        );
        let mut elapsed = 0.;
        for (&update, p) in &self.0 {
            ensure!(
                p.wall_s.is_finite()
                    && p.wall_s > elapsed
                    && (0.0..=p.no_fall).contains(&p.success)
                    && p.no_fall <= 1.0
                    && p.tracking_return.is_finite()
                    && p.object_err >= 0.0
                    && (1000.0 * p.object_err).is_finite()
                    && (0.0..=180.0).contains(&p.ori_max_deg),
                "invalid evaluation or clock at update {update}"
            );
            elapsed = p.wall_s;
        }
        Ok(elapsed)
    }

    pub(super) fn summary(&self) -> Result<BTreeMap<String, f64>> {
        let (_, last) = self
            .0
            .last_key_value()
            .context("no evaluation checkpoints")?;
        let mut report = BTreeMap::from([
            ("success_fraction".into(), last.success),
            ("upright_fraction".into(), last.no_fall),
            ("tracking_return".into(), last.tracking_return),
            ("translation_mm".into(), last.object_err * 1000.0),
            ("rotation_deg".into(), last.ori_max_deg),
        ]);
        if let Some((&k, p)) = self.0.iter().find(|(_, p)| p.success >= 0.90) {
            report.insert("first_90_update".into(), f64::from(k));
            report.insert("time_to_90_s".into(), p.wall_s);
        }
        Ok(report)
    }

    pub(super) fn append(&self, out: &mut String, prefix: &str) -> Result<()> {
        for (update, p) in &self.0 {
            writeln!(
                out,
                "{prefix}\t{update}\t{}\t{}\t{}\t{}\t{}\t{}",
                p.wall_s,
                p.success,
                p.no_fall,
                p.tracking_return,
                p.object_err * 1000.,
                p.ori_max_deg
            )?;
        }
        Ok(())
    }
}
