// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{Device, Entry, Trial, columns},
    initialize_fit,
    regression::Update,
    stage_features,
};

#[derive(Clone, Copy)]
pub struct Prediction {
    pub fraction: f64,
    pub leverage: f64,
    pub allocation: [u32; 4],
}

struct Basis {
    design: [f64; 32],
    duration: [f64; 32],
    leverage: f64,
}

/// The first fit learns the compiler's allocation. The second fits the
/// log-duration correction against measured allocations. For an unbuilt
/// plan *only predicted* allocation is available. Keep those paths separate.
pub struct Model {
    device: Device,
    worlds: u32,
    projection: Box<[f64; 403]>,
    reference: [u32; 4],
    resource: [Update; 3],
    elapsed: Update,
    share: f64,
}

impl Model {
    pub fn fit(trials: &[Trial], stage: usize) -> Result<Self> {
        let first = &trials[0];
        let (projection, _) = initialize_fit::apply(1.).map_err(|e| format!("projection {e:?}"))?;
        // Give each workload the same weight regardless of grid size.
        let share = first
            .cases
            .values()
            .map(|c| c.stages[stage] / (c.stages[0] + c.stages[1]))
            .sum::<f64>()
            / first.cases.len() as f64;
        let mut model = Self {
            device: first.device,
            worlds: first.worlds(),
            reference: first.used[stage],
            projection: projection
                .into_boxed_slice()
                .try_into()
                .map_err(|_| "wrong projection size")?,
            resource: [Update::new(1.)?, Update::new(1.)?, Update::new(1.)?],
            elapsed: Update::new(1.)?,
            share,
        };
        for trial in trials {
            let used = trial.used[stage];
            let basis = model.features(columns(trial.plan, stage), used)?;
            for (i, fit) in model.resource.iter_mut().enumerate() {
                fit.observe(
                    &basis.design,
                    1. + used[i] as f64,
                    1. + model.reference[i] as f64,
                )?;
            }
            let ratio = trial.ratio(first, Some(stage)).0;
            model.elapsed.observe(&basis.duration, ratio, 1.)?;
        }
        Ok(model)
    }

    fn features(&self, plan: Entry, used: [u32; 4]) -> Result<Basis> {
        let hw = self.device.hw;
        let device = [
            hw.warp_size,
            hw.blocks_per_sm,
            hw.registers_per_thread,
            hw.shared_bytes_per_sm,
            hw.multiprocessors,
            self.worlds,
        ];
        let (design, duration, leverage) = stage_features::apply(
            &plan.map(f64::from),
            &device.map(f64::from),
            &used.map(f64::from),
            &self.projection,
            &self.elapsed.covariance,
        )
        .map_err(|e| format!("stage features {e:?}"))?;
        Ok(Basis {
            design,
            duration,
            leverage,
        })
    }

    pub fn predict(&self, plan: Entry) -> Result<Prediction> {
        let design = self.features(plan, self.reference)?.design;
        let mut allocation = [0; 4];
        for (i, fit) in self.resource.iter().enumerate() {
            let predicted = fit
                .estimate
                .predict(&design, 1. + self.reference[i] as f64)?;
            allocation[i] = (predicted - 1.).round() as u32;
        }
        allocation[0] = allocation[0].max(1);
        allocation[3] = self
            .device
            .resident(self.worlds, allocation[0], allocation[1]);
        let observed = self.features(plan, allocation)?;
        let fraction = self
            .elapsed
            .estimate
            .predict(&observed.duration, self.share)?;
        Ok(Prediction {
            fraction,
            leverage: observed.leverage,
            allocation,
        })
    }
}
