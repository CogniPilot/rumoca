// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{Device, Entry, Trial, columns},
    exploration_radius, initialize_fit,
    regression::Update,
    stage_design, stage_duration,
    storage::Storage,
};

#[derive(Clone, Copy)]
pub struct Prediction {
    pub fraction: f64,
    pub leverage: f64,
    pub allocation: [u32; 4],
}

struct Estimate {
    allocation: [u32; 4],
    duration: [f64; 32],
    fraction: f64,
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
    storage: Storage,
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
            storage: Storage::fit(stage, trials)?,
            resource: [Update::new(1.)?, Update::new(1.)?, Update::new(1.)?],
            elapsed: Update::new(1.)?,
            share,
        };
        for trial in trials {
            let used = trial.used[stage];
            let design = model.design(columns(trial.plan, stage))?;
            let duration = model.duration(&design, used)?;
            for (i, fit) in model.resource.iter_mut().enumerate() {
                fit.observe(&design, 1. + used[i] as f64, 1. + model.reference[i] as f64)?;
            }
            let ratio = trial.ratio(first, Some(stage)).0;
            model.elapsed.observe(&duration, ratio, 1.)?;
        }
        Ok(model)
    }

    pub fn storage(&self, plan: Entry) -> Option<u32> {
        self.storage.shared(plan)
    }

    fn hardware(&self) -> [f64; 6] {
        let hw = self.device.hw;
        [
            hw.warp_size,
            hw.blocks_per_sm,
            hw.registers_per_thread,
            hw.shared_bytes_per_sm,
            hw.multiprocessors,
            self.worlds,
        ]
        .map(f64::from)
    }

    fn design(&self, plan: Entry) -> Result<[f64; 32]> {
        let values = plan.map(f64::from);
        let (design,) = stage_design::apply(
            values.first_chunk::<8>().unwrap(),
            &self.hardware(),
            values[8],
        )
        .map_err(|e| format!("allocation features {e:?}"))?;
        Ok(design)
    }

    fn duration(&self, design: &[f64; 32], used: [u32; 4]) -> Result<[f64; 32]> {
        let (duration,) = stage_duration::apply(
            design,
            &self.hardware(),
            &used.map(f64::from),
            &self.projection,
        )
        .map_err(|e| format!("duration features {e:?}"))?;
        Ok(duration)
    }

    fn radius(&self, duration: &[f64; 32]) -> Result<f64> {
        let (radius,) = exploration_radius::apply(duration, &self.elapsed.covariance)
            .map_err(|e| format!("exploration radius {e:?}"))?;
        Ok(radius)
    }

    fn estimate(&self, plan: Entry) -> Result<Estimate> {
        let design = self.design(plan)?;
        let mut allocation = [0; 4];
        let shared = self.storage(plan);
        for (i, fit) in self.resource.iter().enumerate() {
            if i == 1
                && let Some(bytes) = shared
            {
                allocation[1] = bytes;
                continue;
            }
            let predicted = fit
                .estimate
                .predict(&design, 1. + self.reference[i] as f64)?;
            allocation[i] = (predicted - 1.).round() as u32;
        }
        allocation[0] = allocation[0].max(1);
        allocation[3] = self
            .device
            .resident(self.worlds, allocation[0], allocation[1]);
        let duration = self.duration(&design, allocation)?;
        let fraction = self.elapsed.estimate.predict(&duration, self.share)?;
        Ok(Estimate {
            allocation,
            duration,
            fraction,
        })
    }

    /// Diagnostic counterfactual only. Reveal the measured compiler resources
    /// while keeping the fitted time model and scheduling decision frozen.
    pub fn with_allocation(&self, plan: Entry, used: [u32; 4]) -> Result<f64> {
        let duration = self.duration(&self.design(plan)?, used)?;
        self.elapsed.estimate.predict(&duration, self.share)
    }

    pub fn predict(&self, plan: Entry) -> Result<Prediction> {
        let estimate = self.estimate(plan)?;
        Ok(Prediction {
            fraction: estimate.fraction,
            leverage: self.radius(&estimate.duration)?,
            allocation: estimate.allocation,
        })
    }

    /// Skip the covariance product when ranking by elapsed time alone.
    /// The chosen plan still reports its full prediction and uncertainty.
    pub fn cost(&self, plan: Entry, alpha: f64) -> Result<u64> {
        let estimate = self.estimate(plan)?;
        let cost = if alpha == 0. {
            estimate.fraction
        } else {
            estimate.fraction * (-alpha * self.radius(&estimate.duration)?).exp()
        };
        if !cost.is_finite() || cost <= 0. {
            return Err("invalid stage cost".into());
        }
        Ok((cost * 1e9).round().max(1.) as u64)
    }
}
