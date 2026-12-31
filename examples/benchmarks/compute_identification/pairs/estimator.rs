// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{Device, Entry, Trial, columns},
    exploration_radius,
    regression::Update,
    stage_attribution, stage_contrast, stage_design, stage_registers,
    storage::Storage,
    tiles::Tiles,
    traffic::Traffic,
};

use rumoca_phase_schedule::worksharing::register_budget;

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
    origin: [f64; 32],
    reference: [u32; 4],
    resource: [Update; 3],
    registers: [f64; 2],
    storage: Storage,
    pub(super) tiles: Tiles,
    pub(super) traffic: Traffic,
    elapsed: Update,
    share: f64,
}

impl Model {
    pub fn fit(trials: &[Trial], stage: usize) -> Result<Self> {
        let first = &trials[0];
        // Ridge prior in the normalized basis, shared across stages and devices.
        const PENALTY: f64 = 0.2;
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
            origin: [0.; 32],
            storage: Storage::fit(stage, trials)?,
            traffic: Traffic::new(
                if stage == 0 { first.side } else { None },
                first.device.hw.warp_size,
                first.device.sector_bytes,
            )?,
            tiles: Tiles::new(
                if stage == 1 { first.side } else { None },
                first.device.hw.warp_size,
                first.plan[7],
            )?,
            registers: [0.; 2],
            resource: [
                Update::new(PENALTY)?,
                Update::new(PENALTY)?,
                Update::new(PENALTY)?,
            ],
            elapsed: Update::new(PENALTY)?,
            share,
        };
        model.origin = model.design(columns(first.plan, stage))?;
        for trial in trials {
            trial.check(first)?;
            let used = trial.used[stage];
            let plan = columns(trial.plan, stage);
            let design = model.design(plan)?;
            let cap = model.register_limit(plan);
            model.registers = model.register_response(plan, cap, used[0])?.0;
            let (resources, duration) = model.contrast(&design, used)?;
            for (i, fit) in model.resource.iter_mut().enumerate() {
                fit.observe(
                    &resources,
                    1. + used[i] as f64,
                    1. + model.reference[i] as f64,
                )?;
            }
            let ratio = model.attribution(trial, first, stage)?;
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
            &self.tiles.counts(plan[3])?,
            values[9],
            self.traffic.savings(plan[10])?,
        )
        .map_err(|e| format!("allocation features {e:?}"))?;
        Ok(design)
    }

    fn register_limit(&self, plan: Entry) -> Option<u32> {
        let hw = self.device.hw;
        register_budget(hw, hw.warp_size, plan[2])
    }

    fn register_response(
        &self,
        plan: Entry,
        limit: Option<u32>,
        measured: u32,
    ) -> Result<([f64; 2], f64)> {
        stage_registers::apply(
            plan[0].into(),
            plan[1].into(),
            limit.unwrap_or(0).into(),
            measured.into(),
            &self.registers,
        )
        .map_err(|e| format!("register response {e:?}").into())
    }

    fn attribution(&self, trial: &Trial, base: &Trial, stage: usize) -> Result<f64> {
        // Attribute in stage order starting at the stage being fitted.
        let order = [stage, 1 - stage];
        let changes = order.map(|i| f64::from(columns(trial.plan, i) != columns(base.plan, i)));
        let ratios = order.map(|i| trial.ratio(base, Some(i)).0);
        let (targets,) =
            stage_attribution::apply(trial.ratio(base, None).0, &ratios, &changes, self.share)
                .map_err(|e| format!("graph attribution {e:?}"))?;
        Ok(targets[0])
    }

    fn contrast(&self, design: &[f64; 32], used: [u32; 4]) -> Result<([f64; 32], [f64; 32])> {
        stage_contrast::apply(
            design,
            &self.origin,
            &self.hardware(),
            &used.map(f64::from),
            &self.reference.map(f64::from),
        )
        .map_err(|e| format!("relative stage features {e:?}").into())
    }

    fn radius(&self, duration: &[f64; 32]) -> Result<f64> {
        let (radius,) = exploration_radius::apply(duration, &self.elapsed.covariance)
            .map_err(|e| format!("exploration radius {e:?}"))?;
        Ok(radius)
    }

    fn estimate(&self, plan: Entry) -> Result<Estimate> {
        let design = self.design(plan)?;
        if design == self.origin {
            return Ok(Estimate {
                allocation: self.reference,
                duration: [0.; 32],
                fraction: self.share,
            });
        }
        let (resources, _) = self.contrast(&design, self.reference)?;
        let mut allocation = [0; 4];
        let limit = self.register_limit(plan);
        let (_, registers) = self.register_response(plan, limit, 0)?;
        let predicted_registers = (registers > 0.).then(|| registers.round() as u32);
        let direct = [predicted_registers, self.storage(plan), None];
        for (i, fit) in self.resource.iter().enumerate() {
            if let Some(value) = direct[i] {
                allocation[i] = value;
                continue;
            }
            let predicted = fit
                .estimate
                .predict(&resources, 1. + self.reference[i] as f64)?;
            allocation[i] = (predicted - 1.).round() as u32;
        }
        // The kernel declaration sets a register budget even if shared
        // memory subsequently limits how many blocks actually fit.
        let budget = limit.unwrap_or(self.device.hw.registers_per_thread);
        allocation[0] = allocation[0].clamp(1, budget);
        allocation[3] = self
            .device
            .resident(self.worlds, allocation[0], allocation[1]);
        let (_, duration) = self.contrast(&design, allocation)?;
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
        let (_, duration) = self.contrast(&self.design(plan)?, used)?;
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

#[cfg(test)]
mod tests {
    use super::*;

    const HW: [f64; 6] = [32., 16., 255., 102400., 82., 4096.];

    fn design(plan: Entry) -> [f64; 32] {
        let plan = plan.map(f64::from);
        stage_design::apply(
            plan.first_chunk().unwrap(),
            &HW,
            plan[8],
            &[0.; 2],
            plan[9],
            0.,
        )
        .unwrap()
        .0
    }

    #[test]
    fn moving_a_fold_changes_the_features_even_at_equal_residency() {
        let mut plan = [8, 2, 12, 3, 64, 2, 2, 12, 1, 0, 1];
        let base = design(plan);
        plan[9] = 1;
        let fused = design(plan);
        let used = [168., 8032., 56., 11.];
        for (x, y, sign) in [(&fused, &base, 1.), (&base, &fused, -1.)] {
            let (r, t) = stage_contrast::apply(x, y, &HW, &used, &used).unwrap();
            assert_eq!((r[0], t[12]), (sign, sign));
            assert_eq!((t[23], t[24]), (0., 0.));
        }
    }

    #[test]
    fn design_tracks_emitted_visits_for_the_same_row_cap() {
        let plan = [8, 2, 12, 3, 64, 2, 2, 12, 0, 0, 1];
        let request = plan.map(f64::from);
        let base = design(plan);
        assert_eq!(base[3], 0.75);
        let (actual,) =
            stage_design::apply(request.first_chunk().unwrap(), &HW, 0., &[2., 5.], 0., 0.)
                .unwrap();
        assert_eq!(actual[3], 0.4);
        assert_eq!(actual[9], 1.);
    }

    #[test]
    fn exposed_register_fraction_transfers_between_budgets_only_after_observation() {
        let charge = |unroll, limit, measured, history| {
            stage_registers::apply(4., unroll, limit, measured, &history).unwrap()
        };
        let empty = [0.; 2];
        let (one, cold) = charge(4., 128., 96., empty);
        assert_eq!(cold, 0.);
        assert_eq!(one, [0.75, 1.]);
        assert_eq!(charge(4., 0., 200., one), (one, 0.));
        assert_eq!(charge(2., 144., 114., one), (one, 0.));
        assert_eq!(charge(4., 192., 0., one), (one, 144.));
        let (two, prior) = charge(4., 192., 192., one);
        assert_eq!(prior, 144.);
        assert_eq!(charge(4., 160., 0., two), (two, 140.));
    }

    #[test]
    fn same_request_and_allocation_have_unit_ratios_even_after_a_fit() {
        let initial = design([8, 2, 12, 3, 64, 2, 2, 12, 0, 0, 1]);
        let used = [168., 8032., 56., 11.];
        let (r, t) = stage_contrast::apply(&initial, &initial, &HW, &used, &used).unwrap();
        assert_eq!((r, t), ([0.; 32], [0.; 32]));
        let mut fit = Update::new(0.2).unwrap();
        fit.observe(&[1.; 32], 0.5, 1.).unwrap();
        assert_eq!(fit.estimate.predict(&t, 1.).unwrap(), 1.);
    }

    #[test]
    fn residency_changes_grid_waves_only_when_the_grid_crosses_a_boundary() {
        let x = design([8, 2, 12, 3, 64, 2, 2, 12, 0, 0, 1]);
        let reference = [168., 8032., 56., 11.];
        let reduced = [178., 8032., 56., 8.];
        for (grid, waves) in [(1., 1.), (4096., 7. / 5.)] {
            let mut hw = HW;
            hw[5] = grid;
            let (r, t) = stage_contrast::apply(&x, &x, &hw, &reduced, &reference).unwrap();
            assert_eq!(r, [0.; 32]);
            assert!((t[23].exp() - waves).abs() < 1e-12);
            assert_eq!(t[24], t[23].abs());
        }
    }

    #[test]
    fn intact_time_is_preserved_with_coupled_or_isolated_changes() {
        let target = |g, flags| {
            let (r,) = stage_attribution::apply(g, &[1.2, 0.8], &flags, 0.4).unwrap();
            assert!(r[0] > 0. && r[1] > 0.);
            assert!((0.4 * r[0] + 0.6 * r[1] - g).abs() < 1e-12);
            r
        };
        assert_eq!(target(0.9, [0., 1.])[0], 1.);
        assert_eq!(target(0.9, [1., 0.])[1], 1.);
        assert_eq!(target(1., [0., 0.]), [1.; 2]);
        for r in [
            target(1.15, [1., 1.]),
            target(0.3, [1., 0.]),
            target(0.2, [0., 1.]),
        ] {
            assert!((r[0] / r[1] - 1.5).abs() < 1e-12);
        }
    }
}
