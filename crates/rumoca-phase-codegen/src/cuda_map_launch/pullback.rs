// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Pricing for a local reverse recurrence. The target must supply the
//! implementation and establish ownership before using these costs.

use super::CudaPairLaunch;
use crate::CodegenError;
use rumoca_phase_schedule::sequence::profile::Profile;
use serde::{Deserialize, Serialize};

/// A target may hold the reverse state inside one cooperative group.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct CudaPullback {
    /// Largest joined interval. Zero emits only the two separate stages.
    pub max_span: u32,
    /// Keep the separate stages for calibration before timing data is available.
    pub include_split: bool,
    /// Optional residency ceiling for joined invocations, independent
    /// of the forward stages. Zero uses the compiled kernel's occupancy.
    pub max_blocks_per_sm: u32,
    /// Keep contact work in a device function within the gradient launch.
    pub separate_contacts: bool,
    /// Distribute independent local tangent columns over the cooperative group.
    pub parallel_directions: bool,
    /// Place live per-lane branch metadata and direction values in shared memory.
    pub stage_branch: bool,
    /// Hold each body's covector in its lane until its children are consumed.
    pub local_body_loads: bool,
    /// Process each root's adjacent active translation columns in one iteration.
    pub coalesce_translations: bool,
    /// One device and workload per deployment. Match the batch exactly.
    pub timings: Vec<CudaPullbackTiming>,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct CudaPullbackTiming {
    pub worlds: u32,
    /// Zero prices the original two launches for one tick.
    /// Positive spans price one fused invocation covering that many ticks.
    pub span: u32,
    pub duration_ns: u32,
}

impl CudaPullback {
    pub(super) fn validate(&self, pair: Option<CudaPairLaunch>) -> Result<(), CodegenError> {
        if self.max_blocks_per_sm > 32 || (self.max_blocks_per_sm != 0 && self.max_span == 0) {
            return Err(CodegenError::template(
                "CUDA pullback residency requires a joined span and at most 32 blocks per SM",
            ));
        }
        if self.local_body_loads && !self.parallel_directions {
            return Err(CodegenError::template(
                "CUDA lane-local body loads require parallel contact directions",
            ));
        }
        if self.max_span == 0
            && !self.include_split
            && self.timings.is_empty()
            && !self.separate_contacts
            && !self.parallel_directions
            && !self.stage_branch
            && !self.coalesce_translations
        {
            return Ok(());
        }
        if !pair.is_some_and(|p| p.workers_per_world == [32, 32]) {
            return Err(CodegenError::template(
                "CUDA pullbacks require a cooperative pair",
            ));
        }
        if self.max_span > 1024 || self.timings.len() > 1024 {
            return Err(CodegenError::template(
                "CUDA pullbacks support at most 1024 ticks and 1024 timing rows",
            ));
        }
        let rows = self
            .timings
            .iter()
            .map(|t| (t.worlds as usize, t.span as usize, u64::from(t.duration_ns)));
        Profile::new(self.max_span as usize, rows)
            .map(|_| ())
            .map_err(|e| {
                CodegenError::template(format!(
                    "CUDA pullback timings require valid measurements, {e}"
                ))
            })
    }
}

#[cfg(test)]
mod tests {
    use super::{CudaPairLaunch, CudaPullback, CudaPullbackTiming};
    use crate::cuda_map_launch::CudaMapLaunch;

    fn launch(timings: &[(u32, u32, u32)]) -> CudaMapLaunch {
        CudaMapLaunch {
            warp_scratch_bytes: 4096,
            pair: Some(CudaPairLaunch {
                workers_per_world: [32, 32],
                ..Default::default()
            }),
            pullback: CudaPullback {
                max_span: 4,
                include_split: false,
                max_blocks_per_sm: 0,
                separate_contacts: true,
                parallel_directions: false,
                stage_branch: false,
                local_body_loads: false,
                coalesce_translations: false,
                timings: timings
                    .iter()
                    .map(|&(worlds, span, duration_ns)| CudaPullbackTiming {
                        worlds,
                        span,
                        duration_ns,
                    })
                    .collect(),
            },
            ..Default::default()
        }
    }

    #[test]
    fn unpriced_split_and_joined_launches_require_warp_ownership() {
        let mut config = launch(&[]);
        config.pullback.include_split = true;
        assert!(config.validate().is_ok());
        config.pair = None;
        assert!(config.validate().is_err());
        let mut config = CudaMapLaunch::default();
        config.pullback.include_split = true;
        assert!(config.validate().is_err());
    }

    #[test]
    fn reverse_storage_requires_warp_ownership_and_contact_subtotals() {
        let mut config = CudaMapLaunch::default();
        config.pullback.stage_branch = true;
        assert!(config.validate().is_err());

        let mut config = launch(&[]);
        config.pullback.stage_branch = true;
        assert!(config.validate().is_ok());
        config.pullback.local_body_loads = true;
        assert!(config.validate().is_err());
        config.pullback.parallel_directions = true;
        assert!(config.validate().is_ok());
        config.pullback.stage_branch = false;
        assert!(config.validate().is_ok());
        config.pullback.coalesce_translations = true;
        assert!(config.validate().is_ok());
        let mut scalar = CudaMapLaunch::default();
        scalar.pullback.coalesce_translations = true;
        assert!(scalar.validate().is_err());
    }

    #[test]
    fn tangent_columns_require_a_cooperative_launch() {
        let mut config = CudaMapLaunch::default();
        config.pullback.parallel_directions = true;
        assert!(config.validate().is_err());
        config = launch(&[]);
        config.pullback.parallel_directions = true;
        assert!(config.validate().is_ok());
    }

    #[test]
    fn require_warp_ownership_only_for_enabled_pullbacks() {
        assert!(CudaMapLaunch::default().validate().is_ok());
        let mut config = launch(&[]);
        assert!(config.validate().is_ok());
        config.pair = None;
        assert!(config.validate().is_err());
        config.pair = Some(CudaPairLaunch::default());
        assert!(config.validate().is_err());
    }

    #[test]
    fn joined_residency_is_independent_of_forward_limits() {
        let mut config = launch(&[]);
        config.pullback.max_blocks_per_sm = 7;
        assert!(config.validate().is_ok());
        assert_eq!(config.pair.unwrap().max_blocks_per_sm, [0, 0]);
        config.pullback.max_blocks_per_sm = 33;
        assert!(config.validate().is_err());
        config.pullback.max_span = 0;
        config.pullback.max_blocks_per_sm = 4;
        config.pullback.separate_contacts = false;
        assert!(config.validate().is_err());
    }

    #[test]
    fn timings_have_one_split_cost_per_batch_and_only_legal_widths() {
        assert!(
            launch(&[(8, 0, 20), (32, 0, 30), (32, 4, 80)])
                .validate()
                .is_ok()
        );
        for rows in [
            &[(8, 0, 20), (32, 4, 80)][..],
            &[(8, 0, 20), (8, 0, 30)],
            &[(8, 0, 20), (8, 5, 30)],
            &[(0, 0, 20)],
            &[(8, 0, 0)],
        ] {
            assert!(launch(rows).validate().is_err(), "{rows:?}");
        }
        let mut config = launch(&[]);
        config.pullback.max_span = 1025;
        assert!(config.validate().is_err());
        let too_many = (1..=1025).map(|n| (n, 0, 1)).collect::<Vec<_>>();
        assert!(launch(&too_many).validate().is_err());
    }
}
