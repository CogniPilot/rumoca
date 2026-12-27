// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind measured allocations to the tiled-buffer model. Fold the finite
//! storage domain once per fit rather than per launch and pivot choice.

use super::{
    Result,
    data::{Entry, Trial, columns},
    stage_storage,
};

const EXTENTS: usize = 33;

pub(super) struct Storage {
    stage: usize,
    bytes: [f64; 2 * EXTENTS],
}

fn index(stage: usize, entry: Entry) -> Option<usize> {
    // A zero drain interval reserves the entire queue. With a positive
    // Jacobian cache, resident products release the leading mass triangle.
    let (extent, separate) = if stage == 0 {
        (entry[3], entry[3] == 0)
    } else {
        (entry[7], entry[7] > 0 && entry[6] == 2)
    };
    let slot = extent as usize;
    (slot < EXTENTS).then_some(usize::from(separate) * EXTENTS + slot)
}

impl Storage {
    pub(super) fn fit(stage: usize, trials: &[Trial]) -> Result<Self> {
        let missing = [-1.; 2 * EXTENTS];
        let mut samples = missing;
        for trial in trials {
            let entry = columns(trial.plan, stage);
            let i = index(stage, entry).ok_or("invalid tile count")?;
            let bytes = f64::from(trial.used[stage][1]);
            if samples[i] >= 0. && samples[i] != bytes {
                // Another choice changes storage at a fixed extent. Leave
                // this case to the estimator with the full feature vector.
                return Ok(Self {
                    stage,
                    bytes: missing,
                });
            }
            samples[i] = bytes;
        }
        let (bytes,) =
            stage_storage::apply(&samples).map_err(|e| format!("tiled storage features {e:?}"))?;
        let bytes = bytes
            .try_into()
            .map_err(|_| "invalid tile estimate length")?;
        Ok(Self { stage, bytes })
    }

    pub(super) fn shared(&self, entry: Entry) -> Option<u32> {
        let bytes = self.bytes[index(self.stage, entry)?];
        (bytes >= 0. && bytes <= u32::MAX as f64 && bytes.fract() == 0.).then_some(bytes as u32)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn learn_one_stride_across_different_intercepts() {
        let mut samples = [-1.; 2 * EXTENTS];
        samples[0] = 5000.;
        samples[12] = 7304.;
        samples[EXTENTS + 4] = 3136.;
        let (predicted,) = stage_storage::apply(&samples).unwrap();
        assert_eq!(predicted[16], 8072.);
        assert_eq!(predicted[EXTENTS + 16], 5440.);
        // A saturated or padded observation must disable extrapolation.
        samples[8] = 6500.;
        assert_eq!(stage_storage::apply(&samples).unwrap().0, samples);
    }

    #[test]
    fn unknown_slopes_and_unseen_layouts_stay_unknown() {
        let mut samples = [-1.; 2 * EXTENTS];
        samples[1] = 6000.;
        assert_eq!(stage_storage::apply(&samples).unwrap().0, samples);
        samples[8] = 6896.;
        let (predicted,) = stage_storage::apply(&samples).unwrap();
        assert_eq!(predicted[3], 6256.);
        assert_eq!(predicted[EXTENTS], -1.);
        samples[8] = 6999.;
        assert_eq!(stage_storage::apply(&samples).unwrap().0, samples);
        samples[8] = 5993.;
        assert_eq!(stage_storage::apply(&samples).unwrap().0, samples);
    }

    #[test]
    fn changes_of_storage_class_follow_live_buffers() {
        let mut plan = Entry::default();
        assert_eq!(index(0, plan), Some(EXTENTS));
        plan[3] = 1;
        assert_eq!(index(0, plan), Some(1));
        plan[6] = 2;
        assert_eq!(index(1, plan), Some(0));
        plan[7] = 32;
        assert_eq!(index(1, plan), Some(EXTENTS + 32));
        plan[6] = 1;
        assert_eq!(index(1, plan), Some(32));
        plan[7] = 33;
        assert_eq!(index(1, plan), None);
    }
}
