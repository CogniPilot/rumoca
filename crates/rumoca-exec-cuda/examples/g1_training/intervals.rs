// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional calibration inputs, separate from the timed training protocol.

use super::{Args, INPUTS, Result, download};
use crate::{mjlab_learner::STEPS, rollout_samples::Plan};
use rumoca_exec_cuda::{CUdeviceptr, CudaDriver};
use std::{fs, path::PathBuf};

pub(super) struct Intervals {
    dir: PathBuf,
    plan: Plan,
    step: u32,
}

impl Intervals {
    pub(super) fn new(args: &Args) -> Result<Option<Self>> {
        let Some(count) = args.calibration_steps else {
            return Ok(None);
        };
        let steps = args
            .updates
            .checked_mul(u32::try_from(STEPS)?)
            .ok_or("rollout length overflow")?;
        let plan = Plan::new(args.worlds, steps, args.seed, count)?;
        let dir = args
            .capture
            .as_ref()
            .ok_or("missing capture")?
            .join("intervals");
        fs::create_dir(&dir)?;
        Ok(Some(Self { dir, plan, step: 0 }))
    }

    pub(super) fn sample(
        &mut self,
        driver: &CudaDriver,
        inputs: [CUdeviceptr; 6],
        output: &[u8],
    ) -> Result<()> {
        let step = self.step;
        if step >= self.plan.steps {
            return Err("more intervals than requested in calibration".into());
        }
        self.step += 1;
        if !self.plan.indices().any(|i| i == step) {
            return Ok(());
        }
        // The reference writes a separate result. The observation kernel has
        // not reset fallen worlds or advanced the input buffers yet.
        let path = self.dir.join(self.plan.name(step));
        fs::create_dir(&path)?;
        for ((field, width), address) in INPUTS.into_iter().zip(inputs) {
            let data = download(driver, address, width * self.plan.worlds as usize)?;
            if data.iter().any(|x| !x.is_finite()) {
                return Err(format!("invalid calibration input {field} at interval {step}").into());
            }
            let bytes = data
                .into_iter()
                .flat_map(f32::to_le_bytes)
                .collect::<Vec<_>>();
            fs::write(path.join(format!("{field}.bin")), bytes)?;
        }
        fs::write(path.join("next.bin"), output)?;
        Ok(())
    }

    pub(super) fn finish(self) -> Result<()> {
        if self.step != self.plan.steps {
            return Err("incomplete calibration rollout".into());
        }
        fs::write(self.dir.join("intervals.tsv"), self.plan.to_string())?;
        Ok(())
    }
}
