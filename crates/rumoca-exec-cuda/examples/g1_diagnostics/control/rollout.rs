// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Supplement the full reference traces with external policy rollout snapshots.

use super::{Expected, FINAL, replay};
use crate::{Args, CUfunction, CudaDriver, Result, batch_inputs, field, rollout_samples::Plan};
use rumoca_exec_cuda::CudaStagePair;
use std::{fs, path::Path};

pub(crate) fn check(
    driver: &CudaDriver,
    trace: CUfunction,
    pair: CudaStagePair,
    args: &Args,
    path: &Path,
) -> Result<()> {
    let plan: Plan = fs::read_to_string(path.join("intervals.tsv"))?.parse()?;
    if plan.worlds != args.worlds {
        return Err("calibration width differs from the primary reference".into());
    }
    let n = plan.worlds as usize;
    let [producer, _] = pair.functions();
    for step in plan.indices() {
        let name = plan.name(step);
        let dir = path.join(&name);
        let inputs = batch_inputs(&dir, n)?;
        let state = field(&dir, "next", n * FINAL)?;
        replay(
            driver,
            [trace, producer],
            Some(pair),
            args,
            &name,
            inputs,
            Expected::Final(&state),
        )
        .map_err(|err| format!("calibration {name}: {err}"))?;
    }
    let dir = args.capture.as_ref().ok_or("missing rollout capture")?;
    fs::write(dir.join("intervals.tsv"), plan.to_string())?;
    Ok(())
}
