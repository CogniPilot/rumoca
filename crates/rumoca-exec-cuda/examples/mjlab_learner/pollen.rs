// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay Pollen's recorded forwards. Each minibatch uses its captured
//! parameters, so this check is independent of PPO and Adam implementations.

use super::{Blas, Checks, EPOCHS, INPUTS, MINIBATCHES, Operators, Pass, Result, STEPS};
use rumoca_exec_cuda::{CUstream, CudaDriver};
use std::path::Path;

pub(super) fn verify(
    driver: &CudaDriver,
    blas: &Blas<'_>,
    build: &Path,
    capture: &Path,
    worlds: usize,
) -> Result<()> {
    println!("Pollen 3750 forward checks only, {worlds} worlds, captured weights per call");
    let mut result = Ok(());
    for (name, features, outputs) in [("actor", 61, 14), ("critic", 76, 1)] {
        let mut widths = INPUTS;
        widths[0] = features;
        let module = driver.load_cubin(&build.join(name).join("mlp.cubin"))?;
        let ops = Operators::new(driver, module, widths)?;
        let mut pass = Pass::with_inputs(driver, worlds.try_into()?, widths, outputs)?;
        let mut checks = Checks::default();
        let rollout = STEPS + usize::from(outputs == 1);
        for call in 0..rollout + EPOCHS * MINIBATCHES {
            if call == rollout {
                pass = pass.with_rows((worlds * STEPS / MINIBATCHES).try_into()?)?;
            }
            let dir = capture.join(name).join(format!("{call:03}"));
            pass.observations.load(&dir, "input")?;
            pass.normalizer.mean.load(&dir, "mean")?;
            pass.normalizer.deviation.load(&dir, "std")?;
            pass.load_weights(&dir)?;
            pass.forward(&ops, blas, CUstream::null())?;
            driver.synchronize()?;
            pass.check(&dir, &mut checks)?;
        }
        println!("Pollen {name} {widths:?} -> {outputs}");
        // Print both networks' diagnostics even if one failed bitwise equality.
        result = result.and(checks.finish_with_features(worlds, features, outputs));
    }
    result
}
