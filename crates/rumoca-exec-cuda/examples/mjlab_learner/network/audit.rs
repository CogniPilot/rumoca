// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare persistent learner state after the timed graph has completed.

use super::super::verify;
use super::{Buffer, Network, Result, parameters};
use std::path::Path;

impl Network<'_> {
    pub(in super::super) fn restore(&self, dir: &Path) -> Result<()> {
        for (param, state) in self.checked_parameters()?.into_iter().zip(&self.params) {
            param.load(dir, &format!("updated_{}", state.name))?;
            state.first.load(dir, &format!("first_{}", state.name))?;
            state.second.load(dir, &format!("second_{}", state.name))?;
            check_moment("second", &state.name, &state.second)?;
        }
        Ok(())
    }

    pub(in super::super) fn record_initial(&self, dir: &Path) -> Result<()> {
        for (param, state) in self.checked_parameters()?.into_iter().zip(&self.params) {
            param.record(dir, &state.name, false)?;
        }
        Ok(())
    }

    pub(in super::super) fn record_live(&self, dir: &Path) -> Result<()> {
        for (param, state) in self.checked_parameters()?.into_iter().zip(&self.params) {
            for (stage, tensor) in [
                ("updated", param),
                ("first", &state.first),
                ("second", &state.second),
            ] {
                tensor.record(dir, &format!("{stage}_{}", state.name), false)?;
            }
        }
        Ok(())
    }

    pub(in super::super) fn check_initial(&self, dir: &Path) -> Result<()> {
        for (param, state) in self.checked_parameters()?.into_iter().zip(&self.params) {
            param.verify(dir, &state.name)?;
        }
        Ok(())
    }

    fn checked_parameters(&self) -> Result<Vec<&Buffer<'_>>> {
        let params = parameters(&self.pass, self.scale.as_ref());
        if params.len() != self.params.len() {
            return Err("learner parameter and Adam state counts differ".into());
        }
        Ok(params)
    }

    pub(in super::super) fn audit(&self, dir: &Path, atomic: bool) -> Result<f32> {
        let mut max_abs = 0.0_f32;
        for (param, state) in self.checked_parameters()?.into_iter().zip(&self.params) {
            for (stage, tensor) in [
                ("updated", param),
                ("first", &state.first),
                ("second", &state.second),
            ] {
                let name = format!("{stage}_{}", state.name);
                max_abs = max_abs.max(audit_tensor(dir, &name, tensor, atomic)?);
            }
        }
        Ok(max_abs)
    }

    /// Fresh random draws invalidate the captured final weights. Compare
    /// against the common starting parameters and check both Adam moments.
    pub(in super::super) fn audit_finite(&self, initial: &Path) -> Result<f32> {
        let mut max_abs = 0.0_f32;
        for (param, state) in self.checked_parameters()?.into_iter().zip(&self.params) {
            max_abs = max_abs.max(max_delta(initial, &state.name, param)?);
            check_moment("first", &state.name, &state.first)?;
            check_moment("second", &state.name, &state.second)?;
        }
        if max_abs == 0.0 {
            return Err(format!("no parameter changed from {}", initial.display()).into());
        }
        Ok(max_abs)
    }
}

fn check_moment(stage: &str, name: &str, tensor: &Buffer<'_>) -> Result<()> {
    let mut values = vec![0.0_f32; tensor.count];
    tensor.driver.copy_d2h(&mut values, tensor.data)?;
    if let Some(i) = values
        .iter()
        .position(|&x| !x.is_finite() || (stage == "second" && x < 0.0))
    {
        return Err(format!("invalid Adam {stage}_{name}[{i}]").into());
    }
    Ok(())
}

fn audit_tensor(dir: &Path, name: &str, tensor: &Buffer<'_>, atomic: bool) -> Result<f32> {
    if !atomic {
        tensor.verify(dir, name)?;
        return Ok(0.0);
    }
    max_delta(dir, name, tensor)
}

fn max_delta(dir: &Path, name: &str, tensor: &Buffer<'_>) -> Result<f32> {
    let expected = verify::load(dir, name, tensor.count)?;
    let mut actual = vec![0.0_f32; tensor.count];
    tensor.driver.copy_d2h(&mut actual, tensor.data)?;
    let mut max_abs = 0.0_f32;
    for (i, (value, reference)) in actual.into_iter().zip(expected).enumerate() {
        let delta = (value - reference).abs();
        if !delta.is_finite() {
            return Err(format!("{}: nonfinite delta at {name}[{i}]", dir.display()).into());
        }
        max_abs = max_abs.max(delta);
    }
    Ok(max_abs)
}
