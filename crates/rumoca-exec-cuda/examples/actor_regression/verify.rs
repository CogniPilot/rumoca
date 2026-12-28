// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare the actual update (not the much larger initial parameters) and
//! the two uncorrected Adam moments with an independent optimizer trace.

use super::{
    Ptr, Result,
    difference::Difference,
    sample::{Sample, floats},
    storage::Storage,
};
use rumoca_exec_cuda::CudaDriver;
use std::path::Path;

fn check_state(driver: &CudaDriver, store: &Storage) -> Result<()> {
    let mut state = [0u8; 24];
    driver.copy_bytes_d2h(&mut state, store.state)?;
    let code = u32::from_le_bytes(state[20..].try_into()?);
    if code != 0 {
        return Err(format!("operator error {code:#x}").into());
    }
    Ok(())
}

pub(super) struct Checks<'a> {
    pub(super) driver: &'a CudaDriver,
    pub(super) store: &'a Storage,
    pub(super) sample: &'a Sample,
    pub(super) dir: &'a Path,
}

impl Checks<'_> {
    fn compare(&self, file: &str, addr: Ptr, base: Option<&[f32]>, tol: f64) -> Result<bool> {
        let count = self.sample.initial.len();
        let expected = floats(self.dir, file, Some(count))?;
        let mut actual = vec![0f32; count];
        self.driver.copy_d2h(&mut actual, addr)?;
        Ok(Difference::measure(&actual, &expected, base)?.report(file, tol))
    }

    pub(super) fn gradient(&self) -> Result<bool> {
        check_state(self.driver, self.store)?;
        self.compare("gradient", self.store.grad, None, 0.01)
    }

    pub(super) fn optimizer(&self) -> Result<bool> {
        check_state(self.driver, self.store)?;
        let mut losses = vec![0f32; self.sample.rates.len()];
        self.driver.copy_d2h(&mut losses, self.store.losses)?;
        let mean = losses.iter().sum::<f32>() / losses.len() as f32;
        let reference = floats(self.dir, "loss", Some(1))?;
        println!("loss={mean:.10e} reference={:.10e}", reference[0]);
        let mut valid = Difference::measure(&[mean], &reference, None)?.report("loss", 0.001);
        valid &= self.compare("after", self.store.params, Some(&self.sample.initial), 0.01)?;
        valid &= self.compare("mu", self.store.first, None, 0.01)?;
        valid &= self.compare("nu", self.store.second, None, 0.01)?;
        Ok(valid)
    }
}
