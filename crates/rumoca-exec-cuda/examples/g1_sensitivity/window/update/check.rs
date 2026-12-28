// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare displacement, both Adam moments and each target. A zero warmup
//! rate on the first minibatch must not hide a missing parameter update.

use super::{CRITIC, CudaDriver, Learner, NU, Path, Policy, Ptr, Result, read};
use crate::actor_regression::{difference::Difference, storage::Storage};

struct Audit<'a> {
    dir: &'a Path,
    driver: &'a CudaDriver,
}

impl Audit<'_> {
    fn status(driver: &CudaDriver, p: Ptr) -> Result<()> {
        let mut word = [0u8; 4];
        driver.copy_bytes_d2h(&mut word, p)?;
        let code = u32::from_le_bytes(word);
        if code != 0 {
            return Err(format!("learner kernel error {code:#x}").into());
        }
        Ok(())
    }
    fn values(&self, p: Ptr, n: usize) -> Result<Vec<f32>> {
        let mut x = vec![0f32; n];
        self.driver.copy_d2h(&mut x, p)?;
        Ok(x)
    }
    fn compare(
        &self,
        name: &str,
        p: Ptr,
        n: usize,
        base: Option<&[f32]>,
        tol: f64,
    ) -> Result<bool> {
        let actual = self.values(p, n)?;
        let reference = read(self.dir, name, n)?;
        Ok(Difference::measure(&actual, &reference, base)?.report(name, tol))
    }
    fn fit<D>(
        &self,
        name: &str,
        s: &Storage<D>,
        size: usize,
        average: Option<Ptr>,
    ) -> Result<bool> {
        let base = read(self.dir, &format!("{name}_weights"), size)?;
        let losses = self.values(s.losses, s.schedule.steps as usize)?;
        let mean = losses.iter().sum::<f32>() / losses.len() as f32;
        let key = format!("{name}_loss");
        let reference = read(self.dir, &key, 1)?;
        let mut ok = Difference::measure(&[mean], &reference, None)?.report(&key, 0.001);
        for (field, ptr, subtract) in [
            ("after", s.params, true),
            ("first", s.first, false),
            ("second", s.second, false),
        ] {
            ok &= self.compare(
                &format!("{name}_{field}"),
                ptr,
                size,
                subtract.then_some(&base),
                0.01,
            )?;
        }
        if let Some(ptr) = average {
            ok &= self.compare(&format!("{name}_average"), ptr, size, Some(&base), 0.01)?;
        }
        Ok(ok)
    }
}

impl Learner {
    pub(super) fn status(&self, driver: &CudaDriver) -> Result<()> {
        for ptr in [
            self.projection.state + 16,
            self.actor.state + 20,
            self.critic.state + 20,
        ] {
            Audit::status(driver, ptr)?;
        }
        Ok(())
    }

    pub(super) fn verify(&self, driver: &CudaDriver, p: &Policy, dir: &Path) -> Result<()> {
        let audit = Audit { dir, driver };
        let n = self.projection.rows as usize;
        self.status(driver)?;
        let mut ok = audit.compare("live", self.projection.weight, n, None, 0.)?;
        ok &= audit.compare("target", self.projection.target, n * NU, None, 0.0001)?;
        ok &= audit.compare("critic_targets", self.critic.data.targets, n, None, 0.0001)?;
        let measured = audit.values(self.quality.metrics, 4)?;
        let reference = read(dir, "quality", 4)?;
        for (i, name) in [
            "mse_before",
            "mse_after",
            "explained_before",
            "explained_after",
        ]
        .iter()
        .enumerate()
        {
            ok &=
                Difference::measure(&measured[i..=i], &reference[i..=i], None)?.report(name, 0.001);
        }
        ok &= audit.compare("norm_after", p.norm, 2 * CRITIC, None, 0.0001)?;
        ok &= audit.fit("actor", &self.actor, p.actor.count(), Some(self.average))?;
        ok &= audit.fit("critic", &self.critic, p.critic.count(), None)?;
        if !ok {
            return Err("learner mismatch".into());
        }
        println!("Checked resident actor and critic update over {n} transitions");
        Ok(())
    }
}
