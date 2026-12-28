// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate the replay boundary independently of the optimizer and RNG.
//! First resume the whole checked rollout, including its adjoint. Then
//! reconstruct it one transition at a time through the collector interface.
use super::super::super::{DRAWS, FRAMES, PELVIS, SENSOR, SNAP};
use super::{CRITIC, CudaGraph, HORIZON, Inputs, Kernel, NU, Policy, Result, Window};

fn same(label: &str, step: usize, actual: &[f32], expected: &[f32]) -> Result<()> {
    if actual.len() != expected.len() {
        return Err("incorrect replay extent".into());
    }
    for (i, (a, b)) in actual.iter().zip(expected).enumerate() {
        if !a.is_finite() || a.to_bits() != b.to_bits() {
            return Err(
                format!("replay {label} difference at step {step} index {i}: {a} vs {b}").into(),
            );
        }
    }
    Ok(())
}

impl Inputs {
    pub(super) fn check_replay(
        &mut self,
        k: &Kernel<'_>,
        w: &Window<'_>,
        p: &Policy,
        collect: &CudaGraph<'_>,
        learn: &CudaGraph<'_>,
    ) -> Result<()> {
        let h = HORIZON as usize;
        let n = self.n as usize;
        let actions = w.fetch(w.actions, h * NU)?;
        let critic = w.fetch(w.pre, (h + 1) * CRITIC)?;
        let gradient = w.fetch(w.gradient, h * NU)?;
        let sensors = w.fetch(w.hist, FRAMES * SENSOR)?;
        let pelvis = w.fetch(w.pelvis, 2 * PELVIS)?;
        let state = w.fetch(w.last(w.states, SNAP, h)?, SNAP)?;
        let starts = w.fetch(w.states, SNAP)?;
        let arm = starts[206];
        if starts
            .as_chunks::<SNAP>()
            .0
            .iter()
            .any(|row| row[206] != arm || row[209] != 0.)
        {
            return Err("audit needs a common curriculum and fresh starts".into());
        }
        k.driver.copy_h2d(self.controls, &[0f32, arm])?;
        self.replay.write(k, w, w.states, w.pre)?;
        self.replay.read(k, w, None, self.controls, self.error)?;
        w.launch(learn)?;
        p.status(w)?;
        same(
            "action gradient",
            h,
            &w.fetch(w.gradient, h * NU)?,
            &gradient,
        )?;
        same(
            "learner state",
            h,
            &w.fetch(w.last(w.states, SNAP, h)?, SNAP)?,
            &state,
        )?;
        // Use successive slots so the history gather sees every predecessor.
        for t in 0..h {
            self.replay.read(k, w, None, self.controls, self.error)?;
            same(
                "critic observation",
                t,
                &w.fetch(w.pre, CRITIC)?,
                &critic[t * n * CRITIC..(t + 1) * n * CRITIC],
            )?;
            if t > 0 {
                let draws = w.fetch(w.last(w.draws, DRAWS, t)?, DRAWS)?;
                k.driver.copy_h2d(w.draws, &draws)?;
            }
            let mut noise = w.fetch(w.last(p.noise, NU, t)?, NU)?;
            // Collector sigma is twice learner sigma. Preserve the same
            // perturbation with an exact power-of-two shift of the draw.
            for value in &mut noise {
                *value *= 0.5;
            }
            k.driver.copy_h2d(p.noise, &noise)?;
            w.launch(collect)?;
            p.status(w)?;
            same(
                "collector action",
                t,
                &w.fetch(w.actions, NU)?,
                &actions[t * n * NU..(t + 1) * n * NU],
            )?;
            self.replay.audit_next(k, w)?;
        }
        self.replay.read(k, w, None, self.controls, self.error)?;
        self.check(k.driver)?;
        same(
            "critic observation",
            h,
            &w.fetch(w.pre, CRITIC)?,
            &critic[h * n * CRITIC..],
        )?;
        same("collector state", h, &w.fetch(w.states, SNAP)?, &state)?;
        same(
            "sensor history",
            h,
            &w.fetch(w.hist, FRAMES * SENSOR)?,
            &sensors,
        )?;
        same(
            "pelvis history",
            h,
            &w.fetch(w.pelvis, 2 * PELVIS)?,
            &pelvis,
        )?;
        println!("Replay audit passed bitwise over {n} worlds and {h} decisions");
        Ok(())
    }
}
