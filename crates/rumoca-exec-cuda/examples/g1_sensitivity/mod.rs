// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! GPU buffers for a batch of constrained steps and their implicit pullbacks.
//! Layout matches the Modelica-derived G1 step, with a separate warm start.
//! The implicit derivative is with respect to state and commands only.
mod interval;
pub(crate) mod replay;

use interval::Interval;
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver};
use std::error::Error;

pub(crate) type Result<T> = std::result::Result<T, Box<dyn Error>>;
pub(crate) const NQ: usize = 36;
pub(crate) const NV: usize = 35;
pub(crate) const NU: usize = 29;
pub(crate) const STATE: usize = NQ + NV;
pub(crate) const DIFF: usize = STATE + NU;
pub(crate) const INPUT: usize = DIFF + NV + 4;
pub(crate) const OUTPUT: usize = STATE + NV + 3 + NV;

#[derive(Clone, Copy)]
pub(crate) enum Rule {
    Exact,
    Walking,
}

pub(crate) struct Batch {
    pub(crate) next: Vec<f32>,
    pub(crate) gradient: Vec<f32>,
}

impl Batch {
    fn read(driver: &CudaDriver, interval: &Interval<'_>, n: usize) -> Result<Self> {
        let mut status = vec![255; n * 4];
        driver.copy_bytes_d2h(&mut status, interval.status)?;
        for (i, &word) in status.as_chunks::<4>().0.iter().enumerate() {
            let code = u32::from_le_bytes(word);
            if code != 0 {
                return Err(format!("world {i} failed in stage {code}").into());
            }
        }
        let mut next = vec![0.; n * OUTPUT * interval.frames.len()];
        let mut gradient = vec![0.; n * DIFF];
        for (z, frame) in next.chunks_exact_mut(n * OUTPUT).zip(&interval.frames) {
            driver.copy_d2h(z, frame.z)?;
        }
        driver.copy_d2h(&mut gradient, interval.frames[0].gradient)?;
        if !next.iter().chain(&gradient).all(|x: &f32| x.is_finite()) {
            return Err("missing or nonfinite interval output".into());
        }
        Ok(Self { next, gradient })
    }

    pub(super) fn same_bits(lhs: &[f32], rhs: &[f32]) -> Result<()> {
        if lhs.len() != rhs.len() {
            return Err("constrained replay shape changed".into());
        }
        if let Some(i) = lhs
            .iter()
            .zip(rhs)
            .position(|(a, b)| a.to_bits() != b.to_bits())
        {
            return Err(format!(
                "interval replay changed bits at {i}: {} vs {}",
                lhs[i], rhs[i]
            )
            .into());
        }
        Ok(())
    }
}

pub(crate) fn evaluate(
    driver: &CudaDriver,
    module: CUmodule,
    x: &[f32],
    seed: &[f32],
    rule: Rule,
) -> Result<Batch> {
    evaluate_interval(driver, module, x, seed, rule, 1)
}

fn evaluate_interval(
    driver: &CudaDriver,
    module: CUmodule,
    x: &[f32],
    seed: &[f32],
    rule: Rule,
    ticks: usize,
) -> Result<Batch> {
    let n = x.len() / INPUT;
    if n == 0 || n * INPUT != x.len() || n * STATE != seed.len() || n > 1 << 20 {
        return Err("invalid step batch".into());
    }
    let interval = Interval::new(driver, module, n, ticks)?;
    let graph = interval.graph(rule)?;
    driver.copy_h2d(interval.frames[0].x, x)?;
    driver.copy_h2d(interval.seed, seed)?;
    let launch = || -> Result<Batch> {
        driver.copy_bytes_h2d(interval.status, &vec![255; n * 4])?;
        let blank_state = vec![f32::NAN; n * OUTPUT];
        let blank_gradient = vec![f32::NAN; n * DIFF];
        for frame in &interval.frames {
            driver.copy_h2d(frame.z, &blank_state)?;
            driver.copy_h2d(frame.gradient, &blank_gradient)?;
        }
        // SAFETY: module and all storage remain alive through the synchronous read.
        unsafe {
            graph.enqueue(CUstream::null())?;
        }
        Batch::read(driver, &interval, n)
    };
    let first = launch()?;
    let second = launch()?;
    Batch::same_bits(&first.next, &second.next)?;
    Batch::same_bits(&first.gradient, &second.gradient)?;
    Ok(second)
}
