// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! GPU buffers for a batch of constrained steps and their implicit pullbacks.
//! Layout matches the Modelica-derived G1 step, with a separate warm start.
//! The implicit derivative is with respect to state and commands only.
pub(crate) mod cycle;
mod interval;
pub(crate) mod objective;
pub(crate) mod replay;
pub(crate) mod window;

use interval::Interval;
use rumoca_exec_cuda::{CUmodule, CUstream, CudaDriver};
use std::error::Error;

pub(crate) type Result<T> = std::result::Result<T, Box<dyn Error>>;
pub(crate) const NQ: usize = 36;
pub(crate) const NV: usize = 35;
pub(crate) const NU: usize = 29;
const BODY_ROWS: usize = NU + 2;
const OBSERVATION: usize = NQ + 16 * BODY_ROWS;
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
    motion: Vec<f32>,
    combined: Vec<f32>,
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
        let mut motion = Vec::new();
        let mut combined = Vec::new();
        if let Some(o) = &interval.observation {
            motion.resize(n * OBSERVATION, f32::NAN);
            combined.resize(n * STATE, f32::NAN);
            driver.copy_d2h(&mut motion, o.value)?;
            driver.copy_d2h(&mut combined, o.combined)?;
        }
        if !next
            .iter()
            .chain(&gradient)
            .chain(&motion)
            .chain(&combined)
            .all(|x: &f32| x.is_finite())
        {
            return Err("missing or nonfinite interval output".into());
        }
        Ok(Self {
            next,
            gradient,
            motion,
            combined,
        })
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
    evaluate_seeded(driver, module, x, Seed::State(seed), rule, ticks)
}

enum Seed<'a> {
    State(&'a [f32]),
    Motion(&'a [f32], &'a [f32]),
    Tail(&'a [f32]),
}

fn evaluate_seeded(
    driver: &CudaDriver,
    module: CUmodule,
    x: &[f32],
    seed: Seed<'_>,
    rule: Rule,
    ticks: usize,
) -> Result<Batch> {
    let n = x.len() / INPUT;
    if n == 0 || n * INPUT != x.len() || n > 1 << 20 {
        return Err("invalid step batch".into());
    }
    let mut interval = Interval::new(driver, module, n, ticks)?;
    match seed {
        Seed::Tail(tail) if tail.len() == n * DIFF => {
            driver.copy_h2d(interval.with_tail()?, tail)?;
        }
        Seed::State(g) if g.len() == n * STATE => driver.copy_h2d(interval.seed, g)?,
        Seed::Motion(g, cotangent)
            if g.len() == n * STATE && cotangent.len() == n * OBSERVATION =>
        {
            driver.copy_h2d(interval.seed, g)?;
            driver.copy_h2d(interval.with_motion()?, cotangent)?;
        }
        _ => return Err("invalid terminal seed shape".into()),
    }
    let graph = interval.graph(rule)?;
    driver.copy_h2d(interval.frames[0].x, x)?;
    let launch = || -> Result<Batch> {
        driver.copy_bytes_h2d(interval.status, &vec![255; n * 4])?;
        if let Some(o) = &interval.observation {
            driver.copy_h2d(o.value, &vec![f32::NAN; n * OBSERVATION])?;
            driver.copy_h2d(o.combined, &vec![f32::NAN; n * STATE])?;
        }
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
    Batch::same_bits(&first.motion, &second.motion)?;
    Batch::same_bits(&first.combined, &second.combined)?;
    Ok(second)
}
