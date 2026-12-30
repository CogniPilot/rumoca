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

use crate::g1_plant::{
    BODY_ROWS, DIFF, INPUT, Interval, NQ, NU, NV, OBSERVATION, OUTPUT, Result, Rule, STATE,
    checkpoint::{Checkpoint, RecordLayout, ReverseLaunch, checkpoint_words, record_layout},
};
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver};

impl Interval<'_> {
    pub(crate) fn bind_variable_checkpoint(&mut self, launch: ReverseLaunch) -> Result<usize> {
        self.bind_checkpoint(launch, checkpoint_words)
    }
}

/// Own one interval of recorded physics, including the graph's indirection slot.
pub(crate) fn checkpoint(physics: &mut Interval<'_>) -> Result<(Checkpoint, Ptr, RecordLayout)> {
    let layout = physics.bind_checkpoint(ReverseLaunch::default(), record_layout)?;
    let ticks = physics.frames.len();
    let bytes = ticks
        .checked_mul(4 * layout.words())
        .ok_or("record overflow")?;
    let base = physics.pool.rows(bytes)?;
    let slot = physics.pool.bytes(size_of_val(&base))?;
    physics
        .pool
        .driver()
        .copy_bytes_h2d(slot, &base.to_le_bytes())?;
    Ok((
        Checkpoint {
            slot,
            input: physics.frames[0].x,
            output: physics.frames[ticks - 1].z,
            observation: None,
            status: physics.status,
        },
        base,
        layout,
    ))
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
    let graph = interval.graph(rule, None)?;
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
