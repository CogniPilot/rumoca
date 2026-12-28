// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Check one environment boundary with independent task and state seeds.
use super::{
    Result,
    replay::{Delta, read},
};
use crate::g1_plant::Pool;
use rumoca_exec_cuda::{
    CUmodule, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{ffi::OsString, path::Path};

const INPUT: usize = 627;
const PARAMS: usize = 72;
const OUTPUT: usize = 225;
const TOTAL: usize = 24;
const BLOCK: u32 = 32;

pub(super) fn compare(
    dir: &Path,
    name: &str,
    actual: &[f32],
    width: usize,
    groups: &[(&str, usize)],
) -> Result<bool> {
    if width == 0
        || !actual.len().is_multiple_of(width)
        || groups.iter().map(|(_, len)| len).sum::<usize>() != width
    {
        return Err("incomplete task fields".into());
    }
    let expected = read(dir, name, actual.len())?;
    let mut deltas: Vec<_> = groups.iter().map(|_| Delta::default()).collect();
    for (i, (row, reference)) in actual
        .chunks_exact(width)
        .zip(expected.chunks_exact(width))
        .enumerate()
    {
        let mut start = 0;
        for (&(_, len), delta) in groups.iter().zip(&mut deltas) {
            for j in start..start + len {
                delta.update(i * width + j, row[j], reference[j]);
            }
            start += len;
        }
    }
    let mut ok = true;
    for (&(key, _), delta) in groups.iter().zip(deltas) {
        delta.report(&format!("{name} {key}"));
        ok &= delta.within(1e-4, 1e-6);
    }
    Ok(ok)
}

fn evaluate(driver: &CudaDriver, module: CUmodule, n: usize, dir: &Path) -> Result<bool> {
    let mut pool = Pool::new(driver, n);
    let x = pool.rows(4 * INPUT)?;
    let p = pool.rows(4 * PARAMS)?;
    let cot = pool.rows(4 * OUTPUT)?;
    let y = pool.rows(4 * OUTPUT)?;
    let dx = pool.rows(4 * INPUT)?;
    let status = pool.rows(4)?;
    driver.copy_h2d(x, &read(dir, "features", INPUT * n)?)?;
    driver.copy_h2d(p, &read(dir, "context", PARAMS * n)?)?;
    let rows = u32::try_from(n)?;
    let call = CudaKernelStage {
        function: driver.get_function(module, "rmc_task")?,
        grid: [rows.div_ceil(BLOCK), 1, 1],
        block: [BLOCK, 1, 1],
        shared_bytes: 0,
        arguments: &[
            Arg::Address(x),
            Arg::Address(p),
            Arg::Address(cot),
            Arg::Address(y),
            Arg::Address(dx),
            Arg::Address(status),
            Arg::Unsigned(rows),
        ],
        predecessors: &[],
    };
    // SAFETY: The task entry uses one checked row per world. The graph
    // and its synchronous reads complete before any allocation is dropped.
    let graph = unsafe { driver.build_kernel_graph(&[call])? };
    let mut unit = vec![0.0f32; n * OUTPUT];
    for row in unit.as_chunks_mut::<OUTPUT>().0 {
        row[TOTAL] = 1.;
    }
    let mut ok = true;
    let mut previous: Option<Vec<f32>> = None;
    for (field, seed) in [
        ("grad_reward", unit),
        ("grad_task", read(dir, "cot_task", OUTPUT * n)?),
    ] {
        let mut flags = vec![255; 4 * n];
        let mut out = vec![f32::NAN; n * OUTPUT];
        let mut gradient = vec![f32::NAN; n * INPUT];
        driver.copy_h2d(cot, &seed)?;
        driver.copy_h2d(y, &out)?;
        driver.copy_h2d(dx, &gradient)?;
        driver.copy_bytes_h2d(status, &flags)?;
        // SAFETY: All graph bindings remain live in the current CUDA context.
        unsafe { graph.enqueue(CUstream::null())? };
        driver.copy_bytes_d2h(&mut flags, status)?;
        if flags.iter().any(|&f| f != 0) {
            return Err("task operator failed".into());
        }
        driver.copy_d2h(&mut out, y)?;
        driver.copy_d2h(&mut gradient, dx)?;
        if let Some(primal) = &previous {
            super::Batch::same_bits(primal, &out)?;
        } else {
            ok &= compare(
                dir,
                "task",
                &out,
                OUTPUT,
                &[
                    ("tracking", 6),
                    ("pose", 2),
                    ("feet", 7),
                    ("arms", 5),
                    ("actuation", 3),
                    ("penalty", 1),
                    ("total", 1),
                    ("termination", 1),
                    ("critic", 170),
                    ("control", 29),
                ],
            )?;
        }
        previous = Some(out);
        ok &= compare(
            dir,
            field,
            &gradient,
            INPUT,
            &[
                ("q", 36),
                ("v", 35),
                ("position", 93),
                ("orientation", 124),
                ("velocity", 186),
                ("center", 93),
                ("average", 2),
                ("prior", 29),
                ("action", 29),
            ],
        )?;
    }
    Ok(ok)
}

pub(crate) fn check(
    driver: &CudaDriver,
    module: CUmodule,
    n: usize,
    root: &Path,
    cases: impl Iterator<Item = OsString>,
) -> Result<()> {
    let mut ok = true;
    let mut count = 0;
    if !(1..=1 << 20).contains(&n) {
        return Err("invalid task width".into());
    }
    for case in cases {
        println!("walking objective {:?} worlds={n}", case);
        ok &= evaluate(driver, module, n, &root.join(case))?;
        count += 1;
    }
    if !ok || count == 0 {
        return Err("walking objective mismatch or empty input".into());
    }
    Ok(())
}
