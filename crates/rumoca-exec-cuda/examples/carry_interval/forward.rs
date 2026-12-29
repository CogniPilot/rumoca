// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One action held for four physics ticks, with an independent first-tick tape check.
use super::{Capture, ErrorNorm, N, Path, Result, field};
use rumoca_exec_cuda::{
    CUmodule, CUstream, CudaDriver, CudaKernelArgument as Arg, CudaKernelStage, CudaStagePair,
    StagePairBuffers,
};

const STATE: usize = 129;
const TICKS: usize = 4;

fn factors(
    driver: &CudaDriver,
    module: CUmodule,
    pair: CudaStagePair,
    buffers: &StagePairBuffers<'_>,
    dir: &Path,
) -> Result<()> {
    const WIDTH: usize = 2 * 861 + 41 + 320;
    let one = StagePairBuffers {
        states: &buffers.states[..1],
        ..*buffers
    };
    // SAFETY: identical launch layout to the four-tick replay, stopping before the
    // second tick reuses the workspace. The probe reads only the first tick.
    let graph = unsafe { pair.build(driver, N as u32, &one)? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    check_status(driver, buffers)?;
    let out = driver.alloc::<f32>(N * WIDTH)?;
    let stage = CudaKernelStage {
        function: driver.get_function(module, "scene_factors")?,
        grid: [N as u32, 1, 1],
        block: [32, 1, 1],
        shared_bytes: 0,
        arguments: &[Arg::Address(buffers.exchange), Arg::Address(out)],
        predecessors: &[],
    };
    // SAFETY: one warp per exchange and a complete output row of WIDTH floats.
    let probe = unsafe { driver.build_kernel_graph(&[stage])? };
    unsafe { probe.enqueue(CUstream::null())? };
    driver.synchronize()?;
    let mut actual = vec![0.0_f32; N * WIDTH];
    driver.copy_d2h(&mut actual, out)?;
    driver.free(out)?;
    if !actual.iter().all(|x| x.is_finite()) {
        return Err("non-finite factor trace".into());
    }
    let implicit = field(dir, "implicit", N * 902)?;
    let constraint = field(dir, "constraint", N * 1181)?;
    let mut different = 0;
    for (label, expected, skip, count, len, base) in [
        ("L_Q", &implicit, 0, 861, 902, 0),
        ("a_adv robot", &implicit, 861, 35, 902, 861),
        ("a_adv load", &implicit, 896, 6, 902, 896),
        ("L_H", &constraint, 0, 861, 1181, 902),
        ("active rows", &constraint, 861, 320, 1181, 1763),
    ] {
        let mut norm = ErrorNorm::default();
        for (i, (x, y)) in expected
            .chunks_exact(len)
            .zip(actual.chunks_exact(WIDTH))
            .enumerate()
        {
            norm.add(i, &x[skip..skip + count], &y[base..base + count]);
        }
        norm.report(label);
        different += norm.changed;
        if norm.changed != 0 {
            println!(
                "reference {:.8e}, native {:.8e}",
                expected[norm.row * len + skip + norm.column],
                actual[norm.row * WIDTH + base + norm.column]
            );
        }
    }
    if different != 0 {
        return Err("first-tick solver tape differs".into());
    }
    Ok(())
}

fn check_status(driver: &CudaDriver, buffers: &StagePairBuffers<'_>) -> Result<()> {
    let mut flags = vec![0; N * 4];
    driver.copy_bytes_d2h(&mut flags, buffers.status)?;
    for (i, &b) in flags.as_chunks::<4>().0.iter().enumerate() {
        let code = i32::from_le_bytes(b);
        if code != 0 {
            return Err(format!("carry sample {i} failed with status {code}").into());
        }
    }
    Ok(())
}

fn execute(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    dir: &Path,
) -> Result<[Vec<f32>; TICKS]> {
    let pair = driver.bind_stage_pair(module, "G1Carry")?;
    let worlds = N as u32;
    let friction = driver.alloc::<f32>(N)?;
    let offset = driver.alloc::<f32>(N * 3)?;
    driver.copy_h2d(friction, &vec![1.0_f32; N])?;
    driver.copy_h2d(offset, &vec![0.0_f32; N * 3])?;
    let inputs = [
        data.upload(driver, 0, 43)?,
        data.upload(driver, 43, 41)?,
        data.upload(driver, 84, 41)?,
        data.upload(driver, 125, 29)?,
        friction,
        offset,
    ];
    let mut result = std::array::from_fn::<_, TICKS, _>(|_| vec![f32::NAN; N * STATE]);
    let mut states = Vec::new();
    for values in &result {
        let ptr = driver.alloc::<f32>(N * STATE)?;
        driver.copy_h2d(ptr, values)?;
        states.push(ptr);
    }
    let exchange = driver.alloc_bytes(pair.exchange_bytes(worlds, TICKS)?)?;
    let status = driver.alloc_bytes(N * 4)?;
    driver.copy_bytes_h2d(status, &vec![0xff; N * 4])?;
    let buffers = StagePairBuffers {
        inputs: &inputs,
        states: &states,
        exchange,
        status,
    };
    factors(driver, module, pair, &buffers, dir)?;
    // SAFETY: six inputs with the checked G1Carry layout and one independent
    // state per tick. The exchange and status live past graph synchronization.
    let graph = unsafe { pair.build(driver, worlds, &buffers)? };
    unsafe { graph.enqueue(CUstream::null())? };
    driver.synchronize()?;
    check_status(driver, &buffers)?;
    for (ptr, values) in states.iter().zip(&mut result) {
        driver.copy_d2h(values, *ptr)?;
    }
    drop(graph);
    for ptr in inputs.into_iter().chain(states).chain([exchange, status]) {
        driver.free(ptr)?;
    }
    for (tick, values) in result.iter().enumerate() {
        if let Some(i) = values.iter().position(|v| !v.is_finite()) {
            return Err(format!(
                "non-finite state at tick {}, row {}, column {}",
                tick + 1,
                i / STATE,
                i % STATE
            )
            .into());
        }
    }
    Ok(result)
}

pub(in super::super) fn verify(
    driver: &CudaDriver,
    module: CUmodule,
    data: &Capture,
    dir: &Path,
) -> Result<()> {
    let result = execute(driver, module, data, dir)?;
    let four = field(dir, "step4", N * 254)?;
    let mut different = 0;
    for (k, values) in result.iter().enumerate() {
        let tick = k + 1;
        let mut stats = [0; 4];
        for (i, x) in values.chunks_exact(STATE).enumerate() {
            let offset = i * 254 + 125 + 4 * k;
            for j in 0..4 {
                stats[j] += usize::from(x[125 + j] != four[offset + j]);
            }
        }
        println!("tick {tick} differing counts for iterations, contacts, rows, limits: {stats:?}");
        different += stats.iter().sum::<usize>();
        let (reference, width) = match tick {
            1 => (&data.one, 242),
            4 => (&four, 254),
            _ => continue,
        };
        for (label, range) in [("q", 0..43), ("v", 43..84), ("warm", 84..125)] {
            let mut norm = ErrorNorm::default();
            for (i, (a, b)) in reference
                .chunks_exact(width)
                .zip(values.chunks_exact(STATE))
                .enumerate()
            {
                norm.add(i, &a[range.clone()], &b[range.clone()]);
            }
            different += norm.changed;
            norm.report(label);
            if norm.changed != 0 {
                let j = range.start + norm.column;
                println!(
                    "reference {:.8e}, native {:.8e}",
                    reference[norm.row * width + j],
                    values[norm.row * STATE + j]
                );
            }
        }
    }
    if different != 0 {
        return Err("forward results differ".into());
    }
    Ok(())
}
