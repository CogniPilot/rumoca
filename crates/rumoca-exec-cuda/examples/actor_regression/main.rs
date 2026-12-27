// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay a captured first-order actor regression on CUDA. The capture
//! supplies the projected targets, minibatch indices and learning rates.
//! Graph replay times exclude capture, data transfer, reset and validation.

#![allow(unsafe_code)]

mod blas;
mod graph;
mod network;
mod sample;
mod storage;
mod train;
mod verify;

use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUstream, CudaDriver};
use sample::Sample;
use std::{
    env,
    error::Error,
    path::{Path, PathBuf},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

fn execute(
    driver: &CudaDriver,
    cubin: &Path,
    library: &Path,
    fit: &Path,
    sample: &Sample,
) -> Result<()> {
    let module = driver.load_cubin(cubin)?;
    let blas = blas::Blas::open(driver, library)?;
    let store = storage::Storage::new(driver, sample)?;
    let reset = store.reset(driver, &sample.network)?;
    let first = train::build(driver, module, &blas, sample, &store, &sample.rates[..1])?;
    let full = train::build(driver, module, &blas, sample, &store, &sample.rates)?;
    let checks = verify::Checks {
        driver,
        store: &store,
        sample,
        dir: fit,
    };
    let mut timer = driver.graph_timer()?;
    // SAFETY: the driver context and all captured buffers, CUDA module,
    // cuBLAS library and workspace stay alive through the final event.
    // A single stream orders each restoration before the start event.
    let mut run = |graph| -> Result<(u128, u128)> {
        unsafe {
            reset.enqueue(CUstream::null())?;
            driver.stream_synchronize(CUstream::null())?;
            let start = std::time::Instant::now();
            let ns = timer.measure(graph, CUstream::null())?.as_nanos();
            Ok((ns, start.elapsed().as_nanos()))
        }
    };
    run(&first)?;
    let valid = checks.gradient()?;
    run(&full)?;
    if !(checks.optimizer()? && valid) {
        return Err("actor replay exceeded regression error limits".into());
    }
    run(&full)?;
    run(&full)?;
    let mut ns = [0u128; 25];
    let mut wall = [0u128; 25];
    for (t, w) in ns.iter_mut().zip(&mut wall) {
        (*t, *w) = run(&full)?;
        println!("replay_ns={t} wall_ns={w}");
    }
    if !checks.optimizer()? {
        return Err("actor replay drifted".into());
    }
    ns.sort_unstable();
    wall.sort_unstable();
    println!(
        "stage=actor_regression wall_median_ns={}",
        wall[wall.len() / 2]
    );
    println!(
        "stage=actor_regression sample_count={} min_ns={} median_ns={} max_ns={}",
        ns.len(),
        ns[0],
        ns[ns.len() / 2],
        ns[ns.len() - 1]
    );
    Ok(())
}

fn main() -> Result<()> {
    let args: Vec<_> = env::args_os().skip(1).map(PathBuf::from).collect();
    let [cubin, targets, library] = args.as_slice() else {
        return Err("expected CUBIN TARGETS_DIR CUBLAS_LIBRARY".into());
    };
    let fit = targets.with_file_name("fit");
    let sample = Sample::load(targets, &fit)?;
    println!(
        "rows={} batch={} steps={} parameters={}",
        sample.observed,
        sample.batch,
        sample.rates.len(),
        sample.initial.len()
    );
    let driver = CudaDriver::new()?;
    driver.in_context(|| execute(&driver, cubin, library, &fit, &sample))
}
