// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay a captured first-order actor regression on CUDA. The capture
//! supplies the projected targets, minibatch indices and learning rates.
//! Graph replay times exclude capture, data transfer, reset and validation.

#![allow(unsafe_code)]

mod blas;
mod difference;
mod graph;
mod lt;
mod network;
mod probe;
mod reflection;
mod sample;
mod storage;
mod train;
mod verify;

use clap::Parser;
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUstream, CudaDriver};
use sample::Sample;
use std::{
    error::Error,
    path::{Path, PathBuf},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

#[derive(Parser)]
struct Args {
    cubin: PathBuf,
    targets: PathBuf,
    library: PathBuf,
    /// Also compute discarded cotangents of frozen features for comparison.
    #[arg(long)]
    full_adjoint: bool,
    /// Recompute slopes from saved pre-bias BF16 products and FP32 biases.
    #[arg(long)]
    recompute: bool,
    /// Optional trusted cuBLASLt dynamic library.
    #[arg(long, requires = "probe_products")]
    cublas_lt: Option<PathBuf>,
    /// Probe the products of one actual graph on independent device buffers.
    #[arg(long, requires = "cublas_lt")]
    probe_products: Option<PathBuf>,
    /// Also admit split contractions with FP32 temporary sums.
    #[arg(long, requires = "probe_products")]
    parallel_products: bool,
}

fn execute(driver: &CudaDriver, args: &Args, fit: &Path, sample: &Sample) -> Result<()> {
    let module = driver.load_cubin(&args.cubin)?;
    let blas = blas::Blas::open(driver, &args.library, true)?;
    let store = sample.prepare(driver, args.full_adjoint, args.recompute)?;
    if let (Some(lt), Some(path)) = (&args.cublas_lt, &args.probe_products) {
        let plan = train::plan(driver, module, &sample.network, &store, 1)?;
        return probe::run(
            lt,
            &blas,
            driver,
            plan.products(),
            path,
            args.parallel_products,
        );
    }
    let reset = sample.reset(driver, &store)?;
    let first = train::build(driver, module, &blas, &sample.network, &store, 1)?;
    let full = train::build(
        driver,
        module,
        &blas,
        &sample.network,
        &store,
        store.schedule.steps,
    )?;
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
    let args = Args::parse();
    let fit = args.targets.with_file_name("fit");
    let sample = Sample::load(&args.targets, &fit)?;
    println!(
        "full_adjoint={} recompute={}",
        args.full_adjoint, args.recompute
    );
    println!(
        "rows={} batch={} steps={} parameters={}",
        sample.observed,
        sample.batch,
        sample.rates.len(),
        sample.initial.len()
    );
    let driver = CudaDriver::new()?;
    driver.in_context(|| execute(&driver, &args, &fit, &sample))
}
