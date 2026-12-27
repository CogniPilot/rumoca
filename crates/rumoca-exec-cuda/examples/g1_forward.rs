// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare one four-tick G1 control step on identical resident input batches.

#![allow(unsafe_code)]

use clap::Parser;
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage, CudaStagePair,
};
use std::{
    error::Error,
    fs,
    num::NonZeroU32,
    path::{Path, PathBuf},
    time::{Duration, Instant},
};

mod g1_diagnostics;
mod rollout_samples;

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const Q: usize = 36;
const V: usize = 35;
const WIDTH: u32 = 32;
const TICKS: usize = 4;
const PHYSICAL: usize = Q + 2 * V;
const STRIDE: usize = PHYSICAL + 4;
const TRACE: usize = TICKS * STRIDE;
const LIMITS: [f64; 3] = [1e-5, 1e-4, 1e-3];

#[derive(Clone, Parser)]
struct Args {
    #[arg(long)]
    cubin: PathBuf,
    /// Optional second compilation of the same typed stage-pair source.
    #[arg(long, requires = "split")]
    consumer_cubin: Option<PathBuf>,
    /// Interleave a second checked deployment as the timing control.
    #[arg(long, requires_all=["profile_stages","capture"], conflicts_with_all=["profile_residency","compare_residency"])]
    control_cubin: Option<PathBuf>,
    #[arg(long, requires = "control_cubin")]
    control_consumer: Option<PathBuf>,
    #[arg(skip)]
    control: Option<CudaStagePair>,
    #[arg(long, required_unless_present = "check_only", conflicts_with_all = [
        "isolated", "smooth_check", "contact_check", "newton_check"
    ])]
    trace_cubin: Option<PathBuf>,
    /// Use the per-world warp entry for the held control, keeping the trace separate.
    #[arg(long, requires = "trace_cubin")]
    warp_maps: bool,
    /// Check each generated pair against its corresponding diagnostic tick.
    #[arg(long, requires = "trace_cubin", conflicts_with = "warp_maps")]
    split: bool,
    /// Record device timings for each stage after checking the complete graph.
    #[arg(long,requires_all=["split","check_only"])]
    profile_stages: bool,
    /// Sweep attainable SM residency limits on the same binaries.
    #[arg(long, requires_all=["profile_stages","capture"])]
    profile_residency: bool,
    /// Compare a checked pair against stricter limits on the same binary.
    #[arg(long, num_args=2, requires_all=["profile_stages","capture"], conflicts_with="profile_residency")]
    compare_residency: Option<Vec<u32>>,
    #[arg(long, requires_all=["profile_stages","capture"], conflicts_with_all=["free_only","warp_reference"])]
    profile_rollout: Option<PathBuf>,
    #[arg(long)]
    reference: PathBuf,
    #[arg(long)]
    warp_reference: Option<PathBuf>,
    #[arg(long)]
    worlds: u32,
    #[arg(long, value_delimiter = ',', value_parser = ["free", "mf_s0", "mf_s1", "mf_s2", "mf_s3"], required = true)]
    cases: Vec<String>,
    /// Check only the driven free-flight fixture.
    #[arg(long)]
    free_only: bool,
    #[arg(long)]
    capture: Option<PathBuf>,
    #[arg(long)]
    check_only: bool,
    #[arg(long, requires = "check_only", conflicts_with = "warp_reference")]
    isolated: bool,
    #[arg(long, requires_all = ["check_only", "warp_reference"], conflicts_with = "isolated")]
    smooth_check: bool,
    /// Compare pairs, contact geometry, Jacobians and row coefficients before the Newton solve.
    #[arg(long, requires = "check_only", conflicts_with_all = ["isolated","smooth_check","warp_reference"])]
    contact_check: bool,
    #[arg(long, requires = "check_only", conflicts_with_all = ["isolated","smooth_check","contact_check","warp_reference"])]
    newton_check: bool,
    /// Override the linked per-thread stack guard (default 12 GiB across resident threads).
    #[arg(long)]
    cuda_stack_bytes: Option<NonZeroU32>,
}

fn bind(driver: &CudaDriver, producer: CUmodule, second: Option<&Path>) -> Result<CudaStagePair> {
    if let Some(path) = second {
        Ok(driver.bind_stage_pair_modules(producer, driver.load_cubin(path)?, "G1Split")?)
    } else {
        Ok(driver.bind_stage_pair(producer, "G1Split")?)
    }
}

fn entry_name(args: &Args) -> &'static str {
    if args.split {
        "G1Split_producer"
    } else if args.warp_maps {
        "G1Control_warp_batch"
    } else if args.trace_cubin.is_some() {
        "G1Control_batch"
    } else if args.contact_check {
        "G1ContactCheck_batch"
    } else if args.newton_check {
        "G1NewtonCheck_batch"
    } else if args.smooth_check {
        "G1SmoothCheck_batch"
    } else if args.isolated {
        "G1IsolatedStep_batch"
    } else {
        "G1ConstrainedInterval_batch"
    }
}

fn record_partition(args: &Args, driver: &CudaDriver, module: CUmodule) -> Result<()> {
    if args.profile_stages
        && let Some(dir) = &args.capture
        && let Some(side) = driver.optional_global_u32(module, "G1Split_triangle_side")?
    {
        fs::write(dir.join("triangle.tsv"), format!("{side}\n"))?;
    }
    Ok(())
}

fn main() -> Result<()> {
    let mut args = Args::parse();
    if !matches!(args.worlds, 1 | 4096) {
        return Err("expected --worlds 1 or 4096".into());
    }
    if let Some(dir) = &args.capture {
        fs::create_dir(dir)?;
    }
    let driver = CudaDriver::new()?;
    // The driver checks every linked frame and minimum stack before loading.
    // The ceiling limits the footprint on the 24 GiB benchmark device.
    let limit = match args.cuda_stack_bytes {
        Some(bytes) => bytes,
        None => {
            let threads = u64::from(driver.thread_capacity_blocks(1)?);
            NonZeroU32::try_from(u32::try_from((12_u64 << 30) / threads)?)?
        }
    };
    let driver = driver.with_cubin_stack_limit(limit);
    driver.in_context(|| {
        let module = driver.load_cubin(&args.cubin)?;
        record_partition(&args, &driver, module)?;
        let diagnostic = if let Some(path) = &args.trace_cubin {
            let trace = driver.load_cubin(path)?;
            Some(driver.get_function(trace, "G1ConstrainedInterval_batch")?)
        } else {
            None
        };
        let pair = args
            .split
            .then(|| bind(&driver, module, args.consumer_cubin.as_deref()))
            .transpose()?;
        if let Some(path) = &args.control_cubin {
            args.control = Some(bind(
                &driver,
                driver.load_cubin(path)?,
                args.control_consumer.as_deref(),
            )?);
        }
        let entry = entry_name(&args);
        let kernel = if let Some(pair) = pair {
            let [producer, consumer] = pair.functions();
            println!(
                "G1Split_consumer {:?}, {} B exchange/world, blocks {:?}, workers {:?}, {} buckets",
                driver.kernel_resources(consumer)?,
                pair.record_bytes(),
                pair.block_threads(),
                pair.workers_per_world(),
                pair.bucket_count()
            );
            producer
        } else {
            driver.get_function(module, entry)?
        };
        let resources = driver.kernel_resources(kernel)?;
        println!(
            "{entry} {resources:?}, {} worlds, 4 physics ticks",
            args.worlds
        );
        let mut failures = Vec::new();
        for name in args
            .cases
            .iter()
            .map(String::as_str)
            .filter(|&case| !args.free_only || case == "free")
        {
            if let Err(error) = run(
                &driver,
                kernel,
                diagnostic.map(|trace| (trace, pair)),
                &args,
                name,
            ) {
                eprintln!("{name}: {error}");
                failures.push(name);
            }
        }
        if !failures.is_empty() {
            return Err(format!("G1 forward comparison failed for {}", failures.join(", ")).into());
        }
        if let Some(path) = &args.profile_rollout {
            g1_diagnostics::control::rollout::check(
                &driver,
                diagnostic.ok_or("missing trace kernel")?,
                pair.ok_or("missing split graph")?,
                &args,
                path,
            )?;
        }
        Ok(())
    })
}

fn field(dir: &Path, name: &str, count: usize) -> Result<Vec<f32>> {
    let path = dir.join(format!("{name}.bin"));
    let raw = fs::read(&path).map_err(|e| format!("{}: {e}", path.display()))?;
    if raw.len() != count * 4 {
        return Err(format!("expected {count} floats in {}", path.display()).into());
    }
    let values: Vec<_> = raw
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    if values.iter().any(|x| !x.is_finite()) {
        return Err(format!("nonfinite reference {name}").into());
    }
    Ok(values)
}

fn batch_inputs(dir: &Path, n: usize) -> Result<[Vec<f32>; 6]> {
    let input = |key, width| field(dir, key, n * width);
    Ok([
        input("q", Q)?,
        input("v", V)?,
        input("w", V)?,
        input("u", 29)?,
        input("friction", 1)?,
        input("com", 3)?,
    ])
}

fn reference_contacts(info: &[f32]) -> Result<f64> {
    let mut contacts = 0.;
    for (world, row) in info.as_chunks::<4>().0.iter().enumerate() {
        if row.iter().any(|x| *x < 0. || x.fract() != 0.) || row[3] != 0. {
            return Err(format!("invalid or unsupported reference world {world}: {row:?}").into());
        }
        contacts += f64::from(row[1]);
    }
    Ok(contacts)
}

fn upload(driver: &CudaDriver, values: &[f32]) -> Result<CUdeviceptr> {
    let address = driver.alloc::<f32>(values.len())?;
    driver.copy_h2d(address, values)?;
    Ok(address)
}

fn integers(driver: &CudaDriver, ptr: CUdeviceptr, n: usize) -> Result<Vec<i32>> {
    let mut bytes = vec![0; n * 4];
    driver.copy_bytes_d2h(&mut bytes, ptr)?;
    Ok(bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(i32::from_le_bytes)
        .collect())
}

struct Reference {
    engine: &'static str,
    seconds: f64,
    contacts: f64,
    q: Vec<f32>,
    v: Vec<f32>,
    w: Vec<f32>,
    ticks: Vec<f32>,
}

fn reference(dir: &Path, engine: &'static str, n: usize) -> Result<Reference> {
    let bytes = fs::read(dir.join("seconds.bin"))?;
    let seconds = f64::from_le_bytes(bytes.try_into().map_err(|_| "expected one f64 timing")?);
    if !(seconds.is_finite() && seconds > 0.) {
        return Err("invalid reference elapsed time".into());
    }
    Ok(Reference {
        engine,
        seconds,
        contacts: reference_contacts(&field(dir, "info", n * 4)?)?,
        q: field(dir, "next_q", n * Q)?,
        v: field(dir, "next_v", n * V)?,
        w: field(dir, "next_w", n * V)?,
        ticks: field(dir, "ticks", n * TRACE)?,
    })
}

fn run(
    driver: &CudaDriver,
    kernel: CUfunction,
    diagnostic: Option<(CUfunction, Option<rumoca_exec_cuda::CudaStagePair>)>,
    args: &Args,
    name: &str,
) -> Result<()> {
    let n = args.worlds as usize;
    let dir = args.reference.join(name);
    let mut references = vec![reference(&dir, "NablaEngine", n)?];
    if args.isolated || args.smooth_check || args.contact_check || args.newton_check {
        return g1_diagnostics::check(driver, kernel, args, name, &references[0]);
    }
    if let Some(warp) = &args.warp_reference {
        let other = warp.join(name);
        for key in ["q", "v", "w", "u", "friction", "com"] {
            let file = format!("{key}.bin");
            if fs::read(dir.join(&file))? != fs::read(other.join(&file))? {
                return Err(format!("inconsistent {key} inputs").into());
            }
        }
        let stock = reference(&other, "MuJoCoWarp", n)?;
        println!(
            "{name}: Warp vs NablaEngine peak |Δq| {:.6e}, |Δv| {:.6e}",
            worst(&stock.q, &references[0].q)?.0,
            worst(&stock.v, &references[0].v)?.0
        );
        references.push(stock);
    }
    let inputs = batch_inputs(&dir, n)?;
    let warm_worlds = inputs[2]
        .as_chunks::<V>()
        .0
        .iter()
        .filter(|row| row.iter().any(|&x| x != 0.))
        .count();

    let (state, status, elapsed) = if let Some((trace, pair)) = diagnostic {
        g1_diagnostics::control::replay(
            driver,
            [trace, kernel],
            pair,
            args,
            name,
            inputs,
            g1_diagnostics::control::Expected::Trace(&references[0].ticks),
        )?
    } else {
        execute(driver, kernel, args, name, inputs)?
    };
    if let Some(seconds) = elapsed {
        println!(
            "{name}: native {:.6} ms ({:.1} control steps/s), nonzero reference warm starts {warm_worlds}/{n}",
            seconds * 1e3,
            n as f64 / seconds
        );
    }
    compare(name, &state, &status, &references, elapsed, warm_worlds)
}

type Output = (Vec<f32>, Vec<i32>, Option<f64>);

fn execute(
    driver: &CudaDriver,
    kernel: CUfunction,
    args: &Args,
    name: &str,
    inputs: [Vec<f32>; 6],
) -> Result<Output> {
    let (batch, stride, filename) = if args.trace_cubin.is_some() {
        (args.worlds, g1_diagnostics::control::FINAL, "control.bin")
    } else if args.contact_check {
        (
            args.worlds * TICKS as u32,
            g1_diagnostics::GEOMETRY,
            "geometry.bin",
        )
    } else if args.newton_check {
        (
            args.worlds * TICKS as u32,
            g1_diagnostics::NEWTON,
            "newton.bin",
        )
    } else if args.smooth_check {
        (
            args.worlds * TICKS as u32,
            g1_diagnostics::SMOOTH,
            "smooth.bin",
        )
    } else if args.isolated {
        (
            args.worlds * TICKS as u32,
            g1_diagnostics::STEP,
            "isolated.bin",
        )
    } else {
        (args.worlds, TRACE, "ticks.bin")
    };
    let n = batch as usize;
    for (input, width) in inputs.iter().zip([Q, V, V, 29, 1, 3]) {
        if input.len() != width * n {
            return Err("inconsistent G1 input dimensions".into());
        }
    }
    let mut state = vec![f32::NAN; n * stride];
    let result = upload(driver, &state)?;
    let status = driver.alloc_bytes(n * 4)?;
    driver.copy_bytes_h2d(status, &vec![0xff; n * 4])?;
    let input = |index: usize| upload(driver, &inputs[index]).map(Arg::Address);
    let arguments = [
        input(0)?,
        input(1)?,
        input(2)?,
        input(3)?,
        input(4)?,
        input(5)?,
        Arg::Address(result),
        Arg::Address(status),
        Arg::Unsigned(batch),
    ];
    let stage = CudaKernelStage {
        function: kernel,
        grid: [
            if args.warp_maps {
                batch
            } else {
                batch.div_ceil(WIDTH)
            },
            1,
            1,
        ],
        block: [WIDTH, 1, 1],
        shared_bytes: 0,
        arguments: &arguments,
        predecessors: &[],
    };
    // The typed batch entry has eight device pointers and a 32-bit world count.
    // All buffers live in the same context until after the last synchronization.
    let graph = unsafe { driver.build_kernel_graph(&[stage])? };
    let elapsed = if args.check_only {
        // The same immutable inputs, graph and launch order as the measured replay.
        unsafe { graph.enqueue(CUstream::null())? };
        driver.synchronize()?;
        None
    } else {
        Some(time(driver, &graph, name, n)?)
    };
    driver.copy_d2h(&mut state, result)?;
    if let Some(dir) = &args.capture {
        let folder = dir.join(name);
        if args.trace_cubin.is_none() {
            fs::create_dir(&folder)?;
        }
        let bytes: Vec<_> = state.iter().flat_map(|x| x.to_le_bytes()).collect();
        fs::write(folder.join(filename), bytes)?;
    }
    Ok((state, integers(driver, status, n)?, elapsed))
}

fn columns(state: &[f32], tick: usize, start: usize, length: usize) -> Vec<f32> {
    let offset = tick * STRIDE + start;
    state
        .as_chunks::<TRACE>()
        .0
        .iter()
        .flat_map(|row| row[offset..offset + length].iter().copied())
        .collect()
}

fn tick_check(name: &str, state: &[f32], item: &Reference, tick: usize) -> Result<bool> {
    let mut passed = true;
    let mut differences = Vec::new();
    for ((key, offset, size), threshold) in [("q", 0, Q), ("v", Q, V), ("w", Q + V, V)]
        .into_iter()
        .zip(LIMITS)
    {
        let actual = columns(state, tick, offset, size);
        let expected = columns(&item.ticks, tick, offset, size);
        let (error, index) = worst(&actual, &expected)?;
        let failures = actual
            .chunks_exact(size)
            .zip(expected.chunks_exact(size))
            .filter(|(a, b)| {
                a.iter()
                    .zip(*b)
                    .any(|(&x, &y)| (f64::from(x) - f64::from(y)).abs() > threshold)
            })
            .count();
        passed &= failures == 0;
        differences.push(format!(
            "{key}={error:.4e}@{},{} ({failures})",
            index / size,
            index % size
        ));
    }
    let mut counts = [0usize; 4];
    let mut totals = [[0usize; 4]; 2];
    for (actual, expected) in columns(state, tick, PHYSICAL, 4)
        .as_chunks::<4>()
        .0
        .iter()
        .zip(
            columns(&item.ticks, tick, PHYSICAL, 4)
                .as_chunks::<4>()
                .0
                .iter(),
        )
    {
        for i in 0..4 {
            if [actual[i], expected[i]].iter().any(|x| {
                !x.is_finite() || x.fract() != 0. || !(0. ..=[10., 64., 192., 29.][i]).contains(x)
            }) {
                return Err(format!(
                    "invalid solver output at tick {}: {actual:?}, {expected:?}",
                    tick + 1
                )
                .into());
            }
            counts[i] += usize::from(actual[i] != expected[i]);
            totals[0][i] += actual[i] as usize;
            totals[1][i] += expected[i] as usize;
        }
    }
    println!(
        "{name}: {} tick {} {} | iterations/contacts/rows/limits {totals:?} unequal worlds {counts:?}",
        item.engine,
        tick + 1,
        differences.join(", ")
    );
    Ok(passed && counts[1..] == [0; 3])
}

fn final_state_gate(
    name: &str,
    q: &[f32],
    v: &[f32],
    w: &[f32],
    contacts: f64,
    item: &Reference,
) -> Result<bool> {
    let dq = worst(q, &item.q)?.0;
    let dv = worst(v, &item.v)?.0;
    let dw = worst(w, &item.w)?.0;
    let passed = dq <= LIMITS[0] && dv <= LIMITS[1] && dw <= LIMITS[2] && contacts == item.contacts;
    println!(
        "{name} vs {}: final contacts {contacts} vs {}, peak |Δq| {dq:.6e}, |Δv| {dv:.6e}, |Δw| {dw:.6e}, pass={passed}",
        item.engine, item.contacts
    );
    Ok(passed)
}

fn reference_gate(name: &str, references: &[Reference]) -> Result<bool> {
    let mut passed = true;
    for (index, item) in references.iter().enumerate() {
        let replay = format!("{name} {} diagnostic replay", item.engine);
        let last = TICKS - 1;
        let contacts = columns(&item.ticks, last, PHYSICAL + 1, 1);
        passed &= final_state_gate(
            &replay,
            &columns(&item.ticks, last, 0, Q),
            &columns(&item.ticks, last, Q, V),
            &columns(&item.ticks, last, Q + V, V),
            contacts.iter().copied().map(f64::from).sum(),
            item,
        )?;
        for other in &references[index + 1..] {
            let pair = format!("{name} {} vs", item.engine);
            for tick in 0..TICKS {
                passed &= tick_check(&pair, &item.ticks, other, tick)?;
            }
            let label = format!("{name} {} timed", item.engine);
            passed &= final_state_gate(&label, &item.q, &item.v, &item.w, item.contacts, other)?;
        }
    }
    Ok(passed)
}

fn compare(
    name: &str,
    state: &[f32],
    status: &[i32],
    references: &[Reference],
    elapsed: Option<f64>,
    warm_worlds: usize,
) -> Result<()> {
    if state.len() != status.len() * TRACE || references.is_empty() {
        return Err("missing G1 comparison data".into());
    }
    let q = columns(state, TICKS - 1, 0, Q);
    let v = columns(state, TICKS - 1, Q, V);
    let w = columns(state, TICKS - 1, Q + V, V);
    let contacts: Vec<_> = columns(state, TICKS - 1, PHYSICAL + 1, 1)
        .iter()
        .map(|&x| x as i32)
        .collect();
    let total = native_contacts(&contacts, status)?;
    let mut passed = reference_gate(name, references)?;
    for item in references {
        let mut matched = true;
        for tick in 0..TICKS {
            matched &= tick_check(name, state, item, tick)?;
        }
        let label = format!("{name} Rumoca");
        matched &= final_state_gate(&label, &q, &v, &w, total as f64, item)?;
        if name == "free" {
            matched &= total == 0 && item.contacts == 0. && warm_worlds == 0;
        } else {
            matched &= total > 0 && item.contacts == total as f64;
        }
        println!(
            "{label} vs {} all ticks and final pass={matched}",
            item.engine
        );
        passed &= matched;
    }
    if !passed {
        return Err("q/v/w or contact regime failed, speed ratio withheld".into());
    }
    let Some(elapsed) = elapsed else {
        println!("{name}: checked all {TICKS} ticks, timing disabled");
        return Ok(());
    };
    for item in references {
        println!(
            "{name}: native/{} q/v/w-checked forward throughput {:.4}×",
            item.engine,
            item.seconds / elapsed
        );
    }
    Ok(())
}

fn native_contacts(active: &[i32], status: &[i32]) -> Result<i64> {
    if active.is_empty() || active.len() != status.len() {
        return Err("incomplete per-world status".into());
    }
    let mut total = 0;
    for (world, (&contacts, &code)) in active.iter().zip(status).enumerate() {
        if code != 0 || contacts < 0 {
            return Err(format!("native world {world}: status {code}, contacts {contacts}").into());
        }
        total += i64::from(contacts);
    }
    Ok(total)
}

fn worst(actual: &[f32], expected: &[f32]) -> Result<(f64, usize)> {
    if actual.len() != expected.len() || actual.is_empty() {
        return Err("wrong state length".into());
    }
    let mut peak = (0., 0);
    for (index, (&x, &y)) in actual.iter().zip(expected).enumerate() {
        let error = (f64::from(x) - f64::from(y)).abs();
        if !error.is_finite() {
            return Err(format!("nonfinite state at index {index}").into());
        }
        if error > peak.0 {
            peak = (error, index);
        }
    }
    Ok(peak)
}

fn calls_per_round(warm_seconds: f64, count: u32) -> u32 {
    let per_call = warm_seconds / f64::from(count);
    (0.25 / per_call.max(1e-6))
        .round_ties_even()
        .clamp(1., 200.) as u32
}

// Match paper_bench/common.py timeit: individually synchronized warmup,
// then back-to-back launches per round and one sync, discarding round zero.
fn time(driver: &CudaDriver, graph: &CudaGraph<'_>, case: &str, worlds: usize) -> Result<f64> {
    let stream = CUstream::null();
    let round = |count| -> Result<()> {
        for _ in 0..count {
            // The current context's default stream orders all writes. Inputs
            // stay unchanged across all enqueues and outputs are disjoint.
            unsafe { graph.enqueue(stream)? };
        }
        driver.stream_synchronize(stream)?;
        Ok(())
    };
    driver.synchronize()?;
    let start = Instant::now();
    let mut warm = 0;
    while warm < 5 || start.elapsed() < Duration::from_secs(1) {
        round(1)?;
        warm += 1;
    }
    let warmup_s = start.elapsed().as_secs_f64();
    let count = calls_per_round(warmup_s, warm);
    round(count)?;
    let mut samples = [0.; 5];
    for seconds in &mut samples {
        let start = Instant::now();
        round(count)?;
        *seconds = start.elapsed().as_secs_f64() / f64::from(count);
    }
    for (i, seconds) in samples.iter().enumerate() {
        println!(
            "g1_sample_v1 engine=rumoca case={case} worlds={worlds} round={} seconds_per_call={seconds} calls_per_round={count} warmup_calls={warm} warmup_s={warmup_s}",
            i + 1
        );
    }
    samples.sort_by(f64::total_cmp);
    Ok(samples[2])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn follows_the_paper_batching_rule() {
        assert_eq!(calls_per_round(1., 10), 2);
        assert_eq!(calls_per_round(1., 14), 4);
        assert_eq!(calls_per_round(1., 5000), 200);
        assert_eq!(calls_per_round(5., 5), 1);
    }

    #[test]
    fn rejects_unsupported_worlds_and_incomplete_outputs() {
        assert_eq!(reference_contacts(&[3., 5., 4., 0.]).unwrap(), 5.);
        assert!(reference_contacts(&[3., 5., 4., 1.]).is_err());
        assert!(native_contacts(&[1, 0], &[0, 1]).is_err());
        assert!(native_contacts(&[-1], &[0]).is_err());
        assert!(native_contacts(&[0, 0], &[0]).is_err());
        assert!(worst(&[1., f32::NAN], &[1., 2.]).is_err());
        assert!(worst(&[0.], &[0., 1.]).is_err());
        assert_eq!(worst(&[0., 4.], &[0., -2.]).unwrap(), (6., 1));
    }

    #[test]
    fn free_flight_must_pass_against_every_requested_reference() {
        let arm = |engine| Reference {
            engine,
            seconds: 1.,
            contacts: 0.,
            q: vec![0.; Q],
            v: vec![0.; V],
            w: vec![0.; V],
            ticks: vec![0.; TRACE],
        };
        let mut arms = [arm("NablaEngine"), arm("MuJoCoWarp")];
        let state = [0.; TRACE];
        assert!(compare("free", &state, &[0], &arms, Some(1.), 0).is_ok());
        assert!(compare("free", &state, &[0], &arms, Some(1.), 1).is_err());
        arms[0].ticks[STRIDE + Q + V] = 2e-3;
        assert!(compare("free", &state, &[0], &arms, None, 0).is_err());
        arms[0].ticks.fill(0.);
        arms[0].w[0] = 2e-3;
        assert!(compare("free", &state, &[0], &arms, None, 0).is_err());
        arms[0].w.fill(0.);
        arms[1].q[Q - 1] = 2e-5;
        assert!(compare("free", &state, &[0], &arms, Some(1.), 0).is_err());
        // Both references are within tolerance of the candidate, yet disagree with each other.
        arms[1].q[Q - 1] = 9e-6;
        arms[0].q[Q - 1] = -9e-6;
        assert!(!reference_gate("free", &arms).unwrap());
        assert!(compare("free", &state, &[0], &arms, Some(1.), 0).is_err());
        // A timed result must also agree with its own diagnostic replay.
        arms[0].ticks[(TICKS - 1) * STRIDE + Q - 1] = 9e-6;
        assert!(!reference_gate("free", &arms[..1]).unwrap());
    }
}
