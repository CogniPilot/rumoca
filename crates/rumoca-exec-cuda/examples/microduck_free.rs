// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the generated MicroDuck free step with resident actions and state.

#![allow(unsafe_code)]

use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage,
};
use rumoca_phase_schedule::sequence::{self, Partition, Step};
use rumoca_phase_schedule::worksharing::{LaunchLimits, LaunchShape, launch_bounds_candidates};
use std::{
    error::Error,
    fs,
    ops::Range,
    path::Path,
    time::{Duration, Instant},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const TICKS: u32 = 24;
const CHUNKS: [u32; 3] = [TICKS, 4, 1];
const TRIALS: usize = 10;
const ACTIONS: usize = 15;
const OUTPUTS: usize = 64;
const STATE: usize = 43;
const BLOCK: u32 = 32;

struct Layout {
    y: u32,
    p: u32,
    outputs: usize,
    contacts: usize,
}

impl Layout {
    fn read(driver: &CudaDriver, module: CUmodule) -> Result<Self> {
        let words = read_global::<16>(driver, module, "rmc_replay_abi")?;
        let [y, p, outputs, contacts] = words
            .as_chunks::<4>()
            .0
            .try_into()
            .map(|values: &[[u8; 4]; 4]| values.map(u32::from_ne_bytes))?;
        if y == 0
            || p > i32::MAX as u32
            || y > i32::MAX as u32
            || u64::from(outputs) + OUTPUTS as u64 > u64::from(p)
            || contacts >= p
        {
            return Err("invalid MicroDuck state layout".into());
        }
        Ok(Self {
            y,
            p,
            outputs: outputs as usize,
            contacts: contacts as usize,
        })
    }
}

fn read_global<const N: usize>(
    driver: &CudaDriver,
    module: CUmodule,
    name: &str,
) -> Result<[u8; N]> {
    let (address, bytes) = driver.module_global(module, name)?;
    if bytes != N {
        return Err(format!("incorrect size of {name}: {bytes}, expected {N}").into());
    }
    let mut value = [0; N];
    driver.copy_bytes_d2h(&mut value, address)?;
    Ok(value)
}

struct Model {
    layout: Layout,
    load: CUfunction,
    init: CUfunction,
    tick: CUfunction,
    sequence: CUfunction,
    set_actions: CUfunction,
    tasks: CUdeviceptr,
    tasks_bytes: usize,
    y: CUdeviceptr,
    p: CUdeviceptr,
    status: CUdeviceptr,
    status_slots: usize,
    worlds: u32,
}

impl Model {
    fn load(
        driver: &CudaDriver,
        cubin: &Path,
        name: &str,
        worlds: u32,
        status_slots: usize,
    ) -> Result<Self> {
        let module = driver.load_cubin(cubin)?;
        let layout = Layout::read(driver, module)?;
        let stride = usize::try_from(u64::from_ne_bytes(read_global(
            driver,
            module,
            "rmc_trial_pose_stride",
        )?))?;
        let tasks_bytes = sized_batch(worlds, stride)?;
        let tasks = driver.alloc_bytes(tasks_bytes)?;
        let (tasks_slot, bytes) = driver.module_global(module, "rmc_trial_pose_tasks")?;
        if bytes != size_of::<CUdeviceptr>() {
            return Err("invalid MicroDuck scratch pointer slot".into());
        }
        driver.copy_bytes_h2d(tasks_slot, &tasks.to_ne_bytes())?;
        let entry = |suffix| driver.get_function(module, &format!("{name}_{suffix}"));
        Ok(Self {
            load: entry("load_starts_batch")?,
            init: entry("initialize_batch")?,
            tick: entry("clock_tick_batch")?,
            sequence: entry("clock_sequence_batch")?,
            set_actions: entry("set_replay_actions")?,
            tasks,
            tasks_bytes,
            y: driver.alloc::<f64>(sized_batch(worlds, layout.y as usize)?)?,
            p: driver.alloc::<f64>(sized_batch(worlds, layout.p as usize)?)?,
            // Preserve failures from earlier launches even if a later chunk succeeds.
            status: driver.alloc_bytes(sized_batch(worlds, size_of::<i32>() * status_slots)?)?,
            status_slots,
            layout,
            worlds,
        })
    }

    fn reset<'a>(&self, driver: &'a CudaDriver) -> Result<CudaGraph<'a>> {
        use Arg::{Address, Float64, Unsigned};
        let lanes = self.worlds.div_ceil(BLOCK);
        let dims = [self.layout.y, self.layout.p, self.worlds].map(Unsigned);
        let load = [vec![Address(self.y), Address(self.p)], dims.to_vec()].concat();
        let init = [
            vec![
                Float64(0.0),
                Address(self.y),
                Address(self.p),
                Address(self.status),
            ],
            dims.to_vec(),
        ]
        .concat();
        let stages = [
            kernel(self.load, lanes, &load, &[]),
            kernel(self.init, lanes, &init, &[0]),
            CudaGraphStage::Fill {
                destination: self.tasks,
                byte: 0,
                bytes: self.tasks_bytes,
                predecessors: &[1],
            },
        ];
        Ok(unsafe { driver.build_graph(&stages)? })
    }

    fn sequence_arguments(
        &self,
        actions: CUdeviceptr,
        ticks: u32,
        status: CUdeviceptr,
    ) -> [Arg; 6] {
        use Arg::{Address, Unsigned};
        [
            Address(self.p),
            Unsigned(self.layout.p),
            Address(actions),
            Unsigned(ticks),
            Unsigned(self.worlds),
            Address(status),
        ]
    }

    fn sequence<'a>(
        &self,
        driver: &'a CudaDriver,
        actions: CUdeviceptr,
        plan: &Partition,
    ) -> Result<CudaGraph<'a>> {
        let spans = plan.spans();
        if spans.len() > self.status_slots {
            return Err("insufficient MicroDuck sequence status slots".into());
        }
        if spans.last().map(|span| span.end) != Some(TICKS as usize) {
            return Err("incomplete MicroDuck sequence".into());
        }
        let mut arguments = Vec::with_capacity(spans.len());
        for (index, span) in spans.iter().enumerate() {
            let offset = index as u64 * u64::from(self.worlds) * size_of::<i32>() as u64;
            arguments.push(
                self.sequence_arguments(
                    action_at(actions, self.worlds, span.start as u32)?,
                    span.len() as u32,
                    self.status
                        .checked_add(offset)
                        .ok_or("status address overflow")?,
                ),
            );
        }
        let stages: Vec<_> = arguments
            .iter()
            .map(|args| kernel(self.sequence, self.worlds, args, &[]))
            .collect();
        // Each section waits for the preceding chunk to publish the same state buffer.
        let sections: Vec<_> = stages.chunks(1).collect();
        Ok(unsafe { driver.build_graph_sections(&sections)? })
    }

    fn tick<'a>(
        &self,
        driver: &'a CudaDriver,
        time: f64,
        worlds: u32,
        actions: Option<CUdeviceptr>,
    ) -> Result<CudaGraph<'a>> {
        use Arg::{Address, Float64, Unsigned};
        let arguments = [
            Float64(time),
            Address(self.y),
            Address(self.p),
            Address(self.status),
            Unsigned(self.layout.y),
            Unsigned(self.layout.p),
            Unsigned(worlds),
        ];
        if let Some(actions) = actions {
            let setter = [
                Address(self.p),
                Unsigned(self.layout.p),
                Address(actions),
                Unsigned(worlds),
            ];
            let stages = [
                kernel(self.set_actions, worlds.div_ceil(BLOCK), &setter, &[]),
                kernel(self.tick, worlds, &arguments, &[0]),
            ];
            Ok(unsafe { driver.build_graph(&stages)? })
        } else {
            Ok(unsafe { driver.build_graph(&[kernel(self.tick, worlds, &arguments, &[])])? })
        }
    }

    fn check_status(&self, driver: &CudaDriver, expected: i32, count: usize) -> Result<()> {
        let mut values = vec![0; count * size_of::<i32>()];
        driver.copy_bytes_d2h(&mut values, self.status)?;
        for (index, &value) in values.as_chunks::<4>().0.iter().enumerate() {
            let value = i32::from_ne_bytes(value);
            if value != expected {
                let world = index % self.worlds as usize;
                let launch = index / self.worlds as usize;
                return Err(format!(
                    "launch {launch} world {world} returned {value}, expected {expected}"
                )
                .into());
            }
        }
        Ok(())
    }
}

fn sized_batch(worlds: u32, width: usize) -> Result<usize> {
    if worlds == 0 || worlds > i32::MAX as u32 || width == 0 {
        return Err("expected positive MicroDuck dimensions within the CUDA argument range".into());
    }
    (worlds as usize)
        .checked_mul(width)
        .ok_or_else(|| "MicroDuck batch overflows".into())
}

fn kernel<'a>(
    function: CUfunction,
    grid: u32,
    arguments: &'a [Arg],
    predecessors: &'a [usize],
) -> CudaGraphStage<'a> {
    CudaGraphStage::Kernel(CudaKernelStage {
        function,
        grid: [grid, 1, 1],
        block: [BLOCK, 1, 1],
        shared_bytes: 0,
        arguments,
        predecessors,
    })
}

fn read_actions(driver: &CudaDriver, path: &Path, worlds: u32) -> Result<CUdeviceptr> {
    let bytes = fs::read(path)?;
    if bytes.len() != TICKS as usize * ACTIONS * size_of::<f32>() {
        return Err("invalid MicroDuck action trace size".into());
    }
    let commands: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .map(|&value| f64::from(f32::from_le_bytes(value)))
        .collect();
    let mut batch = Vec::with_capacity(sized_batch(worlds, commands.len())?);
    for tick in commands.as_chunks::<ACTIONS>().0 {
        for _ in 0..worlds {
            batch.extend_from_slice(tick);
        }
    }
    let device = driver.alloc::<f64>(batch.len())?;
    driver.copy_h2d(device, &batch)?;
    Ok(device)
}

fn action_at(base: CUdeviceptr, worlds: u32, tick: u32) -> Result<CUdeviceptr> {
    if tick >= TICKS {
        return Err("action tick outside MicroDuck trace".into());
    }
    let offset = u64::from(tick) * u64::from(worlds) * size_of::<[f64; ACTIONS]>() as u64;
    base.checked_add(offset)
        .ok_or_else(|| "action address overflow".into())
}

// One recurrence owns a disjoint state per world. The complete action
// sequence is uploaded before launch and only the final output is observed.
fn partition(cost: impl FnMut(Range<usize>) -> Option<u64>) -> Result<Partition> {
    let steps = [Step::Local {
        key: (),
        ready_after: 0,
        publish: false,
    }; TICKS as usize];
    sequence::select(&steps, steps.len(), cost).ok_or_else(|| "no priced free sequence".into())
}

fn uniform(width: u32) -> Result<Partition> {
    partition(|span| (span.len() == width as usize).then_some(1))
}

/// Calibrate all exact divisors on the current device and batch. The
/// selected graph is timed afresh alongside the fixed controls.
fn calibrate(
    model: &Model,
    driver: &CudaDriver,
    reset: &CudaGraph<'_>,
    actions: CUdeviceptr,
    stream: CUstream,
) -> Result<Partition> {
    let mut timer = driver.graph_timer()?;
    let mut durations = [None; TICKS as usize + 1];
    for width in (1..=TICKS).filter(|&n| TICKS.is_multiple_of(n)) {
        let plan = uniform(width)?;
        let graph = model.sequence(driver, actions, &plan)?;
        let count = plan.spans().len();
        run_graph(driver, reset, stream)?;
        run_graph(driver, &graph, stream)?;
        let mut samples = [0; 5];
        for sample in &mut samples {
            run_graph(driver, reset, stream)?;
            let time = unsafe { timer.measure(&graph, stream)? };
            model.check_status(driver, 0, model.worlds as usize * count)?;
            *sample = u64::try_from(time.as_nanos())? / count as u64;
        }
        samples.sort_unstable();
        durations[width as usize] = Some(samples[samples.len() / 2]);
    }
    partition(|span| durations[span.len()])
}

fn run_graph(driver: &CudaDriver, graph: &CudaGraph<'_>, stream: CUstream) -> Result<()> {
    unsafe { graph.enqueue(stream)? };
    Ok(driver.stream_synchronize(stream)?)
}

fn check_contact_guard(model: &Model, driver: &CudaDriver, stream: CUstream) -> Result<()> {
    driver.copy_h2d(
        model.p + (model.layout.contacts * size_of::<f64>()) as u64,
        &[1.0_f64],
    )?;
    let mut before = vec![0.0_f64; model.layout.p as usize];
    let mut after = before.clone();
    driver.copy_d2h(&mut before, model.p)?;
    let tick = model.tick(driver, 0.005, 1, None)?;
    run_graph(driver, &tick, stream)?;
    model.check_status(driver, -1, 1)?;
    driver.copy_d2h(&mut after, model.p)?;
    if !before
        .iter()
        .zip(after)
        .all(|(a, b)| a.to_bits() == b.to_bits())
    {
        return Err("the free step modified a state with active contact".into());
    }
    Ok(())
}

fn time_sequence(
    model: &Model,
    driver: &CudaDriver,
    reset: &CudaGraph<'_>,
    actions: CUdeviceptr,
    plans: &[Partition],
    stream: CUstream,
) -> Result<[f64; OUTPUTS]> {
    let graphs: Vec<_> = plans
        .iter()
        .map(|spans| model.sequence(driver, actions, spans))
        .collect::<Result<_>>()?;
    let deadline = Instant::now() + Duration::from_millis(250);
    loop {
        for graph in &graphs {
            run_graph(driver, reset, stream)?;
            run_graph(driver, graph, stream)?;
        }
        if Instant::now() >= deadline {
            break;
        }
    }
    let mut timer = driver.graph_timer()?;
    let mut last: Option<[f64; OUTPUTS]> = None;
    let mut values = vec![0.0; sized_batch(model.worlds, model.layout.p as usize)?];
    let mut times = vec![0.0; graphs.len()];
    for trial in 0..TRIALS {
        for offset in 0..graphs.len() {
            let index = (trial + offset) % graphs.len();
            run_graph(driver, reset, stream)?;
            model.check_status(driver, 0, model.worlds as usize)?;
            let elapsed = unsafe { timer.measure(&graphs[index], stream)? };
            model.check_status(
                driver,
                0,
                model.worlds as usize * plans[index].spans().len(),
            )?;
            times[index] = elapsed.as_secs_f64() * 1e6 / f64::from(TICKS);
            if trial + 1 != TRIALS {
                continue;
            }
            let output = read_outputs(model, driver, &mut values, TICKS - 1)?;
            if last.is_some_and(|prior| !exact(&prior, &output)) {
                return Err(format!("MicroDuck plan {index} changed final outputs").into());
            }
            last = Some(output);
        }
        print!("{trial}");
        for time in &times {
            print!("\t{time:.5}");
        }
        println!();
    }
    last.ok_or_else(|| "no MicroDuck sequence was measured".into())
}

fn exact(left: &[f64], right: &[f64]) -> bool {
    left.iter()
        .zip(right)
        .all(|(a, b)| a.to_bits() == b.to_bits())
}

fn read_outputs(
    model: &Model,
    driver: &CudaDriver,
    values: &mut [f64],
    step: u32,
) -> Result<[f64; OUTPUTS]> {
    driver.copy_d2h(values, model.p)?;
    let outputs = model.layout.outputs..model.layout.outputs + OUTPUTS;
    let first = &values[outputs.clone()];
    for (world, lane) in values
        .chunks_exact(model.layout.p as usize)
        .enumerate()
        .skip(1)
    {
        if !exact(first, &lane[outputs.clone()]) {
            return Err(format!("MicroDuck states differ for world {world} at step {step}").into());
        }
    }
    Ok(first.try_into()?)
}

fn record(
    model: &Model,
    driver: &CudaDriver,
    stream: CUstream,
    actions: CUdeviceptr,
    expected: [f64; OUTPUTS],
    prefix_reset: Option<&CudaGraph<'_>>,
) -> Result<(Vec<u8>, Vec<u8>)> {
    let mut full = Vec::new();
    let mut state = Vec::new();
    let width = model.layout.p as usize;
    let mut values = vec![0.0; sized_batch(model.worlds, width)?];
    for step in 0..TICKS {
        if let Some(reset) = prefix_reset {
            // Replay every prefix from the same state. The launch bound applies
            // only to the fused entry, so checking the tick entry would miss it.
            run_graph(driver, reset, stream)?;
            let args = model.sequence_arguments(actions, step + 1, model.status);
            let stage = kernel(model.sequence, model.worlds, &args, &[]);
            let prefix = unsafe { driver.build_graph(&[stage])? };
            run_graph(driver, &prefix, stream)?;
            model.check_status(driver, 0, model.worlds as usize)?;
        } else {
            let address = action_at(actions, model.worlds, step)?;
            let tick = model.tick(
                driver,
                f64::from(step + 1) * 0.005,
                model.worlds,
                Some(address),
            )?;
            run_graph(driver, &tick, stream)?;
            model.check_status(driver, 1, model.worlds as usize)?;
        }
        let first = read_outputs(model, driver, &mut values, step)?;
        if step + 1 == TICKS && !exact(&first, &expected) {
            return Err("MicroDuck tick and sequence graphs produced different states".into());
        }
        full.extend(first.iter().flat_map(|&value| (value as f32).to_le_bytes()));
        state.extend(
            first[..STATE]
                .iter()
                .flat_map(|&value| (value as f32).to_le_bytes()),
        );
    }
    Ok((full, state))
}

/// Record actual resources, then list stricter bounds worth compiling.
/// The partition and allocation geometry are estimates for modern NVIDIA
/// SMs. The driver supplies actual compiled occupancy on every build.
fn launch_report(model: &Model, driver: &CudaDriver) -> Result<String> {
    let sm = driver.sm_limits()?;
    let kernel = driver.kernel_resources(model.sequence)?;
    let multiprocessors = driver.multiprocessor_count()?;
    if sm.warp_size != BLOCK || multiprocessors == 0 {
        return Err("expected a CUDA device with 32-thread warps".into());
    }
    let resident = driver.resident_blocks(model.sequence, BLOCK)? / u64::from(multiprocessors);
    let limits = LaunchLimits {
        multiprocessors,
        warp_size: sm.warp_size,
        warps_per_sm: sm.threads / sm.warp_size,
        blocks_per_sm: sm.blocks,
        registers_per_sm: sm.registers,
        register_partitions: 4,
        registers_per_thread: 255,
        register_granularity: 8,
        shared_bytes_per_sm: sm.shared_bytes,
    };
    let shape = LaunchShape {
        blocks: model.worlds,
        threads: BLOCK,
        shared_bytes: kernel
            .shared_bytes_per_block
            .checked_next_multiple_of(128)
            .and_then(|size| size.checked_add(sm.reserved_bytes_per_block))
            .ok_or("shared memory charge overflow")?,
        default_registers: kernel.registers_per_thread,
    };
    let mut report = format!(
        "{}\t{}\t{}\t{resident}\n",
        kernel.registers_per_thread, kernel.shared_bytes_per_block, kernel.local_bytes_per_thread,
    );
    for bound in launch_bounds_candidates(limits, shape)
        .into_iter()
        .flatten()
    {
        if u64::from(bound) > resident {
            report.push_str(&format!("{bound}\n"));
        }
    }
    Ok(report)
}

fn main() -> Result<()> {
    const USAGE: &str = "usage: microduck_free CUBIN MODEL COMMANDS WORLDS FULL_TRACE STATE_TRACE [--compare-fusion|--calibrate-launch]";
    let arguments: Vec<_> = std::env::args_os().skip(1).collect();
    let [
        cubin,
        model,
        commands,
        worlds,
        full_trace,
        state_trace,
        options @ ..,
    ] = arguments.as_slice()
    else {
        return Err(USAGE.into());
    };
    let (sizes, launch_calibration) = match options {
        [] => (&CHUNKS[..1], false),
        [flag] if flag == "--compare-fusion" => (&CHUNKS[..], false),
        [flag] if flag == "--calibrate-launch" => (&CHUNKS[..1], true),
        _ => return Err(USAGE.into()),
    };
    let mut plans = sizes
        .iter()
        .copied()
        .map(uniform)
        .collect::<Result<Vec<_>>>()?;
    let status_slots = plans
        .iter()
        .map(|plan| plan.spans().len())
        .max()
        .ok_or("missing sequence")?;
    let worlds = worlds
        .to_str()
        .ok_or("invalid world count")?
        .parse::<u32>()?;
    let name = model.to_str().ok_or("invalid MicroDuck model name")?;
    let device = CudaDriver::new()?;
    let model = Model::load(&device, Path::new(cubin), name, worlds, status_slots)?;
    let actions = read_actions(&device, Path::new(commands), worlds)?;
    let stream = device.stream_create()?;
    let reset = model.reset(&device)?;
    run_graph(&device, &reset, stream)?;
    model.check_status(&device, 0, model.worlds as usize)?;
    check_contact_guard(&model, &device, stream)?;
    if sizes.len() > 1 {
        let choice = calibrate(&model, &device, &reset, actions, stream)?;
        fs::write(
            Path::new(state_trace).with_extension("plan"),
            format!("{} ns {:?}\n", choice.duration_ns(), choice.spans()),
        )?;
        plans.push(choice);
    }
    let expected = time_sequence(&model, &device, &reset, actions, &plans, stream)?;
    run_graph(&device, &reset, stream)?;
    let (full, state) = record(
        &model,
        &device,
        stream,
        actions,
        expected,
        launch_calibration.then_some(&reset),
    )?;
    if launch_calibration {
        fs::write(
            Path::new(state_trace).with_extension("bounds"),
            launch_report(&model, &device)?,
        )?;
    }
    fs::write(full_trace, full)?;
    fs::write(state_trace, state)?;
    device.stream_destroy(stream)?;
    Ok(())
}

#[test]
fn fusion_spans_cover_the_trace_once_in_order() {
    for ticks in CHUNKS {
        let plan = uniform(ticks).unwrap();
        assert_eq!(plan.spans().len(), (TICKS / ticks) as usize);
        assert!(plan.spans().iter().cloned().flatten().eq(0..TICKS as usize));
    }
    assert!(uniform(5).is_err());
    assert!(uniform(0).is_err());
}

#[test]
fn time_major_action_address_accounts_for_every_world() -> Result<()> {
    assert_eq!(action_at(64, 3, 4)?, 64 + 4 * 3 * 15 * 8);
    assert!(action_at(64, 3, TICKS).is_err());
    assert!(action_at(u64::MAX, 3, 1).is_err());
    Ok(())
}
