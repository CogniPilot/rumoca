// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the generated MicroDuck free step with resident actions and state.

#![allow(unsafe_code)]

use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaGraph, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{
    error::Error,
    fs,
    path::Path,
    time::{Duration, Instant},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const TICKS: u32 = 24;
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
    worlds: u32,
}

impl Model {
    fn load(driver: &CudaDriver, cubin: &Path, name: &str, worlds: u32) -> Result<Self> {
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
            status: driver.alloc_bytes(sized_batch(worlds, size_of::<i32>())?)?,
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

    fn sequence<'a>(&self, driver: &'a CudaDriver, actions: CUdeviceptr) -> Result<CudaGraph<'a>> {
        use Arg::{Address, Unsigned};
        let arguments = [
            Address(self.p),
            Unsigned(self.layout.p),
            Address(actions),
            Unsigned(TICKS),
            Unsigned(self.worlds),
            Address(self.status),
        ];
        Ok(unsafe { driver.build_graph(&[kernel(self.sequence, self.worlds, &arguments, &[])])? })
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

    fn check_status(&self, driver: &CudaDriver, expected: i32, count: u32) -> Result<()> {
        let mut values = vec![0; count as usize * size_of::<i32>()];
        driver.copy_bytes_d2h(&mut values, self.status)?;
        for (world, &value) in values.as_chunks::<4>().0.iter().enumerate() {
            let value = i32::from_ne_bytes(value);
            if value != expected {
                return Err(format!("world {world} returned {value}, expected {expected}").into());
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
    for tick in commands.chunks_exact(ACTIONS) {
        for _ in 0..worlds {
            batch.extend_from_slice(tick);
        }
    }
    let device = driver.alloc::<f64>(batch.len())?;
    driver.copy_h2d(device, &batch)?;
    Ok(device)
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
    sequence: &CudaGraph<'_>,
    stream: CUstream,
) -> Result<[f64; OUTPUTS]> {
    let deadline = Instant::now() + Duration::from_millis(250);
    loop {
        run_graph(driver, reset, stream)?;
        run_graph(driver, sequence, stream)?;
        if Instant::now() >= deadline {
            break;
        }
    }
    let mut timer = driver.graph_timer()?;
    for trial in 0..10 {
        run_graph(driver, reset, stream)?;
        model.check_status(driver, 0, model.worlds)?;
        let elapsed = unsafe { timer.measure(sequence, stream)? };
        model.check_status(driver, 0, model.worlds)?;
        println!(
            "{trial}\t{:.5}",
            elapsed.as_secs_f64() * 1e6 / f64::from(TICKS)
        );
    }
    let mut last = [0.0; OUTPUTS];
    driver.copy_d2h(
        &mut last,
        model.p + (model.layout.outputs * size_of::<f64>()) as u64,
    )?;
    Ok(last)
}

fn record(
    model: &Model,
    driver: &CudaDriver,
    stream: CUstream,
    actions: CUdeviceptr,
    expected: [f64; OUTPUTS],
) -> Result<(Vec<u8>, Vec<u8>)> {
    let mut full = Vec::new();
    let mut state = Vec::new();
    let width = model.layout.p as usize;
    let mut values = vec![0.0; sized_batch(model.worlds, width)?];
    let exact = |left: &[f64], right: &[f64]| {
        left.iter()
            .zip(right)
            .all(|(a, b)| a.to_bits() == b.to_bits())
    };
    for step in 0..TICKS {
        let words = u64::from(step) * u64::from(model.worlds) * ACTIONS as u64;
        let address = actions + words * size_of::<f64>() as u64;
        let tick = model.tick(
            driver,
            f64::from(step + 1) * 0.005,
            model.worlds,
            Some(address),
        )?;
        run_graph(driver, &tick, stream)?;
        model.check_status(driver, 1, model.worlds)?;
        driver.copy_d2h(&mut values, model.p)?;
        let outputs = model.layout.outputs..model.layout.outputs + OUTPUTS;
        let first = &values[outputs.clone()];
        for (world, lane) in values.chunks_exact(width).enumerate().skip(1) {
            if !exact(first, &lane[outputs.clone()]) {
                return Err(
                    format!("MicroDuck states differ for world {world} at step {step}").into(),
                );
            }
        }
        if step + 1 == TICKS && !exact(first, &expected) {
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

fn main() -> Result<()> {
    let arguments: Vec<_> = std::env::args_os().skip(1).collect();
    let [cubin, model, commands, worlds, full_trace, state_trace] = arguments.as_slice() else {
        return Err(
            "usage: microduck_free CUBIN MODEL COMMANDS WORLDS FULL_TRACE STATE_TRACE".into(),
        );
    };
    let worlds = worlds
        .to_str()
        .ok_or("invalid world count")?
        .parse::<u32>()?;
    let name = model.to_str().ok_or("invalid MicroDuck model name")?;
    let device = CudaDriver::new()?;
    let model = Model::load(&device, Path::new(cubin), name, worlds)?;
    let actions = read_actions(&device, Path::new(commands), worlds)?;
    let stream = device.stream_create()?;
    let reset = model.reset(&device)?;
    let sequence = model.sequence(&device, actions)?;
    run_graph(&device, &reset, stream)?;
    model.check_status(&device, 0, model.worlds)?;
    check_contact_guard(&model, &device, stream)?;
    let expected = time_sequence(&model, &device, &reset, &sequence, stream)?;
    run_graph(&device, &reset, stream)?;
    let (full, state) = record(&model, &device, stream, actions, expected)?;
    fs::write(full_trace, full)?;
    fs::write(state_trace, state)?;
    device.stream_destroy(stream)?;
    Ok(())
}
