//! Bind the one-warp inertia solve at its two resident launch boundaries.

use super::{
    Arg, Buffers, DOFS, Kernel, Layout, MASS_ENTRIES, Result, STATE, STEPS, Stage, WORD,
    build_graph, check_outputs, euler, field_names, inertia_abi, init_state, load_constants,
    read_reference, read_samples, upload_inputs,
};
use rumoca_exec_cuda::{CUdeviceptr, CUstream, CudaDriver, CudaGraph, CudaKernelStage};
use std::{
    fs::File,
    io::{BufReader, Seek, SeekFrom},
    path::Path,
    time::Duration,
};

mod publication;

pub(crate) use publication::compare_factors;

const INPUTS: Layout = &[("constraint_mass_acceleration", DOFS)];
const OUTPUTS: Layout = &[("qacc_smooth", DOFS), ("step_acceleration", DOFS)];
const STATUS: Layout = &[("smooth_inertia_status", 1), ("damped_inertia_status", 1)];
const PINNED_ENTRY: &str = inertia_abi::ENTRY;

#[derive(Clone, Copy)]
pub(crate) enum Abi {
    Resident,
    Pinned,
}

pub(crate) struct Trace {
    inputs: BufReader<File>,
    outputs: BufReader<File>,
}

impl Trace {
    pub(crate) fn open(
        root: &Path,
        manifest: &serde_json::Value,
        worlds: usize,
    ) -> Result<Option<Self>> {
        match (
            manifest.get("inertia_inputs"),
            manifest.get("inertia_outputs"),
        ) {
            (None, None) => Ok(None),
            (Some(inputs), Some(outputs))
                if *inputs == field_names(INPUTS)? && *outputs == field_names(OUTPUTS)? =>
            {
                Ok(Some(Self {
                    inputs: read_samples(root, "inertia-inputs.bin", INPUTS, worlds)?,
                    outputs: read_samples(root, "inertia-outputs.bin", OUTPUTS, worlds)?,
                }))
            }
            _ => Err("unexpected SONIC 089 inertia archive layout".into()),
        }
    }

    pub(crate) fn upload(&mut self, driver: &CudaDriver, buffers: &Buffers) -> Result<()> {
        upload_inputs(driver, buffers, &mut self.inputs, INPUTS)
    }

    pub(crate) fn check(
        &mut self,
        driver: &CudaDriver,
        buffers: &Buffers,
        step: usize,
    ) -> Result<usize> {
        for &(field, _) in STATUS {
            let mut status = vec![0; WORD * buffers.worlds];
            driver.copy_bytes_d2h(&mut status, buffers[field])?;
            let (words, _) = status.as_chunks::<WORD>();
            let failed = words
                .iter()
                .copied()
                .map(i32::from_le_bytes)
                .enumerate()
                .find(|(_, pivot)| *pivot != 0);
            if let Some((world, pivot)) = failed {
                return Err(
                    format!("{field} failed at step {step}, world {world}, pivot {pivot}").into(),
                );
            }
        }
        check_outputs(driver, buffers, &mut self.outputs, step, OUTPUTS)
    }
}

pub(crate) fn load_buffers(driver: &CudaDriver, root: &Path, buffers: &mut Buffers) -> Result<()> {
    load_values(driver, root, buffers)?;
    init_state(driver, STATUS, buffers)
}

fn load_values(driver: &CudaDriver, root: &Path, buffers: &mut Buffers) -> Result<()> {
    load_constants(driver, root, &[("inertia_gather", DOFS * DOFS)], buffers)?;
    for layout in [INPUTS, &OUTPUTS[..1]] {
        init_state(driver, layout, buffers)?;
    }
    Ok(())
}

struct CapturedInput {
    file: BufReader<File>,
    cells_per_step: usize,
    cells_before_field: usize,
    field: Layout,
}

impl CapturedInput {
    fn open(root: &Path, file: &str, layout: Layout, name: &str, worlds: usize) -> Result<Self> {
        let position = layout
            .iter()
            .position(|&(field, _)| field == name)
            .ok_or_else(|| format!("missing {name} in {file} layout"))?;
        Ok(Self {
            file: read_samples(root, file, layout, worlds)?,
            cells_per_step: layout.iter().map(|&(_, cells)| cells).sum(),
            cells_before_field: layout[..position].iter().map(|&(_, cells)| cells).sum(),
            field: &layout[position..=position],
        })
    }

    fn upload(&mut self, driver: &CudaDriver, buffers: &Buffers, step: usize) -> Result<()> {
        let offset = (step * self.cells_per_step + self.cells_before_field) * WORD * buffers.worlds;
        self.file.seek(SeekFrom::Start(offset as u64))?;
        upload_inputs(driver, buffers, &mut self.file, self.field)
    }
}

struct ReplayInputs {
    trace: Trace,
    sources: [CapturedInput; 3],
    buffers: Buffers,
}

impl ReplayInputs {
    fn new(driver: &CudaDriver, archive: &Path, abi: Abi) -> Result<Self> {
        let reference = read_reference(archive)?;
        let worlds = reference.worlds;
        let trace = reference
            .inertia
            .ok_or("inertia-only replay requires a captured inertia trace")?;
        let mut buffers = Buffers::new(worlds);
        match abi {
            Abi::Resident => load_buffers(driver, archive, &mut buffers)?,
            Abi::Pinned => load_values(driver, archive, &mut buffers)?,
        }
        init_state(
            driver,
            &[
                ("M", MASS_ENTRIES),
                ("damped_mass", MASS_ENTRIES),
                ("qfrc_smooth", DOFS),
                ("step_acceleration", DOFS),
            ],
            &mut buffers,
        )?;
        let sources = [
            CapturedInput::open(archive, "samples.bin", STATE, "M", worlds)?,
            CapturedInput::open(
                archive,
                "force-outputs.bin",
                super::resident::FORCE_OUTPUTS,
                "qfrc_smooth",
                worlds,
            )?,
            CapturedInput::open(
                archive,
                "euler-outputs.bin",
                euler::OUTPUTS,
                "damped_mass",
                worlds,
            )?,
        ];
        Ok(Self {
            trace,
            sources,
            buffers,
        })
    }

    fn upload(&mut self, driver: &CudaDriver, step: usize) -> Result<()> {
        for source in &mut self.sources {
            source.upload(driver, &self.buffers, step)?;
        }
        self.trace.upload(driver, &self.buffers)
    }
}

pub(crate) fn replay(cubins: &Path, archive: &Path, abi: Abi) -> Result<()> {
    let driver = CudaDriver::new()?;
    let mut inputs = ReplayInputs::new(&driver, archive, abi)?;
    let graph = match abi {
        Abi::Resident => build_graph(&driver, cubins, &schedule(&inputs.buffers))?,
        Abi::Pinned => bind_pinned_graph(
            &driver,
            &cubins.join("inertia_abi.cubin"),
            PINNED_ENTRY,
            &inputs.buffers,
            [None; 2],
        )?,
    };
    let mut compared = 0;
    for step in 0..STEPS {
        inputs.upload(&driver, step)?;
        // Establish the graph on the first snapshot before measuring the remaining launches.
        let launches = if step == 0 { 3 } else { 1 };
        for _ in 0..launches {
            unsafe { graph.enqueue(CUstream::null())? };
            driver.synchronize()?;
        }
        compared += match abi {
            Abi::Resident => inputs.trace.check(&driver, &inputs.buffers, step)?,
            Abi::Pinned => check_outputs(
                &driver,
                &inputs.buffers,
                &mut inputs.trace.outputs,
                step,
                OUTPUTS,
            )?,
        };
    }
    println!(
        "SONIC 089 CUDA inertia: {compared} bitwise values over {} worlds × {STEPS} snapshots",
        inputs.buffers.worlds
    );
    Ok(())
}

#[derive(Clone, Copy)]
struct FactorOutput {
    data: CUdeviceptr,
    columns: usize,
}

fn pinned_kernels(
    driver: &CudaDriver,
    buffers: &Buffers,
    factors: [Option<FactorOutput>; 2],
    shared_bytes: u32,
) -> Result<[Kernel; 2]> {
    let abi = inertia_abi::InertiaAbi::new(driver)?;
    let worlds = buffers.worlds;
    let launch = |mass, rhs, output, factor: Option<FactorOutput>| Kernel {
        independent_rows: None,
        module: "inertia_abi",
        symbol: PINNED_ENTRY,
        grid: worlds as u32,
        block: inertia_abi::LANES,
        shared_bytes,
        arguments: abi.arguments(
            worlds,
            inertia_abi::Solve {
                gather: buffers["inertia_gather"],
                mass: buffers[mass],
                rhs: buffers[rhs],
                output: buffers[output],
            },
            factor.map(|factor| (factor.data, factor.columns)),
        ),
    };
    Ok([
        launch("M", "qfrc_smooth", "qacc_smooth", factors[0]),
        launch(
            "damped_mass",
            "constraint_mass_acceleration",
            "step_acceleration",
            factors[1],
        ),
    ])
}

fn bind_pinned_graph<'device>(
    driver: &'device CudaDriver,
    cubin: &Path,
    symbol: &str,
    buffers: &Buffers,
    factors: [Option<FactorOutput>; 2],
) -> Result<CudaGraph<'device>> {
    let module = driver.load_cubin(cubin)?;
    let function = driver.get_function(module, symbol)?;
    let kernels = pinned_kernels(
        driver,
        buffers,
        factors,
        inertia_abi::shared_bytes(driver, module)?,
    )?;
    let stages = std::array::from_fn::<_, 2, _>(|index| {
        let kernel = &kernels[index];
        let predecessors: &[usize] = if index == 0 { &[] } else { &[0] };
        CudaKernelStage {
            function,
            grid: [kernel.grid, 1, 1],
            block: [kernel.block, 1, 1],
            shared_bytes: kernel.shared_bytes,
            arguments: &kernel.arguments,
            predecessors,
        }
    });
    // Both cubins export the same by-value launch ABI and use this driver's buffers.
    Ok(unsafe { driver.build_kernel_graph(&stages)? })
}

fn median_micros(times: &mut [Duration; STEPS]) -> f64 {
    times.sort_unstable();
    let mid = times.len() / 2;
    (times[mid - 1].as_secs_f64() + times[mid].as_secs_f64()) * 500_000.0
}

pub(crate) fn compare(cubins: &Path, archive: &Path, reference: &Path) -> Result<()> {
    const WARP_ENTRY: &str =
        "_tile_cholesky_factorize_solve_block__locals__kernel_0251819b_cuda_kernel_forward";
    let driver = CudaDriver::new()?;
    let mut inputs = ReplayInputs::new(&driver, archive, Abi::Pinned)?;
    let mut stock_buffers = inputs.buffers.clone();
    for &(field, _) in OUTPUTS {
        stock_buffers.fields.remove(field);
    }
    init_state(&driver, OUTPUTS, &mut stock_buffers)?;
    let graphs = [
        bind_pinned_graph(&driver, reference, WARP_ENTRY, &stock_buffers, [None; 2])?,
        bind_pinned_graph(
            &driver,
            &cubins.join("inertia_abi.cubin"),
            PINNED_ENTRY,
            &inputs.buffers,
            [None; 2],
        )?,
    ];
    let stream = driver.stream_create()?;
    let mut timer = driver.graph_timer()?;
    let mut times = [[Duration::ZERO; STEPS]; 2];
    let mut checked = [0; 2];
    println!("snapshot\twarp_graph_us\trumoca_graph_us");
    for step in 0..STEPS {
        inputs.upload(&driver, step)?;
        if step == 0 {
            for index in [0, 1, 1, 0] {
                // The graphs share input buffers and run sequentially on one stream.
                unsafe { timer.measure(&graphs[index], stream)? };
            }
        }
        for index in [step % 2, 1 - step % 2] {
            times[index][step] = unsafe { timer.measure(&graphs[index], stream)? };
        }
        let offset = inputs.trace.outputs.stream_position()?;
        let engines = [("Warp", &stock_buffers), ("Rumoca", &inputs.buffers)];
        for (index, (name, buffers)) in engines.into_iter().enumerate() {
            inputs.trace.outputs.seek(SeekFrom::Start(offset))?;
            checked[index] +=
                check_outputs(&driver, buffers, &mut inputs.trace.outputs, step, OUTPUTS)
                    .map_err(|error| format!("{name} inertia replay: {error}"))?;
        }
        let micros = times
            .each_ref()
            .map(|trial| trial[step].as_secs_f64() * 1_000_000.0);
        println!("{step}\t{:.3}\t{:.3}", micros[0], micros[1]);
    }
    driver.stream_destroy(stream)?;
    let medians = times.each_mut().map(median_micros);
    println!("median\t{:.3}\t{:.3}", medians[0], medians[1]);
    println!(
        "Bitwise acceleration checks: Warp {}, Rumoca {}",
        checked[0], checked[1]
    );
    Ok(())
}

pub(crate) fn schedule(buffers: &Buffers) -> [Stage; 2] {
    let launch = |names: &[&str]| {
        let mut arguments: Vec<_> = names
            .iter()
            .map(|field| Arg::Address(buffers[field]))
            .collect();
        arguments.push(Arg::Unsigned(buffers.worlds as u32));
        Stage::Kernel(Kernel {
            independent_rows: None,
            module: "inertia",
            symbol: "SonicResidentInertia",
            grid: buffers.worlds as u32,
            block: 32,
            shared_bytes: 30_304,
            arguments,
        })
    };
    [
        launch(&[
            "inertia_gather",
            "M",
            "qfrc_smooth",
            "qacc_smooth",
            "smooth_inertia_status",
        ]),
        launch(&[
            "inertia_gather",
            "damped_mass",
            "constraint_mass_acceleration",
            "step_acceleration",
            "damped_inertia_status",
        ]),
    ]
}
