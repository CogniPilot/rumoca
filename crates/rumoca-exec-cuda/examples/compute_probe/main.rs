// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Observe generated Modelica work on the CUDA device used for deployment.

#![allow(unsafe_code)]

mod design;

use clap::Parser;
use design::{SHAPES, Work, suite};
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUstream, CudaDriver, CudaGraph, CudaGraphTimer,
    CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{
    error::Error,
    fs::{self, File},
    io::{BufWriter, Write},
    path::{Path, PathBuf},
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

#[derive(Parser)]
enum Args {
    /// Resolve logical CUDA device zero without launching a kernel.
    Pci,
    Device {
        dir: PathBuf,
    },
    Measure {
        dir: PathBuf,
        #[arg(value_parser = clap::value_parser!(u32).range(3..=99))]
        repeats: u32,
    },
}

struct Probe<'a> {
    driver: &'a CudaDriver,
    kernel: CUfunction,
    stream: CUstream,
    sm: u32,
    input: CUdeviceptr,
    output: CUdeviceptr,
}

struct Candidate<'a> {
    graph: CudaGraph<'a>,
    threads: u32,
    lanes: u32,
    resident: u64,
    copies: usize,
}

impl<'a> Probe<'a> {
    fn build(&self, work: Work, lanes: u32, threads: u32) -> Result<Candidate<'a>> {
        let blocks = work.groups.div_ceil(threads / lanes);
        let args = [
            Arg::Address(self.input),
            Arg::Address(self.output),
            Arg::Unsigned(work.groups),
            Arg::Unsigned(work.points),
            Arg::Unsigned(lanes),
            Arg::Float32(0.9999),
            Arg::Float32(0.0002),
            Arg::Float32(work.depth as f32),
        ];
        // Match repeat counts within a workload. CUDA event resolution
        // otherwise dominates the measurement of the shortest grids.
        let copies = work.copies();
        let indices: Vec<_> = (0..copies).collect();
        let stages = (0..copies)
            .map(|i| CudaKernelStage {
                function: self.kernel,
                grid: [blocks, 1, 1],
                block: [threads, 1, 1],
                arguments: &args,
                shared_bytes: 0,
                predecessors: &indices[i.saturating_sub(1)..i],
            })
            .collect::<Vec<_>>();
        // SAFETY: probe.cu.jinja fixes the argument ABI. Each point writes
        // only its own slot and consecutive launches are ordered.
        let graph = unsafe { self.driver.build_kernel_graph(&stages) }?;
        let resident = self.driver.resident_blocks(self.kernel, threads)? / u64::from(self.sm);
        Ok(Candidate {
            graph,
            threads,
            lanes,
            resident,
            copies,
        })
    }

    fn check(&self, work: Work, shapes: &[Candidate<'_>]) -> Result<()> {
        let mut out = vec![f32::NAN; work.items()];
        let mut reference = None;
        for shape in shapes {
            out.fill(f32::NAN);
            self.driver.copy_h2d(self.output, &out)?;
            // SAFETY: the context, buffers, graph and stream are live. Wait before reading.
            unsafe {
                shape.graph.enqueue(self.stream)?;
            }
            self.driver.stream_synchronize(self.stream)?;
            self.driver.copy_d2h(&mut out, self.output)?;
            if !out.iter().all(|x| x.is_finite()) {
                return Err("incomplete or invalid calibration output".into());
            }
            let expected = reference.get_or_insert_with(|| out.clone());
            if !out
                .iter()
                .zip(expected.iter())
                .all(|(x, y)| x.to_bits() == y.to_bits())
            {
                return Err("candidate changed the generated probe output".into());
            }
        }
        Ok(())
    }

    fn measure(&self, shape: &Candidate<'_>, timer: &mut CudaGraphTimer<'_>) -> Result<u128> {
        // SAFETY: same stream and live buffers as the checked warmup.
        let elapsed = unsafe { timer.measure(&shape.graph, self.stream)? };
        if elapsed.is_zero() {
            return Err("zero elapsed CUDA event interval".into());
        }
        Ok(elapsed.as_nanos())
    }

    fn sample(
        &self,
        work: Work,
        index: usize,
        rounds: u32,
        timer: &mut CudaGraphTimer<'_>,
        log: &mut impl Write,
    ) -> Result<()> {
        let shapes = SHAPES
            .iter()
            .map(|&(l, b)| self.build(work, l, b))
            .collect::<Result<Vec<_>>>()?;
        self.check(work, &shapes)?;
        for round in 0..rounds {
            for i in 0..shapes.len() {
                let j = (i + index + round as usize) % shapes.len();
                let shape = &shapes[j];
                let elapsed_ns = self.measure(shape, timer)?;
                writeln!(
                    log,
                    "{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
                    work.groups,
                    work.points,
                    work.depth,
                    shape.lanes,
                    shape.threads,
                    shape.resident,
                    round,
                    i,
                    shape.copies,
                    elapsed_ns
                )?;
            }
        }
        Ok(())
    }
}

fn capture(driver: &CudaDriver, dir: &Path, repeats: u32) -> Result<()> {
    let cubin = driver.load_cubin(&dir.join("probe.cubin"))?;
    let kernel = driver.get_function(cubin, "rumoca_compute_probe")?;
    let resources = driver.kernel_resources(kernel)?;
    let sm = driver.multiprocessor_count()?;
    let limits = driver.sm_limits()?;
    let mut meta = File::create_new(dir.join("hardware.tsv"))?;
    for (key, value) in [
        ("sm", sm),
        ("warp_size", limits.warp_size),
        ("warps_per_sm", limits.threads / limits.warp_size),
        ("blocks_per_sm", limits.blocks),
        ("registers_per_sm", limits.registers),
        ("shared_per_sm", limits.shared_bytes),
        ("reserved_shared", limits.reserved_bytes_per_block),
        ("registers", resources.registers_per_thread),
        ("shared", resources.shared_bytes_per_block),
        ("local", resources.local_bytes_per_thread),
        ("repeats", repeats),
    ] {
        writeln!(meta, "{key}\t{value}")?;
    }
    let cases = suite();
    let cap = cases.iter().map(|w| w.items()).max().ok_or("empty suite")?;
    let input = driver.alloc::<f32>(cap)?;
    let output = driver.alloc::<f32>(cap)?;
    let data = (0..cap)
        .map(|i| ((i * 31) % 8191) as f32 / 8192.)
        .collect::<Vec<_>>();
    driver.copy_h2d(input, &data)?;
    let stream = driver.stream_create()?;
    let probe = Probe {
        driver,
        kernel,
        stream,
        sm,
        input,
        output,
    };
    let mut timer = driver.graph_timer()?;
    let mut log = BufWriter::new(File::create_new(dir.join("measurements.tsv"))?);
    writeln!(
        log,
        "groups\tpoints\tdepth\tlanes\tthreads\tresident\tround\tposition\tcopies\telapsed_ns"
    )?;
    for (i, work) in cases.iter().enumerate() {
        probe.sample(*work, i, repeats, &mut timer, &mut log)?;
    }
    log.flush()?;
    driver.stream_destroy(stream)?;
    driver.free(output)?;
    driver.free(input)?;
    println!(
        "{} CUDA grids, {} legal schedules each, {repeats} rounds",
        cases.len(),
        SHAPES.len()
    );
    Ok(())
}

fn main() -> Result<()> {
    let args = Args::parse();
    let device = CudaDriver::new()?;
    let (major, minor) = device.compute_capability()?;
    let arch = format!("sm_{major}{minor}");
    match args {
        Args::Pci => {
            let (domain, bus, slot) = device.pci_address()?;
            println!("{domain:08x}:{bus:02x}:{slot:02x}.0");
            Ok(())
        }
        Args::Device { dir } => {
            writeln!(File::create_new(dir.join("architecture"))?, "{arch}")?;
            Ok(())
        }
        Args::Measure { dir, repeats } => {
            if fs::read_to_string(dir.join("architecture"))?.trim() != arch {
                return Err("device architecture changed since calibration build".into());
            }
            capture(&device, &dir, repeats)
        }
    }
}
