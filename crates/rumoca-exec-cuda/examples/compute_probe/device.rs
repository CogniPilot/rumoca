// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Synchronized host costs. Keep allocation, graph construction, and validation out of samples.

use super::{
    Result, cases,
    measure::{self, OFFSET, SCALE},
    topology::Cpu,
};
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use std::{
    fs::{self, File},
    io::Write,
    num::NonZeroUsize,
    path::Path,
    time::Instant,
};

pub(super) struct Device<'a> {
    pub driver: &'a CudaDriver,
    kernel: CUfunction,
    pub input: CUdeviceptr,
    pub output: CUdeviceptr,
    pub stream: CUstream,
    pub capacity: usize,
}

impl<'a> Device<'a> {
    pub fn graph(&self, n: usize, depth: usize, reverse: bool) -> Result<CudaGraph<'a>> {
        if !(1..=self.capacity).contains(&n) || !(1..=128).contains(&depth) {
            return Err("map exceeds allocated shape".into());
        }
        let (src, dst) = if reverse {
            (self.output, self.input)
        } else {
            (self.input, self.output)
        };
        let args = [
            Arg::Address(src),
            Arg::Address(dst),
            Arg::Unsigned(n.try_into()?),
            Arg::Float64(SCALE),
            Arg::Float64(OFFSET),
            Arg::Float64(depth as f64),
        ];
        let stage = CudaKernelStage {
            function: self.kernel,
            grid: [(n as u32).div_ceil(128), 1, 1],
            block: [128, 1, 1],
            shared_bytes: 0,
            arguments: &args,
            predecessors: &[],
        };
        // SAFETY: the binary64 probe binding fixes the six argument types. Each
        // thread touches one slot of the two distinct capacity-checked buffers.
        Ok(unsafe { self.driver.build_kernel_graph(&[stage])? })
    }

    pub fn run(&self, graph: &CudaGraph<'_>) -> Result<()> {
        // SAFETY: caller owns the stream and both allocations through completion.
        unsafe {
            graph.enqueue(self.stream)?;
        }
        self.driver.stream_synchronize(self.stream)?;
        Ok(())
    }

    fn maps(&self, cpu: &Cpu, rounds: u32, log: &mut impl Write) -> Result<()> {
        let id = cpu.id;
        for (n, depth) in cases::maps() {
            let graph = self.graph(n, depth, false)?;
            let input = measure::inputs(n);
            let mut expected = vec![f64::NAN; n];
            let mut actual = expected.clone();
            measure::cpu_map(&input, &mut expected, depth)?;
            self.driver.copy_h2d(self.input, &input)?;
            self.driver.copy_h2d(self.output, &actual)?;
            self.run(&graph)?;
            self.driver.copy_d2h(&mut actual, self.output)?;
            compare(&expected, &actual)?;
            for r in 1..=rounds {
                let start = Instant::now();
                self.run(&graph)?;
                let ns = start.elapsed().as_nanos();
                writeln!(log, "gpu_map\t{id}\t{id}\t{}\t{depth}\t{r}\t1\t{ns}", 8 * n)?;
            }
        }
        log.flush()?;
        Ok(())
    }
}

pub(super) fn compare(expected: &[f64], actual: &[f64]) -> Result<()> {
    if expected.len() != actual.len() {
        return Err("map result length changed".into());
    }
    for (i, (&x, &y)) in expected.iter().zip(actual).enumerate() {
        if !x.is_finite() || x.to_bits() != y.to_bits() {
            return Err(format!("binary64 map mismatch at item {i}: expected {x}, got {y}").into());
        }
    }
    Ok(())
}

fn transfer(
    driver: &CudaDriver,
    ptr: CUdeviceptr,
    buffer: &mut [u8],
    upload: bool,
) -> Result<u128> {
    let start = Instant::now();
    if upload {
        driver.copy_bytes_h2d(ptr, buffer)?;
    } else {
        driver.copy_bytes_d2h(buffer, ptr)?;
    }
    driver.synchronize()?;
    Ok(start.elapsed().as_nanos())
}

fn links(driver: &CudaDriver, cpu: &Cpu, rounds: u32, log: &mut impl Write) -> Result<()> {
    let id = cpu.id;
    let sizes = cases::transfers();
    let max = *sizes.iter().max().ok_or("empty transfer suite")?;
    let ptr = driver.alloc_bytes(max)?;
    let mut pinned = driver.pinned_bytes(NonZeroUsize::new(max).ok_or("empty transfer")?)?;
    let mut pageable = vec![0u8; max];
    let mut meta = File::create_new("link.tsv")?;
    writeln!(meta, "round\tbytes\tpcie_speed\tpcie_width\tempty_sync_ns")?;
    let (domain, bus, slot) = driver.pci_address()?;
    let sys = format!("/sys/bus/pci/devices/{domain:04x}:{bus:02x}:{slot:02x}.0");
    let value = |key: &str| {
        fs::read_to_string(Path::new(&sys).join(key))
            .unwrap_or_else(|_| "unknown".into())
            .trim()
            .to_owned()
    };
    for n in sizes {
        for (i, b) in pageable[..n].iter_mut().enumerate() {
            *b = (i * 31 + 19) as u8;
        }
        let locked = &mut pinned.as_mut()[..n];
        locked.fill(0);
        transfer(driver, ptr, &mut pageable[..n], true)?;
        transfer(driver, ptr, locked, false)?;
        if locked != &pageable[..n] {
            return Err("pageable upload or pinned download failed".into());
        }
        for b in &mut *locked {
            *b = !*b;
        }
        transfer(driver, ptr, locked, true)?;
        transfer(driver, ptr, &mut pageable[..n], false)?;
        if locked != &pageable[..n] {
            return Err("pinned upload or pageable download failed".into());
        }
        for round in 1..=rounds {
            let start = Instant::now();
            driver.synchronize()?;
            let empty = start.elapsed().as_nanos();
            let mut modes = [
                ("upload", true, false),
                ("download", false, false),
                ("pinned_upload", true, true),
                ("pinned_download", false, true),
            ];
            cases::mix(&mut modes, (n as u64).wrapping_add(u64::from(round) * 1951));
            for (name, up, locked) in modes {
                let buffer = if locked {
                    pinned.as_mut()
                } else {
                    &mut pageable
                };
                let ns = transfer(driver, ptr, &mut buffer[..n], up)?;
                writeln!(log, "{name}\t{id}\t{id}\t{n}\t0\t{round}\t1\t{ns}")?;
            }
            writeln!(
                meta,
                "{round}\t{n}\t{}\t{}\t{empty}",
                value("current_link_speed"),
                value("current_link_width")
            )?;
        }
        if !pageable[..n]
            .iter()
            .enumerate()
            .all(|(i, &b)| b == !((i * 31 + 19) as u8))
            || pinned.as_mut()[..n] != pageable[..n]
        {
            return Err("host and device transfer contents differ".into());
        }
    }
    driver.free(ptr)?;
    log.flush()?;
    Ok(())
}

fn metadata(d: &CudaDriver, kernel: CUfunction) -> Result<()> {
    let cc = d.compute_capability()?;
    let (domain, bus, slot) = d.pci_address()?;
    let resources = d.kernel_resources(kernel)?;
    let mut out = File::create_new("accelerator.tsv")?;
    for (key, value) in [
        ("major", cc.0),
        ("minor", cc.1),
        ("sm", d.multiprocessor_count()?),
        ("domain", domain),
        ("bus", bus),
        ("slot", slot),
        ("l2", d.l2_cache_bytes()?),
        ("resident", d.resident_blocks(kernel, 128)?.try_into()?),
        ("registers", resources.registers_per_thread),
        ("local", resources.local_bytes_per_thread),
    ] {
        writeln!(out, "{key}\t{value}")?;
    }
    Ok(())
}

pub(crate) fn with_device(path: &Path, run: impl FnOnce(&Device<'_>) -> Result<()>) -> Result<()> {
    let driver = CudaDriver::new()?;
    let module = driver.load_cubin(path)?;
    let kernel = driver.get_function(module, "rumoca_map64")?;
    metadata(&driver, kernel)?;
    let capacity = cases::maps()
        .iter()
        .map(|x| x.0)
        .max()
        .ok_or("empty maps")?;
    let dev = Device {
        driver: &driver,
        kernel,
        capacity,
        stream: driver.stream_create()?,
        input: driver.alloc::<f64>(capacity)?,
        output: driver.alloc::<f64>(capacity)?,
    };
    run(&dev)?;
    driver.stream_destroy(dev.stream)?;
    driver.free(dev.output)?;
    driver.free(dev.input)?;
    Ok(())
}

pub(crate) fn capture(cpu: &Cpu, rounds: u32, log: &mut impl Write) -> Result<()> {
    with_device(Path::new("cuda/probe.cubin"), |dev| {
        links(dev.driver, cpu, rounds, log)?;
        dev.maps(cpu, rounds, log)
    })
}
