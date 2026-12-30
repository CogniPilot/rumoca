// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Resolve logical CUDA device zero once and pin all participants to its UUID.

#[cfg(test)]
mod tests;

use anyhow::{Context, Result, bail, ensure};
use sha2::{Digest, Sha256};
use std::{
    env, fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(serde::Serialize, Clone, Debug)]
pub(super) struct Machine {
    #[serde(skip_serializing)]
    pub(super) uuid: String,
    device_sha256: String,
    pub(super) name: String,
    pub(super) arch: String,
    pub(super) memory_mib: usize,
    driver: String,
    nvcc: String,
    power_limit_w: Option<f64>,
    initial_power_w: Option<f64>,
    initial_temp_c: Option<u32>,
    initial_graphics_mhz: Option<u32>,
    initial_memory_mhz: Option<u32>,
    initial_free_mib: Option<usize>,
    host: Host,
}

#[derive(serde::Serialize, Clone, Debug)]
struct Host {
    platform: String,
    cpu: Option<String>,
    cpu_affinity: Option<String>,
    memory: Option<String>,
    rustc: String,
    gcc: Option<String>,
}

fn output(command: &mut Command) -> Result<String> {
    let result = command
        .output()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(
        result.status.success(),
        "{command:?} exited with {}. {}",
        result.status,
        String::from_utf8_lossy(&result.stderr).trim()
    );
    Ok(String::from_utf8(result.stdout)?.trim().to_owned())
}

fn proc_field(file: &str, field: &str) -> Option<String> {
    fs::read_to_string(file).ok()?.lines().find_map(|line| {
        let (key, value) = line.split_once(':')?;
        (key.trim() == field).then(|| value.trim().to_owned())
    })
}

fn host() -> Result<Host> {
    Ok(Host {
        platform: format!("{}-{}", env::consts::OS, env::consts::ARCH),
        cpu: proc_field("/proc/cpuinfo", "model name"),
        cpu_affinity: proc_field("/proc/self/status", "Cpus_allowed_list"),
        memory: proc_field("/proc/meminfo", "MemTotal"),
        rustc: output(Command::new("rustc").arg("--version"))?,
        gcc: output(Command::new("gcc").args(["-dumpfullversion", "-dumpversion"])).ok(),
    })
}

pub(super) fn nvcc() -> Result<PathBuf> {
    let name = env::var_os("NVCC").unwrap_or_else(|| "nvcc".into());
    let path = Path::new(&name);
    let candidate = if path.components().count() > 1 {
        path.to_path_buf()
    } else {
        env::split_paths(&env::var_os("PATH").unwrap_or_default())
            .map(|dir| dir.join(path))
            .find(|path| path.is_file())
            .context("set NVCC to a CUDA toolkit nvcc executable or add it to PATH")?
    };
    candidate
        .canonicalize()
        .with_context(|| format!("resolve CUDA compiler {}", candidate.display()))
}

fn pci_address() -> Result<String> {
    output(Command::new("cargo").current_dir(crate::repo_root()).args([
        "run", "--quiet", "--locked", "--profile", "msl-fast", "-p",
        "rumoca-exec-cuda", "--example", "compute_probe", "--", "pci"
    ]))
    .context("cannot resolve CUDA ordinal 0. Set CUDA_VISIBLE_DEVICES to one GPU UUID from nvidia-smi -L")
}

fn select_uuid<'a>(
    devices: &'a str,
    visible: Option<&str>,
    pci: impl FnOnce() -> Result<String>,
) -> Result<&'a str> {
    let first = visible.map(|list| list.split(',').next().unwrap_or_default().trim());
    let rows: Vec<_> = devices
        .lines()
        .filter_map(|line| {
            let (uuid, bus) = line.split_once(',')?;
            let uuid = uuid.trim();
            uuid.starts_with("GPU-").then_some((uuid, bus.trim()))
        })
        .collect();
    ensure!(!rows.is_empty(), "nvidia-smi found no GPU UUIDs");
    let selector = first.unwrap_or("0");
    let mut candidates = rows.iter().filter(|(uuid, _)| uuid.starts_with(selector));
    if selector.starts_with("GPU-") && selector.len() > 4 {
        let (uuid, _) = candidates
            .next()
            .context("CUDA_VISIBLE_DEVICES GPU UUID not found by nvidia-smi")?;
        ensure!(
            candidates.next().is_none(),
            "ambiguous CUDA_VISIBLE_DEVICES prefix. Supply one complete GPU UUID"
        );
        return Ok(uuid);
    }
    let ordinal = selector
        .parse::<usize>()
        .context("CUDA_VISIBLE_DEVICES must start with a GPU UUID or nonnegative CUDA ordinal")?;
    if rows.len() == 1 {
        ensure!(
            ordinal == 0,
            "only one GPU is visible. Set CUDA_VISIBLE_DEVICES to 0 or its UUID"
        );
        return Ok(rows[0].0);
    }
    // nvidia-smi ordinals are not CUDA ordinals. Let the driver apply
    // CUDA_DEVICE_ORDER, the visibility mask and any container remapping.
    let address = pci()?;
    let mut matches = rows
        .iter()
        .filter(|(_, bus)| bus.eq_ignore_ascii_case(&address));
    let (uuid, _) = matches
        .next()
        .context("logical CUDA device 0 does not match any nvidia-smi PCI address")?;
    ensure!(
        matches.next().is_none(),
        "ambiguous GPU PCI address. Supply a complete GPU UUID"
    );
    Ok(uuid)
}

pub(in crate::benchmark_cmd) fn device_uuid() -> Result<String> {
    let devices = output(Command::new("nvidia-smi").args([
        "--query-gpu=uuid,pci.bus_id",
        "--format=csv,noheader,nounits",
    ]))?;
    let visible = env::var_os("CUDA_VISIBLE_DEVICES")
        .map(|v| v.into_string())
        .transpose()
        .map_err(|_| anyhow::anyhow!("invalid CUDA_VISIBLE_DEVICES encoding"))?;
    Ok(select_uuid(&devices, visible.as_deref(), pci_address)?.to_owned())
}

impl Machine {
    pub(super) fn check_driver_for_cuda13(&self) -> Result<()> {
        check_driver(&self.driver, 13, &self.arch)
    }
}

fn version_major(version: &str) -> Result<u32> {
    const VERSION_SEPARATOR: char = '.';
    let major = version
        .split_once(VERSION_SEPARATOR)
        .map_or(version, |(major, _)| major);
    major
        .parse()
        .with_context(|| format!("invalid major version in {version:?}"))
}

// Linux driver branches for CUDA minor compatibility, not full feature support.
// https://docs.nvidia.com/deploy/cuda-compatibility/latest/minor-version-compatibility.html
// Blackwell support starts with the 12.8 toolkit and R570.
// https://docs.nvidia.com/cuda/cuda-toolkit-release-notes/index.html#cuda-driver
fn check_driver(driver: &str, major: u32, arch: &str) -> Result<()> {
    let branch = version_major(driver)?;
    let minimum = match major {
        12 if arch == "sm_120" => 570,
        12 => 525,
        13 => 580,
        _ => bail!("select a supported CUDA 12 or 13 toolkit via NVCC. Found CUDA {major}"),
    };
    ensure!(
        branch >= minimum,
        "driver {driver} is too old for CUDA {major} on {arch}. Install NVIDIA R{minimum} or later"
    );
    Ok(())
}

fn toolkit(version: &str, targets: &str, arch: &str, driver: &str) -> Result<String> {
    let release = version
        .lines()
        .find(|line| line.contains("Cuda compilation tools"))
        .and_then(|line| line.rsplit_once(", V"))
        .map(|(_, version)| version.trim())
        .context("unrecognized nvcc --version output")?;
    ensure!(
        targets.split_whitespace().any(|target| target == arch),
        "NVCC {release} cannot emit {arch}. Select a toolkit with native support using NVCC (12.8+ for sm_120)"
    );
    let major = version_major(release)?;
    check_driver(driver, major, arch)?;
    Ok(release.to_owned())
}

fn describe(uuid: String, info: &str, version: &str, targets: &str, host: Host) -> Result<Machine> {
    ensure!(info.lines().count() == 1, "expected one nvidia-smi record");
    let values = info.split(',').map(str::trim).collect::<Vec<_>>();
    let [
        name,
        cc,
        memory,
        driver,
        limit,
        draw,
        temp,
        clock,
        mem_clock,
        free,
    ] = values.as_slice()
    else {
        bail!("unexpected nvidia-smi GPU fields");
    };
    let arch = match *cc {
        "8.6" => "sm_86",
        "12.0" => "sm_120",
        _ => bail!(
            "unsupported GPU {name} (compute capability {cc}). Select an SM 8.6 or 12.0 GPU with CUDA_VISIBLE_DEVICES"
        ),
    };
    let memory_mib = memory.parse().context("missing GPU memory capacity")?;
    ensure!(
        memory_mib > 0 && !name.is_empty(),
        "incomplete GPU inventory"
    );
    let watts = |field: &str| {
        field
            .parse::<f64>()
            .ok()
            .filter(|w| w.is_finite() && *w >= 0.0)
    };
    Ok(Machine {
        device_sha256: format!("{:x}", Sha256::digest(uuid.as_bytes())),
        uuid,
        name: (*name).into(),
        memory_mib,
        arch: arch.into(),
        driver: (*driver).into(),
        nvcc: toolkit(version, targets, arch, driver)?,
        power_limit_w: watts(limit),
        initial_power_w: watts(draw),
        initial_temp_c: temp.parse().ok(),
        initial_graphics_mhz: clock.parse().ok(),
        initial_memory_mhz: mem_clock.parse().ok(),
        initial_free_mib: free.parse().ok(),
        host,
    })
}

pub(super) fn detect() -> Result<Machine> {
    let uuid = device_uuid()?;
    let info = output(Command::new("nvidia-smi").arg("--id").arg(&uuid).args([
        concat!(
            "--query-gpu=name,compute_cap,memory.total,driver_version,power.limit,",
            "power.draw,temperature.gpu,clocks.current.graphics,clocks.current.memory,memory.free"
        ),
        "--format=csv,noheader,nounits",
    ]))?;
    let compiler = nvcc()?;
    let version = output(Command::new(&compiler).arg("--version"))?;
    let targets = output(Command::new(&compiler).arg("--list-gpu-code"))?;
    describe(uuid, &info, &version, &targets, host()?)
}
