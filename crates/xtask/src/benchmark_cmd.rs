use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path, process::Command, time::Instant};

pub(crate) mod agibot_speed;
pub(crate) mod agibot_warp_replay;
pub(crate) mod compute;
pub(crate) mod contact_sensitivity;
mod cuda_builds;
pub(crate) mod cuda_map_stages;
pub(crate) mod cuda_radix;
pub(crate) mod ephemeris;
mod g1_motion;
pub(crate) mod gpu_execution_time;
mod gradient_widths;
pub(crate) mod hobie_replay;
mod host_operator;
pub(crate) mod manifest;
pub(crate) mod microduck_cpu;
pub(crate) mod microduck_cuda;
pub(crate) mod microduck_pollen;
pub(crate) mod microduck_speed;
pub(crate) mod mjlab_agibot;
pub(crate) mod nabla;
pub(crate) mod neural;
mod numpy;
pub(crate) mod python_reference;
pub(crate) mod robot_study;
pub(crate) mod solvers;
pub(crate) mod training_drift;
pub(crate) mod training_samples;

fn compile_cuda_scene(
    scene: &str,
    build_cubin: bool,
    emit: impl FnOnce() -> Result<()>,
    assemble: impl FnOnce() -> Result<()>,
) -> Result<()> {
    let start = Instant::now();
    emit()?;
    if !build_cubin {
        return Ok(());
    }
    let emitted = Instant::now();
    assemble()?;
    let end = Instant::now();
    println!(
        "{scene} Modelica to CUDA {:.3} s, CUDA to cubin {:.3} s, total {:.3} s",
        (emitted - start).as_secs_f64(),
        (end - emitted).as_secs_f64(),
        (end - start).as_secs_f64(),
    );
    Ok(())
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
struct CudaReplayArgs {
    /// Report eligible cyclic maps with a fixed CUDA block width.
    #[arg(long, conflicts_with = "profile_maps")]
    profile_groups: bool,
    /// Probe this many groups of workers per instance, preserving the storage pitch.
    #[arg(long, requires = "profile_groups", conflicts_with = "map_target")]
    probe_map_groups: Option<std::num::NonZeroU32>,
    /// Report device-legal partitions of independent maps for timing calibration.
    #[arg(long)]
    profile_maps: bool,
    /// Probe this width on eligible maps when supported by the loaded kernel.
    #[arg(long, requires = "profile_maps", conflicts_with = "map_target")]
    probe_map_threads: Option<std::num::NonZeroU32>,
    /// Use a measured map partition target for this device, shape and reduction mode.
    #[arg(long)]
    map_target: Option<std::path::PathBuf>,
    /// Estimate elapsed time using a separate calibrated replay.
    #[arg(long)]
    estimate_time: bool,
    /// Measure alternative PPO gradient block widths on private buffers.
    #[arg(long)]
    calibrate_gradient: bool,
    /// Threads per hosted PPO gradient block (32, 64 or 128).
    #[arg(long, default_value_t = 128, value_parser = gradient_threads)]
    gradient_threads: u32,
    /// Maximum persistent worker frame pool in MiB.
    #[arg(long, default_value = "2048")]
    cuda_frame_mib: std::num::NonZeroUsize,
    /// Maximum compiled stack frame size per CUDA thread in bytes.
    #[arg(long, default_value = "4096")]
    cuda_stack_bytes: std::num::NonZeroU32,
}

fn gradient_threads(value: &str) -> Result<u32, &'static str> {
    match value.parse() {
        Ok(width @ (32 | 64 | 128)) => Ok(width),
        _ => Err("expected 32, 64 or 128 threads"),
    }
}

impl CudaReplayArgs {
    fn limits(&self) -> [String; 4] {
        [
            "--cuda-frame-mib".into(),
            self.cuda_frame_mib.to_string(),
            "--cuda-stack-bytes".into(),
            self.cuda_stack_bytes.to_string(),
        ]
    }

    fn append(&self, run: &mut Command, worlds: u32) {
        run.arg("--worlds")
            .arg(worlds.to_string())
            .args(self.limits())
            .arg("--gradient-threads")
            .arg(self.gradient_threads.to_string());
        if self.profile_groups {
            run.arg("--profile-groups");
        }
        if let Some(groups) = self.probe_map_groups {
            run.arg("--probe-map-groups").arg(groups.to_string());
        }
        if self.profile_maps {
            run.arg("--profile-maps");
        }
        if let Some(width) = self.probe_map_threads {
            run.arg("--probe-map-threads").arg(width.to_string());
        }
        if let Some(path) = &self.map_target {
            run.arg("--map-target").arg(path);
        }
        if self.estimate_time {
            run.arg("--estimate-time");
        }
        if self.calibrate_gradient {
            run.arg("--calibrate-gradient");
        }
    }
}

fn first_allowed_core() -> Result<usize> {
    fs::read_to_string("/proc/self/status")?
        .lines()
        .find_map(|line| line.strip_prefix("Cpus_allowed_list:"))
        .and_then(|list| list.trim().split([',', '-']).next())
        .context("cannot determine the benchmark CPU affinity")?
        .parse()
        .context("invalid benchmark CPU affinity")
}

#[derive(Deserialize)]
struct Source {
    url: String,
    rev: String,
}

fn git(dir: &Path, args: &[&str]) -> Result<String> {
    let result = Command::new("git").arg("-C").arg(dir).args(args).output()?;
    ensure!(
        result.status.success(),
        "git {}: {}",
        args[0],
        String::from_utf8_lossy(&result.stderr)
    );
    Ok(String::from_utf8(result.stdout)?.trim().to_owned())
}

/// Whether `path` is the top of its own git checkout. Git prints its top level
/// in its own form (`C:/...` with forward slashes on Windows), so both sides are
/// canonicalized by the operating system before they are compared; comparing
/// git's text with a canonical path (`\\?\C:\...` on Windows) never matched there.
fn is_checkout_root(path: &Path) -> Result<bool> {
    let top = git(path, &["rev-parse", "--show-toplevel"])?;
    Ok(Path::new(&top).canonicalize()? == path.canonicalize()?)
}

fn checkout(parent: &Path, name: &str, source: &Source) -> Result<()> {
    let path = parent.join(name);
    if path.exists() {
        ensure!(
            is_checkout_root(&path)?
                && git(&path, &["rev-parse", "HEAD"])? == source.rev
                && git(&path, &["status", "--porcelain", "--untracked-files=no"])?.is_empty(),
            "{} is not a clean checkout of {}",
            path.display(),
            source.rev
        );
        return Ok(());
    }
    let workspace = tempfile::tempdir_in(parent)?;
    let temporary = workspace.path().join("checkout");
    fs::create_dir(&temporary)?;
    git(&temporary, &["init", "-q"])?;
    git(&temporary, &["remote", "add", "origin", &source.url])?;
    git(
        &temporary,
        &[
            "fetch",
            "--no-recurse-submodules",
            "--depth=1",
            "origin",
            &source.rev,
        ],
    )?;
    git(
        &temporary,
        &[
            "-c",
            "submodule.recurse=false",
            "checkout",
            "--detach",
            "-q",
            &source.rev,
        ],
    )?;
    ensure!(
        git(&temporary, &["rev-parse", "HEAD"])? == source.rev,
        "checkout revision differs"
    );
    fs::rename(temporary, path)?;
    Ok(())
}

pub(crate) fn estimator_sources(destination: &Path) -> Result<()> {
    let pins: BTreeMap<String, Source> = serde_json::from_str(include_str!(
        "../../../examples/benchmarks/estimation/revisions.json"
    ))?;
    fs::create_dir_all(destination)?;
    for (name, source) in pins {
        checkout(destination, &name, &source).with_context(|| format!("fetching {name}"))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cubin_measurement_is_explicit_and_requires_successful_emission() -> Result<()> {
        use clap::Parser;
        #[derive(Parser)]
        enum Cli {
            Agi(Box<agibot_speed::Args>),
            Duck(Box<microduck_cuda::MicroduckCudaArgs>),
        }
        for command in [
            "test agi compiler msl assets output",
            "test duck compiler msl output",
        ] {
            let args = command.split_whitespace();
            assert!(Cli::try_parse_from(args.clone().chain(["--assemble"])).is_err());
            Cli::try_parse_from(args.clone().chain(["--compile-only"]))?;
            Cli::try_parse_from(args.chain(["--compile-only", "--assemble"]))?;
        }
        let mut assembled = false;
        let mut assemble = || {
            assembled = true;
            Ok(())
        };
        compile_cuda_scene("test", false, || Ok(()), &mut assemble)?;
        let failed = compile_cuda_scene(
            "test",
            true,
            || anyhow::bail!("export failed"),
            &mut assemble,
        );
        assert!(failed.is_err());
        assert!(!assembled);
        let result =
            compile_cuda_scene("test", true, || Ok(()), || anyhow::bail!("assembly failed"));
        assert!(result.is_err());
        Ok(())
    }

    #[test]
    fn cuda_replay_options_precede_ordered_stage_arguments() -> Result<()> {
        use clap::Parser;
        #[derive(Parser)]
        struct Cli {
            #[command(flatten)]
            replay: CudaReplayArgs,
        }
        let run = |flags: &[&str]| -> Result<Vec<_>> {
            let mut command = Command::new("cargo");
            let cli = Cli::try_parse_from(std::iter::once("xtask").chain(flags.iter().copied()))?;
            cli.replay.append(&mut command, 369);
            command.args(["image", "trace", "--cooperative-search"]);
            Ok(command.get_args().map(std::ffi::OsStr::to_owned).collect())
        };
        assert_eq!(
            run(&[])?,
            [
                "--worlds",
                "369",
                "--cuda-frame-mib",
                "2048",
                "--cuda-stack-bytes",
                "4096",
                "--gradient-threads",
                "128",
                "image",
                "trace",
                "--cooperative-search",
            ]
        );
        let flags = [
            "--cuda-frame-mib",
            "1024",
            "--cuda-stack-bytes",
            "8192",
            "--gradient-threads",
            "64",
            "--estimate-time",
            "--calibrate-gradient",
        ];
        assert_eq!(run(&flags)?[2..2 + flags.len()], flags);
        for (key, value) in [
            ("--cuda-frame-mib", "0"),
            ("--cuda-stack-bytes", "0"),
            ("--gradient-threads", "96"),
        ] {
            assert!(run(&[key, value]).is_err());
        }
        Ok(())
    }

    #[test]
    fn pinned_checkout_is_repeatable_and_keeps_modified_files() -> Result<()> {
        let origin = tempfile::tempdir()?;
        git(origin.path(), &["init", "-q"])?;
        fs::write(origin.path().join("data"), b"original")?;
        git(origin.path(), &["add", "data"])?;
        git(
            origin.path(),
            &[
                "-c",
                "user.name=Test",
                "-c",
                "user.email=test@example.invalid",
                "-c",
                "commit.gpgsign=false",
                "commit",
                "-qm",
                "fixture",
            ],
        )?;
        let pin = Source {
            url: origin.path().display().to_string(),
            rev: git(origin.path(), &["rev-parse", "HEAD"])?,
        };
        let dest = tempfile::tempdir()?;
        checkout(dest.path(), "firmware", &pin)?;
        assert!(is_checkout_root(&dest.path().join("firmware"))?);
        // A directory inside another checkout is not a checkout of its own.
        fs::create_dir(dest.path().join("firmware/nested"))?;
        assert!(!is_checkout_root(&dest.path().join("firmware/nested"))?);
        checkout(dest.path(), "firmware", &pin)?;
        let data = dest.path().join("firmware/data");
        fs::write(&data, b"local change")?;
        assert!(checkout(dest.path(), "firmware", &pin).is_err());
        assert_eq!(fs::read(data)?, b"local change");
        Ok(())
    }
}
