// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One queue for the independent stage directories. Workers only compile.
//! The caller assembles results and checks cross-stage ABIs after all workers join.

mod cache;
pub(super) mod modelica;

use anyhow::{Context, Result, ensure};
use blake3::{Hash, Hasher};
use std::{
    cell::OnceCell,
    collections::BTreeMap,
    fs,
    num::NonZeroUsize,
    path::{Path, PathBuf},
    process::Command,
    sync::{Arc, Mutex, mpsc},
    thread,
};

// Each queue creates private, short-lived workers. Keep caches scoped
// to this queue, including when two benchmarks run in the same process.
#[derive(Debug)]
struct Cache {
    directory: PathBuf,
    binaries: Mutex<BTreeMap<PathBuf, Hash>>,
}

thread_local! {
    static CACHE: OnceCell<Arc<Cache>> = const { OnceCell::new() };
}

fn cache_dir() -> Option<PathBuf> {
    CACHE.with(|slot| slot.get().map(|cache| cache.directory.clone()))
}

// Pin tools only for the lifetime of one queue. Another build can replace a
// compiler or assembler in place, even in the same xtask process.
fn fingerprint(file: &Path) -> Result<Hash> {
    let read = || -> Result<Hash> {
        let input = fs::File::open(file).with_context(|| file.display().to_string())?;
        Ok(Hasher::new().update_reader(input)?.finalize())
    };
    let Some(cache) = CACHE.with(|slot| slot.get().cloned()) else {
        return read();
    };
    let mut hashes = cache.binaries.lock().expect("compiler fingerprints");
    if let Some(digest) = hashes.get(file) {
        return Ok(*digest);
    }
    let digest = read()?;
    hashes.insert(file.to_owned(), digest);
    Ok(digest)
}

const ALLOW_THP: &str = "MIMALLOC_ALLOW_THP";

// Short-lived compilers can spend seconds compacting fragmented physical
// memory for transparent huge pages. mimalloc reads names case-insensitively.
fn compiler_pages(command: &mut Command, mut names: impl Iterator<Item = std::ffi::OsString>) {
    if cfg!(target_os = "linux")
        && !names.any(|key| {
            key.as_encoded_bytes()
                .eq_ignore_ascii_case(ALLOW_THP.as_bytes())
        })
    {
        command.env(ALLOW_THP, "0");
    }
}

/// A training build already runs several Rumoca processes concurrently.
pub(super) fn stage_compiler(program: &Path) -> Command {
    let mut command = Command::new(program);
    // The stage declares its roots, including any required MSL sources.
    // Inherited paths could change the model and force a full library walk
    // for every kernel, even when this stage has no library dependencies.
    command.env_remove("MODELICAPATH");
    if std::env::var_os("RAYON_NUM_THREADS").is_none() {
        command.env("RAYON_NUM_THREADS", "2");
    }
    compiler_pages(&mut command, std::env::vars_os().map(|(name, _)| name));
    command
}

pub(super) fn checked(command: &mut Command) -> Result<()> {
    if modelica::compile(command)? {
        return Ok(());
    }
    let entry = cache::Entry::for_command(command)?;
    if let Some(entry) = &entry
        && entry.restore()?
    {
        return Ok(());
    }
    let status = command
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(status.success(), "{command:?} exited with {status}");
    if let Some(entry) = entry {
        entry.publish()?;
    }
    Ok(())
}

/// Let the CUDA compiler parallelize optimization of large, multi-entry
/// translation units without changing the target or optimization level.
pub(super) fn split_compile(nvcc: &mut Command) {
    let cores = thread::available_parallelism().map_or(1, |n| n.get());
    nvcc.arg(format!("--split-compile={}", cores.div_ceil(2).min(8)));
}

/// Compile independent entries from one source without relocatable code.
/// Preserve whole-program register allocation within each entry.
pub(super) fn compile_pair(nvcc: &Path, arch: &str, source: &Path, cubin: &Path) -> Result<()> {
    let consumer = cubin.with_extension("consumer.cubin");
    let fingerprint = super::microduck_cuda::hash(source)?;
    let mut jobs = Builds::default();
    let units = [
        ("RMC_PRODUCER_ONLY", cubin),
        ("RMC_CONSUMER_ONLY", consumer.as_path()),
    ]
    .map(|(name, output)| {
        let digest = &fingerprint;
        jobs.submit(move || {
            let mut command = Command::new(nvcc);
            // These two jobs already run concurrently. Each has only
            // one entry. Splitting optimization inside an entry can
            // perturb constant offsets and register assignments across
            // builds of the same source, confounding a schedule trial.
            checked(
                command
                    .args([
                        "--split-compile=1",
                        "-x",
                        "cu",
                        arch,
                        "--fmad=false",
                        "-lineinfo",
                        "-Xptxas=-v",
                        "--cubin",
                    ])
                    .arg(format!("-D{name}"))
                    .arg(format!("-DRMC_PAIR_SOURCE=h{digest}"))
                    .arg(source)
                    .arg("-o")
                    .arg(output),
            )
        })
    });
    jobs.run(&BuildOptions::default(), false);
    for unit in units {
        unit.finish()?;
    }
    Ok(())
}

#[derive(clap::Args, Clone, Debug, Default, Eq, PartialEq)]
pub(super) struct BuildOptions {
    /// Limit simultaneous CUDA stage builds. Defaults to half the logical CPUs
    /// up to 16, or one when compiling with full source roots.
    #[arg(long)]
    build_jobs: Option<NonZeroUsize>,
    #[command(flatten)]
    cache: CacheOptions,
}

#[derive(clap::Args, Clone, Debug, Default, Eq, PartialEq)]
struct CacheOptions {
    /// Reuse unchanged stages in a trusted local directory. Use absolute compiler and output paths.
    #[arg(long, value_name = "DIR")]
    build_cache: Option<PathBuf>,
}

impl BuildOptions {
    pub(super) fn uncached(jobs: NonZeroUsize) -> Self {
        Self {
            build_jobs: Some(jobs),
            ..Self::default()
        }
    }
}

/// Compile one generated CUDA module with the same cache as multi-stage builds.
#[derive(clap::Args, Clone, Debug, Default, Eq, PartialEq)]
pub(super) struct ModuleBuild {
    #[command(flatten)]
    cache: CacheOptions,
    /// Parallelize NVCC optimization. Register allocation and timings can change.
    #[arg(long)]
    split_compile: bool,
}

impl ModuleBuild {
    pub(super) fn run(&self, nvcc: &Path, stage: impl FnOnce() -> Result<()> + Send) -> Result<()> {
        if self.cache.build_cache.is_none() {
            return stage();
        }
        let options = BuildOptions {
            cache: self.cache.clone(),
            ..Default::default()
        };
        let mut jobs = Builds::default();
        jobs.prefetch_toolkit(&options, nvcc);
        let job = jobs.submit(stage);
        jobs.run(&options, false);
        job.finish()
    }

    pub(super) fn cubin(&self, nvcc: &Path, arch: &str) -> Command {
        let mut command = Command::new(nvcc);
        if self.split_compile {
            split_compile(&mut command);
        }
        command.args(["-x", "cu", "-arch", arch, "--fmad=false", "--cubin"]);
        command
    }
}

#[derive(Default)]
pub(super) struct Builds<'a> {
    tasks: Vec<Box<dyn FnOnce() + Send + 'a>>,
}

pub(super) struct Job<T>(mpsc::Receiver<Result<T>>);

impl<T> Job<T> {
    pub(super) fn finish(self) -> Result<T> {
        self.0.try_recv().context("missing CUDA stage result")?
    }
}

impl<'a> Builds<'a> {
    /// Fingerprint the toolkit while independent stages generate their sources.
    /// This is speculative. Each eligible compile still checks the result.
    pub(super) fn prefetch_toolkit(&mut self, options: &BuildOptions, nvcc: &'a Path) {
        if options.cache.build_cache.is_some() && nvcc.is_absolute() {
            self.tasks.push(Box::new(move || {
                let _ = cache::toolkit(nvcc);
            }));
        }
    }

    pub(super) fn submit<T: Send + 'a>(
        &mut self,
        build: impl FnOnce() -> Result<T> + Send + 'a,
    ) -> Job<T> {
        let (sender, receiver) = mpsc::channel();
        self.tasks.push(Box::new(move || {
            let _ = sender.send(build());
        }));
        Job(receiver)
    }

    pub(super) fn run(self, options: &BuildOptions, full_source_roots: bool) {
        // Each resident compiler can use multiple CPUs. Loading the entire
        // MSL per stage also multiplies peak memory, so default to serial there.
        let workers = match options.build_jobs {
            Some(limit) => limit.get(),
            None if full_source_roots => 1,
            None => thread::available_parallelism().map_or(1, |n| n.get().div_ceil(2).min(16)),
        };
        let count = workers.min(self.tasks.len());
        let tasks = Mutex::new(self.tasks.into_iter());
        let next = || tasks.lock().expect("CUDA build queue").next();
        let cache = options.cache.build_cache.as_ref().map(|directory| {
            Arc::new(Cache {
                directory: directory.clone(),
                binaries: Mutex::default(),
            })
        });
        let drain = || {
            if let Some(cache) = &cache {
                CACHE.with(|slot| slot.set(Arc::clone(cache)).expect("new build worker"));
            }
            while let Some(build) = next() {
                build();
            }
        };
        thread::scope(|scope| {
            for _ in 0..count {
                scope.spawn(drain);
            }
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::Parser;
    use std::{
        sync::atomic::{AtomicUsize, Ordering},
        time::Duration,
    };

    #[derive(Parser)]
    struct Cli {
        #[command(flatten)]
        options: BuildOptions,
    }

    #[test]
    fn compiler_page_default_respects_inherited_mimalloc_settings() {
        use std::ffi::OsStr;

        let mut default = Command::new("compiler");
        compiler_pages(&mut default, std::iter::empty());
        let entry = (OsStr::new(ALLOW_THP), Some(OsStr::new("0")));
        assert_eq!(
            default.get_envs().next(),
            cfg!(target_os = "linux").then_some(entry)
        );
        for key in [ALLOW_THP, "mimalloc_allow_thp", "Mimalloc_Allow_Thp"] {
            let mut configured = Command::new("compiler");
            compiler_pages(&mut configured, std::iter::once(key.into()));
            assert_eq!(configured.get_envs().next(), None);
        }
    }

    #[test]
    fn one_build_job_preserves_submission_order() -> Result<()> {
        let parse = |jobs| Cli::try_parse_from(["cuda-test", jobs]);
        assert!(parse("--build-jobs=0").is_err());
        let options = parse("--build-jobs=1")?.options;
        let next = AtomicUsize::new(0);
        let mut builds = Builds::default();
        let [first, second, third] =
            [(); 3].map(|_| builds.submit(|| Ok(next.fetch_add(1, Ordering::SeqCst))));
        builds.run(&options, false);
        assert_eq!(third.finish()?, 2);
        assert_eq!(second.finish()?, 1);
        assert_eq!(first.finish()?, 0);
        Ok(())
    }

    #[test]
    fn independent_stages_can_overlap_and_keep_their_own_results() -> Result<()> {
        let (send, receive) = mpsc::channel();
        let mut builds = Builds::default();
        // A bounded wait catches serial execution without hanging the suite.
        let first = builds.submit(move || {
            receive.recv_timeout(Duration::from_secs(10))?;
            Ok(thread::current().id())
        });
        let second = builds.submit(move || {
            send.send(())?;
            Ok(thread::current().id())
        });
        builds.run(
            &BuildOptions {
                build_jobs: NonZeroUsize::new(2),
                ..Default::default()
            },
            true,
        );
        assert_ne!(first.finish()?, second.finish()?);
        Ok(())
    }

    #[test]
    fn a_failed_stage_keeps_its_error_and_other_results() -> Result<()> {
        let mut builds = Builds::default();
        let failed = builds.submit(|| -> Result<()> { anyhow::bail!("invalid kernel ABI") });
        let other = builds.submit(|| Ok(42));
        builds.run(&BuildOptions::default(), true);
        assert_eq!(
            failed.finish().unwrap_err().to_string(),
            "invalid kernel ABI"
        );
        assert_eq!(other.finish()?, 42);
        Ok(())
    }
}
