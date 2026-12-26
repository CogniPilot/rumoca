//! `cargo xtask repo compile-ceilings compare`: what a change costs the
//! compiler on the slowest models, in user instructions per phase, against
//! another checkout.
//!
//! Seconds on a shared machine move by more than most changes do, and two
//! binaries built in different ways differ by more still. So the command
//! builds both model workers itself, with one command, each into a folder
//! named for its commit, and counts user instructions. Each model gets
//! [`RUNS`] cold runs per binary, each with one job, one worker thread and
//! its own empty cache. A run's cost is what the compile-time line times: the
//! worker's Compile span, and then Solve to the end of the last compared
//! phase. The library load before it is shared by a worker's models, and the
//! simulation that follows is no compile cost and differs from run to run.
//! The run with the median cost is the binary's result, and runs that
//! disagree by more than [`TOLERANCE`] are none.
//!
//! The request is the one a timed simulation makes, because the worker
//! lowers a model to Solve only on the way to simulating it. One more run
//! per binary writes the stage files, so the table can say whether the two
//! binaries made the same DAE, structural DAE and Solve model: where those
//! are the same, a different count is the compiler's own work, not a
//! different model.
//!
//! The command reports; it has no threshold. It fails when it refuses a
//! comparison or when a model has no result.

use anyhow::{Context, Result, bail};
use clap::Args;
use sha2::{Digest, Sha256};
use std::fs::File;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

use crate::library_compile_times::{last_line, stop};

mod phases;
mod report;

#[cfg(all(test, unix))]
use phases::COMPILE_SPAN;
use phases::{COMPARED_PHASES, PERF_EVENT, RunCost, agreed_run, run_cost};
use report::{Build, ModelReport, Outcome, Report, SideCost, Stage, render};

/// The models compared: the ones the MSL gate lists as its slowest compiles.
const MODELS: [&str; 6] = [
    "Modelica.Magnetic.FundamentalWave.Examples.BasicMachines.InductionMachines\
     .ComparisonPolyphase.IMC_DOL_CommonLeakage",
    "Modelica.Mechanics.MultiBody.Examples.Loops.EngineV6_analytic",
    "Modelica.Mechanics.MultiBody.Examples.Systems.RobotR3.FullRobot",
    "Modelica.Fluid.Examples.HeatExchanger.HeatExchangerSimulation",
    "Modelica.Electrical.Spice3.Examples.Spice3BenchmarkFourBitBinaryAdder",
    "Modelica.Magnetic.QuasiStatic.FundamentalWave.Examples.BasicMachines\
     .SynchronousMachines.SMPM_CurrentSource",
];
/// Counted runs of each model per binary.
const RUNS: usize = 3;
/// How far a binary's runs of one model may be apart, as a fraction of the
/// lowest.
const TOLERANCE: f64 = 0.01;
/// The length of a `perf stat` slice, in milliseconds.
const SLICE_MS: &str = "10";
/// The profile both workers are built with.
const PROFILE: &str = "msl-fast";
/// The one build command, run in each checkout.
const BUILD: [&str; 8] = [
    "build",
    "--locked",
    "--profile",
    PROFILE,
    "-p",
    "rumoca-worker",
    "--bin",
    "rumoca-worker",
];
/// The request version the worker has taken since the one-shot mode exists.
const PROTOCOL_VERSION: u32 = 6;
/// The stage files compared, by the name the table gives each.
const STAGES: [(&str, &str); 3] = [
    ("DAE", "ir-dae.json"),
    ("structural DAE", "ir-structural-dae.json"),
    ("Solve model", "ir-solve.json"),
];

#[derive(Debug, Args, Clone)]
pub(crate) struct CompareArgs {
    /// The checkout to compare against, usually one of main.
    #[arg(long, value_name = "DIR")]
    base: PathBuf,
    /// The checkout that holds the change.
    #[arg(long, value_name = "DIR")]
    head: PathBuf,
    /// Source root of the Modelica Standard Library the models come from.
    #[arg(long, value_name = "DIR")]
    msl: PathBuf,
    /// Where the builds and the runs' files go. A commit's build is reused.
    #[arg(long, value_name = "DIR")]
    work: PathBuf,
    /// Also write the record as JSON to this file.
    #[arg(long, value_name = "FILE")]
    report: Option<PathBuf>,
    /// Compare only the models whose name contains this text.
    #[arg(long, value_name = "TEXT")]
    filter: Option<String>,
    /// Stop a run still going after this many seconds; it gives no result.
    #[arg(long, value_name = "SECONDS", default_value_t = 900.0)]
    run_limit: f64,
}

/// A checkout with nothing uncommitted, so its commit names what it builds.
#[derive(Debug, Clone, PartialEq)]
struct Checkout {
    dir: PathBuf,
    commit: String,
}

/// What `program` prints for `args` in `dir`, trimmed.
fn output_of(dir: &Path, program: &Path, args: &[&str]) -> Result<String> {
    let what = || {
        let (program, args) = (program.display(), args.join(" "));
        format!("`{program} {args}` in {}", dir.display())
    };
    let output = Command::new(program)
        .args(args)
        .current_dir(dir)
        .stderr(Stdio::inherit())
        .output()
        .with_context(|| format!("run {}", what()))?;
    if !output.status.success() {
        bail!("{} failed", what());
    }
    Ok(String::from_utf8_lossy(&output.stdout).trim().to_string())
}

/// Refuse a checkout `git status --porcelain` lists changes for: its commit
/// would not describe the binary built from it.
fn refuse_changes(dir: &Path, porcelain: &str) -> Result<()> {
    let changes: Vec<&str> = porcelain.lines().filter(|line| !line.is_empty()).collect();
    if changes.is_empty() {
        return Ok(());
    }
    let shown: Vec<&str> = changes.iter().copied().take(5).collect();
    bail!(
        "{} has {} uncommitted or untracked paths, so its commit does not say what would be \
         built; commit them or use a clean checkout:\n  {}",
        dir.display(),
        changes.len(),
        shown.join("\n  ")
    );
}

fn checkout(dir: &Path) -> Result<Checkout> {
    let dir = dir
        .canonicalize()
        .with_context(|| format!("checkout {}", dir.display()))?;
    let git = Path::new("git");
    let commit = output_of(&dir, git, &["rev-parse", "HEAD"])?;
    refuse_changes(&dir, &output_of(&dir, git, &["status", "--porcelain"])?)?;
    Ok(Checkout { dir, commit })
}

/// The soft limit on core files in a `/proc/<pid>/limits` listing.
fn core_limit(limits: &str) -> Option<&str> {
    limits
        .lines()
        .find_map(|line| line.strip_prefix("Max core file size"))
        .and_then(|rest| rest.split_whitespace().next())
}

/// Refuse to run with core files on: a worker that crashes on one of these
/// models would write gigabytes.
fn require_no_core_files() -> Result<()> {
    let limits = std::fs::read_to_string("/proc/self/limits")
        .context("read /proc/self/limits (the comparison needs Linux and `perf`)")?;
    match core_limit(&limits) {
        Some("0") => Ok(()),
        limit => bail!(
            "core files are on (limit {}); run `ulimit -c 0` first",
            limit.unwrap_or("unknown")
        ),
    }
}

/// The models to compare.
fn selected(filter: Option<&str>) -> Result<Vec<&'static str>> {
    let models: Vec<&str> = MODELS
        .into_iter()
        .filter(|model| filter.is_none_or(|text| model.contains(text)))
        .collect();
    if models.is_empty() {
        bail!("no compared model's name contains {}", filter.unwrap_or(""));
    }
    Ok(models)
}

/// The programs a comparison runs, by the name or path each is run by.
struct Tools<'a> {
    cargo: &'a Path,
    perf: &'a Path,
}

/// Build `checkout`'s worker with `cargo` into the folder of its commit under
/// `work`.
fn build_worker(cargo: &Path, checkout: &Checkout, work: &Path) -> Result<PathBuf> {
    let target = work.join("build").join(&checkout.commit);
    println!(
        "Building the worker of {} in {}",
        checkout.commit,
        target.display()
    );
    let status = Command::new(cargo)
        .args(BUILD)
        .current_dir(&checkout.dir)
        .env("CARGO_TARGET_DIR", &target)
        .env("CARGO_INCREMENTAL", "0")
        .status()
        .context("run cargo")?;
    if !status.success() {
        bail!("the worker of {} did not build", checkout.commit);
    }
    let worker = target.join(PROFILE).join("rumoca-worker");
    if !worker.is_file() {
        bail!("the build left no {}", worker.display());
    }
    Ok(worker)
}

/// The request of one run: a timed simulation, or one that writes the stage
/// files.
fn request(model: &str, msl: &Path, output_dir: &Path, stage_files: bool) -> serde_json::Value {
    serde_json::json!({
        "protocol_version": PROTOCOL_VERSION,
        "model_name": model,
        "run_simulation": true,
        "selected_for_simulation": true,
        "explicit_sim_target": true,
        "root_example": true,
        "emit_json": stage_files,
        "timing_only": !stage_files,
        "source_root_path": msl,
        "output_dir": output_dir,
    })
}

/// The SHA-256 of a file, in hex.
fn sha256(path: &Path) -> Result<String> {
    let mut file = File::open(path).with_context(|| format!("open {}", path.display()))?;
    let mut hasher = Sha256::new();
    std::io::copy(&mut file, &mut hasher).with_context(|| format!("read {}", path.display()))?;
    Ok(format!("{:x}", hasher.finalize()))
}

/// What every run of a comparison shares.
struct Runner<'a> {
    /// The `perf` program.
    perf: &'a Path,
    msl: &'a Path,
    /// How long a run may take.
    limit: Duration,
}

impl Runner<'_> {
    /// Run `worker` on `model` in the new folder `dir`, under `perf stat`
    /// when the run is counted. The worker's files are left in `dir/out`,
    /// and its cache is removed.
    fn run(&self, worker: &Path, model: &str, dir: &Path, counted: bool) -> Result<()> {
        if dir.exists() {
            std::fs::remove_dir_all(dir).with_context(|| format!("clear {}", dir.display()))?;
        }
        let (out, cache) = (dir.join("out"), dir.join("cache"));
        for folder in [&out, &cache] {
            std::fs::create_dir_all(folder)
                .with_context(|| format!("create {}", folder.display()))?;
        }
        let request_path = dir.join("request.json");
        let request = request(model, self.msl, &out, !counted);
        std::fs::write(&request_path, serde_json::to_string_pretty(&request)?)
            .with_context(|| format!("write {}", request_path.display()))?;

        let mut command = if counted {
            let mut command = Command::new(self.perf);
            command
                .args(["stat", "-I", SLICE_MS, "-x,", "-e", PERF_EVENT, "-o"])
                .arg(dir.join("perf.csv"))
                .arg("--")
                .arg(worker);
            command
        } else {
            Command::new(worker)
        };
        let stderr_path = dir.join("stderr");
        command
            .arg("--request-json")
            .arg(&request_path)
            .args(["--jobs", "1"])
            .env("XDG_CACHE_HOME", &cache)
            .env("RAYON_NUM_THREADS", "1")
            .env_remove("MODELICAPATH")
            // Files, not pipes: a pipe nobody reads would block the worker.
            .stdout(Stdio::from(File::create(dir.join("stdout"))?))
            .stderr(Stdio::from(File::create(&stderr_path)?));
        #[cfg(unix)]
        {
            // Its own process group, so stopping it stops what it started.
            use std::os::unix::process::CommandExt;
            command.process_group(0);
        }
        let mut child = command
            .spawn()
            .with_context(|| format!("run {}", worker.display()))?;
        let started = Instant::now();
        let status = loop {
            if let Some(status) = child.try_wait()? {
                break status;
            }
            if started.elapsed() >= self.limit {
                stop(&mut child);
                let _ = std::fs::remove_dir_all(&cache);
                bail!("stopped at its limit of {} s", self.limit.as_secs_f64());
            }
            std::thread::sleep(Duration::from_millis(50));
        };
        let _ = std::fs::remove_dir_all(&cache);
        if !status.success() {
            let said = match std::fs::read(&stderr_path) {
                Ok(stderr) => last_line(&String::from_utf8_lossy(&stderr)),
                Err(error) => format!("its messages could not be read: {error}"),
            };
            bail!("the worker ended with {status}: {said}");
        }
        Ok(())
    }

    /// One counted run's cost.
    fn counted(&self, worker: &Path, model: &str, dir: &Path) -> Result<RunCost> {
        self.run(worker, model, dir, true)?;
        let read = |path: PathBuf| {
            std::fs::read_to_string(&path).with_context(|| format!("read {}", path.display()))
        };
        run_cost(
            &read(dir.join("perf.csv"))?,
            &read(dir.join("out").join("progress.jsonl"))?,
        )
    }

    /// The hash of each stage file `worker` writes for `model`, in
    /// [`STAGES`]' order. The files themselves are removed.
    fn stage_hashes(&self, worker: &Path, model: &str, dir: &Path) -> Result<Vec<String>> {
        self.run(worker, model, dir, false)?;
        let out = dir.join("out");
        let hashes = STAGES
            .iter()
            .map(|(_, file)| sha256(&out.join(file)))
            .collect::<Result<Vec<String>>>()?;
        let _ = std::fs::remove_dir_all(&out);
        Ok(hashes)
    }

    /// What one binary's runs of `model` cost, and its stage hashes. The
    /// runs' files go under `dir`.
    fn side(&self, worker: &Path, model: &str, dir: &Path) -> Result<(SideCost, Vec<String>)> {
        let mut costs = Vec::with_capacity(RUNS);
        for run in 1..=RUNS {
            let cost = self
                .counted(worker, model, &dir.join(run.to_string()))
                .with_context(|| format!("run {run}"))?;
            costs.push(cost);
        }
        let runs: Vec<u64> = costs.iter().map(|cost| cost.line).collect();
        let Some(median) = agreed_run(&runs, TOLERANCE) else {
            bail!(
                "its runs disagree by more than {}%: {runs:?}",
                TOLERANCE * 100.0
            );
        };
        let stages = self
            .stage_hashes(worker, model, &dir.join("stages"))
            .context("the run for the stage files")?;
        let cost = costs.swap_remove(median);
        let side = SideCost {
            runs,
            line: cost.line,
            total: cost.total,
            whole: cost.whole,
            compile: cost.compile,
            phases: cost.phases,
            slack_secs: cost.slack_secs,
        };
        Ok((side, stages))
    }

    /// Compare `model` between the two workers. The runs' files go under
    /// `dir/base` and `dir/head`.
    fn compare(&self, model: &str, base: &Path, head: &Path, dir: &Path) -> Outcome {
        let side = |label: &str, worker: &Path| {
            self.side(worker, model, &dir.join(label))
                .map_err(|error| format!("{label}: {error:#}"))
        };
        let sides = side("base", base).and_then(|base| Ok((base, side("head", head)?)));
        let ((base, base_stages), (head, head_stages)) = match sides {
            Ok(sides) => sides,
            Err(reason) => return Outcome::NoResult { reason },
        };
        let stages = STAGES
            .iter()
            .zip(base_stages.into_iter().zip(head_stages))
            .map(|(&(name, _), (base, head))| Stage { name, base, head })
            .collect();
        Outcome::Compared { base, head, stages }
    }
}

pub(crate) fn run(args: CompareArgs) -> Result<()> {
    require_no_core_files()?;
    let tools = Tools {
        cargo: Path::new("cargo"),
        perf: Path::new("perf"),
    };
    finish(&compare(&args, &tools)?, args.report.as_deref())
}

/// Print the comparison's table, write its record to `record` when one is
/// asked for, and fail when a model has no result.
fn finish(report: &Report, record: Option<&Path>) -> Result<()> {
    print!("\n{}", render(report));
    if let Some(path) = record {
        std::fs::write(path, serde_json::to_string_pretty(report)?)
            .with_context(|| format!("write {}", path.display()))?;
    }
    let missing = report.without_result();
    if !missing.is_empty() {
        bail!(
            "{} of {} models have no result:\n  {}",
            missing.len(),
            report.models.len(),
            missing.join("\n  ")
        );
    }
    Ok(())
}

/// Build both checkouts' workers and compare them on the selected models.
fn compare(args: &CompareArgs, tools: &Tools) -> Result<Report> {
    if !(args.run_limit.is_finite() && args.run_limit > 0.0) {
        bail!("--run-limit {} is not a time", args.run_limit);
    }
    let models = selected(args.filter.as_deref())?;
    let msl = args
        .msl
        .canonicalize()
        .with_context(|| format!("library {}", args.msl.display()))?;
    std::fs::create_dir_all(&args.work)
        .with_context(|| format!("create {}", args.work.display()))?;
    let work = args.work.canonicalize()?;
    let base = checkout(&args.base)?;
    let head = checkout(&args.head)?;
    let rustc = output_of(&base.dir, Path::new("rustc"), &["-V"])?;
    let head_rustc = output_of(&head.dir, Path::new("rustc"), &["-V"])?;
    if rustc != head_rustc {
        bail!("the two checkouts build with different compilers: {rustc} and {head_rustc}");
    }
    let perf = output_of(&work, tools.perf, &["--version"])?;

    let base_worker = build_worker(tools.cargo, &base, &work)?;
    let head_worker = if head.commit == base.commit {
        println!(
            "Both checkouts are at {}: one build, compared with itself",
            base.commit
        );
        base_worker.clone()
    } else {
        build_worker(tools.cargo, &head, &work)?
    };

    let runner = Runner {
        perf: tools.perf,
        msl: &msl,
        limit: Duration::from_secs_f64(args.run_limit),
    };
    let runs = work
        .join("runs")
        .join(format!("{}-{}", base.commit, head.commit));
    let mut compared = Vec::with_capacity(models.len());
    for model in models {
        println!("Counting {model}");
        let outcome = runner.compare(model, &base_worker, &head_worker, &runs.join(model));
        compared.push(ModelReport {
            model: model.to_string(),
            outcome,
        });
    }
    let report = Report {
        base_commit: base.commit,
        head_commit: head.commit,
        build: Build {
            command: format!("CARGO_INCREMENTAL=0 cargo {}", BUILD.join(" ")),
            rustc,
            perf,
        },
        runs_per_binary: RUNS,
        phases: COMPARED_PHASES.to_vec(),
        models: compared,
    };
    Ok(report)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    /// A runnable stand-in for a program: a shell script. A child process
    /// writes it, so this process never holds a writable descriptor to it:
    /// tests run in parallel threads, and one that forks while such a
    /// descriptor is open carries it into its child, where it makes running
    /// the script fail with "Text file busy".
    fn tool(dir: &Path, name: &str, body: &str) -> PathBuf {
        use std::io::Write as _;

        let path = dir.join(name);
        let mut writer = Command::new("/bin/sh")
            .arg("-c")
            .arg("cat > \"$1\" && chmod 755 \"$1\"")
            .arg("write-a-tool")
            .arg(&path)
            .stdin(Stdio::piped())
            .spawn()
            .expect("start the tool's writer");
        writer
            .stdin
            .take()
            .expect("the writer's input")
            .write_all(format!("#!/bin/sh\n{body}\n").as_bytes())
            .expect("send the tool");
        let status = writer.wait().expect("wait for the tool's writer");
        assert!(status.success(), "the tool's writer failed: {status}");
        path
    }

    /// A `perf` that names its version, or runs the command after `--` and
    /// then writes one 9 s slice of `count` instructions.
    fn perf(dir: &Path, count: u64) -> PathBuf {
        let body = format!(
            "if [ \"$1\" = --version ]; then echo 'perf version fixture'; exit 0; fi\n\
             csv=$8; shift 9; \"$@\" || exit $?\n\
             printf '9.0,{count},,instructions:u,1,100.00,,\\n' > \"$csv\""
        );
        tool(dir, "perf", &body)
    }

    /// A `cargo` that builds by copying the worker `built` beside it.
    fn cargo(dir: &Path) -> PathBuf {
        tool(
            dir,
            "cargo",
            "test \"$1\" = build || exit 5\n\
             test \"$CARGO_INCREMENTAL\" = 0 || exit 6\n\
             mkdir -p \"$CARGO_TARGET_DIR/msl-fast\"\n\
             cp \"$(dirname \"$0\")/built\" \"$CARGO_TARGET_DIR/msl-fast/rumoca-worker\"",
        )
    }

    /// Run `git` in `repo` with a fixed identity.
    fn git(repo: &Path, args: &[&str]) {
        let identity = [
            "-c",
            "user.name=Fixture",
            "-c",
            "user.email=fixture@example.invalid",
            "-c",
            "commit.gpgsign=false",
        ];
        let status = Command::new("git")
            .args(identity)
            .arg("-C")
            .arg(repo)
            .args(args)
            .status()
            .expect("git runs");
        assert!(status.success(), "git {args:?}");
    }

    /// A repository at `dir` with one commit, of a file holding `text`.
    fn repository(dir: &Path, text: &str) {
        std::fs::create_dir_all(dir).unwrap();
        git(dir, &["init", "-q"]);
        std::fs::write(dir.join("file"), text).unwrap();
        git(dir, &["add", "-A"]);
        git(dir, &["commit", "-q", "-m", "one"]);
    }

    /// The arguments to compare the adder between two checkouts under `dir`.
    fn arguments(dir: &Path, base: &str, head: &str) -> CompareArgs {
        CompareArgs {
            base: dir.join(base),
            head: dir.join(head),
            msl: dir.to_path_buf(),
            work: dir.join("work"),
            report: None,
            filter: Some("FourBitBinaryAdder".to_string()),
            run_limit: 60.0,
        }
    }

    /// The progress file of a run that loads for 2 s and then runs every
    /// compared phase for 1 s; its Compile span is the four up to ToDae.
    fn progress() -> String {
        let event = |phase: &str, event: &str, at: f64| {
            format!("{{\"phase\":\"{phase}\",\"event\":\"{event}\",\"elapsed_secs\":{at}}}\\n")
        };
        let mut text = event(COMPARED_PHASES[0], "started", 0.0);
        text += &event(COMPARED_PHASES[0], "completed", 2.0);
        text += &event(COMPILE_SPAN, "started", 0.0);
        for (index, phase) in COMPARED_PHASES[1..].iter().enumerate() {
            text += &event(phase, "started", index as f64);
            text += &event(phase, "completed", index as f64 + 1.0);
            if *phase == "ToDae" {
                text += &event(COMPILE_SPAN, "completed", index as f64 + 1.0);
            }
        }
        text
    }

    /// A worker that writes its progress and, asked for them, stage files
    /// holding `stage_text`.
    fn worker(dir: &Path, name: &str, stage_text: &str) -> PathBuf {
        let stages: String = STAGES
            .iter()
            .map(|(_, file)| format!("  printf '{stage_text}' > \"$out/{file}\"\n"))
            .collect();
        tool(
            dir,
            name,
            &format!(
                "out=$(dirname \"$2\")/out\n\
                 test -d \"$XDG_CACHE_HOME\" || exit 3\n\
                 test \"$RAYON_NUM_THREADS\" = 1 || exit 4\n\
                 printf '{}' > \"$out/progress.jsonl\"\n\
                 if grep -q '\"emit_json\": true' \"$2\"; then\n{stages}fi",
                progress()
            ),
        )
    }

    fn runner<'a>(perf: &'a Path, msl: &'a Path, limit: f64) -> Runner<'a> {
        Runner {
            perf,
            msl,
            limit: Duration::from_secs_f64(limit),
        }
    }

    #[test]
    fn the_core_limit_is_the_soft_one() {
        let limits = "Limit                     Soft Limit           Hard Limit           Units\n\
                      Max cpu time              unlimited            unlimited            seconds\n\
                      Max core file size        0                    unlimited            bytes\n";
        assert_eq!(core_limit(limits), Some("0"));
        assert_eq!(
            core_limit(&limits.replace("0  ", "unlimited  ")),
            Some("unlimited")
        );
        assert_eq!(core_limit("Max cpu time  1  2  seconds\n"), None);
    }

    #[test]
    fn a_checkout_with_changes_is_refused_by_what_changed() {
        let dir = Path::new("/checkout");
        assert!(refuse_changes(dir, "").is_ok());
        assert!(refuse_changes(dir, "\n").is_ok());
        let error = refuse_changes(dir, " M crates/a.rs\n?? notes.txt\n").unwrap_err();
        let error = format!("{error:#}");
        assert!(error.contains("/checkout has 2 uncommitted"), "{error}");
        assert!(error.contains("  ?? notes.txt"), "{error}");
    }

    #[test]
    fn the_filter_selects_models_and_selecting_none_is_an_error() {
        assert_eq!(selected(None).unwrap(), MODELS);
        assert_eq!(selected(Some("EngineV6")).unwrap(), [MODELS[1]]);
        assert!(selected(Some("NoSuchModel")).is_err());
    }

    #[test]
    fn a_counted_run_is_a_timed_simulation_and_the_other_writes_stage_files() {
        let counted = request("M", Path::new("/msl"), Path::new("/out"), false);
        assert_eq!(counted["timing_only"], true);
        assert_eq!(counted["emit_json"], false);
        assert_eq!(counted["run_simulation"], true);
        assert_eq!(counted["explicit_sim_target"], true);
        assert_eq!(counted["source_root_path"], "/msl");
        assert_eq!(counted["output_dir"], "/out");
        let stages = request("M", Path::new("/msl"), Path::new("/out"), true);
        assert_eq!(stages["timing_only"], false);
        assert_eq!(stages["emit_json"], true);
    }

    #[test]
    fn two_workers_are_compared_by_their_runs_and_their_stage_files() {
        let dir = tempfile::tempdir().unwrap();
        let perf = perf(dir.path(), 900);
        let base = worker(dir.path(), "base-worker", "same");
        let head = worker(dir.path(), "head-worker", "other");
        let runs = dir.path().join("runs");
        let outcome = runner(&perf, dir.path(), 60.0).compare("Lib.Model", &base, &head, &runs);
        let Outcome::Compared { base, head, stages } = outcome else {
            panic!("{outcome:?}");
        };
        // 100 instructions a second for 9 s; the last phase ends at 8 s.
        // The line times the Compile span's 4 s and the 2 s from Solve on.
        assert_eq!(base.runs, [600, 600, 600]);
        assert_eq!(base.line, 600);
        assert_eq!(base.total, 800);
        assert_eq!(base.whole, 900);
        assert!((base.compile.instructions - 400.0).abs() < 1e-9);
        assert_eq!(base.phases.len(), COMPARED_PHASES.len());
        // The load is 2 s, each later phase 1 s.
        assert!((base.phases[0].instructions - 200.0).abs() < 1e-9);
        assert!((base.phases[5].instructions - 100.0).abs() < 1e-9);
        assert_eq!(base, head);
        let names: Vec<&str> = stages.iter().map(|stage| stage.name).collect();
        assert_eq!(names, ["DAE", "structural DAE", "Solve model"]);
        assert!(stages.iter().all(|stage| stage.base != stage.head));
        assert_eq!(stages[0].base.len(), 64);
        assert_eq!(stages[0].base, stages[2].base);

        // The record of each run stays; its cache and stage files do not.
        let run = runs.join("base").join("1");
        assert!(run.join("perf.csv").is_file());
        assert!(run.join("request.json").is_file());
        assert!(run.join("out").join("progress.jsonl").is_file());
        assert!(!run.join("cache").exists());
        assert!(!runs.join("head").join("stages").join("out").exists());
    }

    #[test]
    fn a_worker_that_fails_gives_the_model_no_result() {
        let dir = tempfile::tempdir().unwrap();
        let perf = perf(dir.path(), 900);
        let base = worker(dir.path(), "base-worker", "same");
        let head = tool(
            dir.path(),
            "head-worker",
            "echo 'no such model' >&2; exit 7",
        );
        let runs = dir.path().join("runs");
        let outcome = runner(&perf, dir.path(), 60.0).compare("Lib.Model", &base, &head, &runs);
        let Outcome::NoResult { reason } = outcome else {
            panic!("{outcome:?}");
        };
        assert!(
            reason.starts_with("head: run 1: the worker ended with"),
            "{reason}"
        );
        assert!(reason.ends_with("no such model"), "{reason}");
    }

    #[test]
    fn a_run_past_its_limit_is_stopped_and_gives_no_result() {
        let dir = tempfile::tempdir().unwrap();
        let perf = perf(dir.path(), 900);
        let slow = tool(dir.path(), "slow-worker", "sleep 30");
        let runs = dir.path().join("runs");
        let started = Instant::now();
        let outcome = runner(&perf, dir.path(), 0.2).compare("Lib.Model", &slow, &slow, &runs);
        assert!(started.elapsed() < Duration::from_secs(10));
        let Outcome::NoResult { reason } = outcome else {
            panic!("{outcome:?}");
        };
        assert_eq!(reason, "base: run 1: stopped at its limit of 0.2 s");
    }

    #[test]
    fn a_worker_that_writes_no_stage_file_gives_the_model_no_result() {
        let dir = tempfile::tempdir().unwrap();
        let perf = perf(dir.path(), 900);
        let body = format!(
            "printf '{}' > \"$(dirname \"$2\")/out/progress.jsonl\"",
            progress()
        );
        let quiet = tool(dir.path(), "quiet-worker", &body);
        let runs = dir.path().join("runs");
        let outcome = runner(&perf, dir.path(), 60.0).compare("Lib.Model", &quiet, &quiet, &runs);
        let Outcome::NoResult { reason } = outcome else {
            panic!("{outcome:?}");
        };
        assert!(
            reason.starts_with("base: the run for the stage files: open "),
            "{reason}"
        );
        assert!(reason.contains("ir-dae.json"), "{reason}");
    }

    #[test]
    fn a_programs_output_is_trimmed_and_its_failure_names_it() {
        let dir = tempfile::tempdir().unwrap();
        let sh = Path::new("sh");
        assert_eq!(
            output_of(dir.path(), sh, &["-c", "echo ' hi '"]).unwrap(),
            "hi"
        );
        let error = output_of(dir.path(), sh, &["-c", "exit 1"]).unwrap_err();
        assert!(
            format!("{error:#}").contains("`sh -c exit 1` in "),
            "{error:#}"
        );
        let missing = dir.path().join("no-such-program");
        let error = output_of(dir.path(), &missing, &[]).unwrap_err();
        assert!(format!("{error:#}").starts_with("run `"), "{error:#}");
    }

    #[test]
    fn a_clean_checkout_is_named_by_its_commit_and_an_untracked_file_refuses_it() {
        let dir = tempfile::tempdir().unwrap();
        let repo = dir.path().join("repo");
        repository(&repo, "one");
        let clean = checkout(&repo).unwrap();
        assert_eq!(clean.commit.len(), 40);
        assert_eq!(clean.dir, repo.canonicalize().unwrap());

        std::fs::write(repo.join("notes"), "not committed").unwrap();
        let error = format!("{:#}", checkout(&repo).unwrap_err());
        assert!(error.contains("has 1 uncommitted or untracked"), "{error}");
        assert!(checkout(&dir.path().join("missing")).is_err());
    }

    #[test]
    fn the_core_file_check_agrees_with_this_process_limits() {
        let limits = std::fs::read_to_string("/proc/self/limits").ok();
        let off = limits.as_deref().and_then(core_limit) == Some("0");
        assert_eq!(require_no_core_files().is_ok(), off);
    }

    #[test]
    fn the_worker_is_built_into_the_folder_of_its_commit() {
        let dir = tempfile::tempdir().unwrap();
        let cargo = cargo(dir.path());
        worker(dir.path(), "built", "same");
        let checkout = Checkout {
            dir: dir.path().to_path_buf(),
            commit: "abc123".to_string(),
        };
        let work = dir.path().join("work");
        let built = build_worker(&cargo, &checkout, &work).unwrap();
        assert_eq!(built, work.join("build/abc123/msl-fast/rumoca-worker"));
        assert!(built.is_file());

        let failing = tool(dir.path(), "failing-cargo", "exit 1");
        let error = build_worker(&failing, &checkout, &work).unwrap_err();
        assert_eq!(format!("{error:#}"), "the worker of abc123 did not build");
        let idle = tool(dir.path(), "idle-cargo", "exit 0");
        let other = Checkout {
            commit: "def456".to_string(),
            ..checkout
        };
        let error = build_worker(&idle, &other, &work).unwrap_err();
        assert!(
            format!("{error:#}").starts_with("the build left no "),
            "{error:#}"
        );
    }

    #[test]
    fn two_checkouts_are_built_and_compared_and_the_record_is_written() {
        let dir = tempfile::tempdir().unwrap();
        repository(&dir.path().join("base"), "base");
        repository(&dir.path().join("head"), "head");
        worker(dir.path(), "built", "same");
        let tools = Tools {
            cargo: &cargo(dir.path()),
            perf: &perf(dir.path(), 900),
        };
        let args = arguments(dir.path(), "base", "head");
        let report = compare(&args, &tools).unwrap();
        assert_ne!(report.base_commit, report.head_commit);
        assert_eq!(report.build.perf, "perf version fixture");
        assert!(report.build.rustc.starts_with("rustc "), "{report:?}");
        assert!(report.build.command.ends_with("--bin rumoca-worker"));
        assert_eq!(report.runs_per_binary, RUNS);
        assert_eq!(report.models.len(), 1);
        assert_eq!(report.models[0].model, MODELS[4]);
        let Outcome::Compared { base, head, stages } = &report.models[0].outcome else {
            panic!("{report:?}");
        };
        assert_eq!(base.line, 600);
        assert_eq!(base, head);
        assert!(stages.iter().all(|stage| stage.base == stage.head));
        let builds = args.work.join("build");
        assert!(builds.join(&report.base_commit).is_dir());
        assert!(builds.join(&report.head_commit).is_dir());

        let record = dir.path().join("record.json");
        finish(&report, Some(&record)).unwrap();
        let written: serde_json::Value =
            serde_json::from_slice(&std::fs::read(&record).unwrap()).unwrap();
        assert_eq!(written["head_commit"], report.head_commit.as_str());
        assert_eq!(written["models"][0]["outcome"], "compared");
    }

    #[test]
    fn one_commit_is_built_once_and_compared_with_itself() {
        let dir = tempfile::tempdir().unwrap();
        repository(&dir.path().join("only"), "only");
        worker(dir.path(), "built", "same");
        let tools = Tools {
            cargo: &cargo(dir.path()),
            perf: &perf(dir.path(), 900),
        };
        let args = arguments(dir.path(), "only", "only");
        let report = compare(&args, &tools).unwrap();
        assert_eq!(report.base_commit, report.head_commit);
        assert_eq!(
            std::fs::read_dir(args.work.join("build")).unwrap().count(),
            1
        );
        assert!(report.without_result().is_empty());
    }

    #[test]
    fn a_model_without_a_result_fails_the_command() {
        let dir = tempfile::tempdir().unwrap();
        repository(&dir.path().join("only"), "only");
        tool(dir.path(), "built", "echo 'refused' >&2; exit 2");
        let tools = Tools {
            cargo: &cargo(dir.path()),
            perf: &perf(dir.path(), 900),
        };
        let report = compare(&arguments(dir.path(), "only", "only"), &tools).unwrap();
        let error = format!("{:#}", finish(&report, None).unwrap_err());
        assert!(
            error.starts_with("1 of 1 models have no result:\n  "),
            "{error}"
        );
        assert!(error.ends_with("refused"), "{error}");
    }

    #[test]
    fn nothing_is_built_when_no_model_is_selected_or_the_limit_is_no_time() {
        let dir = tempfile::tempdir().unwrap();
        let mut args = arguments(dir.path(), "base", "head");
        args.filter = Some("NoSuchModel".to_string());
        // Whether core files are on or not, this stops before any build.
        assert!(run(args.clone()).is_err());
        assert!(!args.work.exists());

        let tools = Tools {
            cargo: Path::new("cargo"),
            perf: Path::new("perf"),
        };
        let error = format!("{:#}", compare(&args, &tools).unwrap_err());
        assert_eq!(error, "no compared model's name contains NoSuchModel");
        args.filter = None;
        args.run_limit = 0.0;
        let error = format!("{:#}", compare(&args, &tools).unwrap_err());
        assert_eq!(error, "--run-limit 0 is not a time");
        assert!(!args.work.exists());
    }
}
