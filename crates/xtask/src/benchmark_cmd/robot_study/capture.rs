// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Each acquired cell is committed by atomic rename only after its evidence passes validation.

use super::{Args, Case, Context, Engine, Method, Plan, Robot, Sample};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context as _, Result, ensure};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    io::Write,
    path::{Component, Path, PathBuf},
    process::{Command, ExitStatus},
    time::{Duration, SystemTime, UNIX_EPOCH},
};

#[cfg(test)]
mod tests;

const FORMAT: u32 = 3;

#[derive(Clone, Debug, Serialize, Deserialize)]
pub(super) struct Manifest {
    format: u32,
    started_unix_s: u64,
    pub(super) revision: String,
    pub(super) edits: Option<String>,
    pub(super) machine: serde_json::Value,
    pub(super) plan: Plan,
    tools: BTreeMap<String, String>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub(super) struct Recorded {
    pub(super) case: Case,
    pub(super) samples: Vec<Sample>,
    files: BTreeMap<PathBuf, String>,
}

pub(super) fn directory(dir: &Path, resume: bool) -> Result<PathBuf> {
    if resume {
        ensure!(dir.is_dir(), "missing run directory {}", dir.display());
    } else {
        if let Some(parent) = dir.parent() {
            fs::create_dir_all(parent)?;
        }
        fs::create_dir(dir).with_context(|| {
            format!(
                "expected a new directory at {}. Use --resume to continue an existing run",
                dir.display()
            )
        })?;
    }
    Ok(dir.canonicalize()?)
}

pub(super) fn trace(
    ctx: &Context,
    cmd: &Command,
    log: &str,
    status: ExitStatus,
    started: SystemTime,
    elapsed: Duration,
) -> Result<()> {
    let mut file = fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(ctx.out.join("commands.jsonl"))?;
    let args = cmd
        .get_args()
        .map(|a| a.to_string_lossy())
        .collect::<Vec<_>>();
    let entry = serde_json::json!({
        "command":cmd.get_program().to_string_lossy(),"arguments":args,"log":log,
        "started_unix_ms":started.duration_since(UNIX_EPOCH)?.as_millis(),
        "process_wall_s":elapsed.as_secs_f64(),"exit":status.code(),
    });
    writeln!(file, "{entry}")?;
    Ok(())
}

fn git(root: &Path, args: &[&str]) -> Result<Vec<u8>> {
    let result = xtask::git_at(root).args(args).output()?;
    ensure!(result.status.success(), "Git source identification failed");
    Ok(result.stdout)
}

fn source(root: &Path) -> Result<(String, Option<String>)> {
    let revision = String::from_utf8(git(root, &["rev-parse", "HEAD"])?)?
        .trim()
        .to_owned();
    let diff = git(
        root,
        &[
            "diff",
            "--no-ext-diff",
            "--binary",
            "HEAD",
            "--",
            "Cargo.toml",
            "Cargo.lock",
            "crates",
            "modelica",
            "infra/benchmarks",
            "examples/benchmarks",
        ],
    )?;
    let files = git(
        root,
        &[
            "ls-files",
            "--others",
            "--exclude-standard",
            "-z",
            "--",
            "crates",
            "modelica",
            "infra/benchmarks",
            "examples/benchmarks",
        ],
    )?;
    if diff.is_empty() && files.is_empty() {
        return Ok((revision, None));
    }
    let mut hasher = Sha256::new();
    hasher.update(&diff);
    for rel in files.split(|b| *b == 0).filter(|s| !s.is_empty()) {
        let path = root.join(std::str::from_utf8(rel)?);
        hasher.update(rel);
        hasher.update(hash(&path)?.as_bytes());
    }
    Ok((revision, Some(format!("{:x}", hasher.finalize()))))
}

fn tools(ctx: &Context) -> Result<BTreeMap<String, String>> {
    let mut tools = BTreeMap::new();
    for (key, path) in [
        ("Cargo.lock", ctx.root.join("Cargo.lock")),
        ("compiler", ctx.compiler.clone()),
        ("nvcc", ctx.nvcc.clone()),
        ("xtask", ctx.xtask.clone()),
        ("Modelica", ctx.msl.join("Modelica 4.1.0/package.mo")),
    ] {
        tools.insert(key.to_owned(), hash(&path)?);
    }
    if !ctx.cublas.as_os_str().is_empty() {
        tools.insert("cuBLAS".into(), hash(&ctx.cublas)?);
    }
    Ok(tools)
}

fn compatible(machine: &serde_json::Value, prior: &serde_json::Value) -> bool {
    [
        "device_sha256",
        "name",
        "arch",
        "memory_mib",
        "driver",
        "nvcc",
        "host",
        "power_limit_w",
    ]
    .iter()
    .all(|k| machine[k] == prior[k])
}

fn load_manifest(dir: &Path) -> Result<Manifest> {
    let bytes = fs::read(dir.join("manifest.json"))?;
    ensure!(
        format!("{:x}", Sha256::digest(&bytes)) == fs::read_to_string(dir.join("manifest.sha256"))?,
        "changed study manifest"
    );
    let data: Manifest = serde_json::from_slice(&bytes)?;
    ensure!(
        data.format == FORMAT && !data.plan.cases.is_empty(),
        "unknown or empty experiment"
    );
    Ok(data)
}

fn write_manifest(dir: &Path, value: &Manifest) -> Result<()> {
    let bytes = serde_json::to_vec_pretty(value)?;
    fs::write(
        dir.join("manifest.sha256"),
        format!("{:x}", Sha256::digest(&bytes)),
    )?;
    fs::write(dir.join("manifest.json"), bytes)?;
    Ok(())
}

pub(super) fn manifest(ctx: &Context, dir: &Path, plan: Plan, args: &Args) -> Result<Manifest> {
    let (revision, edits) = source(&ctx.root)?;
    if edits.is_some() {
        eprintln!("Working tree edits detected. The report will mark this run as exploratory.");
    }
    let tools = tools(ctx)?;
    let machine = serde_json::to_value(&ctx.machine)?;
    let path = dir.join("manifest.json");
    if args.resume && path.is_file() {
        let prior = load_manifest(dir)?;
        ensure!(
            prior.format == FORMAT
                && plan == prior.plan
                && prior.revision == revision
                && prior.edits == edits
                && prior.tools == tools
                && compatible(&machine, &prior.machine),
            "different plan, GPU, build, drivers or checkout. Use a new output directory"
        );
        return Ok(prior);
    }
    ensure!(
        !dir.exists(),
        "incomplete evidence manifest. Use a new directory"
    );
    let value = Manifest {
        format: FORMAT,
        started_unix_s: SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs(),
        revision,
        edits,
        machine,
        plan,
        tools,
    };
    fs::create_dir_all(dir)?;
    write_manifest(dir, &value)?;
    Ok(value)
}

fn stable_source(root: &Path, manifest: &Manifest) -> Result<()> {
    if manifest.edits.is_none() {
        let (revision, edits) = source(root)?;
        ensure!(
            revision == manifest.revision && edits.is_none(),
            "benchmark source changed during the study. Keep the evidence and start a fresh run"
        );
    }
    Ok(())
}

fn safe(path: &Path) -> bool {
    !path.as_os_str().is_empty() && path.components().all(|s| matches!(s, Component::Normal(_)))
}

fn validate_curve(case: &Case, plan: &Plan, s: &Sample) -> Result<()> {
    let expected =
        case.method == Method::NablaPo && case.robot != Robot::Microduck && !plan.native_only;
    ensure!(
        s.curve.0.is_empty() != expected,
        "wrong checkpoint coverage for {}",
        case.id()
    );
    if !expected {
        ensure!(
            !s.quality.contains_key("success_fraction"),
            "unexpected carry score"
        );
        return Ok(());
    }
    let last = s.curve.validate(if plan.smoke { 3 } else { 600 })?;
    ensure!(last <= s.seconds + 0.001, "checkpoint after final export");
    let summary = s.curve.summary()?;
    for k in ["first_90_update", "time_to_90_s"] {
        ensure!(
            summary.contains_key(k) == s.quality.contains_key(k),
            "inconsistent carry threshold at {k}"
        );
    }
    for (k, v) in summary {
        let metric = s.quality.get(&k).context("missing carry quality metric")?;
        ensure!(
            (metric - v).abs() < 1e-10,
            "inconsistent carry quality at {k}"
        );
    }
    Ok(())
}

fn validate(case: &Case, plan: &Plan, samples: &[Sample]) -> Result<()> {
    let n = case
        .decisions(plan.smoke)
        .checked_mul(case.worlds as u64)
        .context("transition overflow")?;
    let order = if case.engines.contains(&Engine::Nabla) {
        "nabla-first"
    } else {
        "warp-first"
    };
    let mut keys = BTreeSet::new();
    for s in samples {
        ensure!(
            s.transitions == n
                && n > 0
                && s.seconds.is_finite()
                && s.seconds > 0.
                && (n as f64 / s.seconds).is_finite(),
            "invalid clock or transition count"
        );
        ensure!(
            case.seeds.contains(&s.seed)
                && case.engines.contains(&s.engine)
                && keys.insert((s.seed, s.engine, s.block.as_str())),
            "unexpected or duplicate trajectory"
        );
        validate_curve(case, plan, s)?;
        let block = match case.method {
            Method::NablaPo => s.block == "full",
            Method::Ppo => s.block == "rumoca-first" || s.block == order,
        };
        ensure!(
            block && safe(&s.evidence),
            "invalid crossover block or evidence path"
        );
        ensure!(
            s.quality.values().all(|v| v.is_finite()),
            "invalid training metrics"
        );
    }
    let count = if case.method == Method::Ppo { 2 } else { 1 };
    ensure!(
        !samples.is_empty() && keys.len() == case.engines.len() * case.seeds.len() * count,
        "incomplete paired measurements"
    );
    Ok(())
}

fn portable(path: &Path) -> bool {
    // Some trainers store weights and optimizer state as JSON alongside the metrics.
    if matches!(
        path.file_name().and_then(|s| s.to_str()),
        Some("policy.json" | "update.json" | "initial.json")
    ) {
        return false;
    }
    matches!(
        path.extension().and_then(|s| s.to_str()),
        Some("log" | "tsv" | "json" | "jsonl" | "toml" | "sha256")
    )
}

fn copy_files(ctx: &Context, dir: &Path, samples: &[Sample]) -> Result<BTreeMap<PathBuf, String>> {
    let mut files = BTreeMap::new();
    for entry in walkdir::WalkDir::new(&ctx.out).follow_links(false) {
        let entry = entry?;
        if !entry.file_type().is_file() {
            continue;
        }
        let path = entry.path();
        let rel = path.strip_prefix(&ctx.out)?;
        if !samples.iter().any(|s| s.evidence == rel)
            && (!portable(rel) || entry.metadata()?.len() > 32 * 1024 * 1024)
        {
            continue;
        }
        let dst = dir.join(rel);
        fs::create_dir_all(dst.parent().context("missing evidence parent")?)?;
        fs::copy(path, &dst)?;
        files.insert(rel.to_owned(), hash(&dst)?);
    }
    Ok(files)
}

fn write_record(dir: &Path, record: &Recorded) -> Result<()> {
    let bytes = serde_json::to_vec_pretty(record)?;
    fs::write(dir.join("cell.json"), &bytes)?;
    fs::write(
        dir.join("cell.sha256"),
        format!("{:x}", Sha256::digest(&bytes)),
    )?;
    Ok(())
}

fn read(dir: &Path, case: &Case, plan: &Plan) -> Result<Recorded> {
    let metadata = fs::read(dir.join("cell.json"))?;
    ensure!(
        format!("{:x}", Sha256::digest(&metadata)) == fs::read_to_string(dir.join("cell.sha256"))?,
        "changed cell manifest for {}",
        case.id()
    );
    let record: Recorded = serde_json::from_slice(&metadata)?;
    ensure!(&record.case == case, "case does not match plan");
    validate(case, plan, &record.samples)?;
    for (file, digest) in &record.files {
        ensure!(
            safe(file) && hash(&dir.join(file))? == *digest,
            "damaged evidence at {}",
            file.display()
        );
    }
    for sample in &record.samples {
        ensure!(
            record.files.contains_key(&sample.evidence)
                && dir.join(&sample.evidence).metadata()?.len() > 0,
            "missing raw measurement for {}",
            case.id()
        );
    }
    Ok(record)
}

pub(super) fn acquire(
    ctx: &mut Context,
    out: &Path,
    case: &Case,
    manifest: &Manifest,
) -> Result<Recorded> {
    let name = case.id();
    let bundle = out.join("evidence");
    let dir = bundle.join(&name);
    if dir.exists() {
        println!("  Checking existing measurements");
        return read(&dir, case, &manifest.plan);
    }
    let base = out.join("raw").join(&name);
    fs::create_dir_all(&base)?;
    ctx.out = tempfile::Builder::new()
        .prefix("run-")
        .tempdir_in(base)?
        .keep();
    let samples = super::telemetry::measure(ctx, case)
        .with_context(|| format!("measure {name} in {}", ctx.out.display()))?;
    stable_source(&ctx.root, manifest)?;
    validate(case, &manifest.plan, &samples)?;
    let tmp = tempfile::tempdir_in(&bundle)?;
    let files = copy_files(ctx, tmp.path(), &samples)?;
    let record = Recorded {
        case: case.clone(),
        samples,
        files,
    };
    write_record(tmp.path(), &record)?;
    let verified = read(tmp.path(), case, &manifest.plan)?;
    fs::rename(tmp.path(), dir)?;
    Ok(verified)
}

pub(super) fn load(path: &Path) -> Result<(Manifest, Vec<Recorded>)> {
    let base = if path.join("evidence/manifest.json").is_file() {
        path.join("evidence")
    } else {
        path.to_owned()
    };
    let data = load_manifest(&base)?;
    let mut seen = BTreeSet::new();
    let mut records = vec![];
    for case in &data.plan.cases {
        ensure!(
            !case.engines.is_empty() && !case.seeds.is_empty() && seen.insert(case.id()),
            "invalid experiment plan"
        );
        records.push(read(&base.join(case.id()), case, &data.plan)?);
    }
    Ok((data, records))
}
