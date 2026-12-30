use super::{Source, git};
use anyhow::{Context, Result};
use clap::Args as ClapArgs;
use serde_json::json;
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeMap,
    fs, io,
    path::{Path, PathBuf},
};
use walkdir::WalkDir;

#[derive(Debug, Clone, PartialEq, Eq, ClapArgs)]
pub(crate) struct Args {
    #[arg(long)]
    native_repo: PathBuf,
    #[arg(long)]
    data_root: PathBuf,
    #[arg(long)]
    results: PathBuf,
    #[arg(long)]
    lower_results: PathBuf,
    #[arg(long)]
    output: PathBuf,
    #[arg(long, default_value = "origin/main")]
    base_ref: String,
}
type Hashes = BTreeMap<String, String>;
fn record(hashes: &mut Hashes, base: &Path, path: &Path) -> Result<()> {
    let mut hash = Sha256::new();
    io::copy(&mut fs::File::open(path)?, &mut hash)?;
    let key = path
        .strip_prefix(base)?
        .to_str()
        .context("non-UTF8 evidence path")?
        .replace('\\', "/");
    hashes.insert(key, format!("{:x}", hash.finalize()));
    Ok(())
}
fn collect(base: &Path, dir: &Path, depth: usize, keep: impl Fn(&Path) -> bool) -> Result<Hashes> {
    let mut hashes = Hashes::new();
    for entry in WalkDir::new(dir).max_depth(depth) {
        let entry = entry?;
        if entry.file_type().is_file() && keep(entry.path()) {
            record(&mut hashes, base, entry.path())?;
        }
    }
    Ok(hashes)
}
pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let suffix = |p: &Path, s: &str| p.extension().and_then(|x| x.to_str()) == Some(s);
    let mut sources = collect(root, &root.join("modelica"), usize::MAX, |p| {
        suffix(p, "mo")
    })?;
    sources.extend(collect(
        root,
        &root.join("infra/modelica_models/tools/estimator_comparison"),
        1,
        |p| suffix(p, "c") || suffix(p, "py"),
    )?);
    for path in [
        "flake.nix",
        "flake.lock",
        "infra/modelica_models/tools/ci.py",
        "examples/benchmarks/estimation/revisions.json",
        "crates/xtask/src/benchmark_cmd/manifest.rs",
    ] {
        record(&mut sources, root, &root.join(path))?;
    }
    let mut captures = Hashes::new();
    let names = ["", "lower_"].into_iter().flat_map(|prefix| {
        ["0.25", "0.6"]
            .into_iter()
            .flat_map(move |speed| [7, 19, 41].map(|seed| format!("{prefix}{speed}_{seed}")))
    });
    for dir in names
        .map(|name| args.data_root.join(name))
        .filter(|dir| dir.is_dir())
    {
        captures.extend(collect(&args.data_root, &dir, 1, |_| true)?);
    }
    let pins: BTreeMap<String, Source> = serde_json::from_str(include_str!(
        "../../../../examples/benchmarks/estimation/revisions.json"
    ))?;
    let outputs = |dir: &Path| collect(dir, dir, 1, |p| suffix(p, "csv"));
    let result = json!({"date":"2026-10-07","rumoca_release":"v0.10.2","rumoca_commit":"276e82bd0fd48960ac201e782918d28bf19cf7ce",
        "px4_commit":pins["px4"].rev,"ardupilot_commit":pins["ardupilot"].rev,
        "native_harness_commit":git(&args.native_repo,&["rev-parse","HEAD"])?,
        "modelica_base_commit":git(root,&["merge-base","HEAD",&args.base_ref])?,
        "source_sha256":sources,"native_harness_sha256":collect(&args.native_repo,&args.native_repo.join("harness"),usize::MAX,|_|true)?,
        "capture_sha256":captures,"high_output_sha256":outputs(&args.results)?,"lower_output_sha256":outputs(&args.lower_results)?,
        "note":"SHA-256 identifies the reviewed source including working-tree changes. Native toolchain and environment defaults can vary across platforms."});
    fs::write(&args.output, serde_json::to_vec_pretty(&result)?)?;
    Ok(())
}
