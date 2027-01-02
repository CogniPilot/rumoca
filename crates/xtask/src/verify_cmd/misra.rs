//! GAL-029..031. Reproduce and build the public CLI's C outputs.
//! Generator guideline evidence belongs to the separate project ledger.

#[cfg(test)]
mod tests;

use super::embedded::{emit, resolve_compiler};
use anyhow::{Context, Result, ensure};
use clap::Args;
use serde_json::json;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const TARGETS: [&str; 2] = ["galec-production", "embedded-c-galec"];
const RUNTIME: [&str; 2] = ["rumoca_galec_kernels.c", "rumoca_galec_kernels.h"];
const LINK_PROBE: &str = "int main(void) { return 0; }\n";
const LINK_FLAGS: &[&str] = &["-std=c99", "-lm"];
const DESIGN_PROFILE: &str = "MISRA C:2025";
const C99: &[&str] = &[
    "-std=c99",
    "-O2",
    "-fno-common",
    "-ffp-contract=off",
    "-pedantic",
    "-Wall",
    "-Wextra",
    "-Wconversion",
    "-Wdouble-promotion",
    "-Wsign-conversion",
    "-Wshadow",
    "-Wundef",
    "-Wcast-qual",
    "-Wstrict-prototypes",
    "-Wmissing-prototypes",
    "-Wvla",
    "-Werror",
    "-x",
    "c",
];

#[derive(Debug, Args, Clone, PartialEq, Eq, Default)]
pub(crate) struct VerifyGeneratedCArgs {
    /// Check this Modelica file instead of examples/models/GalecCounter.mo.
    #[arg(long, requires = "model")]
    entry: Option<PathBuf>,
    /// Class to compile from --entry.
    #[arg(long, requires = "entry")]
    model: Option<String>,
    /// Public rumoca binary. By default build it from the workspace.
    #[arg(long)]
    rumoca_binary: Option<PathBuf>,
}

pub(super) fn sha256(path: &Path) -> Result<String> {
    let mut digest = Sha256::new();
    std::io::copy(&mut fs::File::open(path)?, &mut digest)?;
    Ok(format!("{:x}", digest.finalize()))
}

/// Retain only the C product, with relative names for reproducible diagnostics.
/// Both targets place their complete C library in a single directory.
fn generate(
    rumoca: &Path,
    entry: &Path,
    model: &str,
    target: &str,
    destination: &Path,
) -> Result<BTreeMap<String, String>> {
    let temp = tempfile::tempdir()?;
    let product = emit::emit(
        model,
        entry,
        target,
        &emit::EmitContext {
            rumoca,
            source_root: entry.parent().context("entry has no source root")?,
            out_dir: &temp.path().join("generated"),
            cache_dir: &temp.path().join("cache"),
        },
    )?;
    // Neither model unit needs to call the shared kernels. A successful
    // compile or link alone cannot detect an omitted library (or model).
    let model_source = product.state_header.with_extension("c");
    ensure!(
        product.sources.contains(&model_source)
            && model_source
                .file_name()
                .is_some_and(|name| name != RUNTIME[0]),
        "missing distinct model translation unit for {}",
        product.state_header.display()
    );
    fs::create_dir_all(destination)?;
    let mut files = BTreeMap::new();
    for path in product.sources.iter().chain(&product.headers) {
        let name = path
            .file_name()
            .and_then(|s| s.to_str())
            .context("invalid C file name")?;
        ensure!(
            path.parent() == product.state_header.parent(),
            "unexpected C directory: {name}"
        );
        let output = destination.join(name);
        fs::copy(path, &output)?;
        files.insert(name.to_owned(), sha256(&output)?);
    }
    for name in RUNTIME {
        ensure!(
            files.contains_key(name),
            "missing shared runtime file: {name}"
        );
    }
    Ok(files)
}

fn preflight(dir: &Path, files: &BTreeMap<String, String>) -> Result<Vec<String>> {
    let build = tempfile::tempdir()?;
    let deps_path = build.path().join("dependencies.d");
    let mut link = Command::new("cc");
    let mut units = Vec::new();
    let mut included = std::collections::BTreeSet::new();
    for name in files.keys() {
        // Refuse a stale --rumoca-binary, including one with older shared
        // kernels. The banner identifies the profile, never a compliance result.
        let text = fs::read_to_string(dir.join(name))?;
        ensure!(
            text.split_once("*/").is_some_and(|(banner, _)| {
                banner.starts_with("/*")
                    && banner.contains(DESIGN_PROFILE)
                    && banner.contains("MISRA compliance and DO-178C compliance are not claimed")
            }),
            "missing {DESIGN_PROFILE} design profile or disclaimer in {name}"
        );
        let mut command = Command::new("cc");
        command.current_dir(dir).args(C99);
        if name.ends_with(".c") {
            let object = build.path().join(format!("unit-{}.o", units.len()));
            command
                .args(["-MMD", "-MF"])
                .arg(&deps_path)
                .args(["-c", name, "-o"])
                .arg(&object);
            link.arg(object);
            units.push(name.clone());
        } else {
            command.args(["-fsyntax-only", name]);
        }
        crate::run_status_quiet(command)?;
        if name.ends_with(".c") {
            let deps = fs::read_to_string(&deps_path)?;
            included.extend(
                deps.split_whitespace()
                    .map(|s| s.trim_start_matches("./").to_owned()),
            );
            fs::remove_file(&deps_path)?;
        }
    }
    ensure!(!units.is_empty(), "no generated translation units");
    for header in files.keys().filter(|name| name.ends_with(".h")) {
        ensure!(
            included.contains(header),
            "header outside compiled translation units: {header}"
        );
    }
    // Link the exact objects just checked, with no archive selection. The
    // synthetic entry point is outside the product and is never executed.
    let probe = build.path().join("probe.c");
    fs::write(&probe, LINK_PROBE)?;
    link.arg(probe)
        .args(LINK_FLAGS)
        .arg("-o")
        .arg(build.path().join("host"));
    crate::run_status_quiet(link).context("host link of generated objects failed")?;
    Ok(units)
}

pub(super) fn run(root: &Path, args: &VerifyGeneratedCArgs) -> Result<()> {
    let rumoca = resolve_compiler(root, args.rumoca_binary.as_deref())?;
    let entry = root.join(
        args.entry
            .as_deref()
            .unwrap_or(Path::new("examples/models/GalecCounter.mo")),
    );
    let model = args.model.as_deref().unwrap_or("GalecCounter");
    let reports = root.join("target/verification/misra");
    fs::create_dir_all(&reports)?;
    // A failed, interrupted or concurrent check can never reuse a green report.
    let evidence = tempfile::Builder::new()
        .prefix("run-")
        .tempdir_in(reports)?
        .keep();
    println!("Generated C evidence: {}", evidence.display());
    let repeat = tempfile::tempdir()?;
    let mut products = BTreeMap::new();
    let mut inventory = BTreeMap::new();
    for target in TARGETS {
        let dir = evidence.join(target);
        let files = generate(&rumoca, &entry, model, target, &dir)?;
        let again = generate(&rumoca, &entry, model, target, &repeat.path().join(target))?;
        ensure!(
            files == again,
            "C/H re-render differs for {target}: {files:?} vs {again:?}"
        );
        products.insert(target, preflight(&dir, &files)?);
        inventory.insert(target, files);
    }
    let [production, embedded] = TARGETS;
    for name in RUNTIME {
        ensure!(
            inventory[production][name] == inventory[embedded][name],
            "shared runtime differs between targets: {name}"
        );
    }
    let cc = Command::new("cc").arg("--version").output()?;
    ensure!(cc.status.success(), "cannot identify cc");
    let inputs = json!({
        "design_profile": DESIGN_PROFILE, "evidence_kind": "c99-build-inventory",
        "model": model, "entry_sha256": sha256(&entry)?, "rumoca_sha256": sha256(&rumoca)?,
        "cc": String::from_utf8(cc.stdout)?, "cc_flags": C99, "files_sha256": inventory,
        "translation_units": products, "preflight_only": true,
        "shared_runtime": RUNTIME,
        "host_link": {"inputs": "all-translation-units-per-target", "flags": LINK_FLAGS,
            "probe": LINK_PROBE, "executed": false},
        "misra_assessed": false, "release_authorized": false,
    });
    fs::write(
        evidence.join("preflight.json"),
        serde_json::to_vec_pretty(&inputs)?,
    )?;
    println!(
        "C99 compilation, host link and inventory only. No MISRA assessment or release authorization."
    );
    Ok(())
}
