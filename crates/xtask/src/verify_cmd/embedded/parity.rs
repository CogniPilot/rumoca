//! The binary32 result pin: run the emitted C on the host with the row's
//! driver and compare the SHA-256 of every output byte with the pinned digest.
//!
//! Size alone can be won by computing something else, so a comparison row is
//! only admissible with this pin beside it. The driver is checked into this
//! repository and fixes the inputs; its own digest is pinned too, so editing
//! the inputs is a visible change to the pin rather than a run that passes.
//!
//! The host build is IEEE binary32 throughout: `-ffp-contract=off` keeps the
//! compiler from fusing a multiply into an add, which would change the bits
//! the emitted C specifies. A host that cannot build or run the driver leaves
//! the row unmeasured, and an unmeasured row is red.

use super::emit::{Emission, combined, describe, indent, tail};
use super::manifest::Parity;
use anyhow::{Context, Result, bail};
use sha2::{Digest, Sha256};
use std::fs;
use std::path::Path;
use std::process::Command;

/// Host compiler flags. Fixed here, beside the reason for each, so a pin is a
/// statement about one command line.
pub(crate) const HOST_FLAGS: [&str; 4] = ["-O2", "-std=c99", "-ffp-contract=off", "-fno-fast-math"];

/// What the pin observed, and the commands that observed it.
pub(crate) struct Observed {
    pub(crate) driver_sha256: String,
    pub(crate) output_sha256: String,
    pub(crate) command_line: String,
}

/// Build the driver against `emission` with `host_cc`, run it, and hash what
/// it writes.
pub(crate) fn observe(
    parity: &Parity,
    repository: &Path,
    emission: &Emission,
    host_cc: &str,
    work_dir: &Path,
) -> Result<Observed> {
    let driver = repository.join(&parity.driver);
    let source = fs::read(&driver)
        .with_context(|| format!("failed to read parity driver {}", driver.display()))?;
    fs::create_dir_all(work_dir)
        .with_context(|| format!("failed to create {}", work_dir.display()))?;
    let program = work_dir.join("parity-driver");
    let mut build = Command::new(host_cc);
    build.args(HOST_FLAGS);
    for directory in &emission.include_dirs {
        build.arg("-I").arg(directory);
    }
    build
        .arg(&driver)
        .args(&emission.sources)
        .arg("-lm")
        .arg("-o")
        .arg(&program);
    let build_line = describe(&build);
    let output = build
        .output()
        .with_context(|| format!("failed to run `{build_line}`"))?;
    if !output.status.success() {
        bail!(
            "the parity driver did not build, so no result was checked\n    reproduce: \
             {build_line}\n{}",
            indent(&tail(&combined(&output)))
        );
    }
    let run = Command::new(&program)
        .output()
        .with_context(|| format!("failed to run {}", program.display()))?;
    if !run.status.success() {
        bail!(
            "the parity driver exited with {}, so no result was checked\n{}",
            run.status,
            indent(&tail(&String::from_utf8_lossy(&run.stderr)))
        );
    }
    if run.stdout.is_empty() {
        bail!("the parity driver wrote no output, so no result was checked");
    }
    Ok(Observed {
        driver_sha256: hex(&source),
        output_sha256: hex(&run.stdout),
        command_line: format!("{build_line}\n    then: {}", program.display()),
    })
}

/// Judge what was observed against the pin. Pure, so both red controls run as
/// unit tests.
pub(crate) fn judge(parity: &Parity, observed: &Observed) -> Vec<String> {
    let mut findings = Vec::new();
    if observed.driver_sha256 != parity.driver_sha256 {
        findings.push(format!(
            "parity driver {} has SHA-256 {}, not the pinned {}: the driver fixes the inputs, \
             so changing it changes the pin, and the new digests belong in the manifest",
            parity.driver, observed.driver_sha256, parity.driver_sha256
        ));
    }
    if observed.output_sha256 != parity.output_sha256 {
        findings.push(format!(
            "binary32 results differ from the pin: the outputs hash to {}, not {} ({}). The \
             emitted C now computes different bits for the same inputs",
            observed.output_sha256, parity.output_sha256, parity.reference
        ));
    }
    findings
}

pub(crate) fn hex(bytes: &[u8]) -> String {
    Sha256::digest(bytes)
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect()
}
