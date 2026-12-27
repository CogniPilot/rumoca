// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Pin a new live trial or untimed diagnostic to a measured build.
//! The caller must also retain the external solver, policy and cuBLAS inputs.

use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
};
use walkdir::WalkDir;

pub(super) fn stage_signals(measured: &Path, output: &Path) -> Result<()> {
    // CUDA can choose a different constant table ordering on a rebuild.
    // Keep the measured code together with its port layout.
    let dest = output.join("signals");
    fs::create_dir_all(dest.join("generated"))?;
    for name in [
        "policy_signals.cubin",
        "policy_signals_bridge.cubin",
        "generated/policy_signals_layout.toml",
    ] {
        fs::copy(measured.join("signals").join(name), dest.join(name))
            .with_context(|| format!("missing measured signal artifact {name}"))?;
    }
    Ok(())
}

fn artifacts(root: &Path, trace: &Path) -> Result<BTreeSet<PathBuf>> {
    let mut files = BTreeSet::new();
    for entry in WalkDir::new(root) {
        let entry = entry?;
        if !entry.file_type().is_file() {
            continue;
        }
        let path = entry.path().strip_prefix(root)?;
        if path.starts_with(trace) || path.extension().is_some_and(|ext| ext == "cubin") {
            files.insert(path.to_owned());
        }
    }
    ensure!(
        files.iter().any(|file| file.starts_with(trace)),
        "missing measured trace"
    );
    Ok(files)
}

pub(super) fn check(measured: &Path, output: &Path, trace: &Path) -> Result<()> {
    let trace = trace.strip_prefix(output)?;
    let expected = artifacts(measured, trace)?;
    ensure!(
        expected == artifacts(output, trace)?,
        "different staged replay file sets"
    );
    let mut fingerprint = Sha256::new();
    for file in &expected {
        let bytes = fs::read(output.join(file))?;
        ensure!(
            fs::read(measured.join(file))? == bytes,
            "measured replay differs at {}",
            file.display()
        );
        let relative = file.as_os_str().as_encoded_bytes();
        fingerprint.update((relative.len() as u64).to_le_bytes());
        fingerprint.update(relative);
        fingerprint.update((bytes.len() as u64).to_le_bytes());
        fingerprint.update(bytes);
    }
    println!("training_build_v1 native={:x}", fingerprint.finalize());
    println!(
        "Matched {} local cubin and trace files to {}",
        expected.len(),
        measured.display()
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_extra_missing_or_changed_replay_inputs() -> Result<()> {
        let old = tempfile::tempdir()?;
        let new = tempfile::tempdir()?;
        let trace = new.path().join("trace-0");
        for dir in [old.path(), new.path()] {
            fs::create_dir(dir.join("trace-0"))?;
            fs::write(dir.join("trace-0/initial.bin"), [0])?;
            fs::write(dir.join("kernel.cubin"), [1])?;
        }
        let compare = || check(old.path(), new.path(), &trace);
        compare()?;
        fs::write(new.path().join("kernel.cubin"), [2])?;
        assert!(compare().is_err());
        fs::write(new.path().join("kernel.cubin"), [1])?;
        fs::write(trace.join("initial.bin"), [1])?;
        assert!(compare().is_err());
        fs::write(trace.join("initial.bin"), [0])?;
        fs::write(trace.join("extra.bin"), [1])?;
        assert!(compare().is_err());
        fs::remove_file(trace.join("extra.bin"))?;
        fs::remove_file(trace.join("initial.bin"))?;
        assert!(compare().is_err());
        Ok(())
    }
}
