// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Standalone Newton owners use one Modelica package and two shared definitions.
//! Preserve the package hierarchy for strict within-clause validation. Loading
//! the nested Warp directory as a top-level source root would change its name.

use anyhow::{Context, Result};
use std::{
    fs,
    path::{Path, PathBuf},
};

const OPERATORS: &str = "Benchmarks/MuJoCo/Warp";
const SHARED: &[&str] = &[
    "package.mo",
    "Benchmarks/package.mo",
    "Benchmarks/MuJoCo/package.mo",
    "Benchmarks/MuJoCo/ConstraintState.mo",
    "MathUtilities/package.mo",
    "MathUtilities/fusedMultiplyAdd.mo",
];

pub(super) fn stage(library: &Path, output: &Path) -> Result<PathBuf> {
    let sources = output.join("sources");
    fs::create_dir(&sources)?;
    let package = sources.join("Rumoca");
    fs::create_dir_all(package.join(OPERATORS))?;
    fs::create_dir(package.join("MathUtilities"))?;
    for path in SHARED {
        copy(library, &package, Path::new(path))?;
    }
    let operators = library.join(OPERATORS);
    for entry in walkdir::WalkDir::new(&operators).sort_by_file_name() {
        let entry = entry?;
        let path = entry.path();
        if entry.file_type().is_file()
            && (path.extension().is_some_and(|ext| ext == "mo")
                || entry.file_name() == "package.order")
        {
            let relative = path.strip_prefix(library)?;
            fs::create_dir_all(package.join(relative.parent().context("operator directory")?))?;
            copy(library, &package, relative)?;
        }
    }
    Ok(package)
}

fn copy(library: &Path, package: &Path, path: &Path) -> Result<()> {
    fs::copy(library.join(path), package.join(path))
        .with_context(|| format!("stage Modelica source {}", path.display()))?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resident_sources_preserve_package_paths_and_bytes() -> Result<()> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/Rumoca");
        let output = tempfile::tempdir()?;
        let package = stage(&root, output.path())?;
        assert_eq!(package.file_name().unwrap(), "Rumoca");
        for path in SHARED.iter().copied().chain([
            "Benchmarks/MuJoCo/Warp/package.mo",
            "Benchmarks/MuJoCo/Warp/package.order",
            "Benchmarks/MuJoCo/Warp/NewtonArithmetic.mo",
            "Benchmarks/MuJoCo/Warp/ContactRows.mo",
        ]) {
            assert_eq!(fs::read(package.join(path))?, fs::read(root.join(path))?);
        }
        assert!(!package.join("Benchmarks/MuJoCo/Examples").exists());
        assert!(!package.join("MathUtilities/clip.mo").exists());
        assert!(stage(&root, output.path()).is_err());
        Ok(())
    }
}
