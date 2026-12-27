// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep the live substitution separate from every unmodified trainer report.

use super::NativeFit;
use anyhow::{Result, ensure};
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

impl NativeFit {
    pub(in crate::benchmark_cmd::nabla) fn enabled(&self) -> bool {
        self.native_fit.is_some()
    }

    fn paths(&self) -> Result<(PathBuf, PathBuf)> {
        let (Some(folder), Some(blas)) = (&self.native_fit, &self.cublas) else {
            anyhow::bail!("expected both --native-fit and --cublas");
        };
        let folder = folder.canonicalize()?;
        ensure!(
            folder.join("fit.cubin").is_file() && folder.join("libactor_update.so").is_file(),
            "expected fit.cubin and libactor_update.so in --native-fit"
        );
        ensure!(
            blas.is_absolute() && blas.is_file(),
            "expected an absolute cuBLAS file"
        );
        Ok((folder, blas.canonicalize()?))
    }

    pub(super) fn configure(&self, cmd: &mut Command) -> Result<()> {
        if self.enabled() {
            let (folder, blas) = self.paths()?;
            cmd.arg(folder).arg(blas);
        } else {
            cmd.args(["-", "-"]);
        }
        Ok(())
    }

    fn stamp(&self) -> Result<String> {
        let (folder, blas) = self.paths()?;
        let mut stamp = String::new();
        for file in [
            folder.join("fit.cubin"),
            folder.join("libactor_update.so"),
            blas,
        ] {
            let mut digest = Sha256::new();
            std::io::copy(&mut fs::File::open(file)?, &mut digest)?;
            stamp.push_str(&format!("{:x}\n", digest.finalize()));
        }
        Ok(stamp)
    }

    pub(super) fn seal(&self, out: &Path) -> Result<()> {
        if self.enabled() {
            fs::write(out.join("actor.sha256"), self.stamp()?)?;
        }
        Ok(())
    }

    pub(in crate::benchmark_cmd::nabla) fn verify(&self, out: &Path, updates: u32) -> Result<()> {
        let witness = out.join("actor.checks");
        let stamp = out.join("actor.sha256");
        if self.enabled() {
            ensure!(
                fs::read_to_string(stamp)? == self.stamp()?,
                "changed native actor deployment"
            );
            let count: u32 = fs::read_to_string(witness)?.parse()?;
            ensure!(
                count == updates,
                "observed {count} native actor fits, expected {updates}"
            );
            println!("Verified {count} native actor fits in the external trainer");
        } else {
            ensure!(
                !witness.try_exists()? && !stamp.try_exists()?,
                "unexpected native actor in an upstream run"
            );
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reference_rejects_native_actor_evidence() -> Result<()> {
        let out = tempfile::tempdir()?;
        let reference = NativeFit::default();
        reference.verify(out.path(), 3)?;
        fs::write(out.path().join("actor.checks"), "3")?;
        assert!(reference.verify(out.path(), 3).is_err());
        Ok(())
    }

    #[test]
    fn only_counted_calls_to_the_same_deployment_pass() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let root = temp.path().canonicalize()?;
        let active = NativeFit {
            native_fit: Some(root.clone()),
            cublas: Some(root.join("blas")),
        };
        for file in ["fit.cubin", "libactor_update.so", "blas"] {
            fs::write(root.join(file), file)?;
        }
        active.seal(&root)?;
        assert!(active.verify(&root, 3).is_err());
        fs::write(root.join("actor.checks"), "3")?;
        active.verify(&root, 3)?;
        assert!(active.verify(&root, 4).is_err());
        fs::write(root.join("fit.cubin"), "different")?;
        assert!(active.verify(&root, 3).is_err());
        Ok(())
    }
}
