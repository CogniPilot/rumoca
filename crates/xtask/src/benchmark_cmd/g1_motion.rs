// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The clip and policy shape are shared by the native run and the external comparison.

use super::numpy::{Format, read_field};
use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};
use std::{fs::File, io::Seek, path::Path};
use zip::ZipArchive;

pub(super) const CLIP: &str = "sub12_largebox_036_original";
pub(super) const INPUT_SHA: &str =
    "e025219a51f8b468cd1f21470cbc737fbde59b656296f192a8e8741a581655ed";

const REFERENCE_HIDDEN: &[u32] = &[2048, 1024, 512, 256];

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct Actor {
    /// Experiment with the same comma-separated encoder and decoder hidden widths on both engines.
    /// Omit for the reference policy (2048,1024,512,256).
    #[arg(long, value_delimiter = ',', value_parser = clap::value_parser!(u32).range(1..))]
    actor_hidden: Vec<u32>,
}

impl Actor {
    pub(super) fn widths(&self) -> &[u32] {
        if self.actor_hidden.is_empty() {
            REFERENCE_HIDDEN
        } else {
            &self.actor_hidden
        }
    }

    pub(super) fn is_reference(&self) -> bool {
        self.widths() == REFERENCE_HIDDEN
    }

    pub(super) fn csv(&self) -> String {
        self.widths()
            .iter()
            .map(u32::to_string)
            .collect::<Vec<_>>()
            .join(",")
    }
}

pub(super) fn open(directory: &Path) -> Result<File> {
    let path = directory.join(format!("{CLIP}.npz"));
    let mut file = File::open(&path).with_context(|| path.display().to_string())?;
    let mut hash = Sha256::new();
    std::io::copy(&mut file, &mut hash)?;
    ensure!(
        format!("{:x}", hash.finalize()) == INPUT_SHA,
        "wrong OmniRetarget clip"
    );
    file.rewind()?;
    Ok(file)
}

pub(super) fn poses(directory: &Path) -> Result<Vec<u8>> {
    let mut clip = ZipArchive::new(open(directory)?)?;
    let rate = read_field(&mut clip, "fps", Format::I64, &[])?;
    ensure!(rate == 30_i64.to_le_bytes(), "expected a 30 Hz motion clip");
    read_field(&mut clip, "qpos", Format::F64, &[395, 43])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn file_name_alone_does_not_select_the_reference() -> Result<()> {
        let dir = tempfile::tempdir()?;
        std::fs::write(dir.path().join(format!("{CLIP}.npz")), b"wrong clip")?;
        assert!(
            open(dir.path())
                .unwrap_err()
                .to_string()
                .contains("wrong OmniRetarget clip")
        );
        Ok(())
    }
}
