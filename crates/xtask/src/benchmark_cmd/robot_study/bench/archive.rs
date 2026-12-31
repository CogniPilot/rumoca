// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exchange only evidence. Raw workspaces can contain large checkpoints,
//! build products, package caches and third-party inputs.

use anyhow::{Context as _, Result, ensure};
use std::{
    fs::{self, File},
    io::{self, Read},
    path::{Component, Path},
};
use zip::{ZipArchive, ZipWriter, write::SimpleFileOptions};

pub(super) fn write(run: &Path, output: &Path) -> Result<()> {
    let mut archive = ZipWriter::new(File::create_new(output)?);
    for entry in walkdir::WalkDir::new(run.join("evidence"))
        .follow_root_links(false)
        .sort_by_file_name()
    {
        let file = entry?;
        if file.file_type().is_dir() {
            continue;
        }
        ensure!(
            file.file_type().is_file(),
            "unexpected link or device in {}",
            file.path().display()
        );
        // ZIP names use `/` on every host, and `extract` refuses `\`.
        let name = file
            .path()
            .strip_prefix(run)?
            .iter()
            .map(|part| part.to_str().context("non-UTF8 report filename"))
            .collect::<Result<Vec<_>>>()?
            .join("/");
        archive.start_file(name, SimpleFileOptions::default())?;
        io::copy(&mut File::open(file.path())?, &mut archive)?;
    }
    archive.finish()?;
    Ok(())
}

pub(super) fn extract(input: &Path, dir: &Path) -> Result<()> {
    let mut archive = ZipArchive::new(File::open(input)?)?;
    fs::create_dir(dir)?;
    // Only regular files, written once inside a new, private directory.
    let mut left = 4_u64 * 1024 * 1024 * 1024;
    ensure!(
        archive.len() <= 100_000,
        "too many files in benchmark archive"
    );
    for i in 0..archive.len() {
        let entry = archive.by_index(i)?;
        let name = Path::new(entry.name());
        ensure!(
            entry.is_file()
                && !entry.is_symlink()
                && name.starts_with("evidence")
                && !entry.name().contains('\\')
                && name.components().all(|c| matches!(c, Component::Normal(_))),
            "unsafe entry in benchmark archive"
        );
        let size = entry.size();
        ensure!(size <= left, "oversized benchmark archive");
        let path = dir.join(name);
        fs::create_dir_all(path.parent().context("missing entry parent")?)?;
        let bytes = io::copy(&mut entry.take(size + 1), &mut File::create_new(path)?)?;
        ensure!(bytes == size, "incorrect benchmark entry size");
        left -= bytes;
    }
    Ok(())
}
