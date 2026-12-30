// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build the compiler from this checkout and keep dependency caches outside timed runs.

use super::{Args, Context, Method, Plan, machine};
use crate::verify_cmd::{self, MSL_VERSION, cargo_target_dir};
use anyhow::{Context as _, Result, bail, ensure};
use std::{
    env, fs,
    path::{Path, PathBuf},
};

fn library(root: &Path, args: &Args) -> Result<PathBuf> {
    if let Some(path) = &args.msl {
        ensure!(
            verify_cmd::msl_cache_layout_valid(path),
            "expected the unpacked MSL {MSL_VERSION} root at {}",
            path.display()
        );
        return Ok(path.canonicalize()?);
    }
    let cache = PathBuf::from(format!("msl/ModelicaStandardLibrary-{MSL_VERSION}"));
    for parent in [cargo_target_dir(root), root.join("target")] {
        let dir = parent.join(&cache);
        if verify_cmd::msl_cache_layout_valid(&dir) {
            return Ok(dir.canonicalize()?);
        }
    }
    ensure!(
        !args.offline,
        "offline run requires cached MSL {MSL_VERSION} or --msl"
    );
    verify_cmd::cached_msl_source_root(root)
}

fn find_blas(ctx: &Context) -> Result<PathBuf> {
    let prefix = ctx
        .nvcc
        .parent()
        .and_then(Path::parent)
        .context("nvcc prefix")?;
    let mut dirs = vec![
        prefix.join("lib64"),
        prefix.join("targets/x86_64-linux/lib"),
        prefix.join("lib"),
    ];
    if let Some(paths) = env::var_os("LD_LIBRARY_PATH") {
        dirs.extend(env::split_paths(&paths).filter(|p| p.is_absolute()));
    }
    dirs.extend(["/usr/local/cuda/lib64", "/usr/lib/x86_64-linux-gnu"].map(PathBuf::from));
    for name in ["libcublas.so.12", "libcublas.so.13", "libcublas.so"] {
        if let Some(lib) = dirs
            .iter()
            .map(|p| p.join(name))
            .find(|path| path.is_file())
        {
            return Ok(lib.canonicalize()?);
        }
    }
    if let Some(path) = ctx.nabla.cublas(&ctx.cache) {
        return Ok(path.canonicalize()?);
    }
    bail!(
        "cannot locate cuBLAS for ∇PO. Install the full CUDA toolkit or use --cublas /path/to/libcublas.so.12"
    )
}

pub(super) fn lock(ctx: &Context) -> Result<fs::File> {
    let file = fs::File::create(ctx.cache.join("gpu-study.lock"))?;
    file.try_lock()
        .context("this reference cache is already in use by another study")?;
    Ok(file)
}

// Cargo replaces its executable on rebuild. Keep command dispatch and the
// manifest digest tied to the same bytes for every arm of a long study.
fn pin_tool(source: &Path, dir: &Path, name: &str) -> Result<PathBuf> {
    let local = dir.join(format!("{name}{}", env::consts::EXE_SUFFIX));
    fs::copy(source, &local).with_context(|| format!("pin {name} in {}", dir.display()))?;
    Ok(local)
}

pub(super) fn prepare(
    root: &Path,
    out: &Path,
    base: &Path,
    args: &Args,
    plan: &Plan,
) -> Result<Context> {
    let machine = machine::detect()?;
    println!(
        "Using {} ({}, {} MiB)",
        machine.name, machine.arch, machine.memory_mib
    );
    let cache = args.cache.clone().unwrap_or_else(|| base.join("cache"));
    fs::create_dir_all(&cache)?;
    let dir = tempfile::Builder::new()
        .prefix("setup-")
        .tempdir_in(out)?
        .keep();
    let xtask = pin_tool(&env::current_exe()?, &dir, "xtask")?;
    let mut ctx = Context {
        root: root.to_owned(),
        out: dir,
        modules: out.join("modules"),
        cache: cache.canonicalize()?,
        xtask,
        machine,
        nvcc: machine::nvcc()?,
        compiler: cargo_target_dir(root).join("msl-fast/rumoca"),
        msl: library(root, args)?,
        cublas: PathBuf::new(),
        agibot_mjcf: args.agibot_mjcf.clone(),
        smoke: args.smoke,
        offline: args.offline,
        native_only: args.native_only,
        mapped_replay: args.mapped_replay,
        seeds: vec![],
        external: args.external.clone(),
        nabla: args.nabla.clone(),
    };
    if plan.cases.iter().any(|c| c.method == Method::NablaPo) {
        ctx.cublas = if let Some(path) = &args.cublas {
            path.canonicalize()
                .with_context(|| format!("open cuBLAS at {}", path.display()))?
        } else {
            find_blas(&ctx)?
        };
        ensure!(ctx.cublas.is_file(), "expected a cuBLAS shared library");
    }
    ctx.exec(
        ctx.command("cargo").args([
            "build",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca",
            "--bin",
            "rumoca",
        ]),
        "build-compiler.log",
    )?;
    ensure!(
        ctx.compiler.is_file(),
        "missing Rumoca binary at {}",
        ctx.compiler.display()
    );
    ctx.compiler = pin_tool(&ctx.compiler, &ctx.out, "rumoca")?;
    Ok(ctx)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cargo_rebuild_does_not_change_study_tool() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let current = dir.path().join("current");
        fs::write(&current, b"first build")?;
        let pinned = pin_tool(&current, dir.path(), "xtask")?;
        fs::write(&current, b"second build")?;
        assert_eq!(fs::read(pinned)?, b"first build");
        Ok(())
    }
}
