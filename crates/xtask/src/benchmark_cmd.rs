use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path, process::Command};

pub(crate) mod agibot_speed;
pub(crate) mod agibot_warp_replay;
pub(crate) mod cuda_map_stages;
pub(crate) mod cuda_radix;
pub(crate) mod ephemeris;
pub(crate) mod hobie_replay;
pub(crate) mod manifest;
pub(crate) mod microduck_cpu;
pub(crate) mod microduck_cuda;
pub(crate) mod microduck_speed;
pub(crate) mod mjlab_agibot;
pub(crate) mod neural;
pub(crate) mod python_reference;

fn first_allowed_core() -> Result<usize> {
    fs::read_to_string("/proc/self/status")?
        .lines()
        .find_map(|line| line.strip_prefix("Cpus_allowed_list:"))
        .and_then(|list| list.trim().split([',', '-']).next())
        .context("cannot determine the benchmark CPU affinity")?
        .parse()
        .context("invalid benchmark CPU affinity")
}

#[derive(Deserialize)]
struct Source {
    url: String,
    rev: String,
}

fn git(dir: &Path, args: &[&str]) -> Result<String> {
    let result = Command::new("git").arg("-C").arg(dir).args(args).output()?;
    ensure!(
        result.status.success(),
        "git {}: {}",
        args[0],
        String::from_utf8_lossy(&result.stderr)
    );
    Ok(String::from_utf8(result.stdout)?.trim().to_owned())
}

/// Whether `path` is the top of its own git checkout. Git prints its top level
/// in its own form (`C:/...` with forward slashes on Windows), so both sides are
/// canonicalized by the operating system before they are compared; comparing
/// git's text with a canonical path (`\\?\C:\...` on Windows) never matched there.
fn is_checkout_root(path: &Path) -> Result<bool> {
    let top = git(path, &["rev-parse", "--show-toplevel"])?;
    Ok(Path::new(&top).canonicalize()? == path.canonicalize()?)
}

fn checkout(parent: &Path, name: &str, source: &Source) -> Result<()> {
    let path = parent.join(name);
    if path.exists() {
        ensure!(
            is_checkout_root(&path)?
                && git(&path, &["rev-parse", "HEAD"])? == source.rev
                && git(&path, &["status", "--porcelain", "--untracked-files=no"])?.is_empty(),
            "{} is not a clean checkout of {}",
            path.display(),
            source.rev
        );
        return Ok(());
    }
    let workspace = tempfile::tempdir_in(parent)?;
    let temporary = workspace.path().join("checkout");
    fs::create_dir(&temporary)?;
    git(&temporary, &["init", "-q"])?;
    git(&temporary, &["remote", "add", "origin", &source.url])?;
    git(
        &temporary,
        &[
            "fetch",
            "--no-recurse-submodules",
            "--depth=1",
            "origin",
            &source.rev,
        ],
    )?;
    git(
        &temporary,
        &[
            "-c",
            "submodule.recurse=false",
            "checkout",
            "--detach",
            "-q",
            &source.rev,
        ],
    )?;
    ensure!(
        git(&temporary, &["rev-parse", "HEAD"])? == source.rev,
        "checkout revision differs"
    );
    fs::rename(temporary, path)?;
    Ok(())
}

pub(crate) fn estimator_sources(destination: &Path) -> Result<()> {
    let pins: BTreeMap<String, Source> = serde_json::from_str(include_str!(
        "../../../infra/benchmarks/estimation/revisions.json"
    ))?;
    fs::create_dir_all(destination)?;
    for (name, source) in pins {
        checkout(destination, &name, &source).with_context(|| format!("fetching {name}"))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pinned_checkout_is_repeatable_and_keeps_modified_files() -> Result<()> {
        let origin = tempfile::tempdir()?;
        git(origin.path(), &["init", "-q"])?;
        fs::write(origin.path().join("data"), b"original")?;
        git(origin.path(), &["add", "data"])?;
        git(
            origin.path(),
            &[
                "-c",
                "user.name=Test",
                "-c",
                "user.email=test@example.invalid",
                "-c",
                "commit.gpgsign=false",
                "commit",
                "-qm",
                "fixture",
            ],
        )?;
        let pin = Source {
            url: origin.path().display().to_string(),
            rev: git(origin.path(), &["rev-parse", "HEAD"])?,
        };
        let dest = tempfile::tempdir()?;
        checkout(dest.path(), "firmware", &pin)?;
        assert!(is_checkout_root(&dest.path().join("firmware"))?);
        // A directory inside another checkout is not a checkout of its own.
        fs::create_dir(dest.path().join("firmware/nested"))?;
        assert!(!is_checkout_root(&dest.path().join("firmware/nested"))?);
        checkout(dest.path(), "firmware", &pin)?;
        let data = dest.path().join("firmware/data");
        fs::write(&data, b"local change")?;
        assert!(checkout(dest.path(), "firmware", &pin).is_err());
        assert_eq!(fs::read(data)?, b"local change");
        Ok(())
    }
}
