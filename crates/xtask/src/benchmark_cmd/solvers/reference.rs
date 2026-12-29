//! Only the opt-in comparison needs the external solver. The pinned version
//! has unconditional imports of its optional matrix backend. Apply the
//! feature gates to a private snapshot before Cargo resolves dependencies.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Stdio;

use anyhow::{Context, Result, ensure};
use xtask::git_at;

use crate::{run_status, verify_cmd::extract_snapshot};

pub(super) fn build_reference(source: &Path, work: &Path) -> Result<PathBuf> {
    let template = source.join("diffsol");
    let mut manifest: toml::Value =
        toml::from_str(&fs::read_to_string(template.join("Cargo.toml.in"))?)?;
    let pin = &manifest["package"]["metadata"]["upstream"];
    let rev = pin["rev"].as_str().context("Diffsol revision")?;
    let url = pin["git"].as_str().context("Diffsol repository")?;
    let cache = work.join("diffsol.git");
    fetch_revision(&cache, url, rev)?;

    let stage = tempfile::tempdir_in(work)?;
    let upstream = stage.path().join("upstream");
    extract_snapshot(&cache, rev, &upstream)?;
    let mut patch = git_at(&upstream);
    patch.arg("apply").arg(template.join("optional-faer.patch"));
    run_status(patch)?;

    let package = stage.path().join("benchmark");
    fs::create_dir(&package)?;
    // Both drivers import the very same workload from the working tree.
    let path = &mut manifest["bin"][0]["path"];
    let driver = template.join(path.as_str().context("benchmark binary path")?);
    *path = toml::Value::try_from(driver.canonicalize()?)?;
    fs::write(package.join("Cargo.toml"), toml::to_string(&manifest)?)?;
    fs::copy(template.join("Cargo.lock"), package.join("Cargo.lock"))?;
    super::build(
        &package,
        &work.join("diffsol"),
        "diffsol-benchmark",
        "diffsol-benchmark",
        super::Product::Binary,
    )
}

/// Cache only Git objects. A second run can use the pin offline, and
/// different worktrees can stage different patches without changing it.
fn fetch_revision(cache: &Path, url: &str, rev: &str) -> Result<()> {
    ensure!(
        rev.len() == 40 && rev.bytes().all(|b| b.is_ascii_hexdigit()),
        "expected a full Diffsol commit id"
    );
    fs::create_dir_all(cache)?;
    let mut init = git_at(cache);
    init.args(["init", "--bare", "--quiet"]);
    run_status(init)?;
    if !git_at(cache)
        .args(["cat-file", "-e", &format!("{rev}^{{commit}}")])
        .stderr(Stdio::null())
        .status()?
        .success()
    {
        let mut fetch = git_at(cache);
        fetch.args(["fetch", "--quiet", "--no-tags", "--depth=1", "--", url, rev]);
        run_status(fetch)?;
    }
    Ok(())
}
