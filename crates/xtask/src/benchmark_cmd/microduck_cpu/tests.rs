use super::{HEADERS, stage};
use crate::benchmark_cmd::git;
use anyhow::Result;
use sha2::{Digest, Sha256};
use std::fs;

#[test]
fn staging_applies_the_verified_overlay_to_the_pinned_tree() -> Result<()> {
    let repo = tempfile::tempdir()?;
    let root = repo.path();
    let library = "modelica/Rumoca/package.mo";
    let header = format!("{HEADERS}/fmi3Functions.h");
    git(root, &["init", "-q"])?;
    fs::create_dir_all(root.join("modelica/Rumoca"))?;
    fs::create_dir_all(root.join(HEADERS))?;
    fs::write(root.join(library), "pinned\n")?;
    fs::write(root.join(&header), "original header\n")?;
    git(root, &["add", "--", library, &header])?;
    let revision = git(root, &["write-tree"])?;
    fs::write(root.join(library), "working copy\n")?;
    fs::remove_file(root.join(&header))?;

    let fixture = tempfile::tempdir()?;
    let patch = format!("--- a/{library}\n+++ b/{library}\n@@ -1 +1 @@\n-pinned\n+patched\n");
    let digest = Sha256::digest(patch.as_bytes());
    fs::write(fixture.path().join("library.patch"), patch)?;
    fs::write(
        fixture.path().join("SHA256SUMS"),
        format!("{digest:x}  library.patch\n"),
    )?;
    let out = tempfile::tempdir()?;
    stage(root, fixture.path(), out.path(), &revision)?;
    assert_eq!(fs::read_to_string(out.path().join(library))?, "patched\n");
    assert_eq!(
        fs::read_to_string(out.path().join(header))?,
        "original header\n"
    );
    assert_eq!(fs::read_to_string(root.join(library))?, "working copy\n");

    fs::write(fixture.path().join("library.patch"), "altered\n")?;
    let rejected = tempfile::tempdir()?;
    assert!(stage(root, fixture.path(), rejected.path(), &revision).is_err());
    assert!(!rejected.path().join(library).exists());
    Ok(())
}
