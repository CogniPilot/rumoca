//! The raw-profile check of `cargo xtask coverage run`: before the profiles
//! of the instrumented test run are merged, every one of them must be
//! readable, and each one that is not is named with its size. A process
//! killed while it writes its profile leaves it corrupt, and one corrupt
//! profile otherwise fails the whole merge with a single file name.

use anyhow::{Result, bail};
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::process::Command;

/// One raw profile the reader refused.
#[derive(Debug, PartialEq)]
struct BadProfile {
    name: String,
    size: u64,
    error: String,
}

/// The directory `cargo llvm-cov` writes the raw profiles of a test run to:
/// `CARGO_LLVM_COV_TARGET_DIR` when set, else `llvm-cov-target` under the
/// cargo target directory.
pub(crate) fn profile_dir(root: &Path) -> PathBuf {
    let absolute = |dir: PathBuf| {
        if dir.is_relative() {
            root.join(dir)
        } else {
            dir
        }
    };
    if let Some(dir) = std::env::var_os("CARGO_LLVM_COV_TARGET_DIR") {
        return absolute(PathBuf::from(dir));
    }
    let target =
        std::env::var_os("CARGO_TARGET_DIR").map_or_else(|| root.join("target"), PathBuf::from);
    absolute(target).join("llvm-cov-target")
}

/// Reads one raw profile with `llvm-profdata show`, returning its first error
/// line when it cannot be read.
pub(crate) fn llvm_profdata_reader(llvm_profdata: PathBuf) -> impl Fn(&Path) -> Result<(), String> {
    move |path| {
        let output = Command::new(&llvm_profdata)
            .arg("show")
            .arg(path)
            .output()
            .map_err(|error| format!("failed to run {}: {error}", llvm_profdata.display()))?;
        if output.status.success() {
            return Ok(());
        }
        let stderr = String::from_utf8_lossy(&output.stderr);
        let first = stderr.lines().map(str::trim).find(|line| !line.is_empty());
        Err(first.unwrap_or("unreadable").to_string())
    }
}

/// Checks every raw profile directly under `dir` with `read` and returns how
/// many there are. Fails when there are none, or names each unreadable one
/// with its size and the reader's error.
pub(crate) fn check_profiles(
    dir: &Path,
    read: impl Fn(&Path) -> Result<(), String>,
) -> Result<usize> {
    let profiles = raw_profiles(dir)?;
    if profiles.is_empty() {
        bail!(
            "coverage: the test run wrote no raw profiles under {}",
            dir.display()
        );
    }
    let mut bad = Vec::new();
    for path in &profiles {
        if let Err(error) = read(path) {
            let size = std::fs::metadata(path).map_or(0, |metadata| metadata.len());
            let name = path
                .file_name()
                .map_or_else(String::new, |name| name.to_string_lossy().into_owned());
            bad.push(BadProfile { name, size, error });
        }
    }
    if bad.is_empty() {
        return Ok(profiles.len());
    }
    bail!("{}", describe(&bad, profiles.len(), dir))
}

fn raw_profiles(dir: &Path) -> Result<Vec<PathBuf>> {
    let entries = std::fs::read_dir(dir).map_err(|error| {
        anyhow::anyhow!(
            "coverage: cannot list raw profiles in {}: {error}",
            dir.display()
        )
    })?;
    let mut profiles = Vec::new();
    for entry in entries {
        let path = entry?.path();
        if path.is_file()
            && path
                .extension()
                .is_some_and(|extension| extension == "profraw")
        {
            profiles.push(path);
        }
    }
    profiles.sort();
    Ok(profiles)
}

fn describe(bad: &[BadProfile], total: usize, dir: &Path) -> String {
    let mut message = format!(
        "coverage: {} of {total} raw profiles under {} cannot be read, so they cannot be merged:",
        bad.len(),
        dir.display()
    );
    for profile in bad {
        let _ = write!(
            message,
            "\n  {} ({} bytes): {}",
            profile.name, profile.size, profile.error
        );
    }
    message.push_str(
        "\nA process killed while it writes its profile leaves it corrupt; the name carries its process id.",
    );
    message
}

#[cfg(test)]
mod tests {
    use super::*;

    fn profiles_in(contents: &[(&str, &[u8])]) -> tempfile::TempDir {
        let dir = tempfile::tempdir().expect("temporary directory");
        for (name, bytes) in contents {
            std::fs::write(dir.path().join(name), bytes).expect("write a profile");
        }
        dir
    }

    /// Readable profiles pass and are counted; other files are not profiles.
    #[test]
    fn readable_profiles_pass_and_are_counted() {
        let dir = profiles_in(&[
            ("a-1_0.profraw", b"ok"),
            ("b-2_0.profraw", b"ok"),
            ("notes.txt", b"x"),
        ]);
        let count = check_profiles(dir.path(), |_| Ok(())).expect("all readable");
        assert_eq!(count, 2);
    }

    /// Every unreadable profile is named with its size and the reader's error,
    /// not only the first one.
    #[test]
    fn each_unreadable_profile_is_named_with_its_size() {
        let dir = profiles_in(&[
            ("good-1_0.profraw", b"ok"),
            ("bad-2_0.profraw", &[0u8; 4096]),
            ("bad-3_0.profraw", b""),
        ]);
        let reader = |path: &Path| {
            let name = path.file_name().unwrap_or_default().to_string_lossy();
            if name.starts_with("bad") {
                Err("file header is corrupt".to_string())
            } else {
                Ok(())
            }
        };
        let message = check_profiles(dir.path(), reader)
            .expect_err("two are unreadable")
            .to_string();
        assert!(message.contains("2 of 3 raw profiles"), "{message}");
        assert!(
            message.contains("bad-2_0.profraw (4096 bytes): file header is corrupt"),
            "{message}"
        );
        assert!(
            message.contains("bad-3_0.profraw (0 bytes): file header is corrupt"),
            "{message}"
        );
        assert!(!message.contains("good-1_0.profraw"), "{message}");
    }

    /// A run that wrote no profile at all fails rather than passing empty.
    #[test]
    fn a_run_without_profiles_fails() {
        let dir = profiles_in(&[("notes.txt", b"x")]);
        let message = check_profiles(dir.path(), |_| Ok(()))
            .expect_err("none written")
            .to_string();
        assert!(message.contains("wrote no raw profiles"), "{message}");
    }
}
