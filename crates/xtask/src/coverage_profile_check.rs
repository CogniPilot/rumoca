//! The raw-profile check of `cargo xtask coverage run`: before the profiles
//! of the instrumented test run are merged, every one of them must be
//! readable, and each one that is not is named with its size. A process
//! killed while it writes its profile leaves it corrupt, and one corrupt
//! profile otherwise fails the whole merge with a single file name.

use anyhow::{Result, bail};
use std::ffi::OsString;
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
    profile_dir_from(
        root,
        std::env::var_os("CARGO_LLVM_COV_TARGET_DIR"),
        std::env::var_os("CARGO_TARGET_DIR"),
    )
}

/// [`profile_dir`] given the values of `CARGO_LLVM_COV_TARGET_DIR` and
/// `CARGO_TARGET_DIR`; a relative directory is taken from `root`.
fn profile_dir_from(
    root: &Path,
    llvm_cov_target_dir: Option<OsString>,
    cargo_target_dir: Option<OsString>,
) -> PathBuf {
    let absolute = |dir: PathBuf| {
        if dir.is_relative() {
            root.join(dir)
        } else {
            dir
        }
    };
    if let Some(dir) = llvm_cov_target_dir {
        return absolute(PathBuf::from(dir));
    }
    let target = cargo_target_dir.map_or_else(|| root.join("target"), PathBuf::from);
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

    /// The profiles go to CARGO_LLVM_COV_TARGET_DIR when it is set, else to
    /// llvm-cov-target under the cargo target directory; a relative directory
    /// is taken from the workspace root.
    #[test]
    fn the_profile_directory_follows_the_cargo_variables() {
        let workspace = tempfile::tempdir().expect("temporary directory");
        let elsewhere = tempfile::tempdir().expect("temporary directory");
        let (root, other) = (workspace.path(), elsewhere.path());
        let from = |cov: Option<&Path>, target: Option<&Path>| {
            profile_dir_from(root, cov.map(OsString::from), target.map(OsString::from))
        };
        let cov = "llvm-cov-target";
        assert_eq!(from(None, None), root.join("target").join(cov));
        assert_eq!(from(None, Some(other)), other.join(cov));
        assert_eq!(
            from(None, Some(Path::new("out"))),
            root.join("out").join(cov)
        );
        assert_eq!(from(Some(other), Some(root)), other);
        assert_eq!(from(Some(Path::new("cov")), None), root.join("cov"));
        assert_eq!(
            profile_dir(root),
            profile_dir_from(
                root,
                std::env::var_os("CARGO_LLVM_COV_TARGET_DIR"),
                std::env::var_os("CARGO_TARGET_DIR"),
            )
        );
    }

    /// A reader whose tool cannot be started names the tool.
    #[test]
    fn a_reader_whose_tool_is_missing_names_it() {
        let dir = tempfile::tempdir().expect("temporary directory");
        let tool = dir.path().join("no-such-llvm-profdata");
        let error = llvm_profdata_reader(tool.clone())(&dir.path().join("a.profraw"))
            .expect_err("the tool does not exist");
        assert!(error.starts_with("failed to run "), "{error}");
        assert!(error.contains("no-such-llvm-profdata"), "{error}");
    }

    /// A reader passes a profile its tool accepts, and refuses one the tool
    /// rejects with the tool's first error line, or "unreadable" without one.
    #[cfg(unix)]
    #[test]
    fn a_reader_follows_its_tool_exit_status() {
        let dir = tempfile::tempdir().expect("temporary directory");
        let profile = dir.path().join("a.profraw");
        let accepts = stand_in_tool(dir.path(), "accepts", "exit 0");
        let rejects = stand_in_tool(
            dir.path(),
            "rejects",
            "printf '\\n  bad header\\nmore\\n' >&2; exit 1",
        );
        let silent = stand_in_tool(dir.path(), "silent", "exit 1");
        assert_eq!(read_retrying_busy(accepts, &profile), Ok(()));
        assert_eq!(
            read_retrying_busy(rejects, &profile),
            Err("bad header".to_string())
        );
        assert_eq!(
            read_retrying_busy(silent, &profile),
            Err("unreadable".to_string())
        );
    }

    /// A tool another handle still has open for writing cannot be run
    /// (ETXTBSY); the rows retry exactly that error until the handle closes.
    /// Linux only: macOS runs a file that is open for writing.
    #[cfg(target_os = "linux")]
    #[test]
    fn a_tool_still_open_for_writing_is_run_once_it_is_closed() {
        let dir = tempfile::tempdir().expect("temporary directory");
        let profile = dir.path().join("a.profraw");
        let accepts = stand_in_tool(dir.path(), "accepts", "exit 0");
        let writer = std::fs::OpenOptions::new()
            .append(true)
            .open(&accepts)
            .expect("open the tool for writing");
        let busy = llvm_profdata_reader(accepts.clone())(&profile).expect_err("busy");
        assert!(busy.contains(TEXT_FILE_BUSY), "{busy}");
        let release = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(50));
            drop(writer);
        });
        assert_eq!(read_retrying_busy(accepts, &profile), Ok(()));
        release.join().expect("release the tool");
    }

    /// ETXTBSY as `std::io::Error` prints it on Linux.
    #[cfg(unix)]
    const TEXT_FILE_BUSY: &str = "os error 26";

    /// Writes an executable shell script named `name` under `dir`.
    #[cfg(unix)]
    fn stand_in_tool(dir: &Path, name: &str, body: &str) -> PathBuf {
        let path = dir.join(name);
        std::fs::write(&path, format!("#!/bin/sh\n{body}\n")).expect("write a tool");
        let mut permissions = std::fs::metadata(&path).expect("tool").permissions();
        std::os::unix::fs::PermissionsExt::set_mode(&mut permissions, 0o755);
        std::fs::set_permissions(&path, permissions).expect("make it runnable");
        path
    }

    /// Reads `profile` with `tool`, retrying only ETXTBSY for up to 2 s. A test
    /// thread that forks while a tool is open for writing holds that handle in
    /// its child until the child execs, so a freshly written tool can be busy
    /// for a moment in a multithreaded test binary.
    #[cfg(unix)]
    fn read_retrying_busy(tool: PathBuf, profile: &Path) -> Result<(), String> {
        let read = llvm_profdata_reader(tool);
        for _ in 0..200 {
            match read(profile) {
                Err(error) if error.contains(TEXT_FILE_BUSY) => {
                    std::thread::sleep(std::time::Duration::from_millis(10));
                }
                result => return result,
            }
        }
        read(profile)
    }
}
