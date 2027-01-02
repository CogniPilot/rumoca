//! Exclusive config and canonical result ownership for one MSL gate invocation.
use super::{MslCiEnvironment, gate};
use anyhow::{Context, Result};
use std::{fs, path::Path};

/// Exclusive ownership of the fixed xtask->libtest parity-config channel.
///
/// Libtest cannot receive these knobs through argv, so SPEC_0018 permits one
/// inspectable fixed-path file. The lock must outlive both writing and every
/// consumer: otherwise a concurrent focused run can replace the selected model
/// set while the first harness is starting and silently certify the wrong run.
pub(super) struct ParityConfigLock {
    _file: fs::File,
}

impl ParityConfigLock {
    pub(super) fn acquire(root: &Path) -> Result<Self> {
        let path = root.join("target/msl/parity-config.lock");
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("failed to create {}", parent.display()))?;
        }
        let file = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(&path)
            .with_context(|| format!("failed to open {}", path.display()))?;
        file.lock()
            .with_context(|| format!("failed to lock {}", path.display()))?;
        Ok(Self { _file: file })
    }
}

/// Locks stay held across all child processes, evidence checks and final cleanup.
pub(super) struct ParityRunLease {
    _config: ParityConfigLock,
    _output: std::fs::File,
}

impl MslCiEnvironment {
    // Acquire workspace then canonical output leases before destructive cleanup.
    // A path alias or another worktree sharing the same results directory must
    // not erase a live run's output.
    pub(super) fn acquire_and_clean(&self) -> Result<ParityRunLease> {
        let config = ParityConfigLock::acquire(&self.root)?;
        let output = match std::fs::canonicalize(&self.results_dir) {
            Ok(output) => output,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                // The previous run may remove its output directory at exit.
                // Resolve the parent without creating a new output before the lease.
                let absolute = std::path::absolute(&self.results_dir)?;
                let parent = absolute
                    .parent()
                    .context("MSL results must not be a filesystem root")?;
                std::fs::create_dir_all(parent)?;
                std::fs::canonicalize(parent)?.join(
                    absolute
                        .file_name()
                        .context("MSL results must have a directory name")?,
                )
            }
            Err(error) => return Err(error.into()),
        };
        let parent = output
            .parent()
            .context("MSL results must not be a filesystem root")?;
        let mut lock_name = output
            .file_name()
            .context("MSL results must have a directory name")?
            .to_os_string();
        lock_name.push(".rumoca-results.lock");
        let output_lock = gate::lock_host(&parent.join(lock_name))?;
        self.clean_stale_results()?;
        Ok(ParityRunLease {
            _config: config,
            _output: output_lock,
        })
    }
}
