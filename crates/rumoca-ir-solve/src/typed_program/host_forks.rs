//! A host target's declaration that it forks the passes of proven folds onto
//! threads (`[host_forks]` in its `target.toml`).
use serde::{Deserialize, Serialize};

use super::SolveDeviceArithmetic;

/// The folds a host target forks onto threads: those Solve proved
/// independent (SPEC_0040 SOLVE-C104) whose work estimate reaches
/// `min_work`. A host fork runs the passes on host threads, so their
/// arithmetic is the portable host arithmetic; a target whose calls use
/// device arithmetic declares no host forks.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(try_from = "Declaration")]
pub struct SolveHostForks {
    min_work: u64,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Declaration {
    /// The least work estimate for which the target forks a fold's passes:
    /// below it a fork and join cost more than the passes.
    min_work: u64,
}

impl TryFrom<Declaration> for SolveHostForks {
    type Error = &'static str;

    fn try_from(value: Declaration) -> Result<Self, Self::Error> {
        if value.min_work == 0 {
            return Err("host_forks.min_work must be positive");
        }
        Ok(Self {
            min_work: value.min_work,
        })
    }
}

impl SolveHostForks {
    /// Forks of the folds whose work reaches `min_work`, which is positive.
    ///
    /// # Errors
    /// When `min_work` is zero.
    pub fn new(min_work: u64) -> Result<Self, &'static str> {
        Declaration { min_work }.try_into()
    }

    /// The least work estimate for which the target forks a fold's passes.
    #[must_use]
    pub const fn min_work(&self) -> u64 {
        self.min_work
    }

    /// The arithmetic of a forked pass: host threads run portable arithmetic.
    #[must_use]
    pub const fn arithmetic(&self) -> SolveDeviceArithmetic {
        SolveDeviceArithmetic::Portable
    }
}
