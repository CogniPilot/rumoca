// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Match the block sizes of an identical, generated PPO gradient on
//! both backends. Resource admission stays with the native runner.

use super::CudaReplayArgs;
use anyhow::{Context, Result, ensure};
use std::fs;
use toml::Table;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) struct GradientWidths {
    pub deterministic: u32,
    pub nondeterministic: u32,
}

impl GradientWidths {
    fn new(deterministic: u32, nondeterministic: u32) -> Result<Self> {
        for threads in [deterministic, nondeterministic] {
            ensure!(
                (32..=1024).contains(&threads) && threads.is_multiple_of(32),
                "expected a whole-warp block for hosted_policy_gradient, got {threads}"
            );
        }
        Ok(Self {
            deterministic,
            nondeterministic,
        })
    }

    fn requested(target: &Table, default: u32) -> Result<Self> {
        let get = |mode: &str| -> Result<u32> {
            let Some(section) = target.get(mode) else {
                return Ok(default);
            };
            let Some(kernel) = section
                .as_table()
                .context("expected map table")?
                .get("hosted_policy_gradient")
            else {
                return Ok(default);
            };
            let threads = kernel
                .get("threads")
                .and_then(toml::Value::as_integer)
                .context("missing hosted_policy_gradient threads")?;
            Ok(threads.try_into()?)
        };
        Self::new(get("deterministic")?, get("nondeterministic")?)
    }

    pub(super) fn arguments(request: &CudaReplayArgs) -> Result<[String; 2]> {
        let target = match &request.map_target {
            None => Table::new(),
            Some(path) => toml::from_str(&fs::read_to_string(path)?)?,
        };
        let widths = Self::requested(&target, request.gradient_threads)?;
        Ok([
            widths.deterministic.to_string(),
            widths.nondeterministic.to_string(),
        ])
    }

    pub(super) fn recorded(all: Option<&str>, none: Option<&str>) -> Result<Self> {
        // Before variable launch widths the shared learner always used 128.
        match (all, none) {
            (None, None) => Self::new(128, 128),
            (Some(a), Some(n)) => Self::new(a.parse()?, n.parse()?),
            _ => anyhow::bail!("incomplete pair of gradient launch widths"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_partial_plan_changes_only_the_named_reduction_mode() -> Result<()> {
        let table = toml::from_str("[deterministic]\nhosted_policy_gradient = {threads=64}")?;
        assert_eq!(
            GradientWidths::requested(&table, 128)?,
            GradientWidths::recorded(Some("64"), Some("128"))?
        );
        assert_eq!(
            GradientWidths::requested(&Table::new(), 128)?,
            GradientWidths::recorded(None, None)?
        );
        Ok(())
    }

    #[test]
    fn malformed_requests_and_asymmetric_metadata_cannot_fall_back() -> Result<()> {
        for rule in [
            "{}",
            "{threads=-1}",
            "{threads=0}",
            "{threads=33}",
            "{threads=1056}",
        ] {
            let table = toml::from_str(&format!(
                "[nondeterministic]\nhosted_policy_gradient={rule}"
            ))?;
            assert!(GradientWidths::requested(&table, 128).is_err());
        }
        assert!(GradientWidths::recorded(None, Some("32")).is_err());
        assert!(GradientWidths::recorded(Some("0"), Some("32")).is_err());
        Ok(())
    }
}
