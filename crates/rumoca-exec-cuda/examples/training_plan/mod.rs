// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read a measured or interpolated schedule. The workload owns its launch
//! choices and storage layout, independent of the cost prediction.
use crate::{Result, training_cost::MemoryBasis};
use serde::{Deserialize, de::DeserializeOwned};
use std::{fs, path::Path};

#[derive(Deserialize)]
pub(crate) struct ExecutionPlan<S> {
    deployment: String,
    pub(crate) horizon: usize,
    pub(crate) budget_bytes: usize,
    #[serde(default)]
    pub(crate) host_budget_bytes: Option<u64>,
    #[serde(default)]
    pub(crate) memory_basis: MemoryBasis,
    pub(crate) selected: Selection<S>,
}

#[derive(Deserialize)]
pub(crate) struct Selection<S> {
    pub(crate) worlds: usize,
    pub(crate) schedule: S,
    pub(crate) cost: Cost,
}

#[derive(Deserialize)]
pub(crate) struct Cost {
    elapsed_ns: u64,
    pub(crate) resident_bytes: usize,
    allowance_bytes: usize,
}

impl<S: DeserializeOwned> ExecutionPlan<S> {
    pub(crate) fn read(path: &Path, id: &str) -> Result<Self> {
        Self::read_checked(path, |deployment| {
            if deployment != id {
                return Err("execution plan deployment mismatch".into());
            }
            Ok(())
        })
    }

    pub(crate) fn read_checked(
        path: &Path,
        check: impl FnOnce(&str) -> Result<()>,
    ) -> Result<Self> {
        let plan: Self = toml::from_str(&fs::read_to_string(path)?)?;
        check(&plan.deployment)?;
        Ok(plan)
    }

    pub(crate) fn required_bytes(&self) -> Result<usize> {
        let cost = &self.selected.cost;
        cost.resident_bytes
            .checked_add(cost.allowance_bytes)
            .ok_or_else(|| "execution plan memory overflow".into())
    }

    pub(crate) fn forecast(&self) -> (u64, usize) {
        (
            self.selected.cost.elapsed_ns,
            self.selected.cost.resident_bytes,
        )
    }

    pub(crate) fn check_cost(&self) -> Result<()> {
        let cost = &self.selected.cost;
        if cost.elapsed_ns == 0
            || cost.resident_bytes == 0
            || self.required_bytes()? > self.budget_bytes
        {
            return Err("invalid execution plan cost or device budget".into());
        }
        Ok(())
    }
}
