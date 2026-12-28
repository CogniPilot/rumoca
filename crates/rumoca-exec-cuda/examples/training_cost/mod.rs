// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A complete warmed update, tied to a single hardware and workload identity.
//! Schedule values describe logical choices independent of the batch shape.

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

pub(crate) const SAMPLE: &str = "execution.toml";

#[derive(Clone, Copy, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub(crate) enum MemoryBasis {
    #[default]
    DeviceDelta,
    Process,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Measurement {
    pub deployment: String,
    pub horizon: u32,
    pub worlds: u32,
    pub elapsed_ns: u64,
    pub resident_bytes: u64,
    #[serde(default)]
    pub memory_basis: MemoryBasis,
    pub schedule: BTreeMap<String, u64>,
}
