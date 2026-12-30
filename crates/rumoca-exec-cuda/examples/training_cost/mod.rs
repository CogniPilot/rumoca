// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A complete warmed update, tied to a single hardware and workload identity.
//! Schedule values describe logical choices independent of the batch shape.

pub(crate) mod actor;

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

// TOML integers are signed. Keep the entire bit set representable, including
// the highest bit, without changing any existing all-products plan.
pub(crate) fn record_recompute(schedule: &mut BTreeMap<String, u64>, mask: u64) {
    if mask != 0 {
        schedule.insert("recompute_low".into(), mask & u64::from(u32::MAX));
        schedule.insert("recompute_high".into(), mask >> 32);
    }
}

pub(crate) fn read_recompute(
    schedule: &mut BTreeMap<String, u64>,
    cache: bool,
) -> Result<u64, &'static str> {
    match (
        schedule.remove("recompute_low"),
        schedule.remove("recompute_high"),
    ) {
        (None, None) => Ok(0),
        (Some(lo), Some(hi)) if cache && (lo | hi) != 0 && (lo | hi) <= u64::from(u32::MAX) => {
            Ok(lo | (hi << 32))
        }
        _ => Err("invalid activation retention schedule"),
    }
}
