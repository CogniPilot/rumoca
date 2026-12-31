// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One materialization price table for a single deployment and batch size.
//! Persistent bytes are in addition to a common, pre-reserved scratch area.
//! Every producer's output is either skipped or needed by its direct successor.

use rumoca_phase_schedule::layout::{Region, Variant};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub(super) enum Source {
    Input,
    Previous,
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub(super) struct Layer {
    pub index: usize,
    pub input: u32,
    pub output: u32,
    pub source: Source,
    pub keep_ns: u64,
    /// Complete local duration, including any changed recording cost.
    pub replay_ns: u64,
    /// Produce a live value from a retained record, if needed by its successor.
    pub restore_ns: u64,
    pub persistent_bytes: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Table<S> {
    pub version: u32,
    pub device: String,
    pub campaign: String,
    pub worlds: u32,
    pub horizon: u32,
    pub source_ns: u64,
    /// Reserve observed allocation uncertainty when projecting a new layout.
    #[serde(default)]
    pub allowance_bytes: u64,
    pub schedule: BTreeMap<String, u64>,
    pub layers: Vec<Layer>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub shape: Option<S>,
}

pub(super) struct Layout {
    pub regions: Vec<Region>,
    pub bytes: Vec<Vec<u64>>,
    pub baseline_ns: u64,
    pub baseline_bytes: u64,
}

impl<S> Table<S> {
    pub(super) fn layout(&self) -> Result<Layout, &'static str> {
        if self.version != 1
            || self.device.is_empty()
            || self.campaign.is_empty()
            || self.worlds == 0
            || self.horizon == 0
            || self.layers.is_empty()
        {
            return Err("invalid materialization price table");
        }
        let source = Variant {
            inputs: vec![],
            output: 0,
            duration_ns: 0,
            conversions: BTreeMap::from([(1, self.source_ns)]),
        };
        let mut regions = vec![Region {
            inputs: vec![],
            variants: vec![source],
        }];
        let mut bytes = vec![vec![0]];
        let mut baseline_ns = 0_u64;
        let mut baseline_bytes = 0_u64;
        for (i, l) in self.layers.iter().enumerate() {
            let prior = self.layers[..i].last();
            if l.index >= u64::BITS as usize
                || prior.is_some_and(|p| p.index >= l.index)
                || l.input == 0
                || l.output == 0
                || l.keep_ns == 0
                || l.replay_ns == 0
            {
                return Err("invalid layer or price");
            }
            let predecessor = match l.source {
                Source::Input => 0,
                Source::Previous
                    if prior.is_some_and(|p| p.output == l.input && p.index + 1 == l.index) =>
                {
                    i
                }
                _ => return Err("missing or incompatible predecessor"),
            };
            let keep = Variant {
                inputs: vec![0],
                output: 0,
                duration_ns: l.keep_ns,
                conversions: BTreeMap::from([(1, l.restore_ns)]),
            };
            let replay = Variant {
                inputs: vec![1],
                output: 1,
                duration_ns: l.replay_ns,
                conversions: BTreeMap::from([(0, 0)]),
            };
            regions.push(Region {
                inputs: vec![predecessor],
                variants: vec![keep, replay],
            });
            bytes.push(vec![l.persistent_bytes, 0]);
            baseline_ns = baseline_ns
                .checked_add(l.keep_ns)
                .ok_or("baseline time overflow")?;
            baseline_bytes = baseline_bytes
                .checked_add(l.persistent_bytes)
                .ok_or("baseline byte overflow")?;
        }
        Ok(Layout {
            regions,
            bytes,
            baseline_ns,
            baseline_bytes,
        })
    }
}
