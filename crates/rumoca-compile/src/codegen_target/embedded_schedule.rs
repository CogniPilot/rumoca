//! Fixed resource evidence for the legal emission candidates of one model.
//! The manifest validates the inventory. Checked lowering selects a candidate.

use super::{TargetInlinePolicy, TargetManifest, TargetTemplateIr};
use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum EmbeddedObjective {
    Flash,
    Scratch,
    Stack,
    Ram,
    Preference,
}

#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct EmbeddedSchedule {
    pub objective: EmbeddedObjective,
    pub max_flash_bytes: u64,
    pub max_scratch_bytes: u64,
    pub max_stack_bytes: u64,
    pub max_ram_bytes: u64,
    pub profile: String,
    pub candidates: Vec<EmbeddedCandidate>,
}

#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct EmbeddedCandidate {
    pub inline_policy: TargetInlinePolicy,
    #[serde(default)]
    pub tile_contractions: bool,
    pub solve_blake3: String,
    pub step_sha256: String,
    pub flash_bytes: u64,
    pub scratch_bytes: u64,
    /// Includes scratch. Stack is accounted separately.
    pub nonstack_ram_bytes: u64,
    pub stack_bound_bytes: u64,
}

pub(super) fn validate(manifest: &TargetManifest) -> Result<()> {
    ensure!(
        manifest.tile_contractions.is_none() || manifest.ir == TargetTemplateIr::AlgorithmBlock,
        "tile_contractions requires an algorithm-block target"
    );
    let Some(schedule) = &manifest.embedded_schedule else {
        return Ok(());
    };
    ensure!(
        manifest.ir == TargetTemplateIr::AlgorithmBlock,
        "[embedded_schedule] is only valid for ir = \"algorithm-block\" targets"
    );
    ensure!(
        manifest.inline_policy.is_none(),
        "[embedded_schedule] conflicts with top-level inline_policy"
    );
    ensure!(
        !schedule.profile.trim().is_empty(),
        "[embedded_schedule] requires a nonempty profile"
    );
    ensure!(
        schedule.max_flash_bytes > 0,
        "[embedded_schedule] max_flash_bytes must be positive"
    );
    ensure!(
        (1..=4).contains(&schedule.candidates.len()),
        "[embedded_schedule] requires one to four candidates"
    );

    ensure!(
        manifest.tile_contractions.is_none(),
        "[embedded_schedule] conflicts with top-level tile_contractions"
    );
    let mut policies = BTreeSet::new();
    let mut steps = BTreeMap::new();
    for candidate in &schedule.candidates {
        ensure!(
            policies.insert((candidate.inline_policy, candidate.tile_contractions)),
            "duplicate [embedded_schedule] inline_policy {:?}, tile_contractions {}",
            candidate.inline_policy,
            candidate.tile_contractions
        );
        for (name, digest) in [
            ("solve_blake3", &candidate.solve_blake3),
            ("step_sha256", &candidate.step_sha256),
        ] {
            ensure!(
                digest.len() == 64
                    && digest
                        .bytes()
                        .all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f')),
                "[embedded_schedule] {name} must contain 64 lowercase hexadecimal digits"
            );
        }
        ensure!(
            candidate.flash_bytes > 0,
            "[embedded_schedule] flash_bytes must be positive"
        );
        ensure!(
            candidate.scratch_bytes <= candidate.nonstack_ram_bytes,
            "[embedded_schedule] scratch_bytes exceeds nonstack_ram_bytes"
        );
        // Identical step code must have the same flash and stack costs.
        // Instance storage may differ across the surrounding projections.
        let costs = (candidate.flash_bytes, candidate.stack_bound_bytes);
        ensure!(
            steps
                .insert(&candidate.step_sha256, costs)
                .is_none_or(|previous| previous == costs),
            "[embedded_schedule] conflicting flash or stack evidence for identical step_sha256"
        );
    }
    Ok(())
}
