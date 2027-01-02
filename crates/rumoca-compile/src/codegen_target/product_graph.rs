// SPDX-License-Identifier: Apache-2.0
//! Exact-site timing and complete linked assignment evidence (SPEC_0042 D14).
use super::{TargetManifest, TargetTemplateIr};
use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "lowercase")]
pub enum ProductImplementation {
    Portable,
    Scalar,
    Tiled,
}

#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(tag = "mode", rename_all = "lowercase", deny_unknown_fields)]
pub enum ProductGraph {
    Probe {
        #[serde(default)]
        choices: Vec<ProductImplementation>,
    },
    Optimize(ProductOptimization),
}

#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ProductOptimization {
    pub profile: String,
    pub reference_solve_blake3: String,
    pub budget: usize,
    pub max_flash_bytes: u64,
    pub max_scratch_bytes: u64,
    pub max_stack_bytes: u64,
    pub max_ram_bytes: u64,
    pub measurements: Vec<ProductMeasurement>,
    pub linked: Vec<ProductLink>,
}

#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ProductMeasurement {
    pub site: String,
    pub implementation: ProductImplementation,
    pub samples_ns: Vec<u64>,
}

#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq)]
#[serde(deny_unknown_fields)]
pub struct ProductLink {
    pub choices: Vec<ProductImplementation>,
    pub solve_blake3: String,
    pub step_sha256: String,
    /// Warmed complete-step observations for checking additive model error.
    pub observed_step_ns: Vec<u64>,
    pub flash_bytes: u64,
    pub scratch_bytes: u64,
    pub nonstack_ram_bytes: u64,
    pub stack_bound_bytes: u64,
}

fn digest(value: &str) -> bool {
    value.len() == 64
        && value
            .bytes()
            .all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
}

pub(super) fn validate(manifest: &TargetManifest) -> Result<()> {
    let Some(request) = &manifest.product_graph else {
        return Ok(());
    };
    ensure!(
        manifest.ir == TargetTemplateIr::AlgorithmBlock
            && manifest.package.is_some()
            && manifest.files.iter().any(|file| file.structured_reference),
        "[product_graph] requires a packaged algorithm-block with structured reference files"
    );
    ensure!(
        manifest.inline_policy.is_none()
            && manifest.tile_contractions.is_none()
            && manifest.embedded_schedule.is_none(),
        "[product_graph] conflicts with embedded_schedule, inline_policy or tile_contractions"
    );
    match request {
        ProductGraph::Probe { choices } => ensure!(choices.len() <= 8, "too many probe choices"),
        ProductGraph::Optimize(profile) => validate_profile(profile)?,
    }
    Ok(())
}

fn validate_profile(profile: &ProductOptimization) -> Result<()> {
    ensure!(
        !profile.profile.trim().is_empty()
            && digest(&profile.reference_solve_blake3)
            && profile.max_flash_bytes > 0
            && profile.budget > 0,
        "invalid product graph profile, reference identity, flash ceiling or budget"
    );
    ensure!(
        (1..=24).contains(&profile.measurements.len()) && (1..=64).contains(&profile.linked.len()),
        "expected 1..24 site prices and 1..64 linked product assignments"
    );
    let mut priced = BTreeSet::new();
    for price in &profile.measurements {
        ensure!(
            priced.insert((&price.site, price.implementation))
                && !price.samples_ns.is_empty()
                && !price.samples_ns.contains(&0),
            "duplicate or invalid product graph measurement at {}",
            price.site
        );
    }
    let mut records = BTreeSet::new();
    let mut steps = BTreeMap::new();
    for link in &profile.linked {
        ensure!(
            (1..=8).contains(&link.choices.len())
                && records.insert(&link.choices)
                && digest(&link.solve_blake3)
                && digest(&link.step_sha256)
                && link.observed_step_ns.len() >= 5
                && !link.observed_step_ns.contains(&0)
                && link.flash_bytes > 0
                && link.scratch_bytes <= link.nonstack_ram_bytes
                && link
                    .nonstack_ram_bytes
                    .checked_add(link.stack_bound_bytes)
                    .is_some(),
            "duplicate or invalid linked product graph assignment {:?}",
            link.choices
        );
        let costs = (link.flash_bytes, link.stack_bound_bytes);
        ensure!(
            steps
                .insert(&link.step_sha256, costs)
                .is_none_or(|old| old == costs),
            "conflicting flash or stack evidence for the same step"
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::super::parse_target_manifest;

    const BASE: &str =
        include_str!("../../../rumoca-phase-codegen/src/templates/galec-production/target.toml");

    fn parse(config: &str) -> anyhow::Result<super::TargetManifest> {
        parse_target_manifest(&format!("{BASE}\n[product_graph]\n{config}"))
    }

    #[test]
    fn source_previews_allow_packages_but_refuse_schedule_selection() {
        parse_target_manifest(BASE)
            .unwrap()
            .ensure_algorithm_source_preview()
            .unwrap();
        let fixed = |settings: &str| parse_target_manifest(&format!("{settings}\n{BASE}")).unwrap();
        fixed("inline_policy='none'\ntile_contractions=false")
            .ensure_algorithm_source_preview()
            .unwrap();
        let probe = parse("mode='probe'").unwrap();
        let hash = "c".repeat(64);
        let schedule = parse_target_manifest(&format!(
            r#"{BASE}
[embedded_schedule]
profile='test'
objective='flash'
max_flash_bytes=1
max_scratch_bytes=0
max_stack_bytes=8
max_ram_bytes=8
[[embedded_schedule.candidates]]
inline_policy='none'
solve_blake3='{hash}'
step_sha256='{hash}'
flash_bytes=16
scratch_bytes=0
nonstack_ram_bytes=0
stack_bound_bytes=8"#
        ))
        .unwrap();
        for (manifest, key) in [
            (fixed("inline_policy='all'"), "inline_policy"),
            (fixed("tile_contractions=true"), "tile_contractions"),
            (probe, "[product_graph]"),
            (schedule, "[embedded_schedule]"),
        ] {
            let error = manifest
                .ensure_algorithm_source_preview()
                .unwrap_err()
                .to_string();
            assert!(
                error.contains(key) && error.contains("rumoca CLI"),
                "{error}"
            );
        }
    }

    #[test]
    fn probe_requires_only_known_implementations_and_no_other_schedule() {
        assert!(parse("mode='probe'").is_ok());
        assert!(parse("mode='probe'\nchoices=['scalar','tiled','portable']").is_ok());
        for extra in [
            "choices=['unknown']",
            "budget=1",
            "measurements=[]",
            "[embedded_schedule]",
        ] {
            assert!(parse(&format!("mode='probe'\n{extra}")).is_err());
        }
    }

    #[test]
    fn linked_evidence_is_bounded_and_unambiguous() {
        let hash = "b".repeat(64);
        let config = format!(
            r#"mode='optimize'
profile='test'
reference_solve_blake3='{hash}'
budget=100
max_flash_bytes=16
max_scratch_bytes=0
max_ram_bytes=8
max_stack_bytes=8
[[product_graph.measurements]]
site='f0.d0'
implementation='portable'
samples_ns=[9]
[[product_graph.linked]]
choices=['portable']
solve_blake3='{hash}'
step_sha256='{hash}'
observed_step_ns=[8,8,9,10,10]
flash_bytes=16
scratch_bytes=0
nonstack_ram_bytes=0
stack_bound_bytes=8"#
        );
        assert!(
            parse(&config)
                .unwrap()
                .ensure_algorithm_source_preview()
                .is_err()
        );
        for (key, replacement) in [
            ("samples_ns=[9]", "samples_ns=[0]"),
            ("budget=100", "budget=0"),
            ("[8,8,9,10,10]", "[8,8,9,10]"),
            ("scratch_bytes=0", "scratch_bytes=1"),
            ("stack_bound_bytes=8", ""),
            ("profile='test'", "profile=' '"),
            ("step_sha256='b", "step_sha256='B"),
        ] {
            assert!(parse(&config.replace(key, replacement)).is_err(), "{key}");
        }
        let (_, row) = config.split_once("[[product_graph.linked]]").unwrap();
        let appended = format!("{config}\n[[product_graph.linked]]{row}");
        assert!(parse(&appended).is_err());
        assert!(
            parse(
                &appended
                    .replacen("choices=['portable']\n", "choices=['scalar']\n", 1)
                    .replacen("stack_bound_bytes=8", "stack_bound_bytes=9", 1)
            )
            .is_err()
        );
    }
}
