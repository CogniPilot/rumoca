//! The checked-in embedded budget: which artifacts are gated, and how big each
//! one is allowed to be.
//!
//! Every ceiling lives in `infra/verification/embedded-budget.json` rather than
//! in Rust, so raising one is a reviewed diff on a data file instead of an edit
//! buried in gate logic. That placement is the whole mechanism: the ceilings
//! are fall-only in spirit, lowered as size work lands and never raised without
//! a justification someone signed off on, and the only way to enforce a social
//! rule like that is to make the change visible where review happens.
//!
//! The loader is strict on purpose: `deny_unknown_fields` everywhere, an
//! explicit schema version, and a validation pass that refuses a manifest which
//! cannot be measured (a zero ceiling, a duplicate id, an absolute entry
//! point). A manifest the gate silently half-understood would certify less than
//! no manifest at all.

use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};

/// Location of the budget manifest, relative to the workspace root.
pub(crate) const MANIFEST_PATH: &str = "infra/verification/embedded-budget.json";

/// Bumped whenever a field changes meaning. A manifest written for another
/// version is refused rather than reinterpreted. Version 2 added the
/// floating-point instruction ceiling beside the two size ceilings. Version 3
/// added repository fixtures, the binary32 parity pin and the frozen
/// comparison with other generators.
pub(crate) const MANIFEST_SCHEMA_VERSION: u32 = 3;

/// The whole gated budget.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct BudgetManifest {
    pub(crate) schema_version: u32,
    /// The doc comment carried with the data: what a ceiling means and which
    /// direction it is allowed to move. Prose for the reviewer, never parsed,
    /// but required to be present so the rule travels with the file it governs.
    pub(crate) ceiling_policy: String,
    /// The same for the floating-point ceiling: what `fp_ops` counts and where
    /// the counted instruction set is written down. Its own field rather than a
    /// paragraph appended to [`BudgetManifest::ceiling_policy`], so the rule
    /// about arithmetic and the rule about bytes can be edited independently.
    pub(crate) fp_ops_policy: String,
    pub(crate) entries: Vec<BudgetEntry>,
}

/// One gated (model, target) artifact. A model built for two targets appears
/// twice, each with its own id and its own ceilings, so a failure names exactly
/// one artifact.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct BudgetEntry {
    /// Stable key for this row, used in the report and in the summary JSON.
    pub(crate) id: String,
    /// Fully qualified Modelica class name.
    pub(crate) model: String,
    /// Package entry point passed to the compiler, relative to the models root.
    pub(crate) entry_point: String,
    /// `rumoca compile --target` value.
    pub(crate) target: String,
    /// Why this artifact is gated. Prose for the reviewer, not parsed.
    pub(crate) why: String,
    /// Which root `entry_point` is relative to. A flight model lives in the
    /// models checkout; a comparison fixture lives in this repository and
    /// still compiles against the models root for the library it calls.
    #[serde(default)]
    pub(crate) entry_root: EntryRoot,
    pub(crate) budget: Budget,
    /// The binary32 results the artifact must reproduce, when the row pins
    /// them.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) parity: Option<Parity>,
    /// The same computation as other generators emit it, frozen, when the row
    /// is a matched comparison fixture.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) comparison: Option<Comparison>,
}

/// The root a row's `entry_point` is relative to.
#[derive(Clone, Copy, Debug, Default, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub(crate) enum EntryRoot {
    /// The out-of-tree models checkout named on argv.
    #[default]
    Models,
    /// This repository: a fixture written for the gate.
    Repository,
}

/// A binary32 result pin: a host driver, checked into this repository, feeds
/// the emitted C a fixed set of inputs and writes every output's raw bytes;
/// their SHA-256 must equal the pinned digest.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Parity {
    /// The driver's C source, relative to this repository.
    pub(crate) driver: String,
    /// SHA-256 of the driver source: it fixes the inputs, so a changed driver
    /// is a changed pin rather than a passing run.
    pub(crate) driver_sha256: String,
    /// SHA-256 of the driver's output bytes.
    pub(crate) output_sha256: String,
    /// What reproduces the pinned bytes besides this artifact, and how that was
    /// checked. Prose for the reviewer.
    pub(crate) reference: String,
}

/// A matched comparison: the same equations generated by other tools, their
/// generated sources weighed once under this gate's cross profile, and frozen
/// here, so the gate never installs or runs them.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Comparison {
    /// SHA-256 of the fixture model source (`entry_point`): the frozen
    /// numbers are a statement about these equations only.
    pub(crate) fixture_sha256: String,
    /// The arithmetic every generator was asked for.
    pub(crate) arithmetic: String,
    /// What the compared bytes are, exactly. Prose for the reviewer.
    pub(crate) measure: String,
    pub(crate) references: Vec<ReferenceGenerator>,
}

/// One other generator's artifact for the fixture.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct ReferenceGenerator {
    /// Generator and mode, for example `casadi-mx`.
    pub(crate) generator: String,
    pub(crate) version: String,
    /// SHA-256 of each generated source weighed, by file name.
    pub(crate) artifact_sha256: Vec<(String, String)>,
    /// The cross toolchain and the exact flags it was weighed with.
    pub(crate) profile: String,
    /// Size as `arm-none-eabi-size` reports it (code plus read-only data),
    /// the same measure the row's text ceiling uses.
    pub(crate) text_bytes: u64,
    /// `.text*` sections only, without read-only data.
    pub(crate) code_bytes: u64,
    pub(crate) gate: ReferenceGate,
}

/// What the gate does with a reference generator's recorded size.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ReferenceGate {
    /// The artifact stays strictly below this size, or the row fails.
    Bound,
    /// A size the artifact is working toward: reported on every run, while
    /// the row's own ceiling keeps the artifact from growing. Once reached it
    /// is recorded as `bound`.
    Target,
}

/// The ceilings for one artifact, beside the measurement they were set from.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Budget {
    /// Ceiling on the summed `.text` of every emitted translation unit, in
    /// bytes. The sum rather than the largest file: an artifact that moved code
    /// from one translation unit into another did not get smaller.
    pub(crate) text_bytes: u64,
    /// Ceiling on `sizeof(<Model>State)` for the target ABI, in bytes. This is
    /// the single allocation the integrator has to find room for, so it is
    /// gated separately from code size.
    pub(crate) state_bytes: u64,
    /// Ceiling on the single-precision arithmetic instructions summed over
    /// every emitted translation unit. Bytes say whether the artifact fits;
    /// this says whether it runs in time, and it is the number the step-rate
    /// work moves.
    pub(crate) fp_ops: u64,
    pub(crate) measured: Measured,
}

/// What was actually measured when the ceilings above were set.
///
/// Recorded so a reviewer reading a ceiling can see the headroom it was chosen
/// with, and so the gate can print the drift since the ceiling was set rather
/// than only the distance to the limit.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(crate) struct Measured {
    pub(crate) text_bytes: u64,
    pub(crate) state_bytes: u64,
    pub(crate) fp_ops: u64,
    /// When, with which cross compiler, and under which flags. Prose for the
    /// reviewer: a ceiling is a statement about one toolchain, and this field
    /// is where that toolchain is named.
    pub(crate) comment: String,
}

pub(crate) fn manifest_path(root: &Path) -> PathBuf {
    root.join(MANIFEST_PATH)
}

/// Read and validate the manifest.
pub(crate) fn load(path: &Path) -> Result<BudgetManifest> {
    let raw = fs::read_to_string(path)
        .with_context(|| format!("failed to read embedded budget manifest {}", path.display()))?;
    let manifest: BudgetManifest = serde_json::from_str(&raw).with_context(|| {
        format!(
            "failed to parse embedded budget manifest {}",
            path.display()
        )
    })?;
    validate(&manifest).with_context(|| {
        format!(
            "embedded budget manifest {} is not admissible",
            path.display()
        )
    })?;
    Ok(manifest)
}

pub(crate) fn validate(manifest: &BudgetManifest) -> Result<()> {
    ensure!(
        manifest.schema_version == MANIFEST_SCHEMA_VERSION,
        "embedded budget manifest schema_version {} is not the supported version {}",
        manifest.schema_version,
        MANIFEST_SCHEMA_VERSION
    );
    ensure!(
        !manifest.ceiling_policy.trim().is_empty(),
        "ceiling_policy must state which direction a ceiling is allowed to move"
    );
    ensure!(
        !manifest.fp_ops_policy.trim().is_empty(),
        "fp_ops_policy must say what the floating-point ceiling counts and where the counted \
         instruction set is defined"
    );
    ensure!(
        !manifest.entries.is_empty(),
        "an embedded budget manifest with no entries would certify nothing"
    );
    let mut seen = BTreeSet::new();
    for entry in &manifest.entries {
        ensure!(
            seen.insert(entry.id.as_str()),
            "duplicate embedded budget entry id `{}`",
            entry.id
        );
        validate_entry(entry).with_context(|| format!("embedded budget entry `{}`", entry.id))?;
    }
    Ok(())
}

fn validate_entry(entry: &BudgetEntry) -> Result<()> {
    ensure!(!entry.id.trim().is_empty(), "id must not be empty");
    ensure!(!entry.model.trim().is_empty(), "model must not be empty");
    ensure!(
        !entry.entry_point.trim().is_empty(),
        "entry_point must not be empty"
    );
    ensure!(!entry.target.trim().is_empty(), "target must not be empty");
    ensure!(
        !entry.why.trim().is_empty(),
        "why must say what this row is for"
    );
    ensure!(
        !crate::verify_cmd::manifest_path_is_rooted(&entry.entry_point),
        "entry_point `{}` must be relative to its root",
        entry.entry_point
    );
    if let Some(parity) = &entry.parity {
        validate_parity(parity)?;
    }
    if let Some(comparison) = &entry.comparison {
        ensure!(
            entry.entry_root == EntryRoot::Repository,
            "a comparison pins the fixture's own source, so its entry_point must be a \
             repository fixture"
        );
        ensure!(
            entry.parity.is_some(),
            "a comparison row must also pin its binary32 results: a smaller artifact that \
             computes something else gains nothing"
        );
        validate_comparison(comparison)?;
    }
    validate_budget(&entry.budget)
}

fn validate_parity(parity: &Parity) -> Result<()> {
    ensure!(
        !crate::verify_cmd::manifest_path_is_rooted(&parity.driver),
        "parity driver `{}` must be relative to the repository",
        parity.driver
    );
    ensure!(
        is_sha256(&parity.driver_sha256) && is_sha256(&parity.output_sha256),
        "parity digests must be lowercase hex SHA-256"
    );
    ensure!(
        !parity.reference.trim().is_empty(),
        "parity reference must say what else reproduces the pinned bytes"
    );
    Ok(())
}

fn validate_comparison(comparison: &Comparison) -> Result<()> {
    ensure!(
        is_sha256(&comparison.fixture_sha256),
        "fixture_sha256 must be lowercase hex SHA-256"
    );
    ensure!(
        !comparison.arithmetic.trim().is_empty() && !comparison.measure.trim().is_empty(),
        "a comparison must name its arithmetic and exactly what its bytes include"
    );
    ensure!(
        !comparison.references.is_empty(),
        "a comparison with no reference generator compares nothing"
    );
    let mut seen = BTreeSet::new();
    for reference in &comparison.references {
        ensure!(
            seen.insert(reference.generator.as_str()),
            "duplicate reference generator `{}`",
            reference.generator
        );
        ensure!(
            !reference.version.trim().is_empty() && !reference.profile.trim().is_empty(),
            "reference generator `{}` must name its version and the profile it was weighed with",
            reference.generator
        );
        ensure!(
            !reference.artifact_sha256.is_empty()
                && reference
                    .artifact_sha256
                    .iter()
                    .all(|(name, digest)| !name.trim().is_empty() && is_sha256(digest)),
            "reference generator `{}` must name each weighed source with its SHA-256",
            reference.generator
        );
        ensure!(
            reference.text_bytes > 0 && reference.code_bytes > 0,
            "reference generator `{}` sizes must be positive",
            reference.generator
        );
    }
    Ok(())
}

pub(crate) fn is_sha256(digest: &str) -> bool {
    digest.len() == 64
        && digest
            .bytes()
            .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
}

fn validate_budget(budget: &Budget) -> Result<()> {
    ensure!(
        budget.text_bytes > 0,
        "text_bytes must be a positive ceiling; a zero ceiling no artifact can meet is a \
         permanently red row, not a budget"
    );
    ensure!(
        budget.state_bytes > 0,
        "state_bytes must be a positive ceiling; a zero ceiling no artifact can meet is a \
         permanently red row, not a budget"
    );
    ensure!(
        budget.fp_ops > 0,
        "fp_ops must be a positive ceiling; an artifact that does no floating-point arithmetic \
         is not one of these rows, and a zero ceiling would be permanently red"
    );
    ensure!(
        budget.measured.text_bytes > 0 && budget.measured.state_bytes > 0,
        "measured sizes must be positive: a ceiling recorded against a zero measurement \
         states no headroom at all"
    );
    ensure!(
        budget.measured.fp_ops > 0,
        "measured.fp_ops must be positive: a floating-point ceiling recorded against a zero \
         count states no headroom at all, and a zero count is what an unreadable disassembly \
         looks like"
    );
    ensure!(
        !budget.measured.comment.trim().is_empty(),
        "measured.comment must name the toolchain and date the ceilings were set from"
    );
    Ok(())
}
