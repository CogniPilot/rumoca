//! The standing list of reviewed stage drops: the one home of the fact "this
//! model's final watchdog kill in this stage is accepted, for this cause".
//!
//! Both MSL checks read it: the per-model gate and the promotion ratchet
//! (through [`crate::ReviewedChanges::load`]), and the PR-vs-main loss check
//! (`.github/scripts/msl-main-baseline.mjs`). It applies at every version,
//! not only while a boundary is crossed, so an accepted drop does not go
//! inert once a baseline of the same version is promoted. A reference
//! boundary's `reviewed_changes` cannot carry stage drops.
//!
//! The list is a burn-down list. Every entry names its cause: a public issue
//! or PR, a short plain-text cause, or one of [`LEGITIMATE_CAUSES`] for a
//! cause rumoca cannot fix. An entry whose model completes well inside its
//! budget is refused as stale ([`crate::stale_stage_drops`]) until it is
//! deleted, unless the entry says the outcome depends on the runner's CPU
//! class ([`ReviewedStageDrop::runner_class`]).

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::path::Path;

/// The checked-in standing list, relative to the workspace root.
pub const REVIEWED_STAGE_DROPS_FILE: &str =
    "crates/rumoca-test-msl/tests/msl_tests/msl_reviewed_stage_drops.json";

/// The schema of the standing list file.
pub const REVIEWED_STAGE_DROPS_SCHEMA_VERSION: u32 = 1;

/// The causes that keep an entry with no fix to wait for.
pub const LEGITIMATE_CAUSES: [&str; 2] = ["legitimate: OMC reference", "legitimate: noise"];

/// The watchdog stages an entry may name, by the worker's name for them: the
/// stages killed after the model compiled. A compile-stage kill is never
/// accepted.
pub const REVIEWABLE_KILL_PHASES: [&str; 4] = ["Solve", "SimBuild", "IC", "Sim"];

/// One reviewed stage drop: the stage whose final kill it accepts, by the
/// worker's name for it, and its cause.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ReviewedStageDrop {
    pub phase: String,
    pub cause: String,
    /// Whether the model completes this stage depends on the runner's CPU
    /// class, not its speed: it completes on one class and is killed on
    /// another, with the same work. A completed run then does not show the
    /// drop is no longer needed, so [`crate::stale_stage_drops`] does not
    /// judge the entry, and it is deleted by hand once the cause is fixed.
    #[serde(default, skip_serializing_if = "is_false")]
    pub runner_class: bool,
}

fn is_false(value: &bool) -> bool {
    !*value
}

/// Reviewed stage drops by model name.
pub type ReviewedStageDrops = BTreeMap<String, ReviewedStageDrop>;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StandingListFile {
    schema_version: u32,
    stage_drops: ReviewedStageDrops,
}

/// Parse the standing list, refusing another schema, a stage that is not
/// reviewable, and an entry without a valid cause.
pub fn parse_reviewed_stage_drops(text: &str) -> Result<ReviewedStageDrops, String> {
    let file: StandingListFile = serde_json::from_str(text)
        .map_err(|error| format!("{REVIEWED_STAGE_DROPS_FILE}: {error}"))?;
    if file.schema_version != REVIEWED_STAGE_DROPS_SCHEMA_VERSION {
        return Err(format!(
            "{REVIEWED_STAGE_DROPS_FILE}: schema {} is not the supported \
             {REVIEWED_STAGE_DROPS_SCHEMA_VERSION}",
            file.schema_version
        ));
    }
    for (model, drop) in &file.stage_drops {
        check_entry(drop).map_err(|why| format!("{REVIEWED_STAGE_DROPS_FILE}: {model}: {why}"))?;
    }
    Ok(file.stage_drops)
}

fn check_entry(drop: &ReviewedStageDrop) -> Result<(), String> {
    if !REVIEWABLE_KILL_PHASES.contains(&drop.phase.as_str()) {
        return Err(format!(
            "stage {:?} is not one of {REVIEWABLE_KILL_PHASES:?}",
            drop.phase
        ));
    }
    if drop.runner_class && drop.phase != "Sim" {
        return Err(format!(
            "runner_class is judged for the Sim stage only, not {:?}",
            drop.phase
        ));
    }
    let cause = drop.cause.trim();
    if cause.is_empty() {
        return Err(
            "no cause: name a public issue or PR, a short cause, or a legitimate cause".to_string(),
        );
    }
    if cause.starts_with("legitimate:") && !LEGITIMATE_CAUSES.contains(&cause) {
        return Err(format!(
            "cause {cause:?} is not one of the legitimate causes {LEGITIMATE_CAUSES:?}"
        ));
    }
    if let Some(id) = internal_card_id(cause) {
        return Err(format!(
            "cause cites the internal id {id:?}; cite a public issue or PR instead"
        ));
    }
    Ok(())
}

/// An internal board id (`i-` and eight hex digits) in `text`: the list is
/// public, so a cause must not cite one.
fn internal_card_id(text: &str) -> Option<&str> {
    let bytes = text.as_bytes();
    (0..bytes.len().saturating_sub(9)).find_map(|start| {
        let starts_word = start == 0 || !bytes[start - 1].is_ascii_alphanumeric();
        let end = start + 10;
        let ends_word = end == bytes.len() || !bytes[end].is_ascii_alphanumeric();
        let id = text.get(start..end)?;
        let hex = id.strip_prefix("i-")?;
        (starts_word && ends_word && hex.bytes().all(|b| b.is_ascii_hexdigit())).then_some(id)
    })
}

/// The standing list under `root`, or none when the file is absent (a tree
/// without the file accepts no stage drop).
pub fn read_reviewed_stage_drops(root: &Path) -> Result<ReviewedStageDrops, String> {
    let path = root.join(REVIEWED_STAGE_DROPS_FILE);
    match std::fs::read_to_string(&path) {
        Ok(text) => parse_reviewed_stage_drops(&text),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(BTreeMap::new()),
        Err(error) => Err(format!("read {}: {error}", path.display())),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn file(entry: serde_json::Value) -> String {
        serde_json::json!({ "schema_version": 1, "stage_drops": { "M": entry } }).to_string()
    }

    /// The checked-in list holds exactly three entries: the Sim stage of the
    /// one model whose outcome depends on the runner's CPU class, the
    /// SimBuild stage of the one model whose build now exceeds its budget, and
    /// the Solve stage of the one model whose lowering runs at the edge of its
    /// budget (both judged by hand, since only a Sim entry is judged stale).
    /// Every other model, and every other stage of these three, is still
    /// judged.
    #[test]
    fn the_checked_in_list_holds_a_runner_class_sim_drop_a_simbuild_drop_and_a_solve_drop() {
        let text =
            include_str!("../../rumoca-test-msl/tests/msl_tests/msl_reviewed_stage_drops.json");
        let list = parse_reviewed_stage_drops(text).expect("the checked-in standing list parses");
        let models: Vec<&str> = list.keys().map(String::as_str).collect();
        assert_eq!(
            models,
            [
                "Modelica.Electrical.Analog.Examples.Lines.LightningSegmentedTransmissionLine",
                "Modelica.Fluid.Examples.HeatExchanger.HeatExchangerSimulation",
                "Modelica.Magnetic.FundamentalWave.Examples.BasicMachines.InductionMachines.\
                 ComparisonPolyphase.IMC_DOL_CommonLeakage",
            ]
        );
        let lightning = &list[models[0]];
        assert_eq!(lightning.phase, "Sim");
        assert!(lightning.runner_class);
        let heat_exchanger = &list[models[1]];
        assert_eq!(heat_exchanger.phase, "SimBuild");
        assert!(!heat_exchanger.runner_class);
        let common_leakage = &list[models[2]];
        assert_eq!(common_leakage.phase, "Solve");
        assert!(!common_leakage.runner_class);
    }

    #[test]
    fn runner_class_is_a_boolean_of_a_sim_entry() {
        let entry = |phase: &str, runner_class: serde_json::Value| {
            parse_reviewed_stage_drops(&file(serde_json::json!({
                "phase": phase, "cause": "#1", "runner_class": runner_class
            })))
        };
        assert!(entry("Sim", true.into()).unwrap()["M"].runner_class);
        assert!(!entry("Sim", false.into()).unwrap()["M"].runner_class);
        let absent =
            parse_reviewed_stage_drops(&file(serde_json::json!({ "phase": "Sim", "cause": "#1" })));
        assert!(!absent.unwrap()["M"].runner_class);
        assert!(entry("Sim", "yes".into()).is_err());
        let other_stage = entry("IC", true.into()).unwrap_err();
        assert!(other_stage.contains("Sim stage only"), "{other_stage}");
        entry("IC", false.into()).unwrap();
    }

    #[test]
    fn an_entry_needs_a_cause() {
        for cause in ["", "   "] {
            let error = parse_reviewed_stage_drops(&file(
                serde_json::json!({ "phase": "Sim", "cause": cause }),
            ))
            .unwrap_err();
            assert!(error.contains("no cause"), "{error}");
        }
        let missing = parse_reviewed_stage_drops(&file(serde_json::json!({ "phase": "Sim" })));
        assert!(missing.unwrap_err().contains("missing field `cause`"));
    }

    #[test]
    fn a_cause_is_public_and_a_legitimate_cause_is_one_of_the_two() {
        let parsed = |cause: &str| {
            parse_reviewed_stage_drops(&file(serde_json::json!({ "phase": "Sim", "cause": cause })))
        };
        for cause in LEGITIMATE_CAUSES {
            parsed(cause).unwrap();
        }
        parsed("#694's per-step assertion check; fix in flight").unwrap();
        let invented = parsed("legitimate: slow runner").unwrap_err();
        assert!(
            invented.contains("not one of the legitimate causes"),
            "{invented}"
        );
        let internal = parsed("fixed by i-0123abcd").unwrap_err();
        assert!(
            internal.contains("internal id \"i-0123abcd\""),
            "{internal}"
        );
        // Not an id: too long, or inside a word.
        parsed("see wiki-0123abcd9 and xi-0123abcd").unwrap();
    }

    #[test]
    fn a_compile_stage_or_unknown_stage_is_refused() {
        for phase in ["Flatten", "ToDae", "sim", ""] {
            let error = parse_reviewed_stage_drops(&file(
                serde_json::json!({ "phase": phase, "cause": "#1" }),
            ))
            .unwrap_err();
            assert!(error.contains("is not one of"), "{error}");
        }
    }

    #[test]
    fn another_schema_or_an_unknown_field_is_refused() {
        let other = serde_json::json!({ "schema_version": 2, "stage_drops": {} }).to_string();
        assert!(
            parse_reviewed_stage_drops(&other)
                .unwrap_err()
                .contains("schema 2")
        );
        let typo = file(serde_json::json!({ "phase": "Sim", "cause": "#1", "reason": "x" }));
        assert!(
            parse_reviewed_stage_drops(&typo)
                .unwrap_err()
                .contains("unknown field")
        );
    }

    #[test]
    fn an_absent_file_accepts_nothing() {
        let root = std::env::temp_dir().join(format!("msl-no-stage-drops-{}", std::process::id()));
        assert!(read_reviewed_stage_drops(&root).unwrap().is_empty());
    }
}
