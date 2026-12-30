//! Judging quality snapshots (JSON) per model: the one implementation the PR
//! gate and the promotion ratchet share.
//!
//! The old side's states come from the baseline, or, for the first crossing
//! from a baseline that predates them, from the evidence file a crossed
//! reviewed boundary pins by sha256. The changes the crossed boundaries review
//! (`reviewed_changes`) and the standing list of reviewed stage drops are
//! honored, and the accuracy statement must be keyed to the baseline's sha256.

use crate::{
    AccuracyChange, ModelStates, PerModelVerdict, ReviewedChanges, accuracy_change,
    stated_accuracy, verify_evidence,
};
use serde_json::Value;
use std::path::Path;

/// A snapshot's `model_states`, or `None` when it predates them.
pub fn states_at(snapshot: &Value, name: &str) -> Result<Option<ModelStates>, String> {
    snapshot
        .get("model_states")
        .map(|states| {
            serde_json::from_value(states.clone())
                .map_err(|error| format!("{name}: read model_states: {error}"))
        })
        .transpose()
}

/// The links of `current`'s reference boundary chain that a judgment against
/// `baseline` crosses: from the run's version down to the baseline's. The
/// chain must be unbroken: the head reaches the run's version, each link
/// starts where the next one ends, and the last crossed link starts at the
/// baseline's version. A snapshot or link without its version is refused:
/// read as zero, it would cross every link; and a truncated chain could skip
/// the link that pins the evidence.
pub fn crossed_links<'a>(current: &'a Value, baseline: &Value) -> Result<Vec<&'a Value>, String> {
    let version = |value: &Value, key: &str, what: &str| {
        value
            .get(key)
            .and_then(Value::as_u64)
            .ok_or_else(|| format!("{what} has no {key}"))
    };
    let from = version(baseline, "quality_gate_version", "the baseline")?;
    let to = version(current, "quality_gate_version", "the current snapshot")?;
    if from > to {
        return Err(format!(
            "the baseline's quality gate version {from} is newer than the run's {to}"
        ));
    }
    let mut crossed = Vec::new();
    let mut reached = to;
    let mut link = current.get("reference_boundary_migration");
    while reached > from {
        let Some(boundary) = link.filter(|link| link.is_object()) else {
            return Err(format!(
                "the reference boundary chain stops at version {reached}, above the baseline's {from}"
            ));
        };
        let link_to = version(boundary, "to_quality_gate_version", "a reference boundary")?;
        let link_from = version(
            boundary,
            "from_quality_gate_version",
            "a reference boundary",
        )?;
        if link_to != reached || link_from >= link_to {
            return Err(format!(
                "the reference boundary chain is broken: a link {link_from} -> {link_to} where \
                 one reaching {reached} belongs"
            ));
        }
        if link_from < from {
            return Err(format!(
                "the reference boundary chain skips the baseline's version {from} \
                 (link {link_from} -> {link_to})"
            ));
        }
        crossed.push(boundary);
        reached = link_from;
        link = boundary.get("previous");
    }
    Ok(crossed)
}

/// Whether the old side has states to judge against: the baseline's own, or
/// evidence a crossed boundary pins. Only a baseline without either has none;
/// a pinned evidence file that cannot be read or does not match its pin is an
/// error for [`previous_states`], never "no old side".
pub fn has_old_side(baseline: &Value, crossed: &[&Value]) -> bool {
    baseline.get("model_states").is_some()
        || crossed
            .iter()
            .any(|link| link.get("evidence_model_states").is_some())
}

/// The old side's states: the baseline's own, or the evidence a crossed
/// boundary pins for a baseline that predates them (`file` relative to
/// `evidence_root`).
pub fn previous_states(
    baseline: &Value,
    crossed: &[&Value],
    evidence_root: &Path,
) -> Result<ModelStates, String> {
    let states = recorded_previous_states(baseline, crossed, evidence_root)?;
    let version = baseline.get("quality_gate_version").and_then(Value::as_u64);
    if version.is_some_and(|version| version >= crate::speed::CARRY_GATE_VERSION) {
        return Ok(states);
    }
    // Before the carry rule, each state's own run decided its certification.
    Ok(states
        .into_iter()
        .map(|(model, state)| (model, state.decided_by_own_run()))
        .collect())
}

/// [`previous_states`] as the old side recorded them.
fn recorded_previous_states(
    baseline: &Value,
    crossed: &[&Value],
    evidence_root: &Path,
) -> Result<ModelStates, String> {
    if let Some(states) = states_at(baseline, "baseline snapshot")? {
        return Ok(states);
    }
    let Some(evidence) = crossed
        .iter()
        .find_map(|link| link.get("evidence_model_states"))
    else {
        return Err(
            "cannot judge per model: the baseline records no model_states and no crossed \
                    reference boundary pins evidence for them"
                .to_string(),
        );
    };
    let field = |key: &str| {
        evidence
            .get(key)
            .and_then(Value::as_str)
            .ok_or_else(|| format!("evidence_model_states.{key} must be a string"))
    };
    let (file, sha256) = (field("file")?, field("sha256")?);
    let path = evidence_root.join(file);
    let bytes =
        std::fs::read(&path).map_err(|error| format!("read {}: {error}", path.display()))?;
    let evidence = verify_evidence(&bytes, sha256).map_err(|error| format!("{file}: {error}"))?;
    Ok(evidence.model_states)
}

/// Judge `current` against `baseline` (whose file has `baseline_sha256`) per
/// model, or `None` when `current` predates `model_states`. `statement` is
/// the checked-in accuracy statement's bytes, if there is one.
pub fn judge_snapshot(
    current: &Value,
    baseline: &Value,
    baseline_sha256: &str,
    crossed: &[&Value],
    statement: Option<&[u8]>,
    evidence_root: &Path,
) -> Result<Option<PerModelVerdict>, String> {
    judge_snapshot_with_certification_detail(
        current,
        baseline,
        baseline_sha256,
        crossed,
        statement,
        evidence_root,
        |_| None,
    )
}

/// Judges a snapshot and lets the caller supply details for lost certifications.
pub fn judge_snapshot_with_certification_detail(
    current: &Value,
    baseline: &Value,
    baseline_sha256: &str,
    crossed: &[&Value],
    statement: Option<&[u8]>,
    evidence_root: &Path,
    certification_detail: impl Fn(&str) -> Option<String>,
) -> Result<Option<PerModelVerdict>, String> {
    let Some(after) = states_at(current, "current snapshot")? else {
        return Ok(None);
    };
    crate::standalone::check_snapshot_rosters(current, baseline)
        .map_err(|error| error.to_string())?;
    let before = previous_states(baseline, crossed, evidence_root)?;
    let reviewed = ReviewedChanges::load(crossed, evidence_root)?;
    let own_states = states_at(baseline, "baseline snapshot")?;
    let absorbed = baseline
        .get(crate::ABSORBED_STATEMENT_FIELD)
        .and_then(Value::as_str)
        .zip(own_states.as_ref())
        .map(|(baseline_sha256, states)| crate::AbsorbedStatement {
            baseline_sha256,
            states,
        });
    let stated = stated_accuracy(statement, baseline_sha256, absorbed)?;
    let omc_context_changed = current.get("omc_version") != baseline.get("omc_version");
    Ok(Some(crate::judge_with_certification_detail(
        &before,
        &after,
        &reviewed,
        stated.as_ref(),
        omc_context_changed,
        certification_detail,
    )))
}

/// `states`, a run's own, with every certification decided as the carry rule
/// has it against `baseline` ([`crate::carry_decisions`]): the states the
/// run's snapshot records. `current` is that snapshot so far (its version and
/// boundary chain). `None` when the baseline side has no states to carry from;
/// the run is then left as measured and the aggregate rule judges it.
pub fn carried_states(
    current: &Value,
    baseline: &Value,
    states: &ModelStates,
    evidence_root: &Path,
) -> Result<Option<ModelStates>, String> {
    let crossed = crossed_links(current, baseline)?;
    if !has_old_side(baseline, &crossed) {
        return Ok(None);
    }
    let before = previous_states(baseline, &crossed, evidence_root)?;
    Ok(Some(crate::carry_decisions(&before, states)))
}

/// The models whose certification `current` corrects against `baseline`
/// ([`crate::Transition::Corrected`]): certified in the baseline by a run off
/// the frame, and not certified by a run in it. These alone may leave the
/// certified roster without a regression. Empty when either side records no
/// model states.
pub fn corrected_certifications(
    current: &Value,
    baseline: &Value,
    evidence_root: &Path,
) -> Result<std::collections::BTreeSet<String>, String> {
    let Some(after) = states_at(current, "current snapshot")? else {
        return Ok(Default::default());
    };
    let crossed = crossed_links(current, baseline)?;
    if !has_old_side(baseline, &crossed) {
        return Ok(Default::default());
    }
    let before = previous_states(baseline, &crossed, evidence_root)?;
    let reviewed = ReviewedChanges::load(&crossed, evidence_root)?;
    Ok(crate::transitions(&before, &after, &reviewed)
        .into_iter()
        .filter(|(_, transition)| *transition == crate::Transition::Corrected)
        .map(|(model, _)| model)
        .collect())
}

/// The accuracy change `current` measures against `baseline`, for the
/// generated statement.
pub fn measured_accuracy_change(
    current: &Value,
    baseline: &Value,
    crossed: &[&Value],
    evidence_root: &Path,
) -> Result<Option<AccuracyChange>, String> {
    let after = states_at(current, "current snapshot")?
        .ok_or("the current snapshot records no model_states")?;
    crate::standalone::check_snapshot_rosters(current, baseline)
        .map_err(|error| error.to_string())?;
    let before = previous_states(baseline, crossed, evidence_root)?;
    Ok(accuracy_change(&before, &after))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn baseline_certified_at_shard_speed(version: u64, speed: f64) -> Value {
        let state = crate::ModelState {
            stage: crate::ModelStage::Simulated,
            outcome: None,
            trace: crate::TraceState::Scored(crate::BandLabel::High),
            compared_channels: 1,
            trace_violation_mass: Some(0.0),
            mean_channel_bounded_l1: Some(0.0),
            certified: true,
            certified_at: None,
            ranked_mean_channel_bounded_l1: None,
            ranked_trace_violation_mass: None,
            roster: false,
            stage_seconds: crate::StageSeconds {
                speed: Some(speed),
                ..Default::default()
            },
        };
        json!({ "quality_gate_version": version, "model_states": { "M": state } })
    }

    /// A baseline from before the carry rule records no deciding speed: each
    /// certification was decided by its own run. From version 16 the record
    /// is read as written, so "not decided yet" stays that.
    #[test]
    fn a_baseline_from_before_the_carry_rule_was_decided_by_its_own_run() {
        let root = Path::new(".");
        let old = previous_states(&baseline_certified_at_shard_speed(15, 2.56), &[], root).unwrap();
        assert_eq!(old["M"].certified_at, Some(2.56));
        let new = previous_states(&baseline_certified_at_shard_speed(16, 2.56), &[], root).unwrap();
        assert_eq!(new["M"].certified_at, None);
    }

    fn link(from: u64, to: u64, previous: Option<Value>) -> Value {
        let mut link = json!({ "from_quality_gate_version": from, "to_quality_gate_version": to });
        if let Some(previous) = previous {
            link["previous"] = previous;
        }
        link
    }

    fn chain() -> Value {
        link(14, 15, Some(link(13, 14, Some(link(12, 13, None)))))
    }

    #[test]
    fn only_the_links_above_the_baseline_are_crossed() {
        let current =
            json!({ "quality_gate_version": 15, "reference_boundary_migration": chain() });
        let crossed = crossed_links(&current, &json!({ "quality_gate_version": 13 })).unwrap();
        assert_eq!(crossed.len(), 2);
        let same = crossed_links(&current, &json!({ "quality_gate_version": 15 })).unwrap();
        assert!(same.is_empty());
    }

    #[test]
    fn a_missing_version_is_refused_instead_of_crossing_every_link() {
        let current =
            json!({ "quality_gate_version": 15, "reference_boundary_migration": chain() });
        let error = crossed_links(&current, &json!({})).unwrap_err();
        assert!(
            error.contains("baseline has no quality_gate_version"),
            "{error}"
        );
        let unversioned = json!({ "reference_boundary_migration": chain() });
        assert!(crossed_links(&unversioned, &json!({ "quality_gate_version": 13 })).is_err());
        let unversioned_link = json!({
            "quality_gate_version": 15,
            "reference_boundary_migration": { "previous": {} },
        });
        let error =
            crossed_links(&unversioned_link, &json!({ "quality_gate_version": 13 })).unwrap_err();
        assert!(error.contains("reference boundary has no"), "{error}");
        let newer = crossed_links(&current, &json!({ "quality_gate_version": 16 })).unwrap_err();
        assert!(newer.contains("newer"), "{newer}");
    }

    #[test]
    fn tampered_evidence_is_an_error_not_no_old_side() {
        let dir = std::env::temp_dir().join(format!("msl-evidence-tamper-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("evidence.json"), "{}").unwrap();
        let baseline = json!({ "quality_gate_version": 14 });
        let link = json!({
            "to_quality_gate_version": 15,
            "evidence_model_states": { "file": "evidence.json", "sha256": "0".repeat(64) },
        });
        assert!(has_old_side(&baseline, &[&link]));
        let error = previous_states(&baseline, &[&link], &dir).unwrap_err();
        assert!(error.contains("the reviewed boundary pins"), "{error}");
        assert!(!has_old_side(&baseline, &[]));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_broken_or_truncated_chain_is_refused() {
        let at = |chain: Value| json!({ "quality_gate_version": 15, "reference_boundary_migration": chain });
        let baseline = json!({ "quality_gate_version": 13 });
        // Truncated: the chain ends at 14, above the baseline's 13.
        let error = crossed_links(&at(link(14, 15, None)), &baseline).unwrap_err();
        assert!(error.contains("stops at version 14"), "{error}");
        // A gap: 15 <- 14, then a link ending at 12.
        let gap = link(14, 15, Some(link(11, 12, None)));
        assert!(
            crossed_links(&at(gap), &baseline)
                .unwrap_err()
                .contains("broken")
        );
        // A head that does not reach the run's version.
        assert!(
            crossed_links(&at(link(13, 14, None)), &baseline)
                .unwrap_err()
                .contains("broken")
        );
        // A link that jumps over the baseline's version.
        let jump = link(12, 15, None);
        assert!(
            crossed_links(&at(jump), &baseline)
                .unwrap_err()
                .contains("skips")
        );
        // No chain at all, with versions to cross.
        let none = json!({ "quality_gate_version": 15 });
        assert!(crossed_links(&none, &baseline).is_err());
        // Nothing to cross needs no chain.
        assert!(
            crossed_links(&none, &json!({ "quality_gate_version": 15 }))
                .unwrap()
                .is_empty()
        );
    }
}
