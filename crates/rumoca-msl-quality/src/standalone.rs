//! Standalone example selection is independent of simulation and trace outcomes.

use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use std::io;

#[cfg(test)]
mod tests;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ComponentExamples {
    msl_version: String,
    components: Vec<Component>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Component {
    model: String,
    requires: String,
    example: String,
}

/// Evidence for keeping a class in the compiler checks only.
#[derive(Debug, Serialize)]
#[serde(tag = "reason", rename_all = "snake_case")]
pub enum Exclusion {
    Partial,
    RequiresEnclosingModel { requires: String, example: String },
}

#[derive(Debug)]
pub struct StandaloneTargets {
    pub model_names: Vec<String>,
    pub exclusions: BTreeMap<String, Exclusion>,
}

/// Keep the input order, including on a shard that lacks the enclosing example.
/// Only source partials and explicitly reviewed components can leave the list.
pub fn select<'a>(
    version: &str,
    names: impl IntoIterator<Item = &'a str>,
    partials: &BTreeSet<String>,
) -> io::Result<StandaloneTargets> {
    let manifest: ComponentExamples =
        serde_json::from_str(include_str!("../msl_component_examples.json"))?;
    let mut components = BTreeMap::new();
    if manifest.msl_version == version {
        for entry in manifest.components {
            let reason = Exclusion::RequiresEnclosingModel {
                example: entry.example,
                requires: entry.requires,
            };
            if components.insert(entry.model, reason).is_some() {
                return Err(io::Error::other("duplicate MSL component declaration"));
            }
        }
    }

    let mut model_names = Vec::new();
    let mut exclusions = BTreeMap::new();
    let mut seen = BTreeSet::new();
    for name in names {
        if !seen.insert(name) {
            return Err(io::Error::other(format!("duplicate MSL class {name}")));
        }
        let reason = if partials.contains(name) {
            Some(Exclusion::Partial)
        } else {
            components.remove(name)
        };
        if let Some(reason) = reason {
            exclusions.insert(name.to_owned(), reason);
        } else {
            model_names.push(name.to_owned());
        }
    }
    Ok(StandaloneTargets {
        model_names,
        exclusions,
    })
}

impl StandaloneTargets {
    /// Verify membership by name. Focused runs may select an ordered subset.
    pub fn validate_targets(&self, selected: &[String], full: bool) -> io::Result<()> {
        let mut remaining = self.model_names.iter().collect::<BTreeSet<_>>();
        for name in selected {
            if !remaining.remove(name) {
                return Err(io::Error::other(format!(
                    "duplicate or ineligible simulation target {name}"
                )));
            }
        }
        if full && let Some(missing) = remaining.first() {
            return Err(io::Error::other(format!(
                "missing standalone target {missing}"
            )));
        }
        Ok(())
    }
}

/// Recover the standalone roster of a measured sweep from its complete compiler
/// census. Older snapshots counted every class as a simulation target. Project
/// those counts only when every removed class carries zero trace credit.
pub fn snapshot_targets(snapshot: &serde_json::Value) -> io::Result<Option<StandaloneTargets>> {
    let marked = snapshot.get("standalone_exclusions").is_some();
    let (Some("full"), Some(version), Some(states), Some(partials)) = (
        snapshot["run_scope"].as_str(),
        snapshot["msl_version"].as_str(),
        snapshot["model_states"].as_object(),
        snapshot.get("partial_model_names"),
    ) else {
        if marked {
            return Err(io::Error::other("incomplete standalone roster evidence"));
        }
        return Ok(None);
    };
    let partials: BTreeSet<String> = serde_json::from_value(partials.clone())?;
    if snapshot["partial_models"] != partials.len()
        || !partials.iter().all(|name| states.contains_key(name))
    {
        return Err(io::Error::other(
            "partial classes disagree with the compiler census",
        ));
    }
    let targets = select(version, states.keys().map(String::as_str), &partials)?;
    let expected = if marked {
        targets.model_names.len()
    } else {
        states.len()
    };
    if snapshot["sim_target_models"] != expected {
        return Err(io::Error::other(
            "sim_target_models disagrees with the compiler census",
        ));
    }
    if marked && snapshot["standalone_exclusions"] != serde_json::to_value(&targets.exclusions)? {
        return Err(io::Error::other(
            "standalone exclusions disagree with the compiler census",
        ));
    }
    for name in targets.exclusions.keys() {
        let state: crate::ModelState = serde_json::from_value(states[name].clone())?;
        if state.trace != crate::TraceState::Unscored(crate::UnscoredCause::NotSimulated)
            || state.stage == crate::ModelStage::Simulated
            || state.certified
            || state.roster
            || state.compared_channels != 0
        {
            return Err(io::Error::other(format!(
                "compiler-only class {name} has simulation evidence"
            )));
        }
    }
    Ok(Some(targets))
}

/// Compare the same standalone names across the change in target accounting.
/// Snapshots without the new evidence retain their original comparison rules.
pub fn check_snapshot_rosters(
    current: &serde_json::Value,
    baseline: &serde_json::Value,
) -> io::Result<()> {
    if current.get("standalone_exclusions").is_none()
        && baseline.get("standalone_exclusions").is_none()
    {
        return Ok(());
    }
    let Some(now) = snapshot_targets(current)? else {
        return Err(io::Error::other("missing current standalone roster"));
    };
    let Some(before) = snapshot_targets(baseline)? else {
        return Err(io::Error::other("missing baseline standalone roster"));
    };
    before.validate_targets(&now.model_names, true)
}
