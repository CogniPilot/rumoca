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

/// Evidence for keeping a class in the parity roster only.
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
    let manifest: ComponentExamples = serde_json::from_str(include_str!(
        "../tests/msl_tests/msl_component_examples.json"
    ))?;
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
            return Err(io::Error::other(format!("duplicate parity target {name}")));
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
