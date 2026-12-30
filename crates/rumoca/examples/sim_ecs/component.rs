//! Cross-compilation evidence that a published version still describes the same interface.
use super::*;
use rumoca_phase_resolve::semantic_checks::ecs::component_schema;
use std::collections::BTreeMap;

type Members = BTreeMap<String, String>;
type Revisions = BTreeMap<u32, Members>;

#[derive(Default, serde::Deserialize, serde::Serialize)]
pub(super) struct History(BTreeMap<String, Revisions>);

impl History {
    pub(super) fn load(path: &Path, record: bool) -> Result<Self> {
        if !path.exists() && record {
            return Ok(Self::default());
        }
        let bytes = std::fs::read(path).with_context(|| path.display().to_string())?;
        Ok(serde_json::from_slice(&bytes)?)
    }

    pub(super) fn save(self, path: &Path) -> Result<()> {
        let text = serde_json::to_string_pretty(&self)? + "\n";
        std::fs::write(path, text)?;
        Ok(())
    }

    fn compare(
        &mut self,
        name: &str,
        version: u32,
        current: Members,
        record: bool,
        errors: &mut Errors,
    ) {
        let history = self.0.entry(name.to_owned()).or_default();
        if let Some((&last, _)) = history.last_key_value()
            && version < last
        {
            errors.insert(format!("{name} reverted from version {last} to {version}"));
            return;
        }
        let Some(prior) = history.get(&version) else {
            if record {
                history.insert(version, current);
            } else {
                errors.insert(format!("{name} version {version} is unpublished. Run cargo sim-ecs -- --record-interfaces after reviewing the change."));
            }
            return;
        };
        let keys: BTreeSet<_> = prior.keys().chain(current.keys()).collect();
        for key in keys {
            if prior.get(key) != current.get(key) {
                errors.insert(format!("{name}.{key} changed without advancing interface version {version}. Bump the version on both connectors."));
            }
        }
    }

    pub(super) fn verify(&mut self, schema: Inventory, record: bool, errors: &mut Errors) {
        for (name, (version, members)) in schema.0 {
            self.compare(&name, version, members, record, errors);
        }
    }
}

#[derive(Default)]
pub(super) struct Inventory(BTreeMap<String, (u32, Members)>);

impl Inventory {
    pub(super) fn len(&self) -> usize {
        self.0.len()
    }
}

pub(super) fn inspect(
    ids: &ast::ClassDefIndex<'_>,
    connectors: &HashSet<DefId>,
    errors: &mut Errors,
) -> Result<Inventory> {
    let mut schemas = Inventory::default();
    for &id in connectors {
        let class = ids.get(id).context("missing component")?;
        if class.partial {
            continue;
        }
        let name = ids.qualified_name(id).context("missing component name")?;
        let (prefix, opposite) = if let Some(prefix) = name.strip_suffix("Port") {
            (prefix, "Slot")
        } else if let Some(prefix) = name.strip_suffix("Slot") {
            (prefix, "Port")
        } else {
            continue;
        };
        let peer = format!("{prefix}{opposite}");
        if !ids.def_id_by_qualified_name(&peer).is_some_and(|other| {
            connectors.contains(&other) && ids.get(other).is_some_and(|c| !c.partial)
        }) {
            errors.insert(format!("{name} is missing its concrete counterpart {peer}"));
        }
        if opposite == "Slot"
            && let Some(schema) = component_schema(ids, id)
        {
            schemas
                .0
                .insert(name.to_owned(), (schema.version, schema.members));
        }
    }
    Ok(schemas)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn recording_never_rewrites_a_published_revision() {
        let mut history = History::default();
        let mut errors = Errors::new();
        let members = |s: &str| Members::from([("pose.r".into(), s.to_string())]);
        history.compare("FramePort", 1, members("Real[3]"), true, &mut errors);
        history.compare("FramePort", 1, members("Real[4]"), true, &mut errors);
        assert_eq!(errors.len(), 1);
        assert_eq!(history.0["FramePort"][&1]["pose.r"], "Real[3]");
        history.compare("FramePort", 2, members("Real[4]"), true, &mut errors);
        assert_eq!(errors.len(), 1);
        history.compare("FramePort", 1, members("Real[3]"), true, &mut errors);
        assert_eq!(errors.len(), 2);
    }
}
