//! The index records disabled combinations. Its producer remains the composition run.
use super::*;
use serde::Deserialize;
use std::collections::BTreeMap;
use std::fs;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Index {
    pub schema: u32,
    pub variants: Vec<String>,
    pub worlds: BTreeMap<String, BTreeMap<String, Vec<String>>>,
}

#[derive(Deserialize)]
struct Source {
    id: String,
    package: String,
    #[serde(default)]
    requires: Vec<String>,
}

#[derive(Default, Deserialize)]
#[serde(rename_all = "camelCase")]
struct Metadata {
    scenario_adapters: Option<Vec<String>>,
    placement_model: Option<String>,
    session_model: Option<String>,
    #[serde(default)]
    scenarios: BTreeMap<String, String>,
    #[serde(default)]
    fidelities: BTreeMap<String, Vec<Fidelity>>,
}

#[derive(Deserialize)]
struct Fidelity {
    id: String,
    scenario: Option<String>,
}

#[derive(Default)]
pub(super) struct Catalog {
    pub dependencies: BTreeMap<String, BTreeSet<String>>,
    pub entities: BTreeSet<String>,
    pub worlds: BTreeSet<String>,
    pub sessions: BTreeMap<String, String>,
    pub scenarios: Vec<(String, String)>,
}

fn read<T: serde::de::DeserializeOwned>(path: &Path) -> Result<T> {
    serde_json::from_slice(&fs::read(path).with_context(|| path.display().to_string())?)
        .with_context(|| path.display().to_string())
}

fn packages(root: &Path) -> Result<Vec<PathBuf>> {
    let mut paths = Vec::new();
    for entry in fs::read_dir(root)? {
        let path = entry?.path();
        if path.join("package.mo").is_file() {
            paths.push(path);
        }
    }
    paths.sort();
    Ok(paths)
}

fn add(values: &mut BTreeSet<String>, name: String) -> Result<()> {
    ensure!(
        values.insert(name.clone()),
        "duplicate catalog entry {name}"
    );
    Ok(())
}

impl Catalog {
    fn load(root: &Path) -> Result<Self> {
        let mut catalog = Self::default();
        let mut packs = BTreeMap::new();
        for path in packages(root)? {
            let s: Source = read(&path.join("source-pack.json"))?;
            ensure!(
                path.ends_with(&s.package),
                "pack {} does not match folder {}",
                s.package,
                path.display()
            );
            ensure!(!packs.contains_key(&s.id), "duplicate pack {}", s.id);
            packs.insert(s.id.clone(), s);
        }
        for s in packs.values() {
            let mut dependencies = BTreeSet::new();
            for d in &s.requires {
                let pack = packs
                    .get(d)
                    .with_context(|| format!("{} requires missing pack {d}", s.id))?;
                add(&mut dependencies, pack.package.clone())?;
            }
            catalog.dependencies.insert(s.package.clone(), dependencies);
            catalog.read_kind(root, &s.package, "Entities")?;
            catalog.read_kind(root, &s.package, "Worlds")?;
        }
        Ok(catalog)
    }

    fn read_kind(&mut self, root: &Path, package: &str, kind: &str) -> Result<()> {
        let dir = root.join(package).join(kind);
        if !dir.is_dir() {
            return Ok(());
        }
        for folder in packages(&dir)? {
            let name = folder
                .file_name()
                .context("package folder")?
                .to_str()
                .context("UTF-8 name")?;
            let metadata = folder.join("model.json");
            let meta = if metadata.is_file() {
                read(&metadata)?
            } else {
                Metadata::default()
            };
            let prefix = format!("{package}.{kind}.{name}");
            if kind == "Entities" {
                self.entity(&prefix, &folder, meta)?;
            } else {
                self.world(&prefix, meta)?;
            }
        }
        Ok(())
    }

    fn entity(&mut self, prefix: &str, folder: &Path, meta: Metadata) -> Result<()> {
        let adapters = meta.scenario_adapters.unwrap_or_else(|| {
            if folder.join("System.mo").is_file() {
                vec!["System".to_owned()]
            } else {
                vec![]
            }
        });
        for adapter in adapters {
            add(&mut self.entities, format!("{prefix}.{adapter}"))?;
        }
        if let Some(session) = meta.session_model {
            self.sessions
                .insert(prefix.to_owned(), format!("{prefix}.{session}"));
        }
        Ok(())
    }

    fn world(&mut self, prefix: &str, meta: Metadata) -> Result<()> {
        let name = meta.placement_model.as_deref().unwrap_or("World");
        add(&mut self.worlds, format!("{prefix}.{name}"))?;
        for (entity, scenario) in meta.scenarios {
            let full = format!("{prefix}.{scenario}");
            self.scenarios.push((entity.clone(), full.clone()));
        }
        for (entity, variants) in meta.fidelities {
            ensure!(
                self.scenarios
                    .iter()
                    .any(|(e, path)| e == &entity && path.starts_with(&format!("{prefix}."))),
                "{prefix} declares fidelities for {entity} without a base scenario"
            );
            self.tiers(prefix, &entity, variants)?;
        }
        Ok(())
    }

    fn tiers(&mut self, prefix: &str, entity: &str, variants: Vec<Fidelity>) -> Result<()> {
        let mut tiers = BTreeSet::new();
        for tier in variants {
            add(&mut tiers, tier.id)?;
            if let Some(name) = tier.scenario {
                self.scenarios
                    .push((entity.to_owned(), format!("{prefix}.{name}")));
            }
        }
        Ok(())
    }
}

fn coverage(
    role: &str,
    declared: &BTreeSet<String>,
    published: &BTreeSet<String>,
    errors: &mut Errors,
) {
    for name in declared.difference(published) {
        errors.insert(format!("scene-index.json omits declared {role} {name}"));
    }
    for name in published.difference(declared) {
        errors.insert(format!("scene-index.json lists undeclared {role} {name}"));
    }
}

pub(super) fn check_index(
    cat: &Catalog,
    index: &Index,
    contract: &rumoca::SceneContract,
    errors: &mut Errors,
) -> Result<()> {
    ensure!(index.schema == 1, "unsupported scene index schema");
    let mut adapters = BTreeSet::new();
    for name in &index.variants {
        add(&mut adapters, name.clone())?;
    }
    coverage("system", &cat.entities, &adapters, errors);
    coverage(
        "world",
        &cat.worlds,
        &index.worlds.keys().cloned().collect(),
        errors,
    );
    for (world, excluded) in &index.worlds {
        for (name, reasons) in excluded {
            if !adapters.contains(name)
                || reasons.is_empty()
                || reasons.iter().any(|s| !contract.unbound.contains_key(s))
            {
                errors.insert(format!(
                    "{world} has invalid service exclusions for {name}: {reasons:?}"
                ));
            }
        }
    }
    Ok(())
}

pub(super) fn check(
    root: &Path,
    ids: &ast::ClassDefIndex<'_>,
    scope: &Participants,
    contract: &rumoca::SceneContract,
    errors: &mut Errors,
) -> Result<Catalog> {
    let cat = Catalog::load(root)?;
    let index: Index = read(&root.join("scene-index.json"))?;
    check_index(&cat, &index, contract, errors)?;
    for (names, role, allowed) in [
        (&cat.worlds, "world", &scope.worlds),
        (&cat.entities, "entitySystem", &scope.systems),
    ] {
        for name in names {
            if !ids
                .def_id_by_qualified_name(name)
                .is_some_and(|id| allowed.contains(&id) && concrete(ids, id))
            {
                errors.insert(format!(
                    "{name} must be a concrete {role} derived from {}",
                    contract.roles[role]
                ));
            }
        }
    }
    Ok(cat)
}

pub(super) fn concrete(ids: &ast::ClassDefIndex<'_>, id: DefId) -> bool {
    ids.get(id)
        .is_some_and(|c| !c.partial && matches!(c.class_type, ClassType::Model | ClassType::Block))
}
