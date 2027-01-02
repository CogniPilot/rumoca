//! Resolve one package contract before constructing either renderer. V1
//! directory copies predate the per-artifact projection declaration.
use super::{TargetFile, TargetManifest, TargetTemplateIr, templates};
use anyhow::{Context, Result, bail};
use std::collections::BTreeMap;
use std::sync::OnceLock;

struct Roles {
    name: &'static str,
    ids: BTreeMap<String, bool>,
    templates: BTreeMap<String, bool>,
}

impl Roles {
    fn registered(name: &'static str, files: Vec<TargetFile>) -> Result<Self, String> {
        let mut ids = BTreeMap::new();
        let mut templates = BTreeMap::new();
        for file in files {
            let role = file.structured_reference;
            if let Some(id) = file.id {
                ids.insert(id, role);
            }
            if templates
                .insert(file.template, role)
                .is_some_and(|old| old != role)
            {
                return Err(format!("conflicting projection roles in '{name}'"));
            }
        }
        Ok(Self {
            name,
            ids,
            templates,
        })
    }

    fn owns(&self, manifest: &TargetManifest) -> bool {
        manifest.name.as_deref() == Some(self.name)
            || manifest.files.iter().any(|file| {
                file.id.as_ref().and_then(|id| self.ids.get(id)) == Some(&true)
                    && self.templates.get(&file.template) == Some(&true)
            })
    }

    fn role(&self, file: &TargetFile) -> Result<Option<bool>> {
        let id = file.id.as_ref().and_then(|id| self.ids.get(id));
        let template = self.templates.get(&file.template);
        if let (Some(left), Some(right)) = (id, template)
            && left != right
        {
            bail!(
                "inconsistent structured_reference identities for '{}'",
                file.path
            );
        }
        Ok(id.or(template).copied())
    }
}

// Read only the registered contracts, without recursively parsing a target
// or hard-coding a package name, path, file suffix or checksum topology.
fn contracts() -> Result<&'static [Roles]> {
    static CONTRACTS: OnceLock<Result<Vec<Roles>, String>> = OnceLock::new();
    let result = CONTRACTS.get_or_init(|| {
        let mut roles = Vec::new();
        for target in templates::builtin_targets() {
            let contract: TargetManifest =
                toml::from_str(target.manifest).map_err(|e| e.to_string())?;
            if contract.ir == TargetTemplateIr::AlgorithmBlock && contract.package.is_some() {
                roles.push(Roles::registered(target.name, contract.files)?);
            }
        }
        Ok(roles)
    });
    result.as_deref().map_err(|msg| anyhow::anyhow!("{msg}"))
}

/// A v1 package may omit all roles. Distinguish omission from an explicit
/// false without changing TargetFile's public Boolean. Only ambiguous
/// declarations need another look at the table. Escaped TOML keys can
/// spell the field without its literal name, so never skip those.
fn has_declaration(manifest: &TargetManifest, source: &str) -> Result<bool> {
    if manifest.files.iter().any(|file| file.structured_reference) {
        return Ok(true);
    }
    if !source.contains("structured_reference") && !source.contains('\\') {
        return Ok(false);
    }
    let table = source.parse::<toml::Table>().context("Parse target.toml")?;
    Ok(table
        .get("files")
        .and_then(toml::Value::as_array)
        .is_some_and(|files| {
            files
                .iter()
                .any(|file| file.get("structured_reference").is_some())
        }))
}

pub(super) fn resolve(manifest: &mut TargetManifest, source: &str) -> Result<()> {
    let explicit = has_declaration(manifest, source)?;
    if manifest.ir != TargetTemplateIr::AlgorithmBlock || manifest.package.is_none() {
        if explicit {
            bail!("[[files]] structured_reference requires an algorithm-block package");
        }
        return Ok(());
    }
    let mut matches = contracts()?.iter().filter(|roles| roles.owns(manifest));
    let Some(roles) = matches.next() else {
        return Ok(());
    };
    if matches.next().is_some() {
        bail!("ambiguous package structured_reference roles");
    }
    for file in &mut manifest.files {
        let Some(reference) = roles.role(file)? else {
            continue;
        };
        if explicit && file.structured_reference != reference {
            bail!(
                "inconsistent structured_reference for '{}' in '{}': expected {reference}",
                file.path,
                roles.name
            );
        }
        file.structured_reference = reference;
    }
    Ok(())
}
