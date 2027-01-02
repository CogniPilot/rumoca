//! Resolve one package contract before constructing either renderer. V1
//! directory copies predate the per-artifact projection declaration.
use super::{TargetFile, TargetManifest, TargetTemplateIr, templates};
use anyhow::{Result, bail};
use std::collections::BTreeMap;
use std::sync::OnceLock;

struct Roles {
    name: &'static str,
    ids: BTreeMap<String, bool>,
    templates: BTreeMap<String, bool>,
}

impl Roles {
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
            if contract.ir != TargetTemplateIr::AlgorithmBlock || contract.package.is_none() {
                continue;
            }
            let mut ids = BTreeMap::new();
            let mut templates = BTreeMap::new();
            for file in contract.files {
                let role = file.structured_reference.unwrap_or(false);
                if let Some(id) = file.id {
                    ids.insert(id, role);
                }
                if templates
                    .insert(file.template, role)
                    .is_some_and(|old| old != role)
                {
                    return Err(format!("conflicting projection roles in '{}'", target.name));
                }
            }
            roles.push(Roles {
                name: target.name,
                ids,
                templates,
            });
        }
        Ok(roles)
    });
    result.as_deref().map_err(|msg| anyhow::anyhow!("{msg}"))
}

pub(super) fn resolve(manifest: &mut TargetManifest) -> Result<()> {
    if manifest.ir != TargetTemplateIr::AlgorithmBlock || manifest.package.is_none() {
        return Ok(());
    }
    let mut matches = contracts()?.iter().filter(|roles| roles.owns(manifest));
    let Some(roles) = matches.next() else {
        return Ok(());
    };
    if matches.next().is_some() {
        bail!("ambiguous package structured_reference roles");
    }
    let explicit = manifest
        .files
        .iter()
        .any(|file| file.structured_reference.is_some());
    for file in &mut manifest.files {
        let Some(reference) = roles.role(file)? else {
            continue;
        };
        if explicit && file.structured_reference.unwrap_or(false) != reference {
            bail!(
                "inconsistent structured_reference for '{}' in '{}': expected {reference}",
                file.path,
                roles.name
            );
        }
        file.structured_reference = Some(reference);
    }
    Ok(())
}
