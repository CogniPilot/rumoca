//! Class-based inspection for hosts. The simulation library owns the vocabulary.
mod bindings;

use std::collections::BTreeMap;

use rumoca_compile::{compile::ComponentClasses, parsing::ast};
use rumoca_core::DefId;
use serde::{Deserialize, Serialize};

use super::{Compiler, CompilerError, report_compile_warnings, strict_failure_error};

/// Qualified Modelica declarations identifying roles and unprovided services.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SceneContract {
    pub schema: u32,
    pub roles: BTreeMap<String, String>,
    #[serde(default)]
    pub unbound: BTreeMap<String, String>,
    #[serde(default)]
    pub bindings: Vec<String>,
}

#[derive(Debug, Serialize)]
pub struct SceneManifest {
    pub schema: u32,
    pub model: String,
    pub participants: Vec<SceneParticipant>,
    pub missing: Vec<String>,
}

#[derive(Debug, Serialize)]
pub struct SceneParticipant {
    pub path: String,
    pub model: String,
    pub roles: Vec<String>,
    #[serde(skip)]
    pub(crate) occurrence: ast::QualifiedName,
}

impl Compiler {
    /// Collect enabled occurrences, including inherited and redeclared types,
    /// and identify any reachable service defaults by declaration identity.
    pub fn inspect_scene(
        &self,
        source: &str,
        file_name: &str,
        contract: &SceneContract,
    ) -> Result<SceneManifest, CompilerError> {
        contract.validate()?;
        let (mut session, model_name) = self.prepare_flat(source, file_name)?;
        contract.inspect(&mut session, model_name)
    }

    /// Inspect the selected class followed by additional classes in the same
    /// compilation unit. Only the library and source session are shared.
    pub fn inspect_scenes(
        &self,
        source: &str,
        file_name: &str,
        contract: &SceneContract,
        additional: &[String],
    ) -> Result<Vec<SceneManifest>, CompilerError> {
        contract.validate()?;
        let (mut session, model_name) = self.prepare_flat(source, file_name)?;
        std::iter::once(model_name)
            .chain(additional.iter().map(String::as_str))
            .map(|model| contract.inspect(&mut session, model))
            .collect()
    }
}

impl SceneContract {
    fn validate(&self) -> Result<(), CompilerError> {
        if self.schema != 1 {
            return Err(CompilerError::JsonError(format!(
                "unsupported scene contract version {}",
                self.schema
            )));
        }
        Ok(())
    }

    fn inspect(
        &self,
        session: &mut super::Session,
        model_name: &str,
    ) -> Result<SceneManifest, CompilerError> {
        let mut participants = Vec::new();
        let mut services = Vec::new();
        let flat = session
            .compile_flat_inspected(model_name, |classes| {
                let index = classes.declarations();
                services = selectors(index, &self.unbound);
                participants = collect_participants(&classes, &self.roles);
            })
            .map_err(|failure| strict_failure_error(*failure, CompilerError::FlattenError))?;
        report_compile_warnings(session, model_name);
        let missing = services
            .into_iter()
            .filter(|(_, id)| flat.functions.values().any(|f| f.def_id == Some(*id)))
            .map(|(name, _)| name.clone())
            .collect();
        Ok(SceneManifest {
            schema: self.schema,
            model: model_name.into(),
            participants,
            missing,
        })
    }
}

fn selectors<'a>(
    index: &ast::ClassDefIndex<'_>,
    names: &'a BTreeMap<String, String>,
) -> Vec<(&'a String, DefId)> {
    names
        .iter()
        .filter_map(|(name, class)| Some((name, index.def_id_by_qualified_name(class)?)))
        .collect()
}

fn collect_participants(
    classes: &ComponentClasses<'_>,
    names: &BTreeMap<String, String>,
) -> Vec<SceneParticipant> {
    let index = classes.declarations();
    let selectors = selectors(index, names);
    let mut participants = Vec::new();
    classes.visit(|path, effective, bases| {
        let roles: Vec<_> = selectors
            .iter()
            .filter(|(_, id)| *id == effective || bases.contains(id))
            .map(|(role, _)| (*role).clone())
            .collect();
        if roles.is_empty() {
            return;
        }
        if let Some(model) = index.qualified_name(effective) {
            participants.push(SceneParticipant {
                path: path.to_flat_string(),
                model: model.to_owned(),
                roles,
                occurrence: path.clone(),
            });
        }
    });
    participants.sort_by(|a, b| a.occurrence.parts.cmp(&b.occurrence.parts));
    participants
}
