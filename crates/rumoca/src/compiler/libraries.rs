//! Loading the libraries a compile unit names.

use std::collections::HashSet;

use rumoca_compile::compile::Session;
use rumoca_compile::source_roots::canonical_path_key;

use super::Compiler;
use crate::error::CompilerError;

#[derive(Clone, Copy)]
pub(super) enum SourceRootLoadMode {
    WithSemanticSummary,
    ParsedDocuments,
    SelectedArtifacts,
}

impl SourceRootLoadMode {
    pub(super) fn for_strict_compile(publishes_selection: bool) -> Self {
        if publishes_selection {
            Self::SelectedArtifacts
        } else {
            Self::ParsedDocuments
        }
    }
}

impl Compiler {
    pub(super) fn load_required_source_roots(
        &self,
        session: &mut Session,
        source: &str,
        mode: SourceRootLoadMode,
    ) -> Result<(), CompilerError> {
        let mut completed = HashSet::new();
        loop {
            let load_plan =
                session.required_source_root_load_plan(source, &self.source_root_paths, &completed);
            for skipped in &load_plan.duplicate_root_skips {
                self.log_verbose(format!(
                    "[rumoca] Skipping source root {} (duplicate root '{}' already loaded from {})",
                    skipped.source_root_path, skipped.root_name, skipped.provider_path
                ));
            }
            if load_plan.load_paths.is_empty() {
                break;
            }
            for source_root_path in &load_plan.load_paths {
                self.log_verbose(format!(
                    "[rumoca] Loading source root: {}",
                    source_root_path
                ));
                self.load_source_root_into_session(session, source_root_path, mode)?;
                completed.insert(canonical_path_key(source_root_path));
            }
        }

        Ok(())
    }

    /// Load the libraries the session's documents name: the configured source
    /// roots, then each embedded package no source root or document defines.
    pub(super) fn load_required_libraries(
        &self,
        session: &mut Session,
        source: &str,
        mode: SourceRootLoadMode,
    ) -> Result<(), CompilerError> {
        loop {
            self.load_required_source_roots(session, source, mode)?;
            let embedded = session
                .load_next_embedded_package()
                .map_err(|error| CompilerError::ParseError(format!("{error:#}")))?;
            let Some(name) = embedded else {
                return Ok(());
            };
            self.log_verbose(format!("[rumoca] Loading embedded package: {name}"));
        }
    }
}
