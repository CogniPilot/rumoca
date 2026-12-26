use super::reachability::select_model_closure;
use super::session_impl_diagnostics::resolve_diagnostic_in_target_files;
use super::session_impl_symbols::*;
use super::strict_compile_diagnostics::collect_target_class_sources;
mod navigation;
pub(crate) use navigation::*;

use super::*;
use crate::strict_source_cache::StrictSourceSelection;

/// Maximum number of related-model failures rendered into a strict summary.
const STRICT_MAX_RELATED: usize = 8;

/// Build the structured failure for a compile that never reached a model
/// phase, i.e. parse or resolve failed first.
fn strict_pre_phase_failure(
    model_name: &str,
    failure: StrictTargetResolutionFailure,
) -> StrictCompileFailure {
    let requested = requested_missing_result_message(model_name, &failure.failures);
    let summary =
        format_strict_failure_summary(model_name, requested, &failure.failures, STRICT_MAX_RELATED);
    StrictCompileFailure::pre_phase(summary, failure.failures, failure.source_map)
}

fn resolve_error_diagnostic_failure(diagnostic: &CommonDiagnostic) -> ModelFailureDiagnostic {
    debug_assert!(
        diagnostic.is_error(),
        "only error-severity diagnostics may construct a compile failure"
    );
    let (primary_label, secondary_labels) =
        ModelFailureDiagnostic::split_labels(diagnostic).unzip();
    ModelFailureDiagnostic {
        model_name: "<resolve>".to_string(),
        phase: None,
        error_code: diagnostic.code.clone(),
        error: diagnostic.message.clone(),
        anchor: FailureAnchor::from_label(primary_label),
        secondary_labels: secondary_labels.unwrap_or_default(),
        notes: diagnostic.notes.clone(),
    }
}

fn resolve_error_failures(diagnostics: &CommonDiagnostics) -> Vec<ModelFailureDiagnostic> {
    diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.is_error())
        .map(resolve_error_diagnostic_failure)
        .collect()
}

fn retain_definition_closure(
    definition: &mut ast::StoredDefinition,
    retained_names: &IndexSet<String>,
) {
    let parent = definition
        .within
        .as_ref()
        .map(ToString::to_string)
        .unwrap_or_default();
    retain_nested_definition_closure(&mut definition.classes, &parent, retained_names);
}

pub(super) fn retained_source_closure(
    tree: &ast::ClassTree,
    closure: &ReachableModelClosure,
) -> StrictSourceSelection {
    let mut definitions = IndexSet::new();
    let files = collect_target_class_sources(tree, &closure.reachable_classes, |name| {
        definitions.insert(name.to_string());
    });
    StrictSourceSelection { files, definitions }
}

pub(super) fn resolve_source_definition_closure<'source>(
    sources: impl Iterator<Item = (&'source str, &'source ast::StoredDefinition)>,
    retained_names: &IndexSet<String>,
    source_map: SourceMap,
) -> Result<(Arc<ResolvedTree>, CommonDiagnostics), CommonDiagnostics> {
    let sources: Vec<_> = sources.collect();
    let definitions = sources
        .into_par_iter()
        .map(in_current_capture(
            |(uri, parsed): (&str, &ast::StoredDefinition)| {
                let mut parsed = parsed.clone();
                retain_definition_closure(&mut parsed, retained_names);
                (uri.to_owned(), parsed)
            },
        ))
        .collect();
    let merged = merge_stored_definitions(definitions).map_err(|error| {
        let mut diagnostics = CommonDiagnostics::new();
        diagnostics.emit(merge_error_to_common(&error, &source_map));
        diagnostics
    })?;
    let mut tree = ast::ClassTree::from_parsed(merged);
    tree.source_map = source_map;
    match resolve_with_diagnostics(ast::ParsedTree::new(tree)) {
        Ok(success) => {
            let (resolved, diagnostics) = success.into_parts();
            Ok((Arc::new(resolved), diagnostics))
        }
        Err(failure) => Err(failure.into_diagnostics()),
    }
}

fn retain_nested_definition_closure(
    classes: &mut ast::AstIndexMap<String, ast::ClassDef>,
    parent: &str,
    retained_names: &IndexSet<String>,
) {
    classes.retain(|local_name, class| {
        let qualified_name = if parent.is_empty() {
            local_name.clone()
        } else {
            format!("{parent}.{local_name}")
        };
        if !retained_names.contains(&qualified_name) {
            return false;
        }
        retain_nested_definition_closure(&mut class.classes, &qualified_name, retained_names);
        true
    });
}

impl Session {
    /// Return the current session revision token for snapshot/read coordination.
    pub fn revision(&self) -> u64 {
        self.current_revision.0
    }

    /// Query namespace completion cache for a namespace prefix.
    pub fn namespace_index_query(&mut self, prefix: &str) -> Result<Vec<(String, String, bool)>> {
        let rebuilt = self.refresh_source_root_namespace_cache();
        if rebuilt {
            record_namespace_index_query_miss();
        } else {
            record_namespace_index_query_hit();
        }

        Ok(self.namespace_children_cached(prefix))
    }

    /// Return the stable file id for a URI if it exists in this session.
    pub(crate) fn file_id_for_uri(&self, uri: &str) -> Option<FileId> {
        self.file_ids
            .get(uri)
            .copied()
            .or_else(|| self.file_path_keys.get(&path_lookup_key(uri)).copied())
    }

    /// Return the URI for a stable file id.
    #[cfg(test)]
    fn file_uri_for_id(&self, file_id: FileId) -> Option<&str> {
        self.file_uris.get(&file_id).map(String::as_str)
    }

    /// Return the stable file id for a URI if it exists in this session.
    #[cfg(test)]
    pub(crate) fn file_id(&self, uri: &str) -> Option<FileId> {
        self.file_id_for_uri(uri)
    }

    /// Return the URI for a stable file id.
    #[cfg(test)]
    pub(crate) fn file_uri(&self, file_id: FileId) -> Option<&str> {
        self.file_uri_for_id(file_id)
    }

    /// Return the last revision at which a URI was touched.
    #[cfg(test)]
    pub(crate) fn file_revision(&self, uri: &str) -> Option<RevisionId> {
        self.file_ids
            .get(uri)
            .and_then(|file_id| self.file_revisions.get(file_id).copied())
    }

    /// Return the stable source-set id for a source-set key if it exists.
    pub(crate) fn source_set_id(&self, source_set_key: &str) -> Option<SourceSetId> {
        self.source_sets.get(source_set_key).map(|record| record.id)
    }

    /// Return the last revision at which a source-set was mutated.
    #[cfg(test)]
    pub(crate) fn source_set_revision(&self, source_set_key: &str) -> Option<RevisionId> {
        self.source_sets
            .get(source_set_key)
            .map(|record| record.revision)
    }

    /// Return stable file ids currently associated with the source-set key.
    #[cfg(test)]
    pub(crate) fn source_set_file_ids(&self, source_set_key: &str) -> Vec<FileId> {
        self.source_set_uris(source_set_key)
            .map(|uris| uris.iter().filter_map(|uri| self.file_id(uri)).collect())
            .unwrap_or_default()
    }

    /// Return file ids changed after a revision.
    #[cfg(test)]
    pub(crate) fn changed_file_ids_since(&self, revision: RevisionId) -> Vec<FileId> {
        self.file_revisions
            .iter()
            .filter(|(_, changed)| **changed > revision)
            .map(|(file_id, _)| *file_id)
            .collect()
    }

    /// Return URIs for files changed after a revision.
    #[cfg(test)]
    pub(crate) fn changed_file_uris_since(&self, revision: RevisionId) -> Vec<String> {
        self.changed_file_ids_since(revision)
            .into_iter()
            .filter_map(|file_id| self.file_uri(file_id).map(ToString::to_string))
            .collect()
    }

    pub(super) fn insert_document(&mut self, document: Document, revision: RevisionId) {
        self.record_file_revision(&document.uri, revision);
        let uri = document.uri.clone();
        self.documents.insert(uri.clone(), Arc::new(document));
        self.sync_detached_document_uri(&uri);
    }

    pub(super) fn delete_document_entry(&mut self, uri: &str) {
        self.documents.shift_remove(uri);
        self.detached_document_uris.shift_remove(uri);
    }

    pub(super) fn sync_detached_document_uri(&mut self, uri: &str) {
        if self.documents.contains_key(uri) && !self.uri_is_in_source_set(uri) {
            self.detached_document_uris.insert(uri.to_string());
            return;
        }
        self.detached_document_uris.shift_remove(uri);
    }

    pub(super) fn is_source_root_backed_uri(&self, uri: &str) -> bool {
        !self.source_root_backing_keys_for_uri(uri).is_empty()
    }

    /// Add or update a document in the session.
    ///
    /// Returns an error if parsing fails. For LSP use where you want to store
    /// documents even on parse failure, use [`Session::update_document`] instead.
    pub fn add_document(&mut self, uri: &str, content: &str) -> Result<()> {
        let was_source_root_backed_document = self.is_source_root_backed_uri(uri);
        let revision = self.bump_revision();
        // The stored text is the expanded text: a document's spans are offsets
        // into the text it carries, so the expansion has to happen before the
        // parse that mints them. A refused expansion is not a parse.
        let (parsed, _) = run_phase(
            RecomputePhase::Parse,
            || RecomputeUnit::File(uri.to_string()),
            PhaseInstruments::SESSION_INPUT,
            || match crate::parse::expanded_document_source(content, uri) {
                Ok(content) => {
                    let parsed = crate::parse::parse_source_to_ast(&content, uri);
                    (parsed.map(|parsed| (content, parsed)), true)
                }
                Err(refusal) => (Err(anyhow::Error::new(refusal)), false),
            },
        );
        let (content, parsed) = parsed.inspect_err(|_| record_document_parse_error())?;
        self.detach_uri_from_source_sets(uri, revision, was_source_root_backed_document);
        self.insert_document(
            Document::new(
                uri.to_string(),
                content.into_owned(),
                crate::parse::SyntaxFile::from_parsed(parsed),
            ),
            revision,
        );
        // Invalidate cached state
        self.invalidate_resolved_state(CacheInvalidationCause::DocumentMutation);
        Ok(())
    }

    /// Update a document, storing it even if parsing fails.
    ///
    /// This is designed for LSP use where documents need to be tracked
    /// even when they contain syntax errors. Returns the parse error if any.
    pub fn update_document(&mut self, uri: &str, content: &str) -> Option<String> {
        if let Some(existing) = self.documents.get(uri)
            && existing.content.as_ref() == content
        {
            return existing.parse_error().map(ToString::to_string);
        }
        let revision = self.bump_revision();
        self.apply_text_document_change_at_revision(uri, content, revision)
    }

    /// Add multiple pre-parsed definitions to the session.
    ///
    /// This is the most efficient way to load a large source root like MSL.
    pub fn add_parsed_batch(&mut self, definitions: Vec<(String, ast::StoredDefinition)>) {
        let revision = self.bump_revision();
        for (uri, parsed) in definitions {
            self.detach_uri_from_source_sets(&uri, revision, false);
            self.insert_document(
                Document::new(
                    uri,
                    String::new(),
                    crate::parse::SyntaxFile::from_parsed(parsed),
                ),
                revision,
            );
        }
        self.invalidate_resolved_state(CacheInvalidationCause::SourceSetMutation);
        self.invalidate_source_root_completion_state(CacheInvalidationCause::SourceSetMutation);
    }

    /// Add parser-produced in-memory sources while retaining their canonical
    /// source text for downstream provenance.
    pub fn add_in_memory_parsed_batch(&mut self, documents: Vec<ParsedSourceDocument>) {
        let revision = self.bump_revision();
        for document in documents {
            let document = Document::from_parsed_source(document);
            self.detach_uri_from_source_sets(&document.uri, revision, false);
            self.insert_document(document, revision);
        }
        self.invalidate_resolved_state(CacheInvalidationCause::SourceSetMutation);
        self.invalidate_source_root_completion_state(CacheInvalidationCause::SourceSetMutation);
    }

    /// Remove all parsed documents previously loaded for a source-set id.
    pub fn remove_source_set(&mut self, source_set_id: &str) {
        let revision = self.bump_revision();
        self.remove_source_root_at_revision(source_set_id, revision);
    }

    /// Remove a document from the session.
    pub fn remove_document(&mut self, uri: &str) {
        let revision = self.bump_revision();
        self.apply_document_removal_at_revision(uri, revision);
    }

    /// Get a document by URI.
    pub fn get_document(&self, uri: &str) -> Option<&Document> {
        self.documents.get(uri).map(Arc::as_ref)
    }

    /// Return the canonical source text used to interpret this document's
    /// parser spans.
    pub fn document_source_text(&self, uri: &str) -> Option<Arc<str>> {
        self.get_document(uri).map(source_map_content_for_doc)
    }

    /// Qualify a bare model name against a document's `within` prefix: a name
    /// that is already dotted is returned unchanged; a bare top-level class
    /// declared in a file with `within P;` resolves to `P.<name>`; anything
    /// the document does not declare is returned unchanged. Falls back to the
    /// recovered parse so partial input still resolves.
    ///
    /// This is the single home for the `within`-qualification rule the WASM
    /// bindings need (each loads one in-memory document); the Modelica and
    /// GALEC binding crates call this instead of keeping their own copies.
    #[must_use]
    pub fn qualify_model_name(&self, document_uri: &str, model_name: &str) -> String {
        if model_name.contains('.') {
            return model_name.to_string();
        }
        let Some(parsed) = self
            .get_document(document_uri)
            .and_then(|doc| doc.parsed().or_else(|| doc.recovered()))
        else {
            return model_name.to_string();
        };
        if !parsed.classes.contains_key(model_name) {
            return model_name.to_string();
        }
        parsed
            .within
            .as_ref()
            .map(ToString::to_string)
            .filter(|prefix| !prefix.is_empty())
            .map_or_else(
                || model_name.to_string(),
                |prefix| format!("{prefix}.{model_name}"),
            )
    }

    /// Return structured parse diagnostics and a source map for one document.
    pub fn document_parse_diagnostics_with_source_map(
        &self,
        uri: &str,
    ) -> Option<(Vec<CommonDiagnostic>, SourceMap)> {
        let doc = self.documents.get(uri)?;
        let source_map = self.session_source_map();
        let diagnostics = document_parse_diagnostics(doc, &source_map);
        (!diagnostics.is_empty()).then_some((diagnostics, source_map))
    }

    /// Get all document URIs.
    pub fn document_uris(&self) -> Vec<&str> {
        self.documents.keys().map(|s| s.as_str()).collect()
    }

    /// Build the resolved tree from all documents.
    ///
    /// This performs Parse -> Resolve but NOT typecheck.
    /// Typechecking happens after instantiation so dimension expressions
    /// can be evaluated with full modifier context (MLS §10.1).
    pub(crate) fn build_resolved(&mut self) -> Result<()> {
        self.build_resolved_with_diagnostics()
            .map(|_| ())
            .map_err(|diags| diagnostics_to_anyhow(&diags))
    }

    /// Build the resolved tree, returning diagnostics on failure.
    pub(in crate::session) fn build_resolved_with_diagnostics(
        &mut self,
    ) -> Result<(Arc<ResolvedTree>, CommonDiagnostics), CommonDiagnostics> {
        self.build_resolved_with_diagnostics_inner()
    }

    /// Build the resolved tree for strict target compilation.
    ///
    /// Unlike generic build flows, this ignores parse-error diagnostics from
    /// unrelated documents and resolves from available parsed ASTs. Resolve
    /// errors remain fatal: no recovery path receives a completed Resolve
    /// artifact containing unresolved names.
    pub(in crate::session) fn build_resolution_plan_for_strict_compile(
        &mut self,
    ) -> Result<(ResolutionPlanningTree, CommonDiagnostics), CommonDiagnostics> {
        if let Some(artifact) = self
            .query_state
            .resolved
            .builds
            .strict_compile_recovery
            .as_ref()
        {
            return Ok((
                artifact.tree.clone(),
                diagnostics_from_vec(artifact.diagnostics.clone()),
            ));
        }

        let (built, _) = run_phase(
            RecomputePhase::ResolveStrict,
            || RecomputeUnit::Program,
            PhaseInstruments::SESSION_INPUT,
            || {
                let mode = ResolveBuildMode::StrictCompileRecovery;
                let built = match self.query_state.resolved.builds.strict_lookup.take() {
                    Some(lookup) => {
                        Self::complete_document_lookup(Arc::unwrap_or_clone(lookup), mode)
                    }
                    None => self.resolve_documents_for_mode(mode),
                };
                let ran = built.is_ok();
                (built, ran)
            },
        );
        let (tree, diagnostics, model_names) = built?;
        self.query_state.resolved.model_names = model_names;
        self.query_state.resolved.builds.strict_compile_recovery =
            Some(ResolutionPlanningArtifact {
                tree: tree.clone(),
                diagnostics: diagnostics.iter().cloned().collect(),
            });
        Ok((tree, diagnostics))
    }

    fn ensure_parse_state_for_mode(&self, mode: ResolveBuildMode) -> Result<(), CommonDiagnostics> {
        if !mode.include_parse_error_diags() {
            return Ok(());
        }

        let parse_error_diags =
            collect_parse_error_diagnostics(&self.documents, &self.session_source_map());
        if parse_error_diags.is_empty() {
            Ok(())
        } else {
            Err(diagnostics_from_vec(parse_error_diags))
        }
    }

    pub(in crate::session) fn resolve_documents_for_mode(
        &self,
        mode: ResolveBuildMode,
    ) -> Result<(ResolutionPlanningTree, CommonDiagnostics, Vec<String>), CommonDiagnostics> {
        let lookup = self.lookup_documents_for_mode(mode)?;
        Self::complete_document_lookup(lookup, mode)
    }

    fn lookup_documents_for_mode(
        &self,
        mode: ResolveBuildMode,
    ) -> Result<ResolutionLookup, CommonDiagnostics> {
        self.ensure_parse_state_for_mode(mode)?;

        let session_source_map = self.session_source_map();

        let definitions: Vec<_> = self
            .documents
            .values()
            .filter_map(|doc| {
                let parsed = if mode == ResolveBuildMode::StrictCompileRecovery {
                    doc.parse_error()
                        .and(doc.recovered())
                        .or_else(|| doc.parsed())
                } else {
                    doc.parsed()
                }?;
                Some((doc.uri.as_str(), parsed))
            })
            .collect();
        let definitions = definitions
            .into_par_iter()
            .map(in_current_capture(
                |(uri, parsed): (&str, &ast::StoredDefinition)| (uri.to_owned(), parsed.clone()),
            ))
            .collect();
        let merged = merge_stored_definitions(definitions).map_err(|e| {
            let mut diags = CommonDiagnostics::new();
            diags.emit(merge_error_to_common(&e, &session_source_map));
            diags
        })?;
        let mut tree = ast::ClassTree::from_parsed(merged);
        tree.source_map = session_source_map;

        Ok(resolve_lookup(ast::ParsedTree::new(tree)))
    }

    fn complete_document_lookup(
        lookup: ResolutionLookup,
        mode: ResolveBuildMode,
    ) -> Result<(ResolutionPlanningTree, CommonDiagnostics, Vec<String>), CommonDiagnostics> {
        let (tree, diagnostics) = match lookup.complete() {
            Ok(success) => {
                let (resolved, diagnostics) = success.into_parts();
                (
                    ResolutionPlanningTree::Complete(Arc::new(resolved)),
                    diagnostics,
                )
            }
            Err(failure) => {
                let (tree, diagnostics) = failure.into_parts();
                if mode == ResolveBuildMode::Standard {
                    return Err(diagnostics);
                }
                (
                    ResolutionPlanningTree::Incomplete(Arc::new(tree)),
                    diagnostics,
                )
            }
        };
        let model_names = collect_model_names(&tree.tree().definitions);
        Ok((tree, diagnostics, model_names))
    }

    fn resolve_source_definition_closure(
        &self,
        source_files: &IndexSet<String>,
        retained_names: &IndexSet<String>,
        source_map: SourceMap,
    ) -> Result<(Arc<ResolvedTree>, CommonDiagnostics), CommonDiagnostics> {
        let sources = source_files
            .iter()
            .filter_map(|uri| self.documents.get(uri))
            .filter_map(|document| Some((document.uri.as_str(), document.parsed()?)));
        resolve_source_definition_closure(sources, retained_names, source_map)
    }

    /// Resolve one strict target. An already-built session-wide standard
    /// resolution is reused so editor sessions share one construction;
    /// otherwise only the target's reachable closure is resolved. A
    /// single-model request never builds the session-wide tree.
    /// Resolve `model_name` as the compiled model: refused when its class cannot
    /// be one (`requested_root`).
    fn resolve_strict_compilation_target(
        &mut self,
        model_name: &str,
    ) -> Result<StrictTargetResolution, StrictTargetResolutionFailure> {
        let target = self.resolve_strict_compilation_target_unadmitted(model_name)?;
        admit_root(
            &target.closure.compile_target,
            model_name,
            &target.resolved.inner().source_map,
        )
        .map_err(|failure| with_parse_causes(failure, &self.documents, model_name))?;
        Ok(target)
    }

    fn resolve_strict_compilation_target_unadmitted(
        &mut self,
        model_name: &str,
    ) -> Result<StrictTargetResolution, StrictTargetResolutionFailure> {
        // The shared resolution may predate the structural overrides, and its
        // source map cannot name their virtual sources.
        if self.has_structural_overrides() {
            return self.resolve_strict_target(model_name);
        }
        let Some(artifact) = self.query_state.resolved.builds.standard.clone() else {
            return self.resolve_strict_target(model_name);
        };
        record_standard_resolved_cache_hit();
        let closure = self.reachable_model_closure_query(
            artifact.resolved.inner(),
            ResolveBuildMode::Standard,
            model_name,
        );
        Ok(StrictTargetResolution {
            resolved: artifact.resolved,
            closure,
            diagnostics: artifact.diagnostics,
            query_mode: ResolveBuildMode::Standard,
            source_selection: None,
        })
    }

    /// The strict failure for resolve `diagnostics`. An unresolved reference
    /// (ER002) to an embedded numerics package withheld from the user's path
    /// carries a note saying how to add it.
    pub(super) fn strict_resolution_failure(
        &self,
        diagnostics: &CommonDiagnostics,
        source_map: SourceMap,
    ) -> StrictTargetResolutionFailure {
        let mut failures = resolve_error_failures(diagnostics);
        for failure in &mut failures {
            let unresolved = failure
                .error_code
                .as_deref()
                .is_some_and(|code| code.ends_with("ER002"));
            if unresolved && let Some(note) = self.embedded_numerics.note_for(&failure.error) {
                failure.notes.push(note);
            }
        }
        StrictTargetResolutionFailure {
            failures,
            diagnostics: diagnostics.iter().cloned().collect(),
            source_map: Box::new(source_map),
        }
    }

    pub(in crate::session) fn resolve_strict_target(
        &mut self,
        model_name: &str,
    ) -> Result<StrictTargetResolution, StrictTargetResolutionFailure> {
        if let Some(proof) = self.cached_save_resolution_proof(model_name) {
            return Ok(proof);
        }
        if let Some(plan) = &self.query_state.resolved.builds.strict_compile_recovery {
            let plan = plan.tree.clone();
            return self.resolve_strict_target_from_tree(model_name, plan.tree());
        }
        let lookup = self.strict_lookup()?;
        self.resolve_strict_target_from_tree(model_name, lookup.tree())
    }

    fn strict_lookup(&mut self) -> Result<Arc<ResolutionLookup>, StrictTargetResolutionFailure> {
        if let Some(lookup) = &self.query_state.resolved.builds.strict_lookup {
            return Ok(Arc::clone(lookup));
        }
        let (lookup, _) = run_phase(
            RecomputePhase::ResolveStrict,
            || RecomputeUnit::Program,
            PhaseInstruments::SESSION_INPUT,
            || {
                let lookup =
                    self.lookup_documents_for_mode(ResolveBuildMode::StrictCompileRecovery);
                let ran = lookup.is_ok();
                (lookup, ran)
            },
        );
        let lookup = Arc::new(lookup.map_err(|diagnostics| {
            self.strict_resolution_failure(&diagnostics, self.session_source_map())
        })?);
        self.query_state.resolved.model_names = collect_model_names(&lookup.tree().definitions);
        self.query_state.resolved.builds.strict_lookup = Some(Arc::clone(&lookup));
        Ok(lookup)
    }

    /// Resolve one strict target without installing its planning tree in the
    /// session-wide resolved-build cache.
    pub(in crate::session) fn resolve_strict_target_from_fresh_plan(
        &mut self,
        model_name: &str,
    ) -> Result<StrictTargetResolution, StrictTargetResolutionFailure> {
        let lookup = self
            .lookup_documents_for_mode(ResolveBuildMode::StrictCompileRecovery)
            .map_err(|diagnostics| {
                self.strict_resolution_failure(&diagnostics, self.session_source_map())
            })?;
        self.resolve_strict_target_from_tree(model_name, lookup.tree())
    }

    /// The source files a strict compile of `model_name` reads: the files of
    /// every class it reaches, and of their enclosing packages. It is the set
    /// `resolve_strict_target_from_tree` resolves, so a session holding only
    /// these documents compiles the model as one holding them all.
    pub fn strict_target_source_files(&mut self, model_name: &str) -> Result<Vec<String>> {
        let lookup = self
            .lookup_documents_for_mode(ResolveBuildMode::StrictCompileRecovery)
            .map_err(|diagnostics| {
                anyhow::anyhow!(
                    "the source roots don't resolve ({} diagnostics), so {model_name}'s files are unknown",
                    diagnostics.iter().count()
                )
            })?;
        let planning_tree = lookup.tree();
        let closure = self.select_strict_model_closure(planning_tree, model_name);
        Ok(
            collect_target_source_files(planning_tree, &closure.reachable_classes)
                .into_iter()
                .collect(),
        )
    }

    pub(in crate::session) fn qualified_target_name<'a>(
        &mut self,
        name: &'a str,
    ) -> std::borrow::Cow<'a, str> {
        if !rumoca_core::has_top_level_dot(name)
            && let Some(key) = self.model_key_query(name)
        {
            return key.qualified_name().into();
        }
        name.into()
    }

    fn select_strict_model_closure(
        &mut self,
        tree: &ast::ClassTree,
        model_name: &str,
    ) -> ReachableModelClosure {
        let name = self.qualified_target_name(model_name);
        if self
            .query_state
            .resolved
            .dependency_fingerprints
            .strict_compile_recovery
            .as_ref()
            .is_some_and(|cache| cache.covers(&name))
        {
            return self.reachable_model_closure_query(
                tree,
                ResolveBuildMode::StrictCompileRecovery,
                &name,
            );
        }
        select_model_closure(tree, &name)
    }

    fn resolve_strict_target_from_tree(
        &mut self,
        model_name: &str,
        planning_tree: &ast::ClassTree,
    ) -> Result<StrictTargetResolution, StrictTargetResolutionFailure> {
        let closure = self.select_strict_model_closure(planning_tree, model_name);
        let StrictSourceSelection {
            files: target_source_files,
            definitions: retained_names,
        } = retained_source_closure(planning_tree, &closure);
        // The planning tree is reused across override changes. Its map lacks an
        // override set later and keeps the text of one whose value changed, so
        // the session's current sources are mapped again.
        let source_map = if self.has_structural_overrides() {
            self.session_source_map()
        } else {
            planning_tree.source_map.clone()
        };
        let failures =
            collect_parse_failures_for_files(&self.documents, &source_map, &target_source_files);
        if !failures.is_empty() {
            let diagnostics = collect_parse_error_diagnostics(&self.documents, &source_map)
                .into_iter()
                .filter(|diagnostic| {
                    resolve_diagnostic_in_target_files(
                        planning_tree,
                        &target_source_files,
                        diagnostic,
                    )
                })
                .collect();
            return Err(StrictTargetResolutionFailure {
                failures,
                diagnostics,
                source_map: Box::new(source_map),
            });
        }

        let selected_files = self
            .documents
            .keys()
            .filter(|uri| target_source_files.contains(*uri))
            .cloned()
            .collect();
        let (resolved, closure_diagnostics) = self
            .resolve_source_definition_closure(&selected_files, &retained_names, source_map.clone())
            .map_err(|diagnostics| self.strict_resolution_failure(&diagnostics, source_map))?;
        Ok(StrictTargetResolution {
            resolved,
            closure,
            diagnostics: closure_diagnostics.iter().cloned().collect(),
            query_mode: ResolveBuildMode::StrictCompileRecovery,
            source_selection: Some(StrictSourceSelection {
                files: selected_files,
                definitions: retained_names,
            }),
        })
    }

    fn build_resolved_with_diagnostics_inner(
        &mut self,
    ) -> Result<(Arc<ResolvedTree>, CommonDiagnostics), CommonDiagnostics> {
        self.ensure_parse_state_for_mode(ResolveBuildMode::Standard)?;

        if let Some(artifact) = &self.query_state.resolved.builds.standard {
            record_standard_resolved_cache_hit();
            return Ok((
                artifact.resolved.clone(),
                diagnostics_from_vec(artifact.diagnostics.clone()),
            ));
        }

        let (built, _) = run_phase(
            RecomputePhase::ResolveStandard,
            || RecomputeUnit::Program,
            PhaseInstruments::SESSION_INPUT,
            || match self.resolve_documents_for_mode(ResolveBuildMode::Standard) {
                Ok((ResolutionPlanningTree::Complete(resolved), diagnostics, model_names)) => {
                    (Ok((resolved, diagnostics, model_names)), true)
                }
                Ok((ResolutionPlanningTree::Incomplete(_), diagnostics, _)) => {
                    (Err(diagnostics), false)
                }
                Err(diagnostics) => (Err(diagnostics), false),
            },
        );
        let (resolved, diagnostics, model_names) = built?;
        self.query_state.resolved.model_names = model_names;
        self.query_state
            .resolved
            .builds
            .set_standard(resolved.clone(), diagnostics.iter().cloned().collect());

        Ok((resolved, diagnostics))
    }

    /// Get the resolved tree, returning an error if resolution hasn't been performed.
    pub(crate) fn ensure_resolved(&self) -> Result<&Arc<ResolvedTree>> {
        self.query_state.resolved.builds.standard().ok_or_else(|| {
            anyhow::anyhow!("Session has no resolved tree — call build_resolved() first")
        })
    }

    /// Get all model names in the session.
    pub fn model_names(&mut self) -> Result<&[String]> {
        self.build_resolved()?;
        Ok(&self.query_state.resolved.model_names)
    }

    /// Count all class types in the session (model, connector, function, etc.).
    pub fn class_type_counts(&mut self) -> Result<std::collections::HashMap<String, usize>> {
        self.build_resolved()?;
        let resolved = self.ensure_resolved()?;
        Ok(collect_class_type_counts(&resolved.inner().definitions))
    }

    /// Get all qualified class names from the resolved class tree.
    ///
    /// This includes only declared classes (packages, models, connectors,
    /// records, functions, etc.) from all documents in the session.
    /// Triggers resolution if not already done.
    pub fn all_class_names(&mut self) -> Result<Vec<String>> {
        self.build_resolved()?;
        let resolved = self.ensure_resolved()?;
        Ok(collect_qualified_class_names(&resolved.inner().definitions))
    }

    /// The qualified names of every class that declares an `experiment`
    /// annotation: the models meant to be run as they stand. Read from the
    /// resolution planning tree, like completion, so a resolution error
    /// elsewhere in a loaded library does not hide the list.
    pub fn experiment_class_names(&mut self) -> Result<Vec<String>> {
        let (plan, _) = self
            .build_resolution_plan_for_strict_compile()
            .map_err(|diags| diagnostics_to_anyhow(&diags))?;
        Ok(collect_qualified_class_names_where(
            &plan.tree().definitions,
            &crate::experiment::declares_experiment,
        ))
    }

    /// Get all qualified class names from the resolution planning tree.
    ///
    /// Only declared classes are returned; components, loop indices, and other
    /// non-class definitions are excluded. Unrelated resolution errors do not
    /// block completion, and this query does not expose a completed phase proof.
    pub fn all_class_names_for_completion(&mut self) -> Result<Vec<String>> {
        let (plan, _) = self
            .build_resolution_plan_for_strict_compile()
            .map_err(|diags| diagnostics_to_anyhow(&diags))?;
        Ok(collect_qualified_class_names(&plan.tree().definitions))
    }

    /// Get all qualified class names from indexed source-sets.
    ///
    /// This cache is used for editor namespace completion such as `Modelica.`
    /// and `import NewFolder.Test`. Workspace source-sets participate here so
    /// project packages complete the same way as source-root packages.
    fn collect_namespace_refresh_inputs(
        &self,
    ) -> (
        Vec<SourceSetId>,
        IndexMap<SourceSetId, SourceSetClassGraphSignature>,
        SummarySignature,
        Vec<String>,
    ) {
        let source_set_ids: Vec<SourceSetId> =
            self.source_sets.values().map(|record| record.id).collect();
        let source_set_signatures = source_set_ids
            .iter()
            .filter_map(|source_set_id| {
                self.source_set_class_graph_signature(*source_set_id)
                    .map(|signature| (*source_set_id, signature))
            })
            .collect();

        let mut orphan_signature = SummarySignature::new();
        let mut orphan_uris = Vec::new();
        for (uri, doc) in &self.documents {
            if !doc.content.is_empty() || doc.parsed().is_none() || self.uri_is_in_source_set(uri) {
                continue;
            }
            if let Some(file_id) = self.file_ids.get(uri).copied() {
                orphan_signature.insert(file_id, doc.summary_fingerprint());
                orphan_uris.push(uri.to_string());
            }
        }

        (
            source_set_ids,
            source_set_signatures,
            orphan_signature,
            orphan_uris,
        )
    }

    fn refresh_source_set_namespace_entries(
        &mut self,
        cache_state: &mut SourceRootNamespaceCache,
        source_set_signatures: &IndexMap<SourceSetId, SourceSetClassGraphSignature>,
    ) {
        for (source_set_id, signature) in source_set_signatures {
            let is_hit = cache_state
                .source_set_caches
                .get(source_set_id)
                .is_some_and(|entry| entry.signature == *signature);
            if is_hit {
                continue;
            }
            let Some(def_map) = self
                .source_set_package_def_map_query(*source_set_id)
                .cloned()
            else {
                cache_state.source_set_caches.shift_remove(source_set_id);
                continue;
            };
            let mut cache = NamespaceCompletionCache::default();
            cache.extend_from_package_def_map(&def_map);
            cache_state.source_set_caches.insert(
                *source_set_id,
                SourceSetNamespaceQueryCache {
                    signature: signature.clone(),
                    cache: cache.finalize(),
                },
            );
        }
    }

    fn refresh_orphan_namespace_entry(
        &mut self,
        cache_state: &mut SourceRootNamespaceCache,
        orphan_signature: &SummarySignature,
        orphan_uris: &[String],
    ) -> bool {
        if orphan_uris.is_empty() {
            cache_state.orphan_cache = None;
            return true;
        }

        let is_hit = cache_state
            .orphan_cache
            .as_ref()
            .is_some_and(|entry| entry.signature == *orphan_signature);
        if is_hit {
            return true;
        }

        let Some(orphan_def_map) = self
            .orphan_package_def_map_query(orphan_signature, orphan_uris)
            .cloned()
        else {
            cache_state.orphan_cache = None;
            return false;
        };

        let mut cache = NamespaceCompletionCache::default();
        cache.extend_from_package_def_map(&orphan_def_map);
        cache_state.orphan_cache = Some(OrphanNamespaceQueryCache {
            signature: orphan_signature.clone(),
            cache: cache.finalize(),
        });
        true
    }

    pub(crate) fn refresh_source_root_namespace_cache(&mut self) -> bool {
        let collect_started = maybe_start_timer();
        let (source_set_ids, source_set_signatures, orphan_signature, orphan_uris) =
            self.collect_namespace_refresh_inputs();
        if let Some(elapsed) = maybe_elapsed_duration(collect_started) {
            record_namespace_refresh_collect(elapsed);
        }

        if self
            .query_state
            .ast
            .source_root_namespace_cache
            .as_ref()
            .is_some_and(|cache| {
                cache.merged_cache.is_some()
                    && cache.merged_source_set_signatures == source_set_signatures
                    && cache.orphan_signature == orphan_signature
            })
        {
            record_namespace_completion_cache_hit();
            return false;
        }

        let mut cache_state = self
            .query_state
            .ast
            .source_root_namespace_cache
            .take()
            .unwrap_or_default();
        cache_state
            .source_set_caches
            .retain(|source_set_id, _| source_set_signatures.contains_key(source_set_id));

        let build_started = maybe_start_timer();
        self.refresh_source_set_namespace_entries(&mut cache_state, &source_set_signatures);
        if !self.refresh_orphan_namespace_entry(&mut cache_state, &orphan_signature, &orphan_uris) {
            self.query_state.ast.source_root_namespace_cache = Some(cache_state);
            record_namespace_completion_cache_miss();
            return true;
        }
        if let Some(elapsed) = maybe_elapsed_duration(build_started) {
            record_namespace_refresh_build(elapsed);
        }

        let finalize_started = maybe_start_timer();
        let mut merged_cache = NamespaceCompletionCache::default();
        for source_set_id in &source_set_ids {
            if let Some(entry) = cache_state.source_set_caches.get(source_set_id) {
                merged_cache.extend_from_namespace_cache(&entry.cache);
            }
        }
        if let Some(orphan_cache) = &cache_state.orphan_cache {
            merged_cache.extend_from_namespace_cache(&orphan_cache.cache);
        }
        let merged_cache = merged_cache.finalize();
        if let Some(elapsed) = maybe_elapsed_duration(finalize_started) {
            record_namespace_refresh_finalize(elapsed);
        }

        cache_state.store_merged_cache(merged_cache, source_set_signatures, orphan_signature);
        record_namespace_completion_cache_miss();
        self.query_state.ast.source_root_namespace_cache = Some(cache_state);
        true
    }

    /// Get cached immediate namespace children for a completion prefix.
    ///
    /// Prefixes use the editor completion form (`""`, `Modelica.`, `Modelica.Blocks.`).
    pub fn namespace_children_for_completion(
        &mut self,
        prefix: &str,
    ) -> Result<Vec<(String, String, bool)>> {
        self.namespace_index_query(prefix)
    }

    /// Get cached namespace children without triggering a rebuild.
    pub fn namespace_children_cached(&self, prefix: &str) -> Vec<(String, String, bool)> {
        self.query_state
            .ast
            .source_root_namespace_cache
            .as_ref()
            .and_then(|cache| cache.merged_cache.as_ref())
            .map(|cache| cache.children(prefix))
            .unwrap_or_default()
    }

    /// Get the cached namespace closure fingerprint for a completion prefix.
    pub fn namespace_fingerprint_cached(&self, prefix: &str) -> Option<String> {
        self.query_state
            .ast
            .source_root_namespace_cache
            .as_ref()
            .and_then(|cache| cache.merged_cache.as_ref())
            .and_then(|cache| cache.fingerprint_hex(prefix))
    }

    /// Get cached namespace class names without triggering a rebuild.
    pub fn namespace_class_names_cached(&self) -> Vec<String> {
        self.query_state
            .ast
            .source_root_namespace_cache
            .as_ref()
            .and_then(|cache| cache.merged_cache.as_ref())
            .map(|cache| cache.class_names().to_vec())
            .unwrap_or_default()
    }

    /// Returns true when a resolved tree is already cached in the session.
    ///
    /// This is useful for latency-sensitive paths (like editor completion)
    /// to avoid rebuilding resolution unless it is actually needed.
    #[cfg(test)]
    pub(crate) fn has_resolved_cached(&self) -> bool {
        self.query_state.resolved.builds.has_completed_tree()
    }

    /// Returns true when semantic navigation artifacts already exist for a model.
    #[cfg(test)]
    pub(crate) fn has_semantic_navigation_cached(&self, model_name: &str) -> bool {
        self.query_state
            .resolved
            .semantic_navigation
            .contains_key(model_name)
    }

    /// Get the class tree.
    pub fn tree(&mut self) -> Result<&ast::ClassTree> {
        self.build_resolved()?;
        Ok(self.ensure_resolved()?.inner())
    }

    /// Get the resolved tree.
    pub fn resolved(&mut self) -> Result<ResolvedTree> {
        self.build_resolved()?;
        Ok(self.ensure_resolved()?.as_ref().clone())
    }

    /// Get any cached resolved tree without triggering a full rebuild.
    pub fn resolved_cached(&self) -> Option<ResolvedTree> {
        self.query_state
            .resolved
            .builds
            .standard()
            .map(|resolved| resolved.as_ref().clone())
    }

    /// Construct the strict-compile resolution plan for the loaded sources
    /// now, so later strict compiles in this session start from it instead of
    /// building it inside the first compile.
    ///
    /// The plan is session state invalidated by any source change, so it is
    /// shared exactly by the compiles that see the same sources.
    pub fn prepare_strict_compile_plan(&mut self) -> Result<()> {
        if self.strict_compile_plan_ready() {
            return Ok(());
        }
        self.strict_lookup()
            .map(drop)
            .map_err(|failure| diagnostics_to_anyhow(&diagnostics_from_vec(failure.diagnostics)))
    }

    /// Whether the strict-compile resolution plan for the current sources is
    /// already constructed.
    pub fn strict_compile_plan_ready(&self) -> bool {
        let builds = &self.query_state.resolved.builds;
        builds.strict_lookup.is_some() || builds.strict_compile_recovery.is_some()
    }

    /// Get a strict-recovery planning tree for an active editor target.
    ///
    /// This supports syntax-aware hover/goto planning when unrelated parse or
    /// resolve issues exist, without exposing a completed Resolve phase proof.
    pub fn resolved_for_semantic_navigation(
        &mut self,
        model_name: &str,
    ) -> Result<Arc<ast::ClassTree>> {
        let (plan, _) = self
            .build_resolution_plan_for_strict_compile()
            .map_err(|diags| diagnostics_to_anyhow(&diags))?;
        let fingerprint = self.model_dependency_fingerprint(
            plan.tree(),
            ResolveBuildMode::StrictCompileRecovery,
            model_name,
        );
        if let Some(cached) = self.cached_semantic_navigation(model_name, fingerprint) {
            record_semantic_navigation_cache_hit();
            return Ok(cached);
        }

        record_semantic_navigation_cache_miss();
        record_semantic_navigation_build();
        let tree = Arc::new(plan.tree().clone());
        self.insert_semantic_navigation(model_name.to_string(), fingerprint, tree.clone());
        Ok(tree)
    }

    /// Compile a specific model.
    ///
    /// Uses the phase order: Resolve -> Instantiate -> Typecheck -> Flatten -> ToDae
    pub fn compile_model(&mut self, model_name: &str) -> Result<CompilationResult> {
        match self.compile_model_phases(model_name)? {
            PhaseResult::Success(result) => Ok(*result),
            PhaseResult::NeedsInner { missing_inners, .. } => Err(anyhow::anyhow!(
                "Instantiate error: missing inner declarations: {}",
                missing_inners.join(", ")
            )),
            PhaseResult::Failed {
                phase,
                error,
                error_code,
                ..
            } => {
                if let Some(code) = error_code {
                    Err(anyhow::anyhow!("{} error [{}]: {}", phase, code, error))
                } else {
                    Err(anyhow::anyhow!("{} error: {}", phase, error))
                }
            }
        }
    }

    /// Compile the requested model through Flat using the same strict reachable
    /// closure mode as worker DAE compilation.
    pub fn compile_model_flat_strict_reachable_uncached_with_recovery(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<rumoca_ir_flat::Model, String> {
        self.compile_model_flat_strict_reachable_uncached_with_recovery_detailed(model_name)
            .map_err(|failure| failure.summary)
    }

    /// Same as [`Self::compile_model_flat_strict_reachable_uncached_with_recovery`]
    /// but the failure keeps the structure it was raised with: a refused or
    /// unresolved target carries its diagnostics (code, labels) and the source
    /// map they point into, so a renderer shows them as raised.
    pub fn compile_model_flat_strict_reachable_uncached_with_recovery_detailed(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<rumoca_ir_flat::Model, Box<StrictCompileFailure>> {
        let name = self.qualified_target_name(model_name);
        self.strict_flat_query(&name, |session, tree, mode| {
            session.flat_model_query_impl(tree, mode, &name, false)
        })
    }

    /// Inspect the typed occurrences that feed a strict Flat compile. The view
    /// and Flat share a resolution and a single instantiation. Consume the
    /// inspection only on success, since flattening can still reject the model.
    pub fn compile_flat_inspected(
        &mut self,
        model_name: &str,
        inspect: impl FnOnce(ComponentClasses<'_>),
    ) -> std::result::Result<flat::Model, Box<StrictCompileFailure>> {
        let name = self.qualified_target_name(model_name);
        self.strict_flat_query(&name, |session, tree, mode| {
            let typed = session.typed_model_query_impl(tree, mode, &name, false);
            if let TypedModelOutcome::Success(overlay) = &typed {
                inspect(ComponentClasses::new(tree, overlay));
            }
            let (outcome, warnings) = session.flatten_typed_model(tree, mode, &name, typed, false);
            session
                .connector_quantity_warnings_by_model
                .insert(name.to_string(), warnings);
            outcome
        })
    }

    fn strict_flat_query(
        &mut self,
        model_name: &str,
        query: impl FnOnce(&mut Self, &ast::ClassTree, ResolveBuildMode) -> FlatModelOutcome,
    ) -> std::result::Result<flat::Model, Box<StrictCompileFailure>> {
        self.clear_policy_warnings(model_name);
        let target = self
            .resolve_strict_compilation_target(model_name)
            .map_err(|failure| Box::new(strict_pre_phase_failure(model_name, failure)))?;
        self.retain_strict_target_proof(model_name, &target);
        let tree = target.resolved.inner();
        let outcome = query(self, tree, target.query_mode);
        let failed = match flat_artifact_or_failure(outcome) {
            Ok(artifact) => return Ok(artifact.flat),
            Err(failure) => dae_phase_result_from_dae(tree, model_name, failure),
        };
        let failures = dae_phase_result_to_failures(tree, model_name, &failed);
        Err(strict_failure(tree, model_name, &failed, failures))
    }

    /// Compile a model with phase-level tracking.
    ///
    /// Uses the new phase order: Resolve -> Instantiate -> Typecheck -> Flatten -> ToDae
    pub fn compile_model_phases(&mut self, model_name: &str) -> Result<PhaseResult> {
        self.clear_policy_warnings(model_name);
        self.build_resolved()?;
        let resolved = self.ensure_resolved()?.clone();
        let fingerprint = self.model_dependency_fingerprint(
            resolved.inner(),
            ResolveBuildMode::Standard,
            model_name,
        );
        if let Some(cached) = self.cached_compile_result(model_name, fingerprint) {
            let result = self.compile_result_from_cache_hit(
                resolved.inner(),
                ResolveBuildMode::Standard,
                model_name,
                cached,
            );
            return Ok(result);
        }

        let result = self.compile_phase_result_query(
            resolved.inner(),
            ResolveBuildMode::Standard,
            model_name,
        );
        self.insert_compile_result(model_name.to_string(), fingerprint, &result);
        Ok(result)
    }

    /// Compile multiple models in parallel.
    pub fn compile_models_parallel(
        &mut self,
        model_names: &[&str],
    ) -> Result<Vec<(String, PhaseResult)>> {
        self.build_resolved()?;
        let resolved = self.ensure_resolved()?.clone();
        let names: Vec<String> = model_names.iter().map(|name| (*name).to_string()).collect();
        Ok(self.compile_models_with_cache(resolved.inner(), ResolveBuildMode::Standard, &names))
    }

    /// Compile all models in parallel.
    pub fn compile_all_parallel(&mut self) -> Result<Vec<(String, PhaseResult)>> {
        self.build_resolved()?;
        let resolved = self.ensure_resolved()?.clone();
        let names = self.query_state.resolved.model_names.clone();
        Ok(self.compile_models_with_cache(resolved.inner(), ResolveBuildMode::Standard, &names))
    }

    /// Compile the requested model using strict-reachable semantics with
    /// internal recovery to surface additional diagnostics.
    ///
    /// This compiles the requested model strictly and collects diagnostics from
    /// the target's reachable transitive dependency closure.
    pub fn compile_model_strict_reachable_with_recovery(
        &mut self,
        model_name: &str,
    ) -> StrictCompileReport {
        match self.compile_model_strict_reachable_attempt(model_name, true) {
            Ok((report, _)) => report,
            Err(report) => *report,
        }
    }

    /// Compile one strict reachable target and return its Resolve proof.
    pub fn compile_model_strict(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<StrictCompilation, Box<StrictCompileReport>> {
        let (report, resolved) = self.compile_model_strict_reachable_attempt(model_name, true)?;
        report.into_compilation(resolved)
    }

    /// Compile a single target without building incremental phase caches.
    /// Keep the accepted source proof and warnings for later diagnostics.
    pub fn compile_model_strict_once(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<StrictCompilation, Box<StrictCompileReport>> {
        let name = self.qualified_target_name(model_name);
        let target = self.strict_target_with_report(&name)?;
        self.compile_strict_target_once(&name, target)
    }

    /// Check strict-recovery compilation for the requested model and return coarse timing
    /// stats to help diagnose strict-check latency hotspots.
    pub fn check_model_strict_requested_only_with_timing(
        &mut self,
        model_name: &str,
    ) -> Result<StrictCheckTiming, String> {
        let name = self.qualified_target_name(model_name);
        let total_started = maybe_start_timer();

        let build_resolved_started = maybe_start_timer();
        let target = self
            .resolve_strict_target(&name)
            .and_then(|target| {
                admit_root(
                    &target.closure.compile_target,
                    &name,
                    &target.resolved.inner().source_map,
                )
                .map_err(|failure| with_parse_causes(failure, &self.documents, &name))?;
                Ok(target)
            })
            .map_err(|failure| {
                let requested = requested_missing_result_message(&name, &failure.failures);
                format_strict_failure_summary(&name, requested, &failure.failures, 8)
            })?;
        let target_resolution_ms = maybe_elapsed_duration(build_resolved_started)
            .map(|d| d.as_millis() as u64)
            .unwrap_or(0);

        let tree = target.resolved.inner();
        let mut failures = Vec::new();

        let dae_query_started = maybe_start_timer();
        let requested_result = self.dae_phase_result_query(tree, target.query_mode, &name);
        let dae_phase_query_ms = maybe_elapsed_duration(dae_query_started)
            .map(|d| d.as_millis() as u64)
            .unwrap_or(0);
        let requested = dae_phase_result_requested_message(&name, &requested_result);
        failures.extend(dae_phase_result_to_failures(tree, &name, &requested_result));
        if !failures.is_empty() {
            return Err(format_strict_failure_summary(
                &name, requested, &failures, 8,
            ));
        }

        let total_ms = maybe_elapsed_duration(total_started)
            .map(|d| d.as_millis() as u64)
            .unwrap_or(0);
        Ok(StrictCheckTiming {
            target_resolution_ms,
            dae_phase_query_ms,
            total_ms,
        })
    }

    /// Compile the requested model using strict-reachable semantics with
    /// internal recovery while bypassing the session compile cache.
    ///
    /// This is intended for focused editor-style compiles where source-root AST
    /// and resolved state should be reused, but per-model phase results should not
    /// accumulate across unrelated requests.
    pub fn compile_model_strict_reachable_uncached_with_recovery(
        &mut self,
        model_name: &str,
    ) -> StrictCompileReport {
        match self.compile_model_strict_reachable_attempt(model_name, false) {
            Ok((report, _)) => report,
            Err(report) => *report,
        }
    }

    /// Compile the requested model through DAE using strict-reachable
    /// semantics with internal recovery while bypassing the session compile
    /// cache.
    ///
    /// This keeps the same strict failure behavior as
    /// `compile_model_strict_reachable_uncached_with_recovery`, but returns
    /// only the DAE artifact and experiment metadata that simulation needs.
    pub fn compile_model_dae_strict_reachable_uncached_with_recovery(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<Box<DaeCompilationResult>, String> {
        self.compile_model_dae_strict_reachable_uncached_with_recovery_detailed(model_name)
            .map_err(|failure| failure.summary)
    }

    /// Same as [`Self::compile_model_dae_strict_reachable_uncached_with_recovery`]
    /// but the failure carries structured facts (failing phase, SPEC_0008 error
    /// code, balance breakdown) instead of only the rendered summary string.
    ///
    /// Failure-classifying consumers (the MSL worker, triage tooling) must use
    /// this: re-deriving the phase by sniffing the summary text mislabels every
    /// parse/resolve failure, because those summaries carry no phase marker.
    pub fn compile_model_dae_strict_reachable_uncached_with_recovery_detailed(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<Box<DaeCompilationResult>, Box<StrictCompileFailure>> {
        let name = self.qualified_target_name(model_name);
        self.clear_policy_warnings(&name);
        let target = self
            .resolve_strict_compilation_target(&name)
            .map_err(|failure| Box::new(strict_pre_phase_failure(&name, failure)))?;
        self.compile_strict_target_dae(&name, target)
    }

    /// Read the selection recorded by the normal strict resolver.
    pub fn strict_compile_source_selection(
        &mut self,
        model_name: &str,
    ) -> Option<StrictSourceSelection> {
        let name = self.qualified_target_name(model_name);
        self.cached_save_resolution_proof(&name)?.source_selection
    }

    /// Compile a selection restored by the native source cache using the same
    /// definitive resolution, admission and DAE stages as the full-root path.
    /// The caller repeats the normal load when replay cannot compile the model.
    pub fn compile_dae_from_source_selection(
        &mut self,
        model_name: &str,
        selection: StrictSourceSelection,
    ) -> Option<Box<DaeCompilationResult>> {
        let name = self.qualified_target_name(model_name);
        let target = self.admit_source_selection(&name, selection)?;
        self.compile_strict_target_dae(&name, target).ok()
    }

    /// Compile a restored source selection while retaining the admitted
    /// Resolve and Flat artifacts required by export consumers.
    pub fn compile_from_source_selection(
        &mut self,
        model_name: &str,
        selection: StrictSourceSelection,
    ) -> Option<StrictCompilation> {
        let name = self.qualified_target_name(model_name);
        let target = self.admit_source_selection(&name, selection)?;
        self.compile_strict_target_once(&name, target).ok()
    }

    fn admit_source_selection(
        &mut self,
        model_name: &str,
        selection: StrictSourceSelection,
    ) -> Option<StrictTargetResolution> {
        if !selection.definitions.contains(model_name)
            || !selection
                .files
                .iter()
                .all(|uri| self.documents.contains_key(uri))
        {
            return None;
        }
        self.clear_policy_warnings(model_name);
        let (resolved, diagnostics) = self
            .resolve_source_definition_closure(
                &selection.files,
                &selection.definitions,
                self.session_source_map(),
            )
            .ok()?;
        let closure = self.select_strict_model_closure(resolved.inner(), model_name);
        admit_root(
            &closure.compile_target,
            model_name,
            &resolved.inner().source_map,
        )
        .ok()?;
        Some(StrictTargetResolution {
            resolved,
            closure,
            diagnostics: diagnostics.iter().cloned().collect(),
            query_mode: ResolveBuildMode::StrictCompileRecovery,
            source_selection: Some(selection),
        })
    }

    fn compile_strict_target_dae(
        &mut self,
        model_name: &str,
        target: StrictTargetResolution,
    ) -> std::result::Result<Box<DaeCompilationResult>, Box<StrictCompileFailure>> {
        self.retain_strict_target_proof(model_name, &target);
        let tree = target.resolved.inner();
        let mut failures = Vec::new();

        let (requested_result, warnings, policy_warnings) =
            compile_model_dae_internal_with_warnings(
                tree,
                model_name,
                self.instantiation_options.clone(),
                self.dae_options,
                self.compile_policies,
            );
        self.record_policy_warnings(model_name, policy_warnings);
        failures.extend(dae_phase_result_to_failures(
            tree,
            model_name,
            &requested_result,
        ));
        if !failures.is_empty() {
            return Err(strict_failure(
                tree,
                model_name,
                &requested_result,
                failures,
            ));
        }

        match requested_result {
            DaePhaseResult::Success(result) => {
                if let Some(warnings) = warnings {
                    self.retain_strict_compile_warnings(model_name, &target, warnings);
                }
                Ok(result)
            }
            DaePhaseResult::NeedsInner { .. } | DaePhaseResult::Failed { .. } => {
                Err(Box::new(StrictCompileFailure::from_dae_phase_result(
                    "strict DAE compile returned non-success requested result without collected diagnostics"
                        .to_string(),
                    &requested_result,
                    Vec::new(),
                    Box::new(tree.source_map.clone()),
                )))
            }
        }
    }

    fn compile_model_strict_reachable_attempt(
        &mut self,
        model_name: &str,
        use_compile_cache: bool,
    ) -> std::result::Result<(StrictCompileReport, ResolvedTree), Box<StrictCompileReport>> {
        let name = self.qualified_target_name(model_name);
        let target = self.strict_target_with_report(&name)?;
        Ok(self.compile_admitted_strict_target(&name, target, use_compile_cache))
    }

    fn strict_target_with_report(
        &mut self,
        model_name: &str,
    ) -> std::result::Result<StrictTargetResolution, Box<StrictCompileReport>> {
        self.clear_policy_warnings(model_name);
        self.resolve_strict_compilation_target(model_name)
            .map_err(|failure| {
                Box::new(StrictCompileReport {
                    requested_model: model_name.to_string(),
                    requested_result: None,
                    summary: CompilationSummary::default(),
                    failures: failure.failures,
                    source_map: Some(*failure.source_map),
                })
            })
    }

    fn compile_strict_target_once(
        &mut self,
        model_name: &str,
        target: StrictTargetResolution,
    ) -> std::result::Result<StrictCompilation, Box<StrictCompileReport>> {
        use super::compile_support::compile_model_internal_with_warnings;

        self.retain_strict_target_proof(model_name, &target);
        let tree = target.resolved.inner();
        let (result, warnings, policy_warnings) = compile_model_internal_with_warnings(
            tree,
            model_name,
            self.instantiation_options.clone(),
            self.dae_options,
            self.compile_policies,
        );
        self.record_policy_warnings(model_name, policy_warnings);
        if let Some(warnings) = warnings {
            self.retain_strict_compile_warnings(model_name, &target, warnings);
        }
        finalize_strict_compile_report(
            tree,
            model_name,
            Vec::new(),
            vec![(model_name.to_owned(), result)],
        )
        .into_compilation(target.resolved.as_ref().clone())
    }

    fn compile_admitted_strict_target(
        &mut self,
        model_name: &str,
        target: StrictTargetResolution,
        use_compile_cache: bool,
    ) -> (StrictCompileReport, ResolvedTree) {
        self.retain_strict_target_proof(model_name, &target);
        let tree = target.resolved.inner();
        let failures = Vec::new();
        let report = if use_compile_cache {
            let results = self.compile_models_with_cache(
                tree,
                target.query_mode,
                target.closure.compile_targets(),
            );
            finalize_strict_compile_report(tree, model_name, failures, results)
        } else {
            let (report, policy_warnings) = finalize_strict_compile_report_from_uncached_targets(
                tree,
                model_name,
                failures,
                target.closure.compile_targets(),
                self.instantiation_options.clone(),
                self.dae_options,
                self.compile_policies,
            );
            for (name, warnings) in policy_warnings {
                self.record_policy_warnings(&name, warnings);
            }
            report
        };
        (report, target.resolved.as_ref().clone())
    }

    /// Compile a model with an explicit compilation mode.
    pub fn compile_model_with_mode(
        &mut self,
        model_name: &str,
        mode: CompilationMode,
    ) -> StrictCompileReport {
        match mode {
            CompilationMode::StrictReachable | CompilationMode::StrictReachableWithRecovery => {
                self.compile_model_strict_reachable_with_recovery(model_name)
            }
            CompilationMode::StrictReachableUncachedWithRecovery => {
                self.compile_model_strict_reachable_uncached_with_recovery(model_name)
            }
        }
    }

    pub(in crate::session) fn session_source_map(&self) -> SourceMap {
        let mut source_map = SourceMap::new();
        for doc in self.documents.values() {
            source_map.add_shared(&doc.uri, source_map_content_for_doc(doc));
        }
        self.register_structural_override_sources(&mut source_map);
        source_map
    }

    pub(in crate::session) fn model_dependency_fingerprint(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
    ) -> Fingerprint {
        let name = self.qualified_target_name(model_name);
        self.query_state
            .resolved
            .dependency_fingerprints
            .get_or_insert_with(mode, || DependencyFingerprintCache::from_tree(tree))
            .for_target(tree, &name)
            .model_fingerprint(&name)
    }

    fn compile_models_with_cache(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_names: &[String],
    ) -> Vec<(String, PhaseResult)> {
        if model_names.len() == 1 {
            let name = model_names[0].clone();
            let fingerprint = self.model_dependency_fingerprint(tree, mode, &name);
            if let Some(cached) = self.cached_compile_result(&name, fingerprint) {
                let result = self.compile_result_from_cache_hit(tree, mode, &name, cached);
                return vec![(name, result)];
            }

            let result = self.compile_phase_result_query(tree, mode, &name);
            self.insert_compile_result(name.clone(), fingerprint, &result);
            return vec![(name, result)];
        }

        let models_with_fingerprints: Vec<(String, Fingerprint)> = model_names
            .iter()
            .map(|name| {
                (
                    name.clone(),
                    self.model_dependency_fingerprint(tree, mode, name),
                )
            })
            .collect();

        let misses: Vec<(String, Fingerprint)> = models_with_fingerprints
            .iter()
            .filter_map(|(name, fingerprint)| {
                let hit = self
                    .query_state
                    .dae
                    .compile_results
                    .get(name)
                    .is_some_and(|entry| entry.fingerprint == *fingerprint);
                if hit {
                    None
                } else {
                    Some((name.clone(), *fingerprint))
                }
            })
            .collect();

        if !self.compile_policies.records_warnings() {
            let instantiation_options = self.instantiation_options.clone();
            let dae_options = self.dae_options;
            let compiled_misses: Vec<(String, Fingerprint, PhaseResult)> = misses
                .par_iter()
                .map(in_current_capture(
                    |(name, fingerprint): &(String, Fingerprint)| {
                        let result = compile_model_internal_with_options(
                            tree,
                            name,
                            instantiation_options.clone(),
                            dae_options,
                        );
                        (name.clone(), *fingerprint, result)
                    },
                ))
                .collect();

            for (name, fingerprint, result) in compiled_misses {
                self.insert_full_compile_result(name, fingerprint, result);
            }
        } else {
            // The phase queries record the policy warnings and keep the
            // artifacts that restore them on later cache hits.
            for (name, fingerprint) in misses {
                let result = self.compile_phase_result_query(tree, mode, &name);
                self.insert_compile_result(name, fingerprint, &result);
            }
        }

        let mut results = Vec::with_capacity(models_with_fingerprints.len());
        for (name, fingerprint) in models_with_fingerprints {
            if let Some(cached) = self.cached_compile_result(&name, fingerprint) {
                let result = self.compile_result_from_cache_hit(tree, mode, &name, cached);
                results.push((name, result));
                continue;
            }

            // Defensive fallback: compile directly if cache entry is absent.
            let result = self.compile_phase_result_query(tree, mode, &name);
            self.insert_compile_result(name.clone(), fingerprint, &result);
            results.push((name, result));
        }
        results
    }
}

/// The strict compile failure of a requested model's phase result: its
/// summary, phase, code and structured failures, for the Flat-only and the
/// DAE strict compile alike.
fn strict_failure(
    tree: &ast::ClassTree,
    model_name: &str,
    result: &DaePhaseResult,
    failures: Vec<ModelFailureDiagnostic>,
) -> Box<StrictCompileFailure> {
    let requested = dae_phase_result_requested_message(model_name, result);
    let summary =
        format_strict_failure_summary(model_name, requested, &failures, STRICT_MAX_RELATED);
    Box::new(StrictCompileFailure::from_dae_phase_result(
        summary,
        result,
        failures,
        Box::new(tree.source_map.clone()),
    ))
}
