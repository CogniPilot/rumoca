use super::*;

impl Session {
    /// Let user documents load the embedded numerics packages they name, or
    /// stop them loading packages not yet loaded ([`SessionConfig::user_numerics`]).
    /// Backs the bindings' `numerics` option.
    pub fn set_user_numerics(&mut self, user_numerics: bool) {
        self.embedded_numerics.user_numerics = user_numerics;
    }

    /// Whether user documents may load the embedded numerics packages.
    pub fn user_numerics(&self) -> bool {
        self.embedded_numerics.user_numerics
    }

    /// Plan the next dependency-loading wave from the user source and the
    /// canonical sources already in this session. Call again after loading
    /// the returned paths until the load list is empty. Loaded roots and
    /// duplicate providers are excluded by the shared source-root planner.
    pub fn required_source_root_load_plan(
        &self,
        source: &str,
        source_root_paths: &[String],
        completed_path_keys: &HashSet<String>,
    ) -> crate::source_root_discovery::SourceRootLoadPlan {
        let mut loaded = self.loaded_source_root_path_keys();
        loaded.extend(completed_path_keys.iter().cloned());
        if source_root_paths
            .iter()
            .all(|path| loaded.contains(&crate::source_root_discovery::canonical_path_key(path)))
        {
            return crate::source_root_discovery::SourceRootLoadPlan::default();
        }
        let sources: Vec<_> = self
            .documents
            .keys()
            .filter_map(|uri| self.document_source_text(uri))
            .collect();
        let referenced =
            crate::source_root_discovery::referenced_unloaded_source_root_paths_in_sources(
                std::iter::once(source).chain(sources.iter().map(|source| source.as_ref())),
                source_root_paths,
                &loaded,
            );
        crate::source_root_discovery::plan_source_root_loads(&referenced, &loaded)
    }

    /// Load one embedded numerics package that a document in this session
    /// names and no document defines, and return its name; `None` when there
    /// is none. One package per call, so a caller's own source roots answer
    /// the names the loaded package introduces before the embedded ones do.
    /// A package loaded earlier that a document now defines is unloaded.
    ///
    /// The packages are on a user's path only when asked for
    /// ([`SessionConfig::user_numerics`]); otherwise a named package is
    /// withheld, and an unresolved reference to it says how to add it.
    pub fn load_next_embedded_package(&mut self) -> Result<Option<&'static str>> {
        let defined = self.defines_external_rumoca();
        if !defined && !self.names_identifier("Rumoca") {
            return Ok(None);
        }
        for package in crate::embedded_packages::EMBEDDED_PACKAGES {
            let set_id = format!("embedded::{}", package.name);
            let loaded = self
                .source_set_uris(&set_id)
                .is_some_and(|uris| !uris.is_empty());
            let wanted = !loaded && !defined && self.names_identifier(package.name);
            if loaded && defined {
                self.replace_embedded_package(&set_id, Vec::new());
            } else if wanted && !self.embedded_numerics.user_numerics {
                self.embedded_numerics.withhold(package.name);
            } else if wanted {
                let documents = package.parse()?;
                self.replace_embedded_package(&set_id, documents);
                return Ok(Some(package.name));
            }
        }
        Ok(None)
    }

    fn replace_embedded_package(&mut self, set_id: &str, documents: Vec<ParsedSourceDocument>) {
        self.replace_in_memory_source_set(set_id, SourceRootKind::DurableExternal, documents, None);
    }

    /// An explicitly supplied Rumoca root owns its complete namespace (MLS §13.3).
    fn defines_external_rumoca(&self) -> bool {
        self.documents.iter().any(|(uri, document)| {
            if uri.starts_with("embedded:/") {
                return false;
            }
            let Some(definition) = document.parsed().or_else(|| document.recovered()) else {
                return false;
            };
            let enclosing = definition
                .within
                .as_ref()
                .and_then(|within| within.name.first());
            match enclosing {
                Some(_) => false,
                None => definition.classes.contains_key("Rumoca"),
            }
        })
    }

    fn names_identifier(&self, name: &str) -> bool {
        self.documents.iter().any(|(uri, document)| {
            document
                .embedded_package_names
                .get_or_init(|| {
                    let source = self.document_source_text(uri).unwrap_or_default();
                    crate::embedded_packages::names_in(&source)
                })
                .contains(&name)
        })
    }

    /// Replace a parsed source-set in one operation.
    ///
    /// Existing parsed docs in this source-set are removed first. Documents with
    /// non-empty content (workspace/open docs) are preserved.
    /// Returns the number of parsed documents inserted.
    /// A caller that keeps a definition passes it as an `Arc`, and the session
    /// shares it instead of holding a copy.
    pub fn replace_parsed_source_set<D>(
        &mut self,
        source_set_id: &str,
        kind: SourceRootKind,
        definitions: Vec<(String, D)>,
        exclude_uri: Option<&str>,
    ) -> usize
    where
        D: Into<Arc<ast::StoredDefinition>>,
    {
        let documents = definitions
            .into_iter()
            .map(|(uri, parsed)| {
                Document::new(
                    uri,
                    String::new(),
                    crate::parse::SyntaxFile::from_parsed(parsed),
                )
            })
            .collect();
        self.replace_source_set_documents(source_set_id, kind, documents, exclude_uri)
    }

    /// Replace an in-memory parsed source-set without separating source text
    /// from the parser-produced definition.
    pub fn replace_in_memory_source_set(
        &mut self,
        source_set_id: &str,
        kind: SourceRootKind,
        documents: Vec<ParsedSourceDocument>,
        exclude_uri: Option<&str>,
    ) -> usize {
        let documents = documents
            .into_iter()
            .map(Document::from_parsed_source)
            .collect();
        self.replace_source_set_documents(source_set_id, kind, documents, exclude_uri)
    }

    fn replace_source_set_documents(
        &mut self,
        source_set_id: &str,
        kind: SourceRootKind,
        documents: Vec<Document>,
        exclude_uri: Option<&str>,
    ) -> usize {
        let mut desired_docs: IndexMap<String, Document> = IndexMap::new();
        let mut detached_docs = IndexMap::new();
        for document in documents {
            let uri = document.uri.clone();
            if exclude_uri.is_some_and(|excluded| same_path(&uri, excluded))
                || self
                    .documents
                    .get(&uri)
                    .is_some_and(|existing| !existing.content.is_empty())
            {
                detached_docs.insert(uri, document);
            } else {
                desired_docs.insert(uri, document);
            }
        }
        let inserted_uris: IndexSet<String> = desired_docs.keys().cloned().collect();

        if let Some(previous_uris) = self.source_set_uris(source_set_id)
            && previous_uris == &inserted_uris
            && self.source_root_kind(source_set_id) == Some(kind)
            && self.detached_source_root_documents_match(source_set_id, &detached_docs)
        {
            let unchanged = desired_docs.iter().all(|(uri, desired)| {
                self.documents
                    .get(uri)
                    .is_some_and(|existing| source_root_document_matches(existing, desired))
            });
            if unchanged {
                self.clear_source_root_refresh(source_set_id);
                return inserted_uris.len();
            }
        }

        let revision = self.bump_revision();
        self.drop_detached_source_root_membership(source_set_id);
        for (uri, document) in detached_docs {
            let mut source_root_keys = IndexSet::new();
            source_root_keys.insert(source_set_id.to_string());
            self.cache_detached_source_root_document(&uri, document, source_root_keys);
        }
        let previous_uris = self
            .source_set_uris(source_set_id)
            .cloned()
            .unwrap_or_default();
        let removed_uris: Vec<String> = previous_uris.iter().cloned().collect();
        if !previous_uris.is_empty() {
            let removable: Vec<String> = previous_uris
                .iter()
                .filter(|uri| {
                    self.documents
                        .get(*uri)
                        .is_some_and(|doc| doc.content.is_empty())
                })
                .cloned()
                .collect();
            for uri in removable {
                self.delete_document_entry(&uri);
            }
        }

        let mut inserted_count = 0usize;
        for (uri, document) in desired_docs {
            // Source-set replacement updates file revisions and detached membership
            // in one bulk pass via update_source_set_record below.
            self.documents.insert(uri, Arc::new(document));
            inserted_count += 1;
        }
        for removed_uri in removed_uris {
            self.record_file_revision(&removed_uri, revision);
        }

        self.update_source_set_record(source_set_id, kind, inserted_uris, revision);
        self.invalidate_resolved_state(CacheInvalidationCause::SourceSetMutation);
        if let Some(source_set_id) = self.source_set_id(source_set_id) {
            self.invalidate_source_root_resolved_aggregate_for_source_set(source_set_id);
            self.invalidate_source_root_completion_state_for_source_set(
                source_set_id,
                CacheInvalidationCause::SourceSetMutation,
            );
        } else {
            self.invalidate_source_root_completion_state(CacheInvalidationCause::SourceSetMutation);
        }
        self.mark_source_root_graph_changed();
        inserted_count
    }

    fn detached_source_root_documents_match(
        &self,
        source_set_id: &str,
        desired: &IndexMap<String, Document>,
    ) -> bool {
        // Live overlays contribute their declarations through root membership,
        // even when the set of attached files is unchanged.
        let mut count = 0;
        for backing in self.detached_source_root_documents.values() {
            if !backing.source_root_keys.contains(source_set_id) {
                continue;
            }
            let Some(doc) = desired.get(&backing.document.uri) else {
                return false;
            };
            if !source_root_document_matches(&backing.document, doc) {
                return false;
            }
            count += 1;
        }
        count == desired.len()
    }

    /// Tolerantly load one source-root path into a parsed source-set.
    ///
    /// Parsing/load/cache failures are reported in `diagnostics` and do not
    /// panic or abort the session.
    pub fn load_source_root_tolerant(
        &mut self,
        source_set_id: &str,
        kind: SourceRootKind,
        source_root_path: &Path,
        exclude_uri: Option<&str>,
    ) -> SourceRootLoadReport {
        let cache_dir = resolve_source_root_cache_dir();
        self.load_source_root_tolerant_with_cache_dir(
            source_set_id,
            kind,
            source_root_path,
            exclude_uri,
            cache_dir.as_deref(),
        )
    }

    fn load_source_root_tolerant_with_cache_dir(
        &mut self,
        source_set_id: &str,
        kind: SourceRootKind,
        source_root_path: &Path,
        exclude_uri: Option<&str>,
        cache_dir: Option<&Path>,
    ) -> SourceRootLoadReport {
        let source_root_path_string = source_root_path.display().to_string();
        let parsed = match parse_source_root_with_cache_in(source_root_path, cache_dir) {
            Ok(parsed) => parsed,
            Err(err) => {
                return SourceRootLoadReport {
                    source_set_id: source_set_id.to_string(),
                    source_root_path: source_root_path_string,
                    parsed_file_count: 0,
                    inserted_file_count: 0,
                    cache_status: None,
                    cache_key: None,
                    cache_file: None,
                    diagnostics: vec![format!(
                        "Failed to load source root '{}': {err:#}",
                        source_root_path.display(),
                    )],
                };
            }
        };
        let inserted_file_count =
            self.replace_in_memory_source_set(source_set_id, kind, parsed.documents, exclude_uri);
        let _ = self.sync_source_root_semantic_summary_cache(
            source_set_id,
            source_root_path,
            cache_dir,
        );
        SourceRootLoadReport {
            source_set_id: source_set_id.to_string(),
            source_root_path: source_root_path_string,
            parsed_file_count: parsed.file_count,
            inserted_file_count,
            cache_status: Some(parsed.cache_status),
            cache_key: Some(parsed.cache_key),
            cache_file: parsed.cache_file,
            diagnostics: Vec::new(),
        }
    }

    #[cfg(test)]
    pub(crate) fn load_source_root_tolerant_with_cache_dir_for_tests(
        &mut self,
        source_set_id: &str,
        kind: SourceRootKind,
        source_root_path: &Path,
        exclude_uri: Option<&str>,
        cache_dir: Option<&Path>,
    ) -> SourceRootLoadReport {
        self.load_source_root_tolerant_with_cache_dir(
            source_set_id,
            kind,
            source_root_path,
            exclude_uri,
            cache_dir,
        )
    }
}

fn source_root_document_matches(existing: &Document, desired: &Document) -> bool {
    existing.parsed() == desired.parsed()
        && existing.source_root_content == desired.source_root_content
}

/// Whether user documents may load the embedded numerics packages, and which
/// packages they named while those were withheld.
#[derive(Debug, Clone, Default)]
pub(crate) struct EmbeddedNumericsAccess {
    user_numerics: bool,
    withheld: Vec<&'static str>,
}

impl EmbeddedNumericsAccess {
    pub(crate) fn new(user_numerics: bool) -> Self {
        Self {
            user_numerics,
            withheld: Vec::new(),
        }
    }

    fn withhold(&mut self, name: &'static str) {
        if !self.withheld.contains(&name) {
            self.withheld.push(name);
        }
    }

    /// The note for an unresolved reference to a withheld package, if
    /// `message` names one.
    pub(crate) fn note_for(&self, message: &str) -> Option<String> {
        if self.user_numerics {
            return None;
        }
        let named = self
            .withheld
            .iter()
            .any(|name| crate::source_root_discovery::source_contains_identifier(message, name));
        named.then(|| {
            "rumoca's embedded numerics packages (`Rumoca.*`) are not on a model's path unless \
             asked for: pass `--numerics` to rumoca, or add rumoca's `modelica/` directory as a \
             source root (on MODELICAPATH, or in a binding's source-root paths)"
                .to_string()
        })
    }
}

#[cfg(test)]
mod tests {
    use super::EmbeddedNumericsAccess;

    #[test]
    fn a_withheld_package_has_no_note_once_the_numerics_are_on() {
        let mut access = EmbeddedNumericsAccess::new(false);
        access.withhold("MathUtilities");
        let message = "unresolved function call: 'Rumoca.MathUtilities.clip'";
        assert!(access.note_for(message).is_some());
        access.user_numerics = true;
        assert_eq!(access.note_for(message), None);
    }
}
