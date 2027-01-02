use super::*;

/// Roots and ordinary-overlay selection together identify a semantic
/// workspace. The explicit focus/model exception cannot share a mutable view
/// with a different profile that excludes that same source.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct SourceViewKey {
    roots: Vec<String>,
    exclusions: Vec<String>,
    explicit_paths: Vec<String>,
    workspace_base: Option<PathBuf>,
}

struct FocusSourceSelection {
    preset_only: bool,
    roots: Vec<String>,
    declared: Vec<String>,
    model_path: Option<String>,
    workspace_base: Option<PathBuf>,
}

/// One independent incremental semantic session for an ordered root identity.
pub(super) struct ScopedSourceView {
    server: ModelicaLanguageServer,
    overlays: std::collections::BTreeMap<String, Arc<str>>,
    last_access: Instant,
}

impl ModelicaLanguageServer {
    pub(super) async fn source_view_for_uri(
        &self,
        uri: &Url,
    ) -> std::result::Result<Option<Self>, String> {
        self.source_view_for_request(uri, None).await
    }

    pub(super) async fn source_view_for_request(
        &self,
        uri: &Url,
        lens_model: Option<&str>,
    ) -> std::result::Result<Option<Self>, String> {
        if self.is_source_view
            || (self.workspace_root.read().await.is_none() && !is_scenario_config_uri(uri))
        {
            return Ok(None);
        }
        let focus = session_document_uri_key(uri);
        let selection = self.source_roots_for_focus(uri, &focus, lens_model).await?;
        let roots = selection.roots;
        let base = self.source_root_paths.read().await.clone();
        let mut known_roots = base.clone();
        known_roots.extend(selection.declared);
        known_roots.extend(roots.iter().cloned());
        if let Some(config) = self.scenario_config.read().await.as_ref() {
            // Catalogue is an overlay exclusion, never a load union.
            known_roots.extend(config.workspace_declarations().iter().cloned());
            known_roots.extend(config.resolve_all_source_root_paths());
        }
        known_roots.sort();
        known_roots.dedup();
        let excluded_roots: Vec<_> = known_roots
            .into_iter()
            .filter(|root| !roots.contains(root))
            .collect();
        if !is_scenario_config_uri(uri)
            && excluded_roots.is_empty()
            && overlay_is_in_scope(
                &focus,
                &roots,
                &excluded_roots,
                selection.workspace_base.as_deref(),
            )
        {
            if roots == base && self.primary_lens_roots.get().is_none() {
                return Ok(None);
            }
            if selection.preset_only
                && base.is_empty()
                && let Some(owner) = self.primary_lens_view(&focus, &roots).await
            {
                return Ok(Some(owner));
            }
        }
        let mut explicit_paths: Vec<_> = std::iter::once(focus)
            .chain(selection.model_path)
            .filter(|path| {
                !overlay_is_in_scope(
                    path,
                    &roots,
                    &excluded_roots,
                    selection.workspace_base.as_deref(),
                )
            })
            .collect();
        explicit_paths.sort();
        explicit_paths.dedup();
        let key = SourceViewKey {
            roots,
            exclusions: excluded_roots,
            explicit_paths,
            workspace_base: selection.workspace_base,
        };
        Ok(Some(self.cached_source_view(key).await))
    }

    async fn cached_source_view(&self, key: SourceViewKey) -> Self {
        let mut views = self.scoped_source_views.lock().await;
        let overlays = self.scope_overlays(&key).await;
        const MAX_CACHED_SOURCE_VIEWS: usize = 8;
        if views.len() >= MAX_CACHED_SOURCE_VIEWS && !views.contains_key(&key) {
            let oldest = views
                .iter()
                .min_by(|(key_a, a), (key_b, b)| {
                    a.last_access
                        .cmp(&b.last_access)
                        .then_with(|| key_a.cmp(key_b))
                })
                .map(|(key, _)| key.clone());
            if let Some(oldest) = oldest {
                views.remove(&oldest);
            }
        }
        let view = match views.entry(key.clone()) {
            std::collections::btree_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::btree_map::Entry::Vacant(entry) => {
                let mut server = self.clone();
                server.is_source_view = true;
                server.session =
                    Arc::new(RwLock::new(Session::new(Self::default_session_config())));
                server.source_root_paths = Arc::new(RwLock::new(key.roots));
                server.scoped_source_views = Default::default();
                server.work_lanes = Default::default();
                server.simulation_compile_cache = Default::default();
                server.hover_preview_cache = Default::default();
                server.simulation_prewarm_state = Default::default();
                server.source_root_load_diagnostics = Default::default();
                server.source_root_load_diagnostic_uris = Default::default();
                server.source_root_read_prewarm_finished = Arc::new(tokio::sync::Notify::new());
                entry.insert(ScopedSourceView {
                    server,
                    overlays: Default::default(),
                    last_access: Instant::now(),
                })
            }
        };
        view.sync_overlays(overlays).await;
        view.last_access = Instant::now();
        view.server.clone()
    }

    // A standalone model can use the document owner's session only when no
    // workspace scope, excluded root or unrelated document would come along.
    // Keep that ordered identity immutable. Other profiles use the view cache.
    async fn primary_lens_view(&self, focus: &str, roots: &[String]) -> Option<Self> {
        let session = self.session.read().await;
        if session
            .document_uris()
            .into_iter()
            .any(|uri| uri != focus && !session.is_source_root_backed_document(uri))
            || self.primary_lens_roots.get_or_init(|| roots.to_vec()) != roots
        {
            return None;
        }
        let mut owner = self.clone();
        owner.source_root_paths = Arc::new(RwLock::new(roots.to_vec()));
        owner.is_source_view = true;
        Some(owner)
    }

    async fn lens_source_roots(
        &self,
        workspace: &Path,
        model: &str,
        focus: &Path,
    ) -> std::result::Result<Vec<String>, String> {
        // Initialization normally populates the catalogue. An editor may
        // request analysis before the first config refresh has completed.
        if self.scenario_config.read().await.is_none() {
            let mut catalogue = self.scenario_config.write().await;
            if catalogue.is_none() {
                *catalogue =
                    Some(ScenarioConfig::load_for_editor(workspace).map_err(|e| e.to_string())?);
            }
        }
        let catalogue = self.scenario_config.read().await;
        let Some(config) = catalogue.as_ref() else {
            return Ok(Vec::new());
        };
        config
            .simulation_roots_for_document(model, focus)
            .map_err(|e| e.to_string())
    }

    async fn source_roots_for_focus(
        &self,
        uri: &Url,
        focus: &str,
        lens_model: Option<&str>,
    ) -> std::result::Result<FocusSourceSelection, String> {
        let mut roots = Vec::new();
        let mut declared = Vec::new();
        let mut model_path = None;
        let mut preset_only = false;
        let path = Path::new(focus);
        let workspace_root = self.workspace_root.read().await.clone();
        if let Some(workspace_root) = &workspace_root {
            let config =
                WorkspaceConfig::load(workspace_root, path).map_err(|error| error.to_string())?;
            roots = config.effective_source_roots_for(path);
            declared = config.declared_source_root_paths();
            if let Some(model) = lens_model {
                let selected = self.lens_source_roots(workspace_root, model, path).await?;
                preset_only = !selected.is_empty() && roots.is_empty() && declared.is_empty();
                roots = merge_source_root_paths(&roots, &selected);
            }
        }
        if is_scenario_config_uri(uri) {
            let text = self.open_document_source_for_uri(uri).await?;
            let config = rumoca_compile::scenario::parse_scenario_config_file(&text)
                .map_err(|error| error.to_string())?;
            let scenario_roots =
                rumoca_compile::scenario::scenario_source_root_paths_for_file(path, &config);
            roots = merge_source_root_paths(&roots, &scenario_roots);
            model_path = config
                .model
                .file
                .as_deref()
                .map(|file| path.parent().unwrap_or(Path::new(".")).join(file))
                .map(|file| canonical_path_key(&file.to_string_lossy()));
        }
        let initial = self.initial_source_root_paths.read().await;
        roots = merge_source_root_paths(&roots, &initial);
        Ok(FocusSourceSelection {
            preset_only: preset_only && initial.is_empty(),
            roots,
            declared,
            model_path,
            workspace_base: workspace_root.or_else(|| path.parent().map(Path::to_path_buf)),
        })
    }

    async fn scope_overlays(
        &self,
        key: &SourceViewKey,
    ) -> std::collections::BTreeMap<String, Arc<str>> {
        let versions = self.document_versions.read().await;
        let session = self.session.read().await;
        session
            .document_uris()
            .into_iter()
            .filter_map(|uri| {
                let document = session.get_document(uri)?;
                if document.content.is_empty() && !versions.contains_key(uri) {
                    return None;
                }
                if !key.explicit_paths.iter().any(|path| path == uri)
                    && !overlay_is_in_scope(
                        uri,
                        &key.roots,
                        &key.exclusions,
                        key.workspace_base.as_deref(),
                    )
                {
                    return None;
                }
                Some((uri.to_string(), document.content.clone()))
            })
            .collect()
    }
}

fn overlay_is_in_scope(
    uri: &str,
    roots: &[String],
    excluded: &[String],
    workspace: Option<&Path>,
) -> bool {
    let path = Path::new(uri);
    let in_root = |root: &String| path.starts_with(Path::new(root));
    if roots.iter().any(in_root) {
        return true;
    }
    !excluded.iter().any(in_root) && workspace.is_some_and(|workspace| path.starts_with(workspace))
}

impl ScopedSourceView {
    async fn sync_overlays(&mut self, overlays: std::collections::BTreeMap<String, Arc<str>>) {
        let mut change = SessionChange::default();
        for (uri, text) in &overlays {
            if self.overlays.get(uri) != Some(text) {
                change.set_file_text(uri.clone(), text.to_string());
            }
        }
        for uri in self.overlays.keys() {
            if !overlays.contains_key(uri) {
                change.remove_file(uri.clone());
            }
        }
        if !change.is_empty() {
            self.server.session.write().await.apply_change(change);
            self.server.clear_simulation_compile_cache().await;
        }
        self.overlays = overlays;
    }
}

impl ModelicaLanguageServer {
    async fn parse_source_root_on_indexing_lane(
        &self,
        source_root_path: &str,
    ) -> anyhow::Result<rumoca_compile::source_roots::ParsedSourceRoot> {
        let _indexing_guard = self.work_lanes.indexing.lock().await;
        let source_root_path = source_root_path.to_string();
        tokio::task::spawn_blocking(move || {
            parse_source_root_with_cache(Path::new(&source_root_path))
        })
        .await
        .map_err(|error| anyhow::anyhow!("source-root indexing worker failed: {error}"))?
    }

    async fn notify_source_root_indexing(
        &self,
        reason: SourceRootIndexingReason,
        level: MessageType,
        message: String,
    ) {
        if reason == SourceRootIndexingReason::StartupDurablePrewarm {
            self.client.log_message(level, message).await;
        } else {
            self.client.show_message(level, message).await;
        }
    }

    async fn source_root_load_failure(
        &self,
        lib_path: &str,
        path_key: &str,
        expected_epoch: u64,
        reason: SourceRootIndexingReason,
        err: anyhow::Error,
    ) -> String {
        self.session
            .write()
            .await
            .cancel_source_root_load(path_key, expected_epoch);
        let error_message = source_root_load_error_message(lib_path, &err);
        self.notify_source_root_indexing(
            reason,
            MessageType::WARNING,
            render_source_root_indexing_failed_message(lib_path, reason.label(), &error_message),
        )
        .await;
        if let Some(layout) = err.downcast_ref::<PackageLayoutError>() {
            self.replace_source_root_load_diagnostics(
                lib_path,
                source_root_load_diagnostics_for_package_layout_error(layout),
            )
            .await;
        }
        error_message
    }

    pub(super) async fn reset_session_and_loaded_source_roots(&self) {
        self.clear_simulation_compile_cache().await;
        self.session.write().await.reset_to_open_documents();
        self.source_root_read_prewarm_finished.notify_waiters();
    }

    pub(super) async fn stored_source_root_load_diagnostics(
        &self,
        uri_path: &str,
    ) -> Vec<Diagnostic> {
        self.source_root_load_diagnostics
            .read()
            .await
            .get(&canonical_path_key(uri_path))
            .cloned()
            .unwrap_or_default()
    }

    pub(super) async fn replace_source_root_load_diagnostics(
        &self,
        source_root_path: &str,
        diagnostics_by_uri: HashMap<String, Vec<Diagnostic>>,
    ) {
        let path_key = canonical_path_key(source_root_path);
        let new_keys: HashSet<String> = diagnostics_by_uri.keys().cloned().collect();
        let old_keys = {
            let mut stored = self.source_root_load_diagnostics.write().await;
            let mut owners = self.source_root_load_diagnostic_uris.write().await;
            let old_keys = owners.remove(&path_key).unwrap_or_default();
            for uri in &old_keys {
                stored.remove(uri);
            }
            for (uri, diagnostics) in &diagnostics_by_uri {
                stored.insert(uri.clone(), diagnostics.clone());
            }
            if !new_keys.is_empty() {
                owners.insert(path_key, new_keys.clone());
            }
            old_keys
        };

        for (uri_path, diagnostics) in diagnostics_by_uri {
            if let Ok(uri) = Url::from_file_path(&uri_path) {
                self.client
                    .publish_diagnostics(uri, diagnostics, None)
                    .await;
            }
        }
        for cleared in old_keys.difference(&new_keys) {
            if let Ok(uri) = Url::from_file_path(cleared) {
                self.client.publish_diagnostics(uri, Vec::new(), None).await;
            }
        }
    }

    pub(super) async fn rebuild_dirty_source_roots_before_compile(
        &self,
        current_document_path: &str,
    ) -> std::result::Result<(), String> {
        let dirty_roots = self.dirty_source_roots_for_compile().await;
        if dirty_roots.is_empty() {
            return Ok(());
        }

        for (source_set_key, source_root_kind) in &dirty_roots {
            if self
                .refresh_dirty_source_root_from_live_subtree(source_set_key)
                .await
            {
                continue;
            }

            self.rebuild_dirty_source_root_from_disk(
                source_set_key,
                *source_root_kind,
                current_document_path,
            )
            .await?;
        }
        Ok(())
    }

    async fn dirty_source_roots_for_compile(&self) -> Vec<(String, SourceRootKind)> {
        let session = self.session.read().await;
        session
            .dirty_source_root_keys()
            .into_iter()
            .filter_map(|source_root_key| {
                session
                    .source_root_kind(&source_root_key)
                    .map(|kind| (source_root_key, kind))
            })
            .collect()
    }

    async fn refresh_dirty_source_root_from_live_subtree(&self, source_set_key: &str) -> bool {
        let (plan, status) = {
            let _indexing_guard = self.work_lanes.indexing.lock().await;
            let mut session = self.session.write().await;
            let plan = session.apply_source_root_refresh_plan(source_set_key);
            let status = session.source_root_status(source_set_key);
            (plan, status)
        };
        if plan.as_ref().is_none_or(|plan| plan.full_root_fallback) {
            return false;
        }

        self.source_root_read_prewarm_finished.notify_waiters();
        self.clear_simulation_compile_cache().await;
        let message = status
            .map(|status| render_source_root_status_message(&status))
            .unwrap_or_else(|| {
                format!(
                    "[rumoca] Refreshed dirty source root {} from live subtree edits",
                    source_set_key
                )
            });
        self.client.log_message(MessageType::INFO, message).await;
        true
    }

    async fn rebuild_dirty_source_root_from_disk(
        &self,
        source_set_key: &str,
        source_root_kind: SourceRootKind,
        current_document_path: &str,
    ) -> std::result::Result<(), String> {
        let Some((_, source_root_path)) = source_set_key.split_once("::") else {
            return Ok(());
        };
        let is_compatibility_external_root = matches!(
            source_root_kind,
            SourceRootKind::External | SourceRootKind::DurableExternal
        );
        if is_compatibility_external_root {
            self.client
                .show_message(
                    MessageType::INFO,
                    render_source_root_indexing_started_message(
                        source_root_path,
                        SourceRootIndexingReason::SimulationCompile.label(),
                    ),
                )
                .await;
        }

        let parsed = match self
            .parse_source_root_on_indexing_lane(source_root_path)
            .await
        {
            Ok(parsed) => parsed,
            Err(err) => {
                return Err(self
                    .simulation_compile_parse_error_message(
                        source_root_path,
                        &err,
                        is_compatibility_external_root,
                    )
                    .await);
            }
        };
        if is_compatibility_external_root {
            self.replace_source_root_load_diagnostics(source_root_path, HashMap::new())
                .await;
        }
        let (inserted_count, status) = {
            let mut session = self.session.write().await;
            let inserted_count = session.replace_in_memory_source_set(
                source_set_key,
                source_root_kind,
                parsed.documents,
                Some(current_document_path),
            );
            let status = session.source_root_status(source_set_key);
            (inserted_count, status)
        };
        self.source_root_read_prewarm_finished.notify_waiters();
        self.clear_simulation_compile_cache().await;
        if is_compatibility_external_root {
            self.client
                .show_message(
                    MessageType::INFO,
                    render_source_root_indexing_finished_message(
                        source_root_path,
                        SourceRootIndexingReason::SimulationCompile.label(),
                        parsed.file_count,
                        inserted_count,
                        parsed.cache_status,
                    ),
                )
                .await;
        }
        let message = status
            .map(|status| render_source_root_status_message(&status))
            .unwrap_or_else(|| {
                format!(
                    "[rumoca] Rebuilt dirty source root {} ({:?}) — {} files inserted",
                    source_root_path, parsed.cache_status, inserted_count
                )
            });
        self.client.log_message(MessageType::INFO, message).await;
        Ok(())
    }

    pub(super) async fn simulation_compile_parse_error_message(
        &self,
        source_root_path: &str,
        err: &anyhow::Error,
        is_compatibility_external_root: bool,
    ) -> String {
        let error_message = source_root_load_error_message(source_root_path, err);
        if !is_compatibility_external_root {
            return error_message;
        }
        self.client
            .show_message(
                MessageType::WARNING,
                render_source_root_indexing_failed_message(
                    source_root_path,
                    SourceRootIndexingReason::SimulationCompile.label(),
                    &error_message,
                ),
            )
            .await;
        if let Some(layout) = err.downcast_ref::<PackageLayoutError>() {
            self.replace_source_root_load_diagnostics(
                source_root_path,
                source_root_load_diagnostics_for_package_layout_error(layout),
            )
            .await;
        }
        error_message
    }

    pub(super) async fn load_source_root_if_current(
        &self,
        lib_path: &str,
        path_key: &str,
        source_set_id: &str,
        current_document_path: Option<&str>,
        expected_epoch: u64,
        reason: SourceRootIndexingReason,
    ) -> std::result::Result<Option<SourceRootLoadOutcome>, String> {
        if !self
            .session
            .write()
            .await
            .reserve_source_root_load(path_key, expected_epoch)
        {
            return Ok(None);
        }
        self.notify_source_root_indexing(
            reason,
            MessageType::INFO,
            render_source_root_indexing_started_message(lib_path, reason.label()),
        )
        .await;

        let parsed = match self.parse_source_root_on_indexing_lane(lib_path).await {
            Ok(parsed) => parsed,
            Err(err) => {
                return Err(self
                    .source_root_load_failure(lib_path, path_key, expected_epoch, reason, err)
                    .await);
            }
        };
        self.replace_source_root_load_diagnostics(lib_path, HashMap::new())
            .await;

        let cache_status = parsed.cache_status;
        let cache_key = parsed.cache_key.clone();
        let cache_timing = parsed.timing;
        let initial_source_root_paths = self.initial_source_root_paths.read().await.clone();
        let source_root_kind =
            classify_configured_source_root_kind(lib_path, &initial_source_root_paths);
        let cache_path = parsed
            .cache_file
            .as_deref()
            .map(|p| p.display().to_string())
            .unwrap_or_else(|| "<none>".to_string());
        let parsed_file_count = parsed.file_count;
        let apply_started = Instant::now();
        let Some((inserted_file_count, status)) = ({
            self.session
                .write()
                .await
                .apply_parsed_source_root_if_current(
                    source_set_id,
                    ParsedSourceRootLoad {
                        source_root_kind,
                        source_root_path: Path::new(lib_path),
                        cache_status,
                        path_key,
                        current_document_path,
                        documents: parsed.documents,
                        expected_epoch,
                    },
                )
        }) else {
            let finished_message = render_source_root_indexing_finished_message(
                lib_path,
                &reason.stale_label(),
                parsed_file_count,
                0,
                cache_status,
            );
            self.notify_source_root_indexing(reason, MessageType::INFO, finished_message)
                .await;
            return Ok(None);
        };
        self.source_root_read_prewarm_finished.notify_waiters();
        self.clear_simulation_compile_cache().await;

        if let Some(status) = status.as_ref() {
            self.notify_source_root_indexing(
                reason,
                MessageType::INFO,
                render_source_root_status_message(status),
            )
            .await;
        } else {
            let finished_message = render_source_root_indexing_finished_message(
                lib_path,
                reason.label(),
                parsed_file_count,
                inserted_file_count,
                cache_status,
            );
            self.notify_source_root_indexing(reason, MessageType::INFO, finished_message)
                .await;
        }

        Ok(Some(SourceRootLoadOutcome {
            cache_status,
            parsed_file_count,
            inserted_file_count,
            cache_key,
            cache_path,
            timing: DurableSourceRootLoadTiming {
                cache: cache_timing,
                apply_ms: apply_started.elapsed().as_millis() as u64,
            },
            status,
        }))
    }

    pub(super) async fn reload_scenario_config(&self) {
        let _ = self.reload_scenario_config_with_timing().await;
    }

    pub(super) async fn reload_scenario_config_with_timing(&self) -> ScenarioReloadTiming {
        let reload_started = Instant::now();
        let previous_paths = self.source_root_paths.read().await.clone();
        let initial_source_root_paths = self.initial_source_root_paths.read().await.clone();
        let mut timing = ScenarioReloadTiming::default();
        let next_paths = self
            .resolve_reload_source_root_paths(&initial_source_root_paths, &mut timing)
            .await;

        let should_reset = source_root_paths_changed(&previous_paths, &next_paths);
        timing.source_root_paths_changed = should_reset;
        *self.source_root_paths.write().await = next_paths;
        if should_reset || self.primary_lens_roots.get().is_some() {
            self.apply_source_root_reload(&previous_paths, &mut timing)
                .await;
        }
        timing.total_ms = reload_started.elapsed().as_millis() as u64;
        timing
    }

    async fn resolve_reload_source_root_paths(
        &self,
        initial_source_root_paths: &[String],
        timing: &mut ScenarioReloadTiming,
    ) -> Vec<String> {
        let Some(workspace_root) = self.workspace_root.read().await.clone() else {
            *self.scenario_config.write().await = None;
            let resolve_started = Instant::now();
            let next_paths = merge_source_root_paths(&[], initial_source_root_paths);
            timing.resolve_source_root_paths_ms = resolve_started.elapsed().as_millis() as u64;
            return next_paths;
        };

        self.discover_scenario_config_for_reload(&workspace_root, timing)
            .await;
        let resolve_started = Instant::now();
        let workspace_paths = self
            .workspace_source_roots_for_focus(&workspace_root, &workspace_root)
            .await;
        let next_paths = merge_source_root_paths(&workspace_paths, initial_source_root_paths);
        timing.resolve_source_root_paths_ms = resolve_started.elapsed().as_millis() as u64;
        next_paths
    }

    async fn discover_scenario_config_for_reload(
        &self,
        workspace_root: &Path,
        timing: &mut ScenarioReloadTiming,
    ) {
        let discover_started = Instant::now();
        *self.scenario_config.write().await = self.discover_scenario_config(workspace_root).await;
        timing.scenario_discover_ms = discover_started.elapsed().as_millis() as u64;
    }

    async fn discover_scenario_config(&self, workspace_root: &Path) -> Option<ScenarioConfig> {
        match ScenarioConfig::load_for_editor(workspace_root) {
            Ok(config) => {
                self.log_scenario_diagnostics(&config.diagnostics).await;
                Some(config)
            }
            Err(error) => {
                self.client
                    .log_message(
                        MessageType::WARNING,
                        format!("[rumoca] failed to load colocated model configs: {error}"),
                    )
                    .await;
                None
            }
        }
    }

    async fn workspace_source_roots_for_focus(
        &self,
        workspace_root: &Path,
        workspace_focus_path: &Path,
    ) -> Vec<String> {
        let config = match WorkspaceConfig::discover(workspace_root, workspace_focus_path) {
            Ok(config) => config,
            Err(error) => {
                self.client
                    .log_message(
                        MessageType::ERROR,
                        format!("[rumoca] failed to load workspace config: {error}"),
                    )
                    .await;
                return Vec::new();
            }
        };
        config.map_or_else(Vec::new, |cfg| {
            cfg.effective_source_roots_for(workspace_focus_path)
        })
    }

    async fn apply_source_root_reload(
        &self,
        previous_paths: &[String],
        timing: &mut ScenarioReloadTiming,
    ) {
        let reset_started = Instant::now();
        self.reset_session_and_loaded_source_roots().await;
        timing.reset_session_ms = reset_started.elapsed().as_millis() as u64;
        let initial_startup =
            previous_paths.is_empty() && self.session.read().await.document_uris().is_empty();

        self.prewarm_durable_source_roots_with_timing(timing).await;
        if !initial_startup {
            let workspace_symbol_started = Instant::now();
            self.session
                .read()
                .await
                .workspace_symbol_snapshot()
                .prewarm_workspace_symbol_queries();
            timing.workspace_symbol_prewarm_ms =
                workspace_symbol_started.elapsed().as_millis() as u64;
        }

        let namespace_started = Instant::now();
        self.spawn_background_source_root_read_prewarm().await;
        timing.source_root_read_prewarm_spawn_ms = namespace_started.elapsed().as_millis() as u64;
    }

    async fn prewarm_durable_source_roots_with_timing(&self, timing: &mut ScenarioReloadTiming) {
        let durable_started = Instant::now();
        let durable_timing = self.prewarm_durable_source_roots().await;
        timing.durable_prewarm_ms = durable_started.elapsed().as_millis() as u64;
        timing.durable_collect_files_ms = durable_timing.durable_collect_files_ms;
        timing.durable_hash_inputs_ms = durable_timing.durable_hash_inputs_ms;
        timing.durable_cache_lookup_ms = durable_timing.durable_cache_lookup_ms;
        timing.durable_cache_deserialize_ms = durable_timing.durable_cache_deserialize_ms;
        timing.durable_parse_files_ms = durable_timing.durable_parse_files_ms;
        timing.durable_validate_layout_ms = durable_timing.durable_validate_layout_ms;
        timing.durable_cache_write_ms = durable_timing.durable_cache_write_ms;
        timing.durable_apply_ms = durable_timing.durable_apply_ms;
    }

    pub(super) async fn prewarm_durable_source_roots(&self) -> ScenarioReloadTiming {
        let durable_source_root_paths = self.initial_source_root_paths.read().await.clone();
        let (already_loaded, mut source_root_state_epoch) = {
            let session = self.session.read().await;
            (
                session.loaded_source_root_path_keys(),
                session.source_root_state_epoch(),
            )
        };
        let load_plan = plan_source_root_loads(&durable_source_root_paths, &already_loaded);
        let mut timing = ScenarioReloadTiming::default();

        for source_root_path in load_plan.load_paths {
            let path_key = canonical_path_key(&source_root_path);
            let source_set_id = source_root_source_set_key(&source_root_path);
            let Ok(Some(outcome)) = self
                .load_source_root_if_current(
                    &source_root_path,
                    &path_key,
                    &source_set_id,
                    None,
                    source_root_state_epoch,
                    SourceRootIndexingReason::StartupDurablePrewarm,
                )
                .await
            else {
                continue;
            };
            outcome.timing.accumulate_into(&mut timing);
            source_root_state_epoch = self.session.read().await.source_root_state_epoch();
        }
        timing
    }

    pub(super) async fn spawn_background_source_root_read_prewarm(&self) {
        let session_revision = self.current_analysis_revision().await;
        let snapshot = self.session_snapshot().await;
        if !snapshot.needs_source_root_read_prewarm() {
            return;
        }
        if !self
            .session
            .write()
            .await
            .begin_source_root_read_prewarm(session_revision)
        {
            return;
        }
        let server = self.clone();
        tokio::spawn(async move {
            server
                .run_source_root_read_prewarm_snapshot(snapshot, session_revision)
                .await;
            server
                .finish_source_root_read_prewarm(session_revision)
                .await;
        });
    }
}
