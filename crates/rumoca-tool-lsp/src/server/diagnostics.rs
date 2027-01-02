use super::*;

impl ModelicaLanguageServer {
    /// Load the source roots `text` refers to, then each embedded package the
    /// session's documents name. The roots are planned again after each
    /// package, so a user's own package answers a name it introduces.
    pub(super) async fn ensure_source_roots_loaded_with_paths(
        &self,
        text: &str,
        current_document_path: &str,
        source_root_paths: &[String],
    ) -> bool {
        let already_loaded = self.session.read().await.loaded_source_root_path_keys();
        let referenced_source_root_paths =
            rumoca_compile::source_roots::referenced_unloaded_source_root_paths(
                text,
                source_root_paths,
                &already_loaded,
            );
        let mut load_plan = rumoca_compile::source_roots::plan_source_root_loads(
            &referenced_source_root_paths,
            &already_loaded,
        );
        let mut loaded_any = false;
        loop {
            loaded_any |= self
                .load_planned_source_roots(load_plan, current_document_path)
                .await;
            let embedded = self.session.write().await.load_next_embedded_package();
            let name = match embedded {
                Ok(Some(name)) => name,
                Ok(None) => return loaded_any,
                Err(err) => {
                    let message = format!("embedded package: {err:#}");
                    self.client.log_message(MessageType::WARNING, message).await;
                    return loaded_any;
                }
            };
            loaded_any = true;
            let message = format!("[rumoca] Loading embedded package: {name}");
            self.client.log_message(MessageType::INFO, message).await;
            load_plan = self.session.read().await.required_source_root_load_plan(
                text,
                source_root_paths,
                &HashSet::new(),
            );
        }
    }

    async fn load_planned_source_roots(
        &self,
        load_plan: rumoca_compile::source_roots::SourceRootLoadPlan,
        current_document_path: &str,
    ) -> bool {
        let mut source_root_state_epoch = self.session.read().await.source_root_state_epoch();
        let mut loaded_any = false;
        let mut progress_messages = Vec::new();
        let mut load_errors = Vec::new();
        for skipped in &load_plan.duplicate_root_skips {
            progress_messages.push(format!(
                "[rumoca] Skipping source root {} (duplicate root '{}' already loaded from {})",
                skipped.source_root_path, skipped.root_name, skipped.provider_path
            ));
        }
        for source_root_path in load_plan.load_paths {
            let path_key = canonical_path_key(&source_root_path);
            progress_messages.push(format!("[rumoca] Loading source root: {source_root_path}"));
            let source_set_id = source_root_source_set_key(&source_root_path);
            let loaded = match self
                .load_source_root_if_current(
                    &source_root_path,
                    &path_key,
                    &source_set_id,
                    Some(current_document_path),
                    source_root_state_epoch,
                    SourceRootIndexingReason::SaveDiagnostics,
                )
                .await
            {
                Ok(Some(loaded)) => loaded,
                Ok(None) => continue,
                Err(err) => {
                    load_errors.push(err);
                    continue;
                }
            };
            progress_messages.push(
                loaded
                    .status
                    .as_ref()
                    .map(render_source_root_status_message)
                    .unwrap_or_else(|| {
                        format!(
                            "[rumoca] Source root {} — {} files, {} inserted",
                            source_root_path, loaded.parsed_file_count, loaded.inserted_file_count
                        )
                    }),
            );
            loaded_any = true;
            source_root_state_epoch = self.session.read().await.source_root_state_epoch();
        }
        for message in progress_messages {
            self.client.log_message(MessageType::INFO, message).await;
        }
        for err in load_errors {
            self.client.log_message(MessageType::WARNING, err).await;
        }
        loaded_any
    }

    pub(super) async fn publish_diagnostics(
        &self,
        uri: Url,
        text: &str,
        trigger: DiagnosticsTrigger,
        stats_before: rumoca_compile::compile::SessionCacheStatsSnapshot,
    ) {
        match self.source_view_for_uri(&uri).await {
            Ok(Some(view)) => {
                let token = view.begin_analysis_request().await;
                view.publish_diagnostics_with_token(uri, text, trigger, stats_before, token)
                    .await;
                return;
            }
            Ok(None) => {}
            Err(error) => {
                self.client.log_message(MessageType::ERROR, error).await;
                return;
            }
        }
        let request_token = self.begin_analysis_request().await;
        self.publish_diagnostics_with_token(uri, text, trigger, stats_before, request_token)
            .await;
    }

    pub(super) async fn publish_diagnostics_with_token(
        &self,
        uri: Url,
        text: &str,
        trigger: DiagnosticsTrigger,
        stats_before: rumoca_compile::compile::SessionCacheStatsSnapshot,
        mut request_token: AnalysisRequestToken,
    ) {
        let request_started = Instant::now();
        let file_name = session_document_uri_key(&uri);
        let request_mutation_epoch = request_token.mutation_epoch;
        let diagnostics_timing_path = self.diagnostics_timing_path.read().await.clone();
        let publish_diagnostics_timing =
            |request_was_stale: bool,
             requested_source_root_load: bool,
             source_root_load_ms: u64,
             ran_compile: bool,
             diagnostics_compute_ms: u64| {
                let stats_after = session_cache_stats();
                let session_cache_delta = stats_after.delta_since(stats_before);
                write_diagnostics_timing_summary(
                    &DiagnosticsTimingSummary {
                        requested_edit_epoch: request_mutation_epoch,
                        request_was_stale,
                        uri: file_name.clone(),
                        trigger: diagnostics_trigger_label(trigger),
                        semantic_layer: diagnostics_semantic_layer_label(
                            request_was_stale,
                            ran_compile,
                            &session_cache_delta,
                        ),
                        requested_source_root_load,
                        source_root_load_ms,
                        ran_compile,
                        diagnostics_compute_ms,
                        total_ms: request_started.elapsed().as_millis() as u64,
                        session_cache_delta,
                    },
                    diagnostics_timing_path.as_deref(),
                );
            };
        let should_compile = matches!(trigger, DiagnosticsTrigger::Open | DiagnosticsTrigger::Save);
        if should_compile {
            let source_root_load_started = Instant::now();
            let source_root_paths = self.source_root_paths.read().await.clone();
            self.ensure_source_roots_loaded_with_paths(text, &file_name, &source_root_paths)
                .await;
            let source_root_load_ms = source_root_load_started.elapsed().as_millis() as u64;
            request_token = self.refresh_analysis_request_revision(request_token).await;
            if self.analysis_request_is_stale(request_token).await {
                publish_diagnostics_timing(true, should_compile, source_root_load_ms, false, 0);
                return;
            }
            let diagnostics_started = Instant::now();
            let tool_options = self.tool_options_for_document_or_default(&file_name).await;
            let mut session = self.session.write().await;
            let mut diagnostics = handlers::compute_diagnostics_with_strict_compile(
                text,
                &file_name,
                &mut session,
                &tool_options.lint,
                rumoca_compile::compile::SemanticDiagnosticsMode::Save,
            );
            drop(session);
            let diagnostics_compute_ms = diagnostics_started.elapsed().as_millis() as u64;
            diagnostics.extend(self.stored_source_root_load_diagnostics(&file_name).await);
            self.client
                .publish_diagnostics(uri, diagnostics, None)
                .await;
            publish_diagnostics_timing(
                false,
                should_compile,
                source_root_load_ms,
                true,
                diagnostics_compute_ms,
            );
            return;
        }
        let diagnostics_started = Instant::now();
        let tool_options = self.tool_options_for_document_or_default(&file_name).await;
        let mut diagnostics = handlers::compute_diagnostics_with_options(
            text,
            &file_name,
            None,
            &tool_options.lint,
            rumoca_compile::compile::SemanticDiagnosticsMode::Standard,
        );
        let diagnostics_compute_ms = diagnostics_started.elapsed().as_millis() as u64;
        if self.analysis_request_is_stale(request_token).await {
            publish_diagnostics_timing(true, false, 0, false, diagnostics_compute_ms);
            return;
        }
        diagnostics.extend(self.stored_source_root_load_diagnostics(&file_name).await);
        self.client
            .publish_diagnostics(uri, diagnostics, None)
            .await;
        publish_diagnostics_timing(false, false, 0, false, diagnostics_compute_ms);
    }
}
