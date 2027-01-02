use super::*;

impl ModelicaLanguageServer {
    pub(super) async fn publish_diagnostics(
        &self,
        uri: Url,
        text: &str,
        trigger: DiagnosticsTrigger,
        stats_before: rumoca_compile::compile::SessionCacheStatsSnapshot,
        revision: Option<&Arc<i32>>,
    ) {
        let view = match self.source_view_for_uri(&uri).await {
            Ok(view) => view,
            Err(error) => {
                self.client.log_message(MessageType::ERROR, error).await;
                return;
            }
        };
        let server = view.as_ref().unwrap_or(self);
        let request_token = server.begin_analysis_request().await;
        server
            .publish_diagnostics_with_token(
                uri,
                text,
                trigger,
                stats_before,
                revision,
                request_token,
            )
            .await;
    }

    pub(super) async fn publish_diagnostics_with_token(
        &self,
        uri: Url,
        text: &str,
        trigger: DiagnosticsTrigger,
        stats_before: rumoca_compile::compile::SessionCacheStatsSnapshot,
        revision: Option<&Arc<i32>>,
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
        let source_root_load_ms = if should_compile {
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
            source_root_load_ms
        } else {
            0
        };
        let diagnostics_started = Instant::now();
        let tool_options = self.tool_options_for_document_or_default(&file_name).await;
        let mut diagnostics = if should_compile {
            let mut session = self.session.write().await;
            handlers::compute_diagnostics_with_strict_compile(
                text,
                &file_name,
                &mut session,
                &tool_options.lint,
                rumoca_compile::compile::SemanticDiagnosticsMode::Save,
            )
        } else {
            handlers::compute_diagnostics_with_options(
                text,
                &file_name,
                None,
                &tool_options.lint,
                rumoca_compile::compile::SemanticDiagnosticsMode::Standard,
            )
        };
        let diagnostics_compute_ms = diagnostics_started.elapsed().as_millis() as u64;
        diagnostics.extend(self.stored_source_root_load_diagnostics(&file_name).await);
        let stale = (!should_compile && self.analysis_request_is_stale(request_token).await)
            || !self.matches_document_revision(&file_name, revision).await;
        // The stdio benchmark reads the timing row as soon as diagnostics arrive.
        // Finish the optional append before the notification can reach the client.
        publish_diagnostics_timing(
            stale,
            should_compile,
            source_root_load_ms,
            should_compile,
            diagnostics_compute_ms,
        );
        if !stale {
            let version = revision
                .filter(|_| self.diagnostic_version_support.get() == Some(&true))
                .map(|revision| **revision);
            self.client
                .publish_diagnostics(uri, diagnostics, version)
                .await;
        }
    }

    async fn matches_document_revision(&self, key: &str, revision: Option<&Arc<i32>>) -> bool {
        let Some(revision) = revision else {
            return true;
        };
        self.document_versions
            .read()
            .await
            .get(key)
            .is_some_and(|doc| Arc::ptr_eq(&doc.revision, revision))
    }
}
