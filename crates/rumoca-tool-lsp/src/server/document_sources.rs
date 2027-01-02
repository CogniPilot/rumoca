//! Plan document dependencies and complete namespaces against the same session.
//! The lower-level loader owns reservations and rejects stale indexing results.

use std::collections::HashSet;

use rumoca_compile::source_roots::{
    SourceRootCacheStatus, SourceRootLoadPlan, canonical_path_key, plan_source_root_loads,
    referenced_unloaded_source_root_paths, render_source_root_status_message,
    source_root_source_set_key,
};
use tower_lsp::lsp_types::{MessageType, Position};

use super::ModelicaLanguageServer;
use super::support::{SourceRootIndexingReason, SourceRootLoadOutcome, maybe_log_completion_debug};
use crate::completion_metrics::extract_namespace_completion_prefix;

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
            referenced_unloaded_source_root_paths(text, source_root_paths, &already_loaded);
        let mut load_plan = plan_source_root_loads(&referenced_source_root_paths, &already_loaded);
        let mut loaded_any = false;
        loop {
            let epoch = self.session.read().await.source_root_state_epoch();
            loaded_any |= self
                .load_planned_source_roots(
                    load_plan,
                    current_document_path,
                    epoch,
                    SourceRootIndexingReason::SaveDiagnostics,
                )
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

    pub(super) async fn ensure_completion_source_roots(
        &self,
        source: &str,
        position: Position,
        current_document_path: &str,
    ) -> Option<String> {
        let Some(completion_prefix) = extract_namespace_completion_prefix(source, position) else {
            maybe_log_completion_debug(&self.client, "no namespace completion prefix detected")
                .await;
            return None;
        };
        maybe_log_completion_debug(
            &self.client,
            format!("completion prefix={completion_prefix} doc={current_document_path}"),
        )
        .await;
        let source_root_paths = self.source_root_paths.read().await.clone();
        maybe_log_completion_debug(
            &self.client,
            format!(
                "configured source root paths={}",
                source_root_paths.join(" | ")
            ),
        )
        .await;
        let (already_loaded, epoch) = {
            let session = self.session.read().await;
            (
                session.loaded_source_root_path_keys(),
                session.source_root_state_epoch(),
            )
        };
        let load_plan = plan_source_root_loads(&source_root_paths, &already_loaded);
        self.load_planned_source_roots(
            load_plan,
            current_document_path,
            epoch,
            SourceRootIndexingReason::CompletionImports,
        )
        .await;
        Some(completion_prefix)
    }

    async fn load_planned_source_roots(
        &self,
        plan: SourceRootLoadPlan,
        document: &str,
        mut epoch: u64,
        reason: SourceRootIndexingReason,
    ) -> bool {
        let completion = reason == SourceRootIndexingReason::CompletionImports;
        let mut loaded_any = false;
        let mut progress = Vec::new();
        let mut errors = Vec::new();
        for skipped in plan.duplicate_root_skips {
            progress.push(format!(
                "[rumoca] Skipping source root {} (duplicate root '{}' already loaded from {})",
                skipped.source_root_path, skipped.root_name, skipped.provider_path
            ));
        }
        for path in plan.load_paths {
            if completion {
                maybe_log_completion_debug(&self.client, format!("loading {path}")).await;
            } else {
                progress.push(format!("[rumoca] Loading source root: {path}"));
            }
            let result = self
                .load_source_root_if_current(
                    &path,
                    &canonical_path_key(&path),
                    &source_root_source_set_key(&path),
                    Some(document),
                    epoch,
                    reason,
                )
                .await;
            if completion {
                let message = completion_load_detail(&path, &result);
                maybe_log_completion_debug(&self.client, message).await;
            }
            match result {
                Ok(Some(loaded)) => {
                    loaded_any = true;
                    progress.push(progress_message(&path, &loaded, completion));
                    // Only a committed load can advance this plan's expected epoch.
                    epoch = self.session.read().await.source_root_state_epoch();
                }
                Ok(None) => {}
                Err(err) => errors.push(err),
            }
        }
        for message in progress {
            self.client.log_message(MessageType::INFO, message).await;
        }
        for error in errors {
            self.client.log_message(MessageType::WARNING, error).await;
        }
        loaded_any
    }
}

fn completion_load_detail(
    path: &str,
    result: &Result<Option<SourceRootLoadOutcome>, String>,
) -> String {
    match result {
        Ok(Some(loaded)) => format!(
            "loaded {path}: inserted={} indexed={} cache={:?}",
            loaded.inserted_file_count, loaded.parsed_file_count, loaded.cache_status
        ),
        Ok(None) => format!("load for {path} returned no-op"),
        Err(err) => format!("load for {path} failed: {err}"),
    }
}

fn progress_message(path: &str, loaded: &SourceRootLoadOutcome, completion: bool) -> String {
    if let Some(status) = &loaded.status {
        return render_source_root_status_message(status);
    }
    if !completion {
        return format!(
            "[rumoca] Source root {path} — {} files, {} inserted",
            loaded.parsed_file_count, loaded.inserted_file_count
        );
    }
    let status = match loaded.cache_status {
        SourceRootCacheStatus::Hit => "cache hit",
        SourceRootCacheStatus::Miss => "cache miss",
        SourceRootCacheStatus::Disabled => "cache disabled",
    };
    format!(
        "[rumoca] Source root {path} ({status}) — {} files, {} inserted [key={}, cache={}]",
        loaded.parsed_file_count, loaded.inserted_file_count, loaded.cache_key, loaded.cache_path
    )
}
