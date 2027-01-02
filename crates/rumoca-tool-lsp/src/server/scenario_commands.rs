use super::*;
use std::path::{Path, PathBuf};

use anyhow::Context;
use rumoca_compile::codegen::targets::{
    RenderedTargetFile, TargetBundle, TargetManifest, TargetTemplateIr, TargetTemplateSource,
    builtin_target_descriptors_for_ir, ensure_target_has_rendered_files, render_dae_target_files,
    validate_solve_target_capabilities, validate_solve_target_capabilities_with_calls,
};
use rumoca_compile::codegen::{SolveTemplateRenderer, render_dae_template_with_name};
use rumoca_compile::compile_products::{OutputRecord, publish_rendered_files};
use rumoca_compile::scenario::{
    ScenarioConfigFile, parse_scenario_config_file, resolve_scenario_codegen_target,
    scenario_codegen_output_path, scenario_config_full_to_json_for_path,
    scenario_config_response_for_path,
};

fn builtin_template_descriptors() -> Vec<rumoca_compile::codegen::targets::BuiltinTargetDescriptor>
{
    let mut descriptors = builtin_target_descriptors_for_ir(TargetTemplateIr::Dae);
    descriptors.extend(builtin_target_descriptors_for_ir(TargetTemplateIr::Solve));
    descriptors.extend(builtin_target_descriptors_for_ir(
        TargetTemplateIr::AlgorithmCode,
    ));
    descriptors.extend(builtin_target_descriptors_for_ir(
        TargetTemplateIr::AlgorithmBlock,
    ));
    descriptors.extend(builtin_target_descriptors_for_ir(TargetTemplateIr::Fmi));
    descriptors
}

struct CodegenMaterialization {
    config: ScenarioConfigFile,
    output: PathBuf,
    record: OutputRecord,
}

impl CodegenMaterialization {
    fn admit(path: &Path, text: &str, model: &str, target: &str) -> anyhow::Result<Self> {
        let config = parse_scenario_config_file(text)?;
        anyhow::ensure!(
            config.rumoca.task == ScenarioTask::Codegen,
            "a materialized target requires a codegen scenario"
        );
        anyhow::ensure!(
            config.model.name.as_deref().map(str::trim) == Some(model)
                && config.codegen.target.as_deref().map(str::trim) == Some(target),
            "model or target changed; rerun the selected scenario"
        );
        let output = scenario_codegen_output_path(path, &config)?;
        let record = OutputRecord::target(path, target, Some(model), Some(&output))?;
        record.invalidate()?;
        Ok(Self {
            config,
            output,
            record,
        })
    }

    fn response(&self, target: &str, files: Vec<RenderedTargetFile>) -> anyhow::Result<Value> {
        let paths = publish_rendered_files(
            &self.record,
            &self.output,
            files.into_iter().map(|file| (file.path, file.content)),
        )?;
        Ok(json!({
            "ok": true,
            "target": target,
            "paths": paths,
            "outputRoot": self.output,
        }))
    }
}

fn codegen_response(
    target: &str,
    files: Vec<RenderedTargetFile>,
    materialization: Option<&CodegenMaterialization>,
) -> Value {
    match materialization {
        Some(owner) => match owner.response(target, files) {
            Ok(result) => result,
            Err(error) => ModelicaLanguageServer::simulation_error_value(error.to_string()),
        },
        None => json!({"ok": true, "target": target, "files": files}),
    }
}

impl ModelicaLanguageServer {
    pub(super) async fn simulation_request_settings_for_model_prewarm(
        &self,
        model: &str,
    ) -> SimulationRequestSettings {
        let mut fallback = EffectiveSimulationConfig::default();
        fallback.source_root_paths = self.source_root_paths.read().await.clone();
        let Some(workspace_root) = self.workspace_root.read().await.clone() else {
            return simulation_request_settings_from_effective(&fallback);
        };
        let mut settings = load_simulation_snapshot_for_model(&workspace_root, model, &fallback)
            .map(|snapshot| simulation_request_settings_from_effective(&snapshot.effective))
            .unwrap_or_else(|_| simulation_request_settings_from_effective(&fallback));
        // Prewarming is a compiler cache optimization, not a scenario launch.
        // It may never import roots from a different logical profile into the
        // current editing view.
        settings.source_root_paths = fallback.source_root_paths;
        settings
    }

    pub(super) async fn prewarm_simulation_model_for_uri(
        &self,
        uri: Url,
        model: &str,
        settings: SimulationRequestSettings,
    ) {
        let request_token = self.begin_analysis_request().await;
        let focus_key = session_document_uri_key(&uri);
        let source_root_epoch = self.session.read().await.source_root_state_epoch();
        let prewarm_key = SimulationPrewarmKey::new(model, &focus_key);
        {
            let pending = self.simulation_prewarm_state.read().await;
            if pending.get(&prewarm_key).is_some_and(|state| {
                state.matches(request_token.session_revision, source_root_epoch) && !state.is_done()
            }) {
                return;
            }
        }

        let state = Arc::new(SimulationPrewarmState::new(
            request_token.session_revision,
            source_root_epoch,
        ));
        self.simulation_prewarm_state
            .write()
            .await
            .insert(prewarm_key.clone(), state.clone());

        let server = self.clone();
        let model_name = model.to_string();
        tokio::spawn(async move {
            let _ = server
                .run_prepare_simulation_models_request(
                    uri,
                    vec![model_name.clone()],
                    settings,
                    Some(request_token),
                )
                .await;
            server.finish_simulation_prewarm(&prewarm_key, &state).await;
        });
    }

    pub(super) async fn log_scenario_diagnostics(&self, diagnostics: &[String]) {
        for diagnostic in diagnostics {
            self.client
                .log_message(
                    MessageType::WARNING,
                    format!("[rumoca] colocated model config: {diagnostic}"),
                )
                .await;
        }
    }

    pub(super) async fn execute_get_builtin_targets(&self) -> Option<Value> {
        serde_json::to_value(builtin_template_descriptors()).ok()
    }

    pub(super) async fn execute_get_scenario_config(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let uri = obj.get("uri").and_then(Value::as_str)?;
        let uri = Url::parse(uri).ok()?;
        if !is_scenario_config_uri(&uri) {
            return Some(Self::simulation_error_value(
                "scenario config must be a rumoca-scenario.toml or rumoca-scenario.<profile>.toml file",
            ));
        }
        let source = match obj.get("source").and_then(Value::as_str) {
            Some(source) => source.to_string(),
            None => match self.open_document_source_for_uri(&uri).await {
                Ok(source) => source,
                Err(error) => return Some(Self::simulation_error_value(error)),
            },
        };
        Some(scenario_config_response_for_path(
            &source,
            &uri.to_file_path().ok()?,
        ))
    }

    pub(super) async fn execute_get_scenario_config_full(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let uri = obj.get("uri").and_then(Value::as_str)?;
        let uri = Url::parse(uri).ok()?;
        if !is_scenario_config_uri(&uri) {
            return Some(Self::simulation_error_value(
                "scenario config must be a rumoca-scenario.toml or rumoca-scenario.<profile>.toml file",
            ));
        }
        let source = match obj.get("source").and_then(Value::as_str) {
            Some(source) => source.to_string(),
            None => match self.open_document_source_for_uri(&uri).await {
                Ok(source) => source,
                Err(error) => return Some(Self::simulation_error_value(error)),
            },
        };
        let mut response =
            scenario_config_full_to_json_for_path(&source, &uri.to_file_path().ok()?);
        if let Some(obj) = response.as_object_mut() {
            obj.insert("uri".to_string(), Value::String(uri.to_string()));
        }
        Some(response)
    }

    pub(super) async fn execute_render_scenario_config(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let config = params_value.get("config").unwrap_or(&params_value);
        match scenario_config_text_from_json(config) {
            Ok(content) => Some(json!({
                "ok": true,
                "content": content,
            })),
            Err(error) => Some(Self::simulation_error_value(error)),
        }
    }

    pub(super) async fn execute_set_scenario_config(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let uri = obj.get("uri").and_then(Value::as_str)?;
        let uri = Url::parse(uri).ok()?;
        if !is_scenario_config_uri(&uri) {
            return Some(Self::simulation_error_value(
                "scenario config must be a rumoca-scenario.toml or rumoca-scenario.<profile>.toml file",
            ));
        }
        let uri_path = session_document_uri_key(&uri);
        if self.document_versions.read().await.contains_key(&uri_path) {
            return Some(Self::simulation_error_value(
                "scenario config is open in the editor; render the config and apply an editor edit",
            ));
        }
        let config = obj.get("config")?;
        let content = match scenario_config_text_from_json(config) {
            Ok(content) => content,
            Err(error) => return Some(Self::simulation_error_value(error)),
        };
        let path = match uri.to_file_path() {
            Ok(path) => path,
            Err(()) => {
                return Some(Self::simulation_error_value(
                    "scenario URI must be a file URI",
                ));
            }
        };
        if let Err(error) = std::fs::write(&path, content) {
            return Some(Self::simulation_error_value(format!(
                "failed to write scenario config: {error}",
            )));
        }
        if let Some(workspace_root) = self.workspace_root.read().await.as_ref()
            && path.starts_with(workspace_root)
        {
            self.reload_scenario_config().await;
        }
        Some(json!({ "ok": true }))
    }

    pub(super) async fn execute_render_target(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let uri = obj.get("uri").and_then(Value::as_str)?;
        let uri = Url::parse(uri).ok()?;
        let model = obj.get("model").and_then(Value::as_str)?.trim().to_string();
        let target_name = obj
            .get("target")
            .and_then(Value::as_str)?
            .trim()
            .to_string();
        if model.is_empty() {
            return Some(Self::simulation_error_value("model is required"));
        }
        if target_name.is_empty() {
            return Some(Self::simulation_error_value("target is required"));
        }

        let materialization = if obj.get("materialize").and_then(Value::as_bool) == Some(true) {
            let path = match uri.to_file_path() {
                Ok(path) if is_scenario_config_uri(&uri) => path,
                _ => {
                    return Some(Self::simulation_error_value(
                        "materialization requires a selected scenario file",
                    ));
                }
            };
            let text = match self.open_document_source_for_uri(&uri).await {
                Ok(text) => text,
                Err(error) => return Some(Self::simulation_error_value(error)),
            };
            match CodegenMaterialization::admit(&path, &text, &model, &target_name) {
                Ok(owner) => Some(owner),
                Err(error) => return Some(Self::simulation_error_value(error.to_string())),
            }
        } else {
            None
        };
        let mut request_token = self.begin_analysis_request().await;
        let focus = match &materialization {
            Some(owner) => self.simulation_focus_for_config(&uri, &owner.config).await,
            None => self.simulation_focus_for_uri(&uri).await,
        };
        let (_focus_uri, uri_path, source) = match focus {
            Ok(focus) => focus,
            Err(error) => return Some(Self::simulation_error_value(error)),
        };
        let target_base_path = render_target_base_path(&uri, Path::new(&uri_path));

        if self
            .wait_for_simulation_prewarm_if_current(&model, &uri_path)
            .await
        {
            request_token = self.refresh_analysis_request_revision(request_token).await;
        }

        let source_root_paths = self.source_root_paths.read().await.clone();
        let loaded_source_roots = self
            .ensure_source_roots_loaded_with_paths(&source, &uri_path, &source_root_paths)
            .await;
        if loaded_source_roots {
            request_token = self.refresh_analysis_request_revision(request_token).await;
        }
        if let Some(response) = self.stale_simulation_response(request_token).await {
            return Some(response);
        }

        let _strict_lane = self.work_lanes.strict.lock().await;
        let compiled = match self.compile_model_for_simulation(&model, &uri_path).await {
            Ok(result) => result,
            Err(error) => {
                return Some(Self::simulation_error_value(format!(
                    "compilation failed: {error}",
                )));
            }
        };
        if let Some(response) = self.stale_simulation_response(request_token).await {
            return Some(response);
        }

        let target_path = resolve_scenario_codegen_target(&target_base_path, &target_name);
        if raw_jinja_target(&target_path) {
            return match render_raw_jinja_target(compiled.dae.as_ref(), &model, &target_path) {
                Ok(files) => Some(codegen_response(
                    &target_name,
                    files,
                    materialization.as_ref(),
                )),
                Err(error) => Some(Self::simulation_error_value(format!(
                    "target render failed: {error}",
                ))),
            };
        }

        let bundle = match load_codegen_target_bundle(&target_name, &target_path) {
            Ok(bundle) => bundle,
            Err(error) => return Some(Self::simulation_error_value(error.to_string())),
        };
        let manifest = match bundle.parse_manifest() {
            Ok(manifest) => manifest,
            Err(error) => return Some(Self::simulation_error_value(error.to_string())),
        };
        let rendered = match render_manifest_target(&bundle, &manifest, &compiled, &model) {
            Ok(rendered) => rendered,
            Err(error) => {
                return Some(Self::simulation_error_value(format!(
                    "target '{target_name}' uses {error}; editor target rendering supports DAE, Solve, FMI, or Algorithm Code IR",
                )));
            }
        };
        match rendered {
            Ok(files) => Some(codegen_response(
                &target_name,
                files,
                materialization.as_ref(),
            )),
            Err(error) => Some(Self::simulation_error_value(format!(
                "target render failed: {error}",
            ))),
        }
    }

    pub(super) async fn execute_get_simulation_config(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root_default = self.workspace_root.read().await.clone();
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)
            .or(workspace_root_default)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let fallback = parse_fallback_simulation(obj.get("fallback"))?;

        let snapshot = if let Some(uri) = obj.get("uri").and_then(Value::as_str) {
            let uri = Url::parse(uri).ok()?;
            let path = uri.to_file_path().ok()?;
            let source = match obj.get("source").and_then(Value::as_str) {
                Some(source) => source.to_string(),
                None => match self.open_document_source_for_uri(&uri).await {
                    Ok(source) => source,
                    Err(error) => return Some(Self::simulation_error_value(error)),
                },
            };
            // The UI fallback is not a second source-root authority. Resolve
            // workspace context for the selected path, append that scenario's
            // roots in the compile owner, and host-local roots last.
            let mut fallback = fallback;
            let workspace = match WorkspaceConfig::load(&workspace_root, &path) {
                Ok(config) => config,
                Err(error) => return Some(Self::simulation_error_value(error.to_string())),
            };
            fallback.source_root_paths = workspace.effective_source_roots_for(&path);
            match rumoca_compile::scenario::simulation_snapshot_for_scenario(
                &workspace_root,
                &path,
                &source,
                &model,
                &fallback,
            ) {
                Ok(mut snapshot) => {
                    snapshot.effective.source_root_paths = merge_source_root_paths(
                        &snapshot.effective.source_root_paths,
                        &self.initial_source_root_paths.read().await,
                    );
                    snapshot
                }
                Err(error) => return Some(Self::simulation_error_value(error.to_string())),
            }
        } else {
            match load_simulation_snapshot_for_model(&workspace_root, &model, &fallback) {
                Ok(snapshot) => snapshot,
                Err(error) => return Some(Self::simulation_error_value(error.to_string())),
            }
        };
        // A read-only model lookup may prewarm its already matching semantic
        // identity. A selected scenario runs through its own source view; no
        // speculative load may pollute the root session with another profile.
        if obj.get("uri").is_none()
            && snapshot.effective.source_root_paths == *self.source_root_paths.read().await
        {
            let waited = self
                .wait_for_simulation_model_prewarm_for_open_document_if_current(&model)
                .await;
            if !waited {
                self.prewarm_simulation_model_for_open_document(&model, &snapshot.effective)
                    .await;
            }
        }
        Some(json!({
            "preset": snapshot
                .preset
                .as_ref()
                .map(simulation_preset_to_json),
            "defaults": simulation_settings_to_json(&snapshot.defaults),
            "effective": simulation_settings_to_json(&snapshot.effective),
            "scenarioPath": snapshot.scenario_path,
            "diagnostics": snapshot.diagnostics,
            "parameterOverrides": snapshot.parameter_overrides,
        }))
    }

    async fn prewarm_simulation_model_for_open_document(
        &self,
        model: &str,
        settings: &EffectiveSimulationConfig,
    ) {
        let snapshot = self.session_snapshot().await;
        let Some(uri) = find_open_workspace_document_for_model(&snapshot, model) else {
            return;
        };
        self.prewarm_simulation_model_for_uri(
            uri,
            model,
            simulation_request_settings_from_effective(settings),
        )
        .await;
    }

    async fn wait_for_simulation_model_prewarm_for_open_document_if_current(
        &self,
        model: &str,
    ) -> bool {
        let snapshot = self.session_snapshot().await;
        let Some(uri) = find_open_workspace_document_for_model(&snapshot, model) else {
            return false;
        };
        let focus_key = session_document_uri_key(&uri);
        self.wait_for_simulation_prewarm_if_current(model, &focus_key)
            .await
    }

    pub(super) async fn execute_set_simulation_preset(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let preset = simulation_override_from_json(obj.get("preset")?)?;

        write_model_simulation_preset(&workspace_root, &model, preset).ok()?;
        if self.workspace_root.read().await.as_ref() == Some(&workspace_root) {
            self.reload_scenario_config().await;
        }
        Some(json!({ "ok": true }))
    }

    pub(super) async fn execute_reset_simulation_preset(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();

        clear_model_simulation_preset(&workspace_root, &model).ok()?;
        if self.workspace_root.read().await.as_ref() == Some(&workspace_root) {
            self.reload_scenario_config().await;
        }
        Some(json!({ "ok": true }))
    }

    pub(super) async fn execute_get_visualization_config(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root_default = self.workspace_root.read().await.clone();
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)
            .or(workspace_root_default)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let views = load_plot_views_for_model(&workspace_root, &model).ok()?;
        Some(visualization_views_to_json(views))
    }

    pub(super) async fn execute_set_visualization_config(
        &self,
        params: Option<Value>,
    ) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let views = parse_views_payload(obj.get("views")?)?;
        write_plot_views_for_model(&workspace_root, &model, views).ok()?;
        if self.workspace_root.read().await.as_ref() == Some(&workspace_root) {
            self.reload_scenario_config().await;
        }
        Some(json!({ "ok": true }))
    }

    pub(super) async fn execute_get_codegen_config(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root_default = self.workspace_root.read().await.clone();
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)
            .or(workspace_root_default)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let config = load_codegen_config_for_model(&workspace_root, &model).ok()?;
        Some(codegen_config_to_json(&config))
    }

    pub(super) async fn execute_set_codegen_config(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let config = codegen_config_from_json(obj.get("config")?)?;
        write_codegen_config_for_model(&workspace_root, &model, config).ok()?;
        if self.workspace_root.read().await.as_ref() == Some(&workspace_root) {
            self.reload_scenario_config().await;
        }
        Some(json!({ "ok": true }))
    }

    pub(super) async fn execute_get_source_roots(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root_default = self.workspace_root.read().await.clone();
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)
            .or(workspace_root_default)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let task = scenario_task_from_json(obj.get("task")).unwrap_or_default();
        let paths = load_source_roots_for_model_task(&workspace_root, &model, task).ok()?;
        Some(source_roots_to_json(&paths))
    }

    pub(super) async fn execute_set_source_roots(&self, params: Option<Value>) -> Option<Value> {
        let params_value = params?;
        let obj = params_value.as_object()?;
        let workspace_root = obj
            .get("workspaceRoot")
            .and_then(Value::as_str)
            .map(PathBuf::from)?;
        let model = obj.get("model").and_then(Value::as_str)?.to_string();
        let task = scenario_task_from_json(obj.get("task")).unwrap_or_default();
        let source_roots = source_roots_from_json(obj.get("config")?)?;
        write_source_roots_for_model_task(&workspace_root, &model, task, source_roots).ok()?;
        if self.workspace_root.read().await.as_ref() == Some(&workspace_root) {
            self.reload_scenario_config().await;
        }
        Some(json!({ "ok": true }))
    }
}

fn render_solve_target_files(
    source: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    dae: &rumoca_compile::compile::Dae,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    ensure_target_has_rendered_files(manifest)?;
    let capabilities = manifest
        .capabilities
        .as_ref()
        .context("Solve target manifest must declare a [capabilities] table")?;
    // As in the CLI, the pure-call owners lowered with the problem let the
    // scalar targets inline `PureCall` ops; the gate reads the same pair.
    let package = rumoca_sim::lower_solve_package(dae).context("Lower checked DAE to Solve IR")?;
    validate_solve_target_capabilities_with_calls(
        &package.problem,
        Some(&package.pure_calls),
        manifest,
        capabilities,
    )?;
    let artifacts = package
        .executable_artifacts()
        .context("Lower checked Solve artifacts")?;
    let renderer = SolveTemplateRenderer::new_owned_with_dae_and_calls(
        package.problem,
        artifacts,
        package.pure_calls,
        dae,
    )?;
    if capabilities.scalar_fallback == Some(true) {
        renderer.require_scalar_derivative_programs()?;
    }

    manifest
        .files
        .iter()
        .map(|file| {
            let path = renderer
                .render_with_name(&file.path, model_name)
                .with_context(|| format!("Render target output path '{}'", file.path))?;
            let template = source.template_source(&file.template)?;
            let content = renderer
                .render_with_name(template.as_ref(), model_name)
                .with_context(|| format!("Render target template '{}'", file.template))?;
            Ok(RenderedTargetFile {
                path: path.trim().to_string(),
                content,
            })
        })
        .collect()
}

/// Render a manifest target by its IR, or the IR the editor cannot render.
fn render_manifest_target(
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    compiled: &rumoca_compile::compile::DaeCompilationResult,
    model: &str,
) -> std::result::Result<anyhow::Result<Vec<RenderedTargetFile>>, String> {
    Ok(match manifest.ir {
        TargetTemplateIr::Dae => {
            render_dae_target_files(bundle, manifest, compiled.dae.as_ref(), model)
        }
        TargetTemplateIr::Solve => {
            render_solve_target_files(bundle, manifest, compiled.dae.as_ref(), model)
        }
        TargetTemplateIr::AlgorithmCode | TargetTemplateIr::AlgorithmBlock => {
            render_algorithm_code_source_files(bundle, manifest, compiled, model)
        }
        TargetTemplateIr::Fmi => render_fmi_target_files(bundle, manifest, compiled, model),
        TargetTemplateIr::Flat | TargetTemplateIr::Ast => {
            return Err(format!("{:?} IR", manifest.ir));
        }
    })
}

/// Package metadata an FMI template reads (`artifact.identities.<file id>`),
/// minted once per render like the CLI's artifact session.
#[derive(serde::Serialize)]
struct FmiArtifact {
    generated_at: String,
    generation_tool: String,
    identities: std::collections::BTreeMap<String, String>,
}

/// The unpacked source FMU of an FMI target, each file under the package
/// root (`<model>/modelDescription.xml`, `<model>/sources/...`).
///
/// The editor writes rendered files as text, so the zipped `.fmu` archive the
/// CLI also writes is left out; the unpacked source FMU is the complete,
/// standards-valid FMU content, and an importer such as FMPy builds it.
fn render_fmi_target_files(
    source: &impl TargetTemplateSource,
    manifest: &TargetManifest,
    compiled: &rumoca_compile::compile::DaeCompilationResult,
    model_name: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    ensure_target_has_rendered_files(manifest)?;
    let capabilities = manifest
        .capabilities
        .as_ref()
        .context("FMI target manifest must declare a [capabilities] table")?;
    let component = rumoca_sim::lower_fmi_component(compiled.dae.as_ref())
        .context("Construct checked FMI component")?;
    validate_solve_target_capabilities(component.problem(), manifest, capabilities)?;
    let c_profile = component
        .into_codegen_view()
        .try_c()
        .context("Project checked FMI component for a storage-backed target")?;
    let c_profile = if manifest
        .files
        .iter()
        .any(|file| file.path == rumoca_core::simulation_terminal::TERMINALS_FILE)
    {
        c_profile.with_terminal_declarations(&compiled.flat.terminal_declarations)?
    } else {
        c_profile
    };
    let renderer = SolveTemplateRenderer::new_owned_with_fmi(c_profile)?;
    let artifact = FmiArtifact {
        generated_at: time::OffsetDateTime::now_utc()
            .format(&time::format_description::well_known::Rfc3339)
            .context("Format artifact generation timestamp")?,
        generation_tool: format!("rumoca {}", env!("CARGO_PKG_VERSION")),
        identities: manifest
            .files
            .iter()
            .filter_map(|file| file.id.clone())
            .map(|id| (id, uuid::Uuid::new_v4().hyphenated().to_string()))
            .collect(),
    };
    let render =
        |template: &str| renderer.render_with_name_and_artifact(template, model_name, &artifact);
    let root = match manifest.package.as_ref() {
        Some(package) => render(&package.root)?.trim().to_string(),
        None => String::new(),
    };
    let mut files = Vec::with_capacity(manifest.files.len());
    for file in &manifest.files {
        let path = render(&file.path)
            .with_context(|| format!("Render target output path '{}'", file.path))?;
        let template = source.template_source(&file.template)?;
        let content = render(template.as_ref())
            .with_context(|| format!("Render target template '{}'", file.template))?;
        if !file.emits(&content) {
            continue;
        }
        let path = path.trim();
        files.push(RenderedTargetFile {
            path: if root.is_empty() {
                path.to_string()
            } else {
                format!("{root}/{path}")
            },
            content,
        });
    }
    Ok(files)
}

fn scenario_task_from_json(value: Option<&Value>) -> Option<ScenarioTask> {
    match value.and_then(Value::as_str) {
        Some("simulate") => Some(ScenarioTask::Simulate),
        Some("codegen") => Some(ScenarioTask::Codegen),
        _ => None,
    }
}

fn load_codegen_target_bundle(
    target_name: &str,
    target_path: &Path,
) -> anyhow::Result<TargetBundle> {
    if let Some(bundle) = TargetBundle::builtin(target_name) {
        return Ok(bundle);
    }
    TargetBundle::load(
        target_path
            .to_str()
            .ok_or_else(|| anyhow::anyhow!("codegen target path is not UTF-8"))?,
    )
}

/// Render a GALEC codegen target's inspectable sources for the scenario
/// "Generate Code" flow: the `.alg` plus, for the C tracks, the `.h`/`.c`.
/// Uses the shared identity-free renderer (the same one the WASM addon uses)
/// over the checked DAE.
#[derive(serde::Serialize)]
struct SourceArtifactFacts {
    generated_at: &'static str,
    generation_tool: &'static str,
    identities: std::collections::BTreeMap<String, String>,
    checksums: std::collections::BTreeMap<String, String>,
}

fn render_algorithm_code_source_files(
    bundle: &TargetBundle,
    manifest: &TargetManifest,
    compiled: &rumoca_compile::compile::DaeCompilationResult,
    model: &str,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    manifest.ensure_algorithm_source_preview()?;
    let model_id = model.replace('.', "_");
    let package = rumoca_phase_galec::lower_to_algorithm_code(
        &rumoca_phase_galec::GalecInput::new(compiled.dae.as_ref(), &model_id),
        &rumoca_phase_galec::GalecOptions::default(),
    )
    .map_err(|diagnostics| {
        anyhow::anyhow!(
            "GALEC projection failed: {}",
            diagnostics
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join("; ")
        )
    })?;
    let artifact = SourceArtifactFacts {
        generated_at: "1970-01-01T00:00:00Z",
        generation_tool: "rumoca editor source preview",
        identities: std::collections::BTreeMap::new(),
        checksums: std::collections::BTreeMap::new(),
    };
    // No source map anchors these previews (as before): traces keep their
    // hash-and-range form. An `algorithm-block` target prints its C from the
    // Solve refinement (#483), refined before any file renders.
    let sources = rumoca_core::SourceMap::new();
    let renderer = if manifest.ir == TargetTemplateIr::AlgorithmBlock {
        let block = crate::refine_algorithm_package(&package, manifest.algorithm_block_profile()?)
            .map_err(|error| anyhow::anyhow!("Solve refinement refused the target: {error}"))?;
        rumoca_phase_codegen::AlgorithmCodeTemplateRenderer::from_refinement(&block, &sources)?
    } else {
        rumoca_phase_codegen::AlgorithmCodeTemplateRenderer::new(&package, &sources)?
    };
    let mut rendered = Vec::new();
    for file in &manifest.files {
        let extension = Path::new(&file.path)
            .extension()
            .and_then(|value| value.to_str());
        if !matches!(extension, Some("alg" | "h" | "c")) {
            continue;
        }
        let path = renderer.render_with_name_and_artifact(&file.path, &model_id, &artifact)?;
        let source = bundle.template_source(&file.template)?;
        let content =
            renderer.render_with_name_and_artifact(source.as_ref(), &model_id, &artifact)?;
        rendered.push(RenderedTargetFile {
            path: path.trim().to_owned(),
            content,
        });
    }
    Ok(rendered)
}

fn render_target_base_path(request_uri: &Url, focus_path: &Path) -> PathBuf {
    if is_scenario_config_uri(request_uri)
        && let Ok(config_path) = request_uri.to_file_path()
    {
        return config_path;
    }
    focus_path.to_path_buf()
}

fn raw_jinja_target(target_path: &Path) -> bool {
    target_path
        .extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| extension == "jinja")
}

fn render_raw_jinja_target(
    dae: &rumoca_compile::compile::Dae,
    model: &str,
    target_path: &Path,
) -> anyhow::Result<Vec<RenderedTargetFile>> {
    let template = std::fs::read_to_string(target_path)
        .with_context(|| format!("Read template: {}", target_path.display()))?;
    let model_identifier = model.replace('.', "_");
    let content = render_dae_template_with_name(dae, &template, &model_identifier)
        .with_context(|| format!("Render raw template: {}", target_path.display()))?;
    Ok(vec![RenderedTargetFile {
        path: raw_jinja_output_path(target_path),
        content,
    }])
}

fn raw_jinja_output_path(target_path: &Path) -> String {
    target_path
        .file_stem()
        .and_then(|stem| stem.to_str())
        .filter(|stem| !stem.is_empty())
        .unwrap_or("rendered")
        .to_string()
}
