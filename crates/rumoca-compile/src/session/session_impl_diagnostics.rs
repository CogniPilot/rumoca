use super::*;

#[derive(Debug, Clone)]
struct InterfaceSemanticDiagnosticsResult {
    resolved: Arc<ResolvedTree>,
    fingerprint: Fingerprint,
    class_type: Option<rumoca_core::ClassType>,
    /// Warning-severity resolve diagnostics scoped to the model's source
    /// files (advisory contract rules survive a successful resolve).
    warnings: Vec<CommonDiagnostic>,
}

#[derive(Debug, Clone)]
struct BodySemanticDiagnosticsResult {
    diagnostics: ModelDiagnostics,
    blocks_model_stage: bool,
}

impl Session {
    pub(in crate::session) fn cached_save_resolution_proof(
        &mut self,
        model_name: &str,
    ) -> Option<StrictTargetResolution> {
        let key = SemanticDiagnosticsCacheKey::new(model_name, SemanticDiagnosticsMode::Save);
        let proof = self
            .query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .shift_remove(&key)?;
        let result = proof.clone();
        self.query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .insert(key, proof);
        Some(result)
    }

    /// Retain a strict compilation's target resolution as the model's save
    /// resolution proof, so the target-scoped diagnostics of that compilation
    /// read the resolution it compiled instead of resolving the source set
    /// again. A target taken from the Standard resolution is not a strict proof.
    pub(in crate::session) fn retain_strict_target_proof(
        &mut self,
        model_name: &str,
        target: &StrictTargetResolution,
    ) {
        if target.query_mode == ResolveBuildMode::StrictCompileRecovery {
            self.insert_save_resolution_proof(model_name, target.clone());
        }
    }

    /// Retain a successful strict compilation's warnings for the model's Save
    /// diagnostics, under the same condition as its resolution proof.
    pub(in crate::session) fn retain_strict_compile_warnings(
        &mut self,
        model_name: &str,
        target: &StrictTargetResolution,
        warnings: StrictCompileWarnings,
    ) {
        if target.query_mode != ResolveBuildMode::StrictCompileRecovery {
            return;
        }
        let key = SemanticDiagnosticsCacheKey::new(model_name, SemanticDiagnosticsMode::Save);
        let records = &mut self
            .query_state
            .flat
            .semantic_diagnostics
            .save_compile_warnings;
        records.shift_remove(&key);
        records.insert(key, warnings);
        Self::trim_lru_cache(records, MAX_SESSION_SEMANTIC_DIAGNOSTICS_CACHE_ENTRIES);
    }

    fn cached_save_compile_warnings(&mut self, model_name: &str) -> Option<StrictCompileWarnings> {
        let key = SemanticDiagnosticsCacheKey::new(model_name, SemanticDiagnosticsMode::Save);
        let records = &mut self
            .query_state
            .flat
            .semantic_diagnostics
            .save_compile_warnings;
        let record = records.shift_remove(&key)?;
        let result = record.clone();
        records.insert(key, record);
        Some(result)
    }

    fn insert_save_resolution_proof(&mut self, model_name: &str, proof: StrictTargetResolution) {
        let key = SemanticDiagnosticsCacheKey::new(model_name, SemanticDiagnosticsMode::Save);
        self.query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .shift_remove(&key);
        self.query_state
            .flat
            .semantic_diagnostics
            .save_resolution_proofs
            .insert(key, proof);
        Self::trim_lru_cache(
            &mut self
                .query_state
                .flat
                .semantic_diagnostics
                .save_resolution_proofs,
            MAX_SESSION_SEMANTIC_DIAGNOSTICS_CACHE_ENTRIES,
        );
    }

    fn cached_interface_semantic_diagnostics(
        &mut self,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
    ) -> Option<Option<rumoca_core::ClassType>> {
        let key = SemanticDiagnosticsCacheKey::new(model_name, mode);
        let artifact = self
            .query_state
            .flat
            .semantic_diagnostics
            .interface_artifacts
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let class_type = artifact.class_type.clone();
        self.query_state
            .flat
            .semantic_diagnostics
            .interface_artifacts
            .insert(key, artifact);
        is_hit.then_some(class_type)
    }

    fn insert_interface_semantic_diagnostics(
        &mut self,
        model_name: String,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
        class_type: Option<rumoca_core::ClassType>,
    ) {
        let key = SemanticDiagnosticsCacheKey::new(&model_name, mode);
        self.query_state
            .flat
            .semantic_diagnostics
            .interface_artifacts
            .shift_remove(&key);
        self.query_state
            .flat
            .semantic_diagnostics
            .interface_artifacts
            .insert(
                key,
                InterfaceSemanticDiagnosticsArtifact {
                    fingerprint,
                    class_type,
                },
            );
        Self::trim_lru_cache(
            &mut self
                .query_state
                .flat
                .semantic_diagnostics
                .interface_artifacts,
            MAX_SESSION_SEMANTIC_DIAGNOSTICS_CACHE_ENTRIES,
        );
    }

    fn cached_body_semantic_diagnostics(
        &mut self,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
    ) -> Option<BodySemanticDiagnosticsResult> {
        let key = SemanticDiagnosticsCacheKey::new(model_name, mode);
        let artifact = self
            .query_state
            .flat
            .semantic_diagnostics
            .body_artifacts
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let diagnostics = artifact.diagnostics.clone();
        let blocks_model_stage = artifact.blocks_model_stage;
        self.query_state
            .flat
            .semantic_diagnostics
            .body_artifacts
            .insert(key, artifact);
        is_hit.then_some(BodySemanticDiagnosticsResult {
            diagnostics,
            blocks_model_stage,
        })
    }

    fn insert_body_semantic_diagnostics(
        &mut self,
        model_name: String,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
        diagnostics: ModelDiagnostics,
        blocks_model_stage: bool,
    ) {
        let key = SemanticDiagnosticsCacheKey::new(&model_name, mode);
        self.query_state
            .flat
            .semantic_diagnostics
            .body_artifacts
            .shift_remove(&key);
        self.query_state
            .flat
            .semantic_diagnostics
            .body_artifacts
            .insert(
                key,
                BodySemanticDiagnosticsArtifact {
                    fingerprint,
                    diagnostics,
                    blocks_model_stage,
                },
            );
        Self::trim_lru_cache(
            &mut self.query_state.flat.semantic_diagnostics.body_artifacts,
            MAX_SESSION_SEMANTIC_DIAGNOSTICS_CACHE_ENTRIES,
        );
    }

    fn cached_model_stage_semantic_diagnostics(
        &mut self,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
    ) -> Option<ModelDiagnostics> {
        let key = SemanticDiagnosticsCacheKey::new(model_name, mode);
        let artifact = self
            .query_state
            .flat
            .semantic_diagnostics
            .model_stage_artifacts
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let diagnostics = artifact.diagnostics.clone();
        self.query_state
            .flat
            .semantic_diagnostics
            .model_stage_artifacts
            .insert(key, artifact);
        is_hit.then_some(diagnostics)
    }

    fn insert_model_stage_semantic_diagnostics(
        &mut self,
        model_name: String,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
        diagnostics: ModelDiagnostics,
    ) {
        let key = SemanticDiagnosticsCacheKey::new(&model_name, mode);
        self.query_state
            .flat
            .semantic_diagnostics
            .model_stage_artifacts
            .shift_remove(&key);
        self.query_state
            .flat
            .semantic_diagnostics
            .model_stage_artifacts
            .insert(
                key,
                SemanticDiagnosticsArtifact {
                    fingerprint,
                    diagnostics,
                },
            );
        Self::trim_lru_cache(
            &mut self
                .query_state
                .flat
                .semantic_diagnostics
                .model_stage_artifacts,
            MAX_SESSION_SEMANTIC_DIAGNOSTICS_CACHE_ENTRIES,
        );
    }

    fn build_semantic_diagnostics_resolved(
        &mut self,
        mode: SemanticDiagnosticsMode,
        model_name: &str,
    ) -> Result<(Arc<ResolvedTree>, CommonDiagnostics), CommonDiagnostics> {
        if mode == SemanticDiagnosticsMode::Save {
            if let Some(target) = self.cached_save_resolution_proof(model_name) {
                return Ok((target.resolved, diagnostics_from_vec(target.diagnostics)));
            }
            let target = self
                .resolve_strict_target_from_fresh_plan(model_name)
                .map_err(|failure| diagnostics_from_vec(failure.diagnostics))?;
            let resolved = target.resolved.clone();
            let diagnostics = diagnostics_from_vec(target.diagnostics.clone());
            self.insert_save_resolution_proof(model_name, target);
            return Ok((resolved, diagnostics));
        }

        self.build_resolved_with_diagnostics()
    }

    /// Warning-severity resolve diagnostics scoped to the model's source
    /// files; errors are handled by the save-mode gate / resolve failure path.
    fn target_resolve_warnings(
        &mut self,
        tree: &ast::ClassTree,
        resolve_diagnostics: &CommonDiagnostics,
        model_name: &str,
    ) -> Vec<CommonDiagnostic> {
        if resolve_diagnostics.is_empty() {
            return Vec::new();
        }
        let closure = self.reachable_model_closure_query(
            tree,
            ResolveBuildMode::StrictCompileRecovery,
            model_name,
        );
        let target_source_files = collect_target_source_files(tree, &closure.reachable_classes);
        if target_source_files.is_empty() {
            return Vec::new();
        }
        resolve_diagnostics
            .iter()
            .filter(|diag| !diag.is_error())
            .filter(|diag| resolve_diagnostic_in_target_files(tree, &target_source_files, diag))
            .cloned()
            .collect()
    }

    fn save_mode_target_resolve_diagnostics(
        &mut self,
        tree: &ast::ClassTree,
        resolve_diagnostics: &CommonDiagnostics,
        model_name: &str,
    ) -> Vec<CommonDiagnostic> {
        if resolve_diagnostics.is_empty() {
            return Vec::new();
        }

        let closure = self.reachable_model_closure_query(
            tree,
            ResolveBuildMode::StrictCompileRecovery,
            model_name,
        );
        let target_source_files = collect_target_source_files(tree, &closure.reachable_classes);
        if target_source_files.is_empty() {
            return Vec::new();
        }

        resolve_diagnostics
            .iter()
            .filter(|diag| diag.is_error())
            .filter(|diag| resolve_diagnostic_in_target_files(tree, &target_source_files, diag))
            .cloned()
            .collect()
    }

    fn semantic_diagnostics_fingerprint(
        &mut self,
        tree: &ast::ClassTree,
        mode: SemanticDiagnosticsMode,
        model_name: &str,
    ) -> Fingerprint {
        let started = maybe_start_timer();
        let name = self.qualified_target_name(model_name);
        let fingerprint = self
            .query_state
            .flat
            .semantic_diagnostics
            .dependency_fingerprints_by_mode
            .entry(mode)
            .or_insert_with(|| DependencyFingerprintCache::from_tree(tree))
            .for_target(tree, &name)
            .model_fingerprint(&name);
        let _ = maybe_elapsed_duration(started);
        fingerprint
    }

    fn interface_semantic_diagnostics_class_type(
        &mut self,
        model_name: &str,
    ) -> Option<rumoca_core::ClassType> {
        let target = self.lookup_query_class_target(model_name)?;
        self.class_interface_query(&target.uri, &target.qualified_name)
            .map(|class_interface| class_interface.class_type().clone())
    }

    fn interface_semantic_diagnostics_query(
        &mut self,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
    ) -> Result<InterfaceSemanticDiagnosticsResult, Box<ModelDiagnostics>> {
        let (resolved, resolve_diagnostics) =
            match self.build_semantic_diagnostics_resolved(mode, model_name) {
                Ok(tree) => tree,
                Err(diags) => {
                    record_interface_semantic_diagnostics_cache_miss();
                    record_interface_semantic_diagnostics_build();
                    return Err(Box::new(global_resolution_failure_diagnostics(
                        self.session_source_map(),
                        diags.iter().cloned().collect(),
                    )));
                }
            };

        let warnings =
            self.target_resolve_warnings(resolved.inner(), &resolve_diagnostics, model_name);
        if mode == SemanticDiagnosticsMode::Save {
            let target_resolve_diagnostics = self.save_mode_target_resolve_diagnostics(
                resolved.inner(),
                &resolve_diagnostics,
                model_name,
            );
            if !target_resolve_diagnostics.is_empty() {
                record_interface_semantic_diagnostics_cache_miss();
                record_interface_semantic_diagnostics_build();
                return Err(Box::new(model_diagnostics_for_tree(
                    resolved.inner(),
                    target_resolve_diagnostics,
                )));
            }
        }

        let fingerprint = self.semantic_diagnostics_fingerprint(resolved.inner(), mode, model_name);
        if let Some(class_type) =
            self.cached_interface_semantic_diagnostics(model_name, mode, fingerprint)
        {
            record_interface_semantic_diagnostics_cache_hit();
            return Ok(InterfaceSemanticDiagnosticsResult {
                resolved,
                fingerprint,
                class_type,
                warnings,
            });
        }

        record_interface_semantic_diagnostics_cache_miss();
        record_interface_semantic_diagnostics_build();
        let class_type = self.interface_semantic_diagnostics_class_type(model_name);
        self.insert_interface_semantic_diagnostics(
            model_name.to_string(),
            mode,
            fingerprint,
            class_type.clone(),
        );
        Ok(InterfaceSemanticDiagnosticsResult {
            resolved,
            fingerprint,
            class_type,
            warnings,
        })
    }

    fn body_semantic_diagnostics_query(
        &mut self,
        tree: &ast::ClassTree,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
    ) -> BodySemanticDiagnosticsResult {
        if let Some(cached) = self.cached_body_semantic_diagnostics(model_name, mode, fingerprint) {
            record_body_semantic_diagnostics_cache_hit();
            return cached;
        }

        record_body_semantic_diagnostics_cache_miss();
        record_body_semantic_diagnostics_build();
        let typed = self.typed_model_query(tree, mode.resolve_build_mode(), model_name);
        let outcome = build_model_diagnostics_for_typed_model(tree, model_name, typed);
        self.insert_body_semantic_diagnostics(
            model_name.to_string(),
            mode,
            fingerprint,
            outcome.diagnostics.clone(),
            outcome.blocks_model_stage,
        );
        outcome
    }

    fn model_stage_semantic_diagnostics_query(
        &mut self,
        tree: &ast::ClassTree,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
        fingerprint: Fingerprint,
    ) -> ModelDiagnostics {
        if let Some(cached) =
            self.cached_model_stage_semantic_diagnostics(model_name, mode, fingerprint)
        {
            record_model_stage_semantic_diagnostics_cache_hit();
            return cached;
        }

        record_model_stage_semantic_diagnostics_cache_miss();
        record_model_stage_semantic_diagnostics_build();
        let dae = self.dae_model_query(tree, mode.resolve_build_mode(), model_name);
        let diagnostics = build_model_diagnostics_for_dae_model(tree, model_name, dae);
        self.insert_model_stage_semantic_diagnostics(
            model_name.to_string(),
            mode,
            fingerprint,
            diagnostics.clone(),
        );
        diagnostics
    }

    /// Query semantic diagnostics for a model using a phase-owned cache mode.
    pub fn semantic_diagnostics_query(
        &mut self,
        model_name: &str,
        mode: SemanticDiagnosticsMode,
    ) -> ModelDiagnostics {
        let interface = match self.interface_semantic_diagnostics_query(model_name, mode) {
            Ok(interface) => interface,
            Err(diags) => return *diags,
        };

        let tree = interface.resolved.inner();
        let warnings = model_diagnostics_for_tree(tree, interface.warnings.clone());
        // A successful strict compile already established the body and model-stage
        // warnings; report them instead of building both stages again.
        let compiled = (mode == SemanticDiagnosticsMode::Save)
            .then(|| self.cached_save_compile_warnings(model_name))
            .flatten();
        if let Some(compiled) = compiled {
            let model_span = class_primary_span(tree, model_name)
                .unwrap_or_else(|| default_tree_span(&tree.source_map));
            let body = model_diagnostics_for_tree(
                tree,
                synthesized_inner_diagnostics(
                    &compiled.synthesized_inners,
                    &compiled.synthesized_inner_messages,
                    model_span,
                ),
            );
            if interface
                .class_type
                .as_ref()
                .is_some_and(|class_type| !is_simulatable_class_type(class_type))
            {
                return merge_model_diagnostics(warnings, body);
            }
            let model_stage = model_diagnostics_for_tree(
                tree,
                structural_selection_warnings(&compiled.structural_selections)
                    .into_iter()
                    .chain(unevaluated_call_warnings(&compiled.unevaluated_calls))
                    .chain(package_constant_ambiguity_warnings(
                        &compiled.package_constant_ambiguities,
                        model_span,
                    ))
                    .chain(ignored_call_equation_warnings(
                        &compiled.ignored_call_equations,
                    ))
                    .collect(),
            );
            return merge_model_diagnostics(warnings, merge_model_diagnostics(body, model_stage));
        }
        let body =
            self.body_semantic_diagnostics_query(tree, model_name, mode, interface.fingerprint);
        if interface
            .class_type
            .as_ref()
            .is_some_and(|class_type| !is_simulatable_class_type(class_type))
        {
            return merge_model_diagnostics(warnings, body.diagnostics);
        }
        if body.blocks_model_stage {
            return merge_model_diagnostics(warnings, body.diagnostics);
        }

        let model_stage = self.model_stage_semantic_diagnostics_query(
            tree,
            model_name,
            mode,
            interface.fingerprint,
        );
        merge_model_diagnostics(
            warnings,
            merge_model_diagnostics(body.diagnostics, model_stage),
        )
    }

    /// Compile a model and collect all diagnostics from the first failing phase.
    pub fn compile_model_diagnostics(&mut self, model_name: &str) -> ModelDiagnostics {
        self.semantic_diagnostics_query(model_name, SemanticDiagnosticsMode::Standard)
    }
}

fn build_model_diagnostics_for_typed_model(
    tree: &ast::ClassTree,
    model_name: &str,
    typed: TypedModelOutcome,
) -> BodySemanticDiagnosticsResult {
    let mut collected = Vec::new();
    let model_span =
        class_primary_span(tree, model_name).unwrap_or_else(|| default_tree_span(&tree.source_map));
    let overlay = match typed {
        TypedModelOutcome::Success(overlay) => *overlay,
        TypedModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
            ..
        } => {
            let primary_span = missing_spans.first().copied().unwrap_or(model_span);
            let mut diag = CommonDiagnostic::error(
                "EI008",
                format!(
                    "model needs inner declarations: {}",
                    missing_inners.join(", ")
                ),
                PrimaryLabel::new(primary_span).with_message("missing matching `inner`"),
            );
            for (idx, span) in missing_spans.iter().enumerate().skip(1) {
                diag = diag.with_label(missing_inner_label(idx, *span));
            }
            collected.push(diag);
            return BodySemanticDiagnosticsResult {
                diagnostics: model_diagnostics_for_tree(tree, collected),
                blocks_model_stage: true,
            };
        }
        TypedModelOutcome::InstantiateError(error) => {
            collected.push(error.to_diagnostic());
            return BodySemanticDiagnosticsResult {
                diagnostics: model_diagnostics_for_tree(tree, collected),
                blocks_model_stage: true,
            };
        }
        TypedModelOutcome::TypecheckError(diags) => {
            return BodySemanticDiagnosticsResult {
                diagnostics: model_diagnostics_for_tree(tree, diags),
                blocks_model_stage: true,
            };
        }
    };

    collected.extend(synthesized_inner_diagnostics(
        &overlay.synthesized_inners,
        &overlay.synthesized_inner_messages,
        model_span,
    ));

    BodySemanticDiagnosticsResult {
        diagnostics: model_diagnostics_for_tree(tree, collected),
        blocks_model_stage: false,
    }
}

/// One WD001 warning per structural use of ordinary parameters: a guard
/// selecting between structurally different branches (MLS 3.7 §8.3.4), an
/// array dimension (§10.1), a for-equation range (§8.3.3), or a call argument
/// a declared input or output dimension of the callee reads (§10.1, §12.2).
/// Each fixes its
/// parameters at translation, so they cannot be set (SPEC_0040 DAE-C22).
fn structural_selection_warnings(
    selections: &[rumoca_phase_dae::StructuralSelection],
) -> Vec<CommonDiagnostic> {
    selections
        .iter()
        .map(|selection| {
            let plural = if selection.parameters.len() == 1 {
                ""
            } else {
                "s"
            };
            let parameters = selection.parameters.join(", ");
            let (message, label) = match selection.kind {
                rumoca_ir_flat::StructuralParameterUse::BranchSelection => (
                    format!(
                        "the branch of this equation is selected at translation, so parameter{plural} \
                         {parameters} cannot be set: its branches differ in structure (MLS 3.7 §8.3.4)"
                    ),
                    "branch fixed at translation",
                ),
                rumoca_ir_flat::StructuralParameterUse::ArrayDimension => (
                    format!(
                        "this array dimension is fixed at translation, so parameter{plural} \
                         {parameters} cannot be set (MLS 3.7 §10.1)"
                    ),
                    "dimension fixed at translation",
                ),
                rumoca_ir_flat::StructuralParameterUse::ForRange => (
                    format!(
                        "this for-equation range is fixed at translation, so parameter{plural} \
                         {parameters} cannot be set (MLS 3.7 §8.3.3)"
                    ),
                    "range fixed at translation",
                ),
                rumoca_ir_flat::StructuralParameterUse::WhenTargetSubscript => (
                    format!("this when-equation target is fixed at translation, so parameter{plural} {parameters} cannot be set (MLS 3.7 §8.3.5.3)"),
                    "when coordinate fixed at translation",
                ),
                rumoca_ir_flat::StructuralParameterUse::DiscreteDependencySubscript => (
                    format!("this discrete-value dependency is selected at translation, so parameter{plural} {parameters} cannot be set (MLS 3.7 §8.3.5, §10.5)"),
                    "discrete dependency fixed at translation",
                ),
                rumoca_ir_flat::StructuralParameterUse::SpecializationArgument => (
                    format!(
                        "this argument is fixed at translation because a declared dimension of the \
                         called function's inputs or outputs depends on it, so parameter{plural} \
                         {parameters} cannot be set (MLS 3.7 §10.1, §12.2)"
                    ),
                    "argument fixed at translation",
                ),
            };
            CommonDiagnostic::warning(
                "WD001",
                message,
                PrimaryLabel::new(selection.span).with_message(label),
            )
        })
        .collect()
}

/// One WD002 warning per function-call equation (MLS 3.7 §8.3) whose function
/// is not evaluated: its body is outside the checks ToDAE can replay, so the
/// assertions in it are not raised. The model still translates, and the
/// warning names the call that was not checked.
fn unevaluated_call_warnings(
    calls: &[rumoca_phase_dae::UnevaluatedCallEquation],
) -> Vec<CommonDiagnostic> {
    calls
        .iter()
        .map(|call| {
            CommonDiagnostic::warning(
                "WD002",
                format!(
                    "`{}` is called as an equation but is not evaluated, so its checks do not \
                     run: its body is outside what rumoca can evaluate yet (MLS 3.7 §8.3)",
                    call.function
                ),
                PrimaryLabel::new(call.span).with_message("call not evaluated"),
            )
        })
        .collect()
}

/// One WF001 warning per package constant read by its declaration alone while
/// packages expose it with different values (MLS 3.7 §7.3): the value used is
/// the last exposure recorded, which may not be the package the read meant.
fn package_constant_ambiguity_warnings(
    ambiguities: &[rumoca_ir_flat::PackageConstantAmbiguity],
    model_span: Span,
) -> Vec<CommonDiagnostic> {
    ambiguities
        .iter()
        .map(|ambiguity| {
            CommonDiagnostic::warning(
                "WF001",
                format!(
                    "the value of `{}` depends on which package it is read through: {} expose \
                     different values, and no package could be determined for this read, so the \
                     value of {} is used (MLS 3.7 §7.3)",
                    ambiguity.constant,
                    ambiguity.packages.join(", "),
                    ambiguity.used,
                ),
                // A read without a source location is reported at the model.
                PrimaryLabel::new(ambiguity.span.unwrap_or(model_span))
                    .with_message("package constant read without its package"),
            )
        })
        .collect()
}

fn ignored_call_equation_warnings(
    calls: &[rumoca_ir_flat::IgnoredCallEquation],
) -> impl Iterator<Item = CommonDiagnostic> + '_ {
    calls.iter().map(|call| {
        CommonDiagnostic::warning(
            "WF002",
            format!(
                "standalone function-call equation `{}(...)` is not evaluated; its checks do not run",
                call.function
            ),
            PrimaryLabel::new(call.span).with_message("call omitted from the equation system"),
        )
    })
}

/// One WD002 warning per discrete-valued definition that the DAE accepted as
/// an observation (SPEC_0022 EXPR-012): its value is not a discrete-time
/// expression and nothing reads the variable, so it is evaluated at every
/// output point instead of changing only at events (MLS 3.7 §3.8.5).
fn observed_definition_warnings(model: &dae::Dae) -> Vec<CommonDiagnostic> {
    model.inspect(|view| {
        (0..view.discrete_value_owner_count())
            .filter_map(|index| view.discrete_value_owner(view.discrete_value_owner_id(index)?))
            .filter(|owner| owner.observed())
            .map(|owner| {
                let names = owner
                    .targets()
                    .iter()
                    .filter_map(|target| view.variable(target.variable().into()))
                    .map(|variable| format!("`{}`", variable.name()))
                    .collect::<Vec<_>>()
                    .join(", ");
                CommonDiagnostic::warning(
                    "WD002",
                    format!(
                        "{names} is discrete-valued, but its definition is not a discrete-time \
                         expression and nothing reads it, so it is an observation evaluated at \
                         every output point and generates no event (MLS 3.7 §3.8.5)"
                    ),
                    PrimaryLabel::new(owner.provenance().span())
                        .with_message("continuous-time definition of a discrete-valued variable"),
                )
            })
            .collect()
    })
}

fn build_model_diagnostics_for_dae_model(
    tree: &ast::ClassTree,
    model_name: &str,
    dae_outcome: DaeModelOutcome,
) -> ModelDiagnostics {
    let mut collected = Vec::new();
    let model_span =
        class_primary_span(tree, model_name).unwrap_or_else(|| default_tree_span(&tree.source_map));

    match dae_outcome {
        DaeModelOutcome::Success(artifact) => {
            collected.extend(structural_selection_warnings(
                &artifact.structural_selections,
            ));
            collected.extend(unevaluated_call_warnings(&artifact.unevaluated_calls));
            collected.extend(package_constant_ambiguity_warnings(
                &artifact.flat.package_constant_ambiguities,
                model_span,
            ));
            collected.extend(ignored_call_equation_warnings(
                &artifact.flat.ignored_call_equations,
            ));
            collected.extend(observed_definition_warnings(&artifact.dae));
        }
        DaeModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
            ..
        } => {
            let primary_span = missing_spans.first().copied().unwrap_or(model_span);
            let mut diag = CommonDiagnostic::error(
                "EI008",
                format!(
                    "model needs inner declarations: {}",
                    missing_inners.join(", ")
                ),
                PrimaryLabel::new(primary_span).with_message("missing matching `inner`"),
            );
            for (idx, span) in missing_spans.iter().enumerate().skip(1) {
                diag = diag.with_label(missing_inner_label(idx, *span));
            }
            collected.push(diag);
            return model_diagnostics_for_tree(tree, collected);
        }
        DaeModelOutcome::InstantiateError(error) => {
            collected.push(error.to_diagnostic());
            return model_diagnostics_for_tree(tree, collected);
        }
        DaeModelOutcome::TypecheckError(diags) => {
            return model_diagnostics_for_tree(tree, diags);
        }
        // The body stage already reported any synthesized inner (WI013).
        DaeModelOutcome::FlattenError { error, .. } => {
            collected.push(error.to_diagnostic());
            return model_diagnostics_for_tree(tree, collected);
        }
        DaeModelOutcome::ToDaeError { error, .. } => {
            collected.push(error.to_diagnostic());
            return model_diagnostics_for_tree(tree, collected);
        }
    }

    model_diagnostics_for_tree(tree, collected)
}

impl SynthesizedInners {
    /// The WI013 warning for these inners, at `model_name`'s declaration: the
    /// compile path's one report of them when a later phase fails (the editor
    /// path reports them from the typed overlay).
    pub(super) fn diagnostics(
        &self,
        tree: &ast::ClassTree,
        model_name: &str,
    ) -> Vec<CommonDiagnostic> {
        let model_span = class_primary_span(tree, model_name)
            .unwrap_or_else(|| default_tree_span(&tree.source_map));
        synthesized_inner_diagnostics(&self.names, &self.messages, model_span)
    }
}

fn synthesized_inner_diagnostics(
    synthesized_inners: &[String],
    synthesized_inner_messages: &[String],
    model_span: Span,
) -> Vec<CommonDiagnostic> {
    InstantiateWarning::synthesized_inner(
        synthesized_inners,
        synthesized_inner_messages,
        model_span,
    )
    .map(|warning| warning.to_diagnostic())
    .into_iter()
    .collect()
}

pub(super) fn resolve_diagnostic_in_target_files(
    tree: &ast::ClassTree,
    target_source_files: &IndexSet<String>,
    diagnostic: &CommonDiagnostic,
) -> bool {
    diagnostic.labels.iter().any(|label| {
        let Some((file_name, _)) = tree.source_map.get_source(label.span.source) else {
            return false;
        };
        target_source_files
            .iter()
            .any(|file| same_path(file, file_name))
    })
}
