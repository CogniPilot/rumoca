use super::*;

impl Session {
    fn cached_reachable_model_closure(
        &mut self,
        model_key: &ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
    ) -> Option<ReachableModelClosure> {
        let key = ReachableModelClosureCacheKey::new(model_key.clone(), mode);
        let artifact = self
            .query_state
            .resolved
            .reachable_model_closures
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let closure = artifact.closure.clone();
        self.query_state
            .resolved
            .reachable_model_closures
            .insert(key, artifact);
        is_hit.then_some(closure)
    }

    fn insert_reachable_model_closure(
        &mut self,
        model_key: ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
        closure: ReachableModelClosure,
    ) {
        let key = ReachableModelClosureCacheKey::new(model_key, mode);
        self.query_state
            .resolved
            .reachable_model_closures
            .shift_remove(&key);
        self.query_state.resolved.reachable_model_closures.insert(
            key,
            ReachableModelClosureArtifact {
                fingerprint,
                closure,
            },
        );
        Self::trim_lru_cache(
            &mut self.query_state.resolved.reachable_model_closures,
            MAX_SESSION_MODEL_QUERY_CACHE_ENTRIES,
        );
    }

    fn build_reachable_model_closure(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
    ) -> ReachableModelClosure {
        let dep_cache = self
            .query_state
            .resolved
            .dependency_fingerprints
            .get_or_insert_with(mode, || DependencyFingerprintCache::from_tree(tree))
            .for_target(tree, model_name);
        ReachabilityPlanner::new(dep_cache.class_dependencies()).model_closure(tree, model_name)
    }

    pub(in crate::session) fn reachable_model_closure_query(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
    ) -> ReachableModelClosure {
        let Some(model_key) = self.model_key_query(model_name) else {
            return self.build_reachable_model_closure(tree, mode, model_name);
        };

        let fingerprint = self.model_dependency_fingerprint(tree, mode, model_name);
        if let Some(cached) = self.cached_reachable_model_closure(&model_key, mode, fingerprint) {
            return cached;
        }

        let closure = self.build_reachable_model_closure(tree, mode, &model_key.qualified_name());
        self.insert_reachable_model_closure(model_key, mode, fingerprint, closure.clone());
        closure
    }

    fn cached_instantiated_model(
        &mut self,
        model_key: &ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
    ) -> Option<InstantiatedModelOutcome> {
        let key = InstantiatedModelCacheKey::new(model_key.clone(), mode);
        let artifact = self
            .query_state
            .flat
            .instantiated_models
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let outcome = artifact.outcome.clone();
        self.query_state
            .flat
            .instantiated_models
            .insert(key, artifact);
        is_hit.then_some(outcome)
    }

    fn insert_instantiated_model(
        &mut self,
        model_key: ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
        outcome: InstantiatedModelOutcome,
    ) {
        let key = InstantiatedModelCacheKey::new(model_key, mode);
        self.query_state.flat.instantiated_models.shift_remove(&key);
        self.query_state.flat.instantiated_models.insert(
            key,
            InstantiatedModelArtifact {
                fingerprint,
                outcome,
            },
        );
        Self::trim_lru_cache(
            &mut self.query_state.flat.instantiated_models,
            MAX_SESSION_MODEL_QUERY_CACHE_ENTRIES,
        );
    }

    fn build_instantiated_model(
        &mut self,
        tree: &ast::ClassTree,
        model_name: &str,
        record_compile_timings: bool,
    ) -> InstantiatedModelOutcome {
        instantiate_phase(
            tree,
            model_name,
            self.instantiation_options.clone(),
            PhaseInstruments::session_stage(record_compile_timings),
        )
    }

    fn instantiated_model_query(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        record_compile_timings: bool,
    ) -> InstantiatedModelOutcome {
        let Some(model_key) = self.model_key_query(model_name) else {
            record_instantiated_model_cache_miss();
            return self.build_instantiated_model(tree, model_name, record_compile_timings);
        };

        let fingerprint = self.model_dependency_fingerprint(tree, mode, model_name);
        if let Some(cached) = self.cached_instantiated_model(&model_key, mode, fingerprint) {
            record_instantiated_model_cache_hit();
            return cached;
        }

        record_instantiated_model_cache_miss();
        let outcome = self.build_instantiated_model(
            tree,
            &model_key.qualified_name(),
            record_compile_timings,
        );
        self.insert_instantiated_model(model_key, mode, fingerprint, outcome.clone());
        outcome
    }

    fn cached_typed_model(
        &mut self,
        model_key: &ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
    ) -> Option<(TypedModelOutcome, Vec<CommonDiagnostic>)> {
        let key = TypedModelCacheKey::new(model_key.clone(), mode);
        let artifact = self
            .query_state
            .flat
            .typed_models
            .artifacts
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let outcome = (
            artifact.outcome.clone(),
            artifact.unit_metadata_warnings.clone(),
        );
        self.query_state
            .flat
            .typed_models
            .artifacts
            .insert(key, artifact);
        is_hit.then_some(outcome)
    }

    fn insert_typed_model(
        &mut self,
        model_key: ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
        outcome: TypedModelOutcome,
        unit_metadata_warnings: Vec<CommonDiagnostic>,
    ) {
        let key = TypedModelCacheKey::new(model_key, mode);
        self.query_state
            .flat
            .typed_models
            .artifacts
            .shift_remove(&key);
        self.query_state.flat.typed_models.artifacts.insert(
            key,
            TypedModelArtifact {
                fingerprint,
                outcome,
                unit_metadata_warnings,
            },
        );
        Self::trim_lru_cache(
            &mut self.query_state.flat.typed_models.artifacts,
            MAX_SESSION_MODEL_QUERY_CACHE_ENTRIES,
        );
    }

    pub(super) fn typed_model_query_impl(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        record_compile_timings: bool,
    ) -> TypedModelOutcome {
        self.typed_model_with_warnings(tree, mode, model_name, record_compile_timings)
            .0
    }

    pub(super) fn typed_model_with_warnings(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        record_compile_timings: bool,
    ) -> (TypedModelOutcome, &[CommonDiagnostic]) {
        let (typed, warnings) =
            self.lookup_or_build_typed_model(tree, mode, model_name, record_compile_timings);
        let current = self
            .unit_metadata_warnings_by_model
            .entry(model_name.to_string())
            .or_default();
        *current = warnings;
        (typed, current)
    }

    fn lookup_or_build_typed_model(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        record_compile_timings: bool,
    ) -> (TypedModelOutcome, Vec<CommonDiagnostic>) {
        let instruments = PhaseInstruments::session_stage(record_compile_timings);
        let Some(model_key) = self.model_key_query(model_name) else {
            record_typed_model_cache_miss();
            record_instantiated_model_cache_miss();
            let instantiated =
                self.build_instantiated_model(tree, model_name, record_compile_timings);
            return typecheck_phase(
                tree,
                model_name,
                instantiated,
                self.compile_policies.unit_metadata,
                instruments,
            );
        };

        let fingerprint = self.model_dependency_fingerprint(tree, mode, model_name);
        if let Some((cached, warnings)) = self.cached_typed_model(&model_key, mode, fingerprint) {
            record_typed_model_cache_hit();
            return (cached, warnings);
        }

        record_typed_model_cache_miss();
        let instantiated =
            self.instantiated_model_query(tree, mode, model_name, record_compile_timings);
        let (typed, warnings) = typecheck_phase(
            tree,
            model_name,
            instantiated,
            self.compile_policies.unit_metadata,
            instruments,
        );

        self.insert_typed_model(
            model_key,
            mode,
            fingerprint,
            typed.clone(),
            warnings.clone(),
        );
        (typed, warnings)
    }

    fn cached_flat_model(
        &mut self,
        model_key: &ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
    ) -> Option<(FlatModelOutcome, Vec<CommonDiagnostic>)> {
        let key = FlatModelCacheKey::new(model_key.clone(), mode);
        let artifact = self
            .query_state
            .flat
            .flat_models
            .artifacts
            .shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let outcome = (
            artifact.outcome.clone(),
            artifact.connector_quantity_warnings.clone(),
        );
        self.query_state
            .flat
            .flat_models
            .artifacts
            .insert(key, artifact);
        is_hit.then_some(outcome)
    }

    fn insert_flat_model(
        &mut self,
        model_key: ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
        outcome: FlatModelOutcome,
        connector_quantity_warnings: Vec<CommonDiagnostic>,
    ) {
        let key = FlatModelCacheKey::new(model_key, mode);
        self.query_state
            .flat
            .flat_models
            .artifacts
            .shift_remove(&key);
        self.query_state.flat.flat_models.artifacts.insert(
            key,
            FlatModelArtifact {
                fingerprint,
                outcome,
                connector_quantity_warnings,
            },
        );
        Self::trim_lru_cache(
            &mut self.query_state.flat.flat_models.artifacts,
            MAX_SESSION_MODEL_QUERY_CACHE_ENTRIES,
        );
    }

    pub(super) fn flat_model_query_impl(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        record_compile_timings: bool,
    ) -> FlatModelOutcome {
        let Some(model_key) = self.model_key_query(model_name) else {
            record_flat_model_cache_miss();
            let typed = self.typed_model_query_impl(tree, mode, model_name, record_compile_timings);
            let (flat, connector_quantity_warnings) =
                self.flatten_typed_model(tree, mode, model_name, typed, record_compile_timings);
            self.connector_quantity_warnings_by_model
                .insert(model_name.to_string(), connector_quantity_warnings);
            return flat;
        };

        let fingerprint = self.model_dependency_fingerprint(tree, mode, model_name);
        if let Some((cached, connector_quantity_warnings)) =
            self.cached_flat_model(&model_key, mode, fingerprint)
        {
            record_flat_model_cache_hit();
            self.connector_quantity_warnings_by_model
                .insert(model_name.to_string(), connector_quantity_warnings);
            // A flat artifact can be reused after the session warning view
            // was cleared by an unrelated input revision. Restore the typed
            // artifact's structured warnings independently of the flat hit.
            if self.compile_policies.unit_metadata != UnitMetadataPolicy::Strict {
                let _ = self.typed_model_query_impl(tree, mode, model_name, false);
            }
            return cached;
        }

        record_flat_model_cache_miss();
        let typed = self.typed_model_query_impl(tree, mode, model_name, record_compile_timings);
        let (flat, connector_quantity_warnings) =
            self.flatten_typed_model(tree, mode, model_name, typed, record_compile_timings);

        self.connector_quantity_warnings_by_model
            .insert(model_name.to_string(), connector_quantity_warnings.clone());
        self.insert_flat_model(
            model_key,
            mode,
            fingerprint,
            flat.clone(),
            connector_quantity_warnings,
        );
        flat
    }

    /// Flatten a typed model on the session path, with its reachable closure
    /// computed inside the phase.
    pub(super) fn flatten_typed_model(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        typed: TypedModelOutcome,
        record_compile_timings: bool,
    ) -> (FlatModelOutcome, Vec<CommonDiagnostic>) {
        let connector_quantity_policy = self.compile_policies.connector_quantity;
        flatten_phase(
            tree,
            model_name,
            || self.reachable_model_closure_query(tree, mode, model_name),
            typed,
            connector_quantity_policy,
            PhaseInstruments::session_stage(record_compile_timings),
        )
    }

    fn cached_dae_model(
        &mut self,
        model_key: &ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
    ) -> Option<(DaeModelOutcome, Vec<CommonDiagnostic>)> {
        let key = DaeModelCacheKey::new(model_key.clone(), mode);
        let artifact = self.query_state.dae.dae_models.shift_remove(&key)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let outcome = (
            artifact.outcome.clone(),
            artifact.connector_quantity_warnings.clone(),
        );
        self.query_state.dae.dae_models.insert(key, artifact);
        is_hit.then_some(outcome)
    }

    fn insert_dae_model(
        &mut self,
        model_key: ModelKey,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
        outcome: DaeModelOutcome,
        connector_quantity_warnings: Vec<CommonDiagnostic>,
    ) {
        let key = DaeModelCacheKey::new(model_key, mode);
        self.query_state.dae.dae_models.shift_remove(&key);
        self.query_state.dae.dae_models.insert(
            key,
            DaeModelArtifact {
                fingerprint,
                outcome,
                connector_quantity_warnings,
            },
        );
        Self::trim_lru_cache(
            &mut self.query_state.dae.dae_models,
            MAX_SESSION_MODEL_QUERY_CACHE_ENTRIES,
        );
    }

    fn dae_model_query_impl(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        record_compile_timings: bool,
    ) -> DaeModelOutcome {
        let Some(model_key) = self.model_key_query(model_name) else {
            record_dae_model_cache_miss();
            let flat = self.flat_model_query_impl(tree, mode, model_name, record_compile_timings);
            let dae = todae_phase(
                tree,
                model_name,
                flat,
                self.dae_options,
                PhaseInstruments::session_stage(record_compile_timings),
            );
            return dae;
        };

        let fingerprint = self.model_dependency_fingerprint(tree, mode, model_name);
        if let Some((cached, connector_quantity_warnings)) =
            self.cached_dae_model(&model_key, mode, fingerprint)
        {
            record_dae_model_cache_hit();
            self.connector_quantity_warnings_by_model
                .insert(model_name.to_string(), connector_quantity_warnings);
            // DAE cache hits bypass both the flat and typed query paths. Warm
            // the typed artifact so warnings are present after this compile.
            if self.compile_policies.unit_metadata != UnitMetadataPolicy::Strict {
                let _ = self.typed_model_query_impl(tree, mode, model_name, false);
            }
            return cached;
        }

        record_dae_model_cache_miss();
        let flat = self.flat_model_query_impl(tree, mode, model_name, record_compile_timings);
        let connector_quantity_warnings = self
            .connector_quantity_warnings_by_model
            .get(model_name)
            .cloned()
            .unwrap_or_default();
        let dae = todae_phase(
            tree,
            model_name,
            flat,
            self.dae_options,
            PhaseInstruments::session_stage(record_compile_timings),
        );

        self.insert_dae_model(
            model_key,
            mode,
            fingerprint,
            dae.clone(),
            connector_quantity_warnings,
        );
        dae
    }

    pub(in crate::session) fn dae_model_query(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
    ) -> DaeModelOutcome {
        self.dae_model_query_impl(tree, mode, model_name, false)
    }

    pub(in crate::session) fn dae_phase_result_query(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
    ) -> DaePhaseResult {
        let dae = self.dae_model_query_impl(tree, mode, model_name, true);
        dae_phase_result_from_dae(tree, model_name, dae)
    }

    pub(in crate::session) fn compile_phase_result_query(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
    ) -> PhaseResult {
        let dae = self.dae_model_query_impl(tree, mode, model_name, true);
        compile_phase_result_from_dae(tree, model_name, dae)
    }
}
