use super::*;

struct BatchResult {
    last_request: usize,
    fingerprint: Fingerprint,
    result: PhaseResult,
    full: bool,
}

impl BatchResult {
    fn cached(&self) -> CachedCompileResult {
        if self.full {
            CachedCompileResult::Full(self.result.clone())
        } else {
            CachedCompileResult::from_phase_result(&self.result)
        }
    }
}

impl Session {
    pub(super) fn compile_batch(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        names: &[String],
    ) -> Vec<(String, PhaseResult)> {
        // Protect hits before any new result can evict them. Each distinct
        // model is requested once, even when the batch exceeds the LRU.
        let mut last_request = IndexMap::new();
        for (index, name) in names.iter().enumerate() {
            last_request.insert(name.as_str(), index);
        }
        let protect_dae = self.compile_policies.records_warnings()
            && last_request.len() > MAX_SESSION_MODEL_QUERY_CACHE_ENTRIES;
        let mut ready = IndexMap::with_capacity(last_request.len());
        let mut misses = Vec::new();
        for (name, last_request) in last_request {
            let fingerprint = self.model_dependency_fingerprint(tree, mode, name);
            let hit = self
                .query_state
                .dae
                .compile_results
                .shift_remove(name)
                .filter(|entry| entry.fingerprint == fingerprint);
            let Some(entry) = hit else {
                misses.push((name, last_request, fingerprint));
                continue;
            };
            let full = matches!(entry.result, CachedCompileResult::Full(_));
            // A success marker can outlive its DAE. Rebuilding that model
            // before reading the other markers can evict the next hit.
            if protect_dae && !full && !self.has_cached_dae(name, mode, fingerprint) {
                misses.push((name, last_request, fingerprint));
                continue;
            }
            let result = self.compile_result_from_cache_hit(tree, mode, name, entry.result);
            ready.insert(
                name,
                BatchResult {
                    last_request,
                    fingerprint,
                    result,
                    full,
                },
            );
        }

        if self.compile_policies.records_warnings() {
            // Phase queries retain artifacts needed to restore policy warnings.
            for (name, last_request, fingerprint) in misses {
                let result = self.compile_phase_result_query(tree, mode, name);
                ready.insert(
                    name,
                    BatchResult {
                        last_request,
                        fingerprint,
                        result,
                        full: false,
                    },
                );
            }
        } else {
            let instantiation_options = self.instantiation_options.clone();
            let dae_options = self.dae_options;
            let compiled: Vec<_> = misses
                .into_par_iter()
                .map(in_current_capture(|(name, last_request, fingerprint)| {
                    let result = compile_model_internal_with_options(
                        tree,
                        name,
                        instantiation_options.clone(),
                        dae_options,
                    );
                    (
                        name,
                        BatchResult {
                            last_request,
                            fingerprint,
                            result,
                            full: true,
                        },
                    )
                }))
                .collect();
            ready.extend(compiled);
        }
        self.finish_batch(names, ready)
    }

    fn has_cached_dae(
        &mut self,
        name: &str,
        mode: ResolveBuildMode,
        fingerprint: Fingerprint,
    ) -> bool {
        let Some(model_key) = self.model_key_query(name) else {
            return false;
        };
        self.query_state
            .dae
            .dae_models
            .get(&DaeModelCacheKey::new(model_key, mode))
            .is_some_and(|artifact| artifact.fingerprint == fingerprint)
    }

    fn finish_batch(
        &mut self,
        names: &[String],
        mut ready: IndexMap<&str, BatchResult>,
    ) -> Vec<(String, PhaseResult)> {
        let mut results = Vec::with_capacity(names.len());
        for (index, name) in names.iter().enumerate() {
            let entry = &ready[name.as_str()];
            if entry.last_request != index {
                results.push((name.clone(), entry.result.clone()));
                continue;
            }
            let entry = ready
                .swap_remove(name.as_str())
                .expect("one result per model");
            // Only the last cache-sized suffix of distinct uses will survive.
            // Move every other result directly into the caller's batch.
            if ready.len() < MAX_SESSION_COMPILE_CACHE_ENTRIES {
                self.insert_compile_cache_entry(name.clone(), entry.fingerprint, entry.cached());
            }
            results.push((name.clone(), entry.result));
        }
        results
    }

    pub(super) fn cached_compile_result(
        &mut self,
        model_name: &str,
        fingerprint: Fingerprint,
    ) -> Option<CachedCompileResult> {
        let entry = self
            .query_state
            .dae
            .compile_results
            .shift_remove(model_name)
            .filter(|entry| entry.fingerprint == fingerprint)?;
        let result = entry.result.clone();
        self.query_state
            .dae
            .compile_results
            .insert(model_name.to_string(), entry);
        Some(result)
    }

    pub(super) fn compile_result_from_cache_hit(
        &mut self,
        tree: &ast::ClassTree,
        mode: ResolveBuildMode,
        model_name: &str,
        cached: CachedCompileResult,
    ) -> PhaseResult {
        match cached {
            CachedCompileResult::Full(result) => {
                // A cached result can outlive the session revision that
                // cleared the policy warnings; the DAE query restores them
                // from the phase artifacts.
                if self.compile_policies.records_warnings() {
                    let _ = self.compile_phase_result_query(tree, mode, model_name);
                }
                result
            }
            CachedCompileResult::Success => self.compile_phase_result_query(tree, mode, model_name),
        }
    }

    pub(crate) fn trim_lru_cache<C>(cache: &mut C, max_entries: usize)
    where
        C: SessionLruCache,
    {
        cache.trim_lru_to(max_entries);
    }

    pub(super) fn insert_compile_result(
        &mut self,
        model_name: String,
        fingerprint: Fingerprint,
        result: &PhaseResult,
    ) {
        self.insert_compile_cache_entry(
            model_name,
            fingerprint,
            CachedCompileResult::from_phase_result(result),
        );
    }

    fn insert_compile_cache_entry(
        &mut self,
        model_name: String,
        fingerprint: Fingerprint,
        result: CachedCompileResult,
    ) {
        self.query_state
            .dae
            .compile_results
            .shift_remove(&model_name);
        self.query_state.dae.compile_results.insert(
            model_name,
            CompileCacheEntry {
                fingerprint,
                result,
            },
        );
        Self::trim_lru_cache(
            &mut self.query_state.dae.compile_results,
            MAX_SESSION_COMPILE_CACHE_ENTRIES,
        );
    }

    pub(super) fn cached_semantic_navigation(
        &mut self,
        model_name: &str,
        fingerprint: Fingerprint,
    ) -> Option<Arc<ast::ClassTree>> {
        let artifact = self
            .query_state
            .resolved
            .semantic_navigation
            .shift_remove(model_name)?;
        let is_hit = artifact.fingerprint == fingerprint;
        let tree = artifact.tree.clone();
        self.query_state
            .resolved
            .semantic_navigation
            .insert(model_name.to_string(), artifact);
        is_hit.then_some(tree)
    }

    pub(super) fn insert_semantic_navigation(
        &mut self,
        model_name: String,
        fingerprint: Fingerprint,
        tree: Arc<ast::ClassTree>,
    ) {
        self.query_state
            .resolved
            .semantic_navigation
            .shift_remove(&model_name);
        self.query_state
            .resolved
            .semantic_navigation
            .insert(model_name, SemanticNavigationArtifact { fingerprint, tree });
        Self::trim_lru_cache(
            &mut self.query_state.resolved.semantic_navigation,
            MAX_SESSION_SEMANTIC_NAVIGATION_CACHE_ENTRIES,
        );
    }
}
