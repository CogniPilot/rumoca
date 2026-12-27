//! Array dimension inference and propagation for the flatten context: seeding
//! from declared dims and array literals, inferring from builtin calls, and
//! propagating through component-reference bindings (MLS §10.1, §10.4).

use super::param_binding::{ParamBinding, is_array_literal_binding};
use super::*;
use rumoca_eval_flat::phase_constant::DimensionInference;

impl Context {
    /// Initialize array dimensions from declared dims (MLS §10.1).
    pub(super) fn init_array_dimensions(&mut self, flat: &Model) {
        for (name, var) in &flat.variables {
            if var.dims.is_empty() {
                continue;
            }
            let dims_to_use = try_infer_better_dims(var);
            self.values
                .dimensions_mut()
                .insert(name.to_string(), dims_to_use);
        }
    }

    /// Infer dimensions from array literal bindings (MLS §10.1).
    pub(super) fn infer_dims_from_literals(&mut self, flat: &Model) {
        for (name, var) in &flat.variables {
            if self
                .values
                .dimensions()
                .contains_key(name.to_string().as_str())
            {
                continue;
            }
            if let Some(binding) = &var.binding
                && let Some(inferred_dims) = infer_array_dimensions(binding)
            {
                #[cfg(feature = "tracing")]
                tracing::debug!(var = %name, dims = ?inferred_dims, "inferred array dimensions from binding");
                self.values
                    .dimensions_mut()
                    .insert(name.to_string(), inferred_dims);
            }
        }
    }

    /// Try to infer array dimensions using known integer parameters (MLS §10.4).
    ///
    /// This allows evaluating `zeros(n)`, `ones(m)`, `fill(v, n1, n2)` when
    /// the dimension arguments are now-known parameter values.
    ///
    /// Also handles Range expressions like `2:size(table, 2)` when the array
    /// dimensions of the referenced arrays are known.
    ///
    /// Also handles conditional expressions like `table = if cond then A else B`
    /// by evaluating conditions using known boolean and enum parameters.
    pub(super) fn eval_array_dimensions(&mut self, var_bindings: &[ParamBinding<'_>]) -> bool {
        let mut bindings = var_bindings.iter().copied();
        let mut new_dims = false;
        // A new dimension is visible to the very next binding. Prepare the
        // function and enum indexes only once between inventory changes.
        loop {
            let mut inference = DimensionInference::new(self.param_eval_context(None));
            let next = bindings.find_map(|binding| {
                self.better_binding_dimensions(&mut inference, binding)
                    .map(|dims| (binding.name, dims))
            });
            let Some((name, dims)) = next else {
                return new_dims;
            };
            #[cfg(feature = "tracing")]
            tracing::debug!(var = %name, dims = ?dims, "inferred array dimensions from builtin");
            self.values.dimensions_mut().insert(name.to_string(), dims);
            new_dims = true;
        }
    }

    fn better_binding_dimensions<'a>(
        &self,
        inference: &mut DimensionInference<'a>,
        ParamBinding {
            name,
            binding,
            binding_from_modification,
            ..
        }: ParamBinding<'a>,
    ) -> Option<Vec<i64>> {
        // An unindexed parent modifier (e.g. L=fill(L1sigma,m)) on each
        // expanded element describes the parent shape, not that of its L.
        if has_embedded_array_subscript_in_parent(name)
            && !(binding_from_modification && is_array_literal_binding(binding))
        {
            return None;
        }
        let dims = inference.infer(binding, Some(name))?;
        self.values
            .dimensions()
            .get(name)
            .is_none_or(|existing| dims_are_better(&dims, existing))
            .then_some(dims)
    }

    /// Propagate array dimensions for VarRef bindings (MLS §10.1, §7.2.3).
    ///
    /// When a parameter has a VarRef binding (e.g., `table = cellData.OCV_SOC_internal`),
    /// we need to propagate dimensions from the target variable. This handles:
    /// - Direct VarRef lookups
    /// - VarRef targets that need alias resolution
    /// - Better dimension propagation (more complete dims replace incomplete ones)
    pub(super) fn propagate_varref_dimensions(
        &mut self,
        var_bindings: &[ParamBinding<'_>],
    ) -> bool {
        var_bindings
            .iter()
            .filter_map(|ParamBinding { name, binding, .. }| {
                self.try_propagate_varref_dims(name, binding)
            })
            .count()
            > 0
    }

    /// Try to propagate dimensions from a VarRef binding.
    fn try_propagate_varref_dims(&mut self, name: &str, binding: &Expression) -> Option<()> {
        let target_name = match binding {
            Expression::VarRef {
                name: target,
                subscripts,
                ..
            } if subscripts.is_empty() => target.to_string(),
            _ => return None,
        };

        // Skip when the name passes through an expanded array component element.
        if has_embedded_array_subscript_in_parent(name) {
            return None;
        }

        let direct_dims = self.values.dimensions().get(&target_name);
        let resolved_name = self.resolve_alias(&target_name);
        let alias_dims = (resolved_name != target_name)
            .then(|| self.values.dimensions().get(&resolved_name))
            .flatten();

        // Use better (more complete) dimensions
        let target_dims = best_dims(direct_dims, alias_dims)?;

        // Update if we don't have dims or new dims are better
        let should_update = self
            .values
            .dimensions()
            .get(name)
            .is_none_or(|existing| dims_are_better(&target_dims, existing));

        if should_update {
            self.values
                .dimensions_mut()
                .insert(name.to_string(), target_dims);
            Some(())
        } else {
            None
        }
    }

    /// Get array dimensions for a variable.
    ///
    /// Returns the dimensions vector if the variable has array dimensions,
    /// or None for scalar variables.
    pub(crate) fn get_array_dimensions(&self, name: &str) -> Option<&Vec<i64>> {
        self.values.dimensions().get(name)
    }

    /// Look up array dimensions, resolving through aliases if needed.
    pub(crate) fn get_array_dims(&self, name: &str) -> Option<Vec<i64>> {
        // Try direct lookup first
        if let Some(dims) = self.values.dimensions().get(name) {
            return Some(dims.clone());
        }
        // Try alias resolution
        let resolved = self.resolve_alias(name);
        if resolved != name {
            return self.values.dimensions().get(&resolved).cloned();
        }
        None
    }
}
