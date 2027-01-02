//! Constant collection for compile-time dimension evaluation.
//!
//! Populates the [`TypeChecker`] evaluation context with constants reachable
//! through imports, extends chains, and redeclare overrides so dimension
//! expressions can be evaluated (MLS §10.1, §12.4).

use super::*;

impl TypeChecker {
    /// Collect constants from direct model-level `extends(... redeclare ...)` overrides.
    ///
    /// MLS §7.3: redeclare modifiers in an extends clause define the effective
    /// replacement class/package in the derived class scope.
    pub(crate) fn collect_model_extends_redeclare_constants(
        tree: &ClassTree,
        model_name: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        let model_class = tree.get_class_by_qualified_name(model_name).or_else(|| {
            tree.get_class_by_qualified_name(crate::path_utils::class_name_leaf(model_name))
        });
        let Some(model_class) = model_class else {
            return;
        };

        let override_roots = Self::collect_redeclare_override_roots(tree, model_class);
        if override_roots.is_empty() {
            return;
        }

        // MLS §5.3 + §7.3: model-level redeclare package bindings are in the
        // local class scope and must take precedence over unrelated global
        // import aliases (e.g. other `import Medium = ...` entries in MSL).
        for (alias, _) in &override_roots {
            Self::clear_alias_scope_values(ctx, alias);
        }

        const MAX_PASSES: usize = 5;
        for _ in 0..MAX_PASSES {
            let prev =
                ctx.integers.len() + ctx.dimensions.len() + ctx.reals.len() + ctx.booleans.len();
            for (alias, def_id) in &override_roots {
                Self::extract_override_class_constants(tree, alias, *def_id, ctx);
            }
            let new =
                ctx.integers.len() + ctx.dimensions.len() + ctx.reals.len() + ctx.booleans.len();
            if new == prev {
                break;
            }
        }
    }

    pub(crate) fn clear_alias_scope_values(
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
        alias: &str,
    ) {
        let prefix = format!("{alias}.");
        ctx.integers.retain(|k, _| !k.starts_with(&prefix));
        ctx.reals.retain(|k, _| !k.starts_with(&prefix));
        ctx.booleans.retain(|k, _| !k.starts_with(&prefix));
        ctx.enums.retain(|k, _| !k.starts_with(&prefix));
        ctx.dimensions.retain(|k, _| !k.starts_with(&prefix));
        ctx.enum_sizes.retain(|k, _| !k.starts_with(&prefix));
        ctx.enum_ordinals.retain(|k, _| !k.starts_with(&prefix));
    }

    /// Collect `(alias, def_id)` pairs from direct model extends redeclare modifiers.
    fn collect_redeclare_override_roots(
        tree: &ClassTree,
        model_class: &ClassDef,
    ) -> Vec<(String, DefId)> {
        let mut roots = Vec::new();
        let mut seen = std::collections::HashSet::<(String, DefId)>::new();

        for ext_mod in model_class
            .extends
            .iter()
            .flat_map(|ext| ext.modifications.iter())
        {
            let Some((alias, def_id)) = Self::extract_redeclare_override_root(tree, ext_mod) else {
                continue;
            };
            if seen.insert((alias.clone(), def_id)) {
                roots.push((alias, def_id));
            }
        }

        roots
    }

    /// Resolve one extends redeclare modifier to `(target alias, replacement def_id)`.
    fn extract_redeclare_override_root(
        tree: &ClassTree,
        ext_mod: &rumoca_ir_ast::ExtendModification,
    ) -> Option<(String, DefId)> {
        if !ext_mod.redeclare {
            return None;
        }

        let Expression::Modification { target, value, .. } = &ext_mod.expr else {
            return None;
        };
        let alias = target.parts.first()?.ident.text.to_string();
        let def_id = Self::resolve_redeclare_target_def_id(tree, value)?;
        Some((alias, def_id))
    }

    /// Resolve the replacement class/package def id from a redeclare value expression.
    fn resolve_redeclare_target_def_id(tree: &ClassTree, value: &Expression) -> Option<DefId> {
        let cref = match value {
            Expression::ComponentReference(cref) => cref,
            Expression::ClassModification { target, .. } => target,
            _ => return None,
        };
        // A qualified replacement can be relative. Its first segment is
        // the enclosing package, while its last segment denotes the class.
        cref.target_def_id()
            .filter(|id| tree.get_class_by_def_id(*id).is_some())
    }

    /// Extract constants for one resolved redeclare override root.
    ///
    /// Redeclared package constants are reachable both through the lexical
    /// alias (`Medium.nXi`) and through concrete package references preserved
    /// by instantiation (`Modelica.Media.Air.ReferenceAir.Air_pT.nXi`).
    pub(crate) fn extract_override_class_constants(
        tree: &ClassTree,
        alias: &str,
        def_id: DefId,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        Self::extract_override_class_constants_at_prefix(tree, alias, def_id, ctx);
        if let Some(target_name) = tree.def_map.get(&def_id)
            && target_name != alias
        {
            Self::extract_override_class_constants_at_prefix(tree, target_name, def_id, ctx);
        }
    }

    /// Extract constants for one resolved redeclare override root under one prefix.
    fn extract_override_class_constants_at_prefix(
        tree: &ClassTree,
        alias: &str,
        def_id: DefId,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        let Some(class) = tree.get_class_by_def_id(def_id) else {
            return;
        };

        Self::extract_inherited_constants(tree, alias, class, ctx);
        Self::extract_nested_class_constants_for_import(tree, alias, class, ctx);
    }

    /// Return lookup prefixes for imported classes/packages used in constant extraction.
    ///
    /// Includes both short import names and full qualified paths so structural
    /// dimension expressions can resolve either spelling without heuristic fallback.
    pub(crate) fn import_constant_prefixes(
        import: &ScopeImport,
    ) -> Vec<(String, rumoca_core::DefId)> {
        let mut out: Vec<(String, rumoca_core::DefId)> = Vec::new();
        let mut seen: std::collections::HashSet<(String, rumoca_core::DefId)> =
            std::collections::HashSet::new();
        let mut push_unique = |name: String, def_id: rumoca_core::DefId| {
            if name.is_empty() {
                return;
            }
            if seen.insert((name.clone(), def_id)) {
                out.push((name, def_id));
            }
        };

        match import {
            ScopeImport::Renamed {
                alias,
                path,
                def_id,
                ..
            } => {
                push_unique(alias.as_str().to_string(), *def_id);
                push_unique(path.join("."), *def_id);
                if let Some(last) = path.last() {
                    push_unique(last.clone(), *def_id);
                }
            }
            ScopeImport::Qualified { path, def_id } => {
                if let Some(last) = path.last() {
                    push_unique(last.clone(), *def_id);
                }
                push_unique(path.join("."), *def_id);
            }
            ScopeImport::Unqualified { .. } => {}
        }

        out
    }

    /// Extract constants from nested classes of an imported class.
    fn extract_nested_class_constants_for_import(
        tree: &ClassTree,
        prefix: &str,
        class: &ClassDef,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        for (nested_name, nested_class) in &class.classes {
            let qualified = format!("{}.{}", prefix, nested_name);
            Self::extract_inherited_constants(tree, &qualified, nested_class, ctx);
        }
    }

    /// Extract constant-affecting extends modifiers into the eval context.
    ///
    /// MLS §7.2/§7.3: extends modifiers override inherited constants and must be
    /// visible before evaluating dependent constants (e.g., nS/nX/nXi).
    fn extract_extends_modification_constants(
        alias: &str,
        ext: &rumoca_ir_ast::Extend,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        for ext_mod in &ext.modifications {
            if ext_mod.redeclare {
                continue;
            }
            Self::extract_extends_modification_expr(alias, &ext_mod.expr, ctx);
        }
    }

    /// Re-evaluate component-scoped extends modifiers inside the dimension fixpoint.
    ///
    /// MLS §7.2/§7.3 modifications are part of instantiation. When an extends
    /// modifier depends on a sibling array dimension, such as
    /// `extends SIMO(final nout=size(columns, 1))`, it cannot be evaluated until
    /// colon dimensions for `columns[:]` have been inferred.
    pub(crate) fn reevaluate_component_scoped_extends_modification_constants(
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) -> bool {
        let mut progress = false;
        for instance_data in overlay.components.values() {
            let comp_scope = instance_data.qualified_name.to_component_path();
            if comp_scope.is_root() {
                continue;
            }
            let Some(id) = instance_data.type_def_id else {
                continue;
            };
            for ancestor in Self::constant_hierarchy(tree, id).rev() {
                progress |= Self::reevaluate_class_extends_modification_constants_for_scope(
                    &comp_scope,
                    ancestor,
                    ctx,
                );
            }
        }
        progress
    }

    fn reevaluate_class_extends_modification_constants_for_scope(
        comp_scope: &ComponentPath,
        class_def: &ClassDef,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) -> bool {
        let mut progress = false;
        for ext in &class_def.extends {
            for ext_mod in ext
                .modifications
                .iter()
                .filter(|ext_mod| !ext_mod.redeclare)
            {
                progress |=
                    Self::reevaluate_extends_modification_expr(comp_scope, &ext_mod.expr, ctx);
            }
        }
        progress
    }

    fn reevaluate_extends_modification_expr(
        comp_scope: &ComponentPath,
        expr: &Expression,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) -> bool {
        let Expression::Modification { target, value, .. } = expr else {
            return false;
        };
        let Some(target_path) = Self::component_reference_path(target) else {
            return false;
        };
        let full_path = comp_scope.join(&target_path).to_flat_string();
        let scope_name = comp_scope.to_flat_string();

        let mut progress = false;
        if let Some(val) = rumoca_eval_ast::eval::eval_integer_with_scope(value, ctx, &scope_name)
            && ctx.integers.get(full_path.as_str()).copied() != Some(val)
        {
            ctx.integers.insert(full_path.clone(), val);
            progress = true;
        }
        if let Some(val) = rumoca_eval_ast::eval::eval_boolean_with_scope(value, ctx, &scope_name)
            && ctx.booleans.get(full_path.as_str()).copied() != Some(val)
        {
            ctx.booleans.insert(full_path.clone(), val);
            progress = true;
        }
        if let Some(val) =
            rumoca_eval_ast::eval::infer_dimensions_from_binding_with_scope(value, ctx, &scope_name)
            && ctx.dimensions.get(full_path.as_str()) != Some(&val)
        {
            ctx.dimensions.insert(full_path, val);
            progress = true;
        }
        progress
    }

    fn component_reference_path(
        reference: &rumoca_ir_ast::ComponentReference,
    ) -> Option<ComponentPath> {
        if reference.parts.is_empty() {
            return None;
        }
        let mut parts = Vec::with_capacity(reference.parts.len());
        for part in &reference.parts {
            if part.subs.as_ref().is_some_and(|subs| !subs.is_empty()) {
                return None;
            }
            parts.push(part.ident.text.to_string());
        }
        Some(ComponentPath::from_parts(parts))
    }

    /// Walk an extends-modification expression and record scalar/dimension overrides.
    fn extract_extends_modification_expr(
        alias: &str,
        expr: &Expression,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        if let Expression::Modification { target, value, .. } = expr {
            let target_name = target.to_string();
            let full_name = if alias.is_empty() {
                target_name
            } else {
                format!("{alias}.{}", target)
            };

            if let Some(val) = rumoca_eval_ast::eval::eval_integer_with_scope(value, ctx, alias) {
                ctx.integers.insert(full_name.clone(), val);
            }
            if let Some(val) = rumoca_eval_ast::eval::eval_boolean_with_scope(value, ctx, alias) {
                ctx.booleans.insert(full_name.clone(), val);
            }
            if let Some(dims) =
                rumoca_eval_ast::eval::infer_dimensions_from_binding_with_scope(value, ctx, alias)
            {
                ctx.dimensions.insert(full_name, dims);
            }
        }
    }

    /// Extract constant integer/real/boolean values and array dimensions from a class definition.
    /// MLS §4.5: Constants have values determined at compile time.
    pub(crate) fn extract_class_constants(
        prefix: &str,
        class: &ClassDef,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        for (name, comp) in &class.components {
            if !matches!(comp.variability, rumoca_core::Variability::Constant(_)) {
                continue;
            }
            let full_name = if prefix.is_empty() {
                name.clone()
            } else {
                format!("{}.{}", prefix, name)
            };
            let type_name = comp.type_name.to_string();
            // MLS §4.4.4: a constant's value is its declaration binding. `start`
            // is an initial guess (MLS §4.9) that the parser seeds with the
            // declared type's default, so it is not read here — a constant
            // without a binding contributes no value (SPEC_0008).
            let Some(expr) = comp.binding.as_ref() else {
                continue;
            };
            Self::insert_constant_value(&full_name, &type_name, expr, prefix, ctx);
            // Also extract array dimensions from bindings (e.g., substanceNames = {mediumName})
            Self::insert_constant_dimensions(&full_name, &comp.shape, expr, prefix, ctx);
        }
    }

    /// Extract and insert array dimensions for a constant component.
    ///
    /// For array constants, dimensions come from either:
    /// - The component's explicit shape (e.g., `String[2] names`)
    /// - The binding expression (e.g., `String[:] names = {"air"}` → dims = [1])
    fn insert_constant_dimensions(
        full_name: &str,
        shape: &[usize],
        binding: &Expression,
        scope: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        if ctx.dimensions.contains_key(full_name) {
            return;
        }
        // Use explicit shape if available and non-empty
        if !shape.is_empty() {
            ctx.dimensions.insert(full_name.to_string(), shape.to_vec());
            return;
        }
        // Try to infer dimensions from the binding expression
        if let Some(dims) =
            rumoca_eval_ast::eval::infer_dimensions_from_binding_with_scope(binding, ctx, scope)
        {
            ctx.dimensions.insert(full_name.to_string(), dims);
        }
    }

    /// Evaluate and insert a single constant value into the eval context.
    fn insert_constant_value(
        full_name: &str,
        type_name: &str,
        expr: &Expression,
        scope: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        match type_name {
            "Integer" => {
                if let Some(val) = rumoca_eval_ast::eval::eval_integer_with_scope(expr, ctx, scope)
                {
                    ctx.integers.entry(full_name.to_string()).or_insert(val);
                }
            }
            "Real" => {
                if let Some(val) = rumoca_eval_ast::eval::eval_real_with_scope(expr, ctx, scope) {
                    ctx.reals.entry(full_name.to_string()).or_insert(val);
                }
            }
            "Boolean" => {
                if let Some(val) = rumoca_eval_ast::eval::eval_boolean_with_scope(expr, ctx, scope)
                {
                    ctx.booleans.entry(full_name.to_string()).or_insert(val);
                }
            }
            _ => {}
        }
    }

    /// Collect constants from nested classes in the model being compiled (MLS §7.3).
    ///
    /// When a model has `replaceable package Medium = SomeMedium`, the
    /// package-level constants (nX, nXi, nC, nS) are not instantiated as
    /// overlay components. This function finds the model's ClassDef and all
    /// its ancestors, then extracts constants from their nested class
    /// declarations (following extends chains to concrete types).
    ///
    /// Uses multi-pass extraction to resolve cascading dependencies like:
    /// `substanceNames[1]` → `nS = size(substanceNames,1)` → `nX = nS`
    pub(crate) fn collect_nested_class_constants(
        tree: &ClassTree,
        model_name: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        let Some(id) = tree
            .get_class_by_qualified_name(model_name)
            .and_then(|model| model.def_id)
        else {
            return;
        };
        let ancestors: Vec<_> = Self::constant_hierarchy(tree, id).rev().collect();
        const MAX_PASSES: usize = 5;
        for _pass in 0..MAX_PASSES {
            let prev_count = ctx.integers.len() + ctx.dimensions.len() + ctx.reals.len();
            for ancestor in &ancestors {
                Self::extract_nested_class_constants_from(tree, ancestor, model_name, ctx);
            }
            let new_count = ctx.integers.len() + ctx.dimensions.len() + ctx.reals.len();
            if new_count == prev_count {
                break;
            }
        }
    }

    /// Extract constants from nested classes of a given class definition.
    fn extract_nested_class_constants_from(
        tree: &ClassTree,
        class_def: &ClassDef,
        model_name: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        // Walk nested class declarations (e.g., `package Medium = SomeMedium`)
        for (nested_name, nested_class) in &class_def.classes {
            let qualified_name = format!("{model_name}.{nested_name}");
            Self::extract_nested_class_alias_constants(tree, nested_name, nested_class, ctx);
            Self::extract_nested_class_alias_constants(tree, &qualified_name, nested_class, ctx);
        }
    }

    fn extract_nested_class_alias_constants(
        tree: &ClassTree,
        alias: &str,
        nested_class: &ClassDef,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        // MLS §5.3: local nested class/package names shadow imported aliases.
        // Clear stale alias-prefixed values before seeding this class scope.
        Self::clear_alias_scope_values(ctx, alias);
        Self::extract_inherited_constants(tree, alias, nested_class, ctx);
        for ext in &nested_class.extends {
            Self::extract_nested_extends_redeclare_constants(tree, alias, ext, ctx);
        }
    }

    /// Extract nested/redeclare constants for each instantiated component type
    /// into the component instance scope.
    pub(crate) fn collect_component_type_nested_constants(
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        const MAX_PASSES: usize = 4;
        for _ in 0..MAX_PASSES {
            let prev =
                ctx.integers.len() + ctx.dimensions.len() + ctx.reals.len() + ctx.booleans.len();
            for instance_data in overlay.components.values() {
                Self::collect_component_instance_type_nested_constants(tree, instance_data, ctx);
            }
            let new =
                ctx.integers.len() + ctx.dimensions.len() + ctx.reals.len() + ctx.booleans.len();
            if new == prev {
                break;
            }
        }
    }

    fn collect_component_instance_type_nested_constants(
        tree: &ClassTree,
        instance_data: &rumoca_ir_ast::InstanceData,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        let comp_scope = instance_data.qualified_name.to_flat_string();
        if comp_scope.is_empty() {
            return;
        }
        let Some(id) = instance_data.type_def_id else {
            return;
        };
        for ancestor in Self::constant_hierarchy(tree, id).rev() {
            Self::extract_class_extends_constants_for_scope(tree, ancestor, &comp_scope, ctx);
            Self::extract_nested_class_constants_from_scoped(tree, ancestor, &comp_scope, ctx);
        }
    }

    /// Materialize class-level extends redeclare constants under an instance scope.
    ///
    /// Example:
    /// `comp_scope = voltage.term`, class has
    /// `extends Interfaces.TerminalDC(redeclare package PhaseSystem = ...);`
    /// -> populate `voltage.term.PhaseSystem.*`.
    fn extract_class_extends_constants_for_scope(
        tree: &ClassTree,
        class_def: &ClassDef,
        comp_scope: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        for ext in &class_def.extends {
            Self::extract_extends_modification_constants(comp_scope, ext, ctx);
            Self::extract_nested_extends_redeclare_constants(tree, comp_scope, ext, ctx);
        }
    }

    /// Scoped variant of nested class constant extraction.
    ///
    /// Emits constants under `<base_scope>.<nested_name>.*` so dimension
    /// expressions in nested members resolve lexically in instance scope.
    fn extract_nested_class_constants_from_scoped(
        tree: &ClassTree,
        class_def: &ClassDef,
        base_scope: &str,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        for (nested_name, nested_class) in &class_def.classes {
            let nested_alias = format!("{base_scope}.{nested_name}");
            Self::extract_inherited_constants(tree, &nested_alias, nested_class, ctx);
            for ext in &nested_class.extends {
                Self::extract_nested_extends_redeclare_constants(tree, &nested_alias, ext, ctx);
            }
        }
    }

    /// Materialize nested-class `extends(... redeclare package/class ...)` constants.
    ///
    /// Example: inside nested class `TwoPin`,
    /// `extends Interfaces.TerminalDC(redeclare package PhaseSystem = PhaseSystems.TwoConductor)`
    /// must populate `TwoPin.PhaseSystem.*` so expressions like `PhaseSystem.n`
    /// in inherited dimension declarations become evaluable.
    fn extract_nested_extends_redeclare_constants(
        tree: &ClassTree,
        nested_alias: &str,
        ext: &rumoca_ir_ast::Extend,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        for ext_mod in &ext.modifications {
            let Expression::Modification { target, value, .. } = &ext_mod.expr else {
                continue;
            };
            let looks_like_class_or_package_rebind = matches!(
                value.as_ref(),
                Expression::ComponentReference(_) | Expression::ClassModification { .. }
            );
            if !ext_mod.redeclare && !looks_like_class_or_package_rebind {
                continue;
            }
            let Some(def_id) = Self::resolve_redeclare_target_def_id(tree, value) else {
                continue;
            };
            let alias_scope = format!("{nested_alias}.{target}");
            Self::extract_override_class_constants(tree, &alias_scope, def_id, ctx);
        }
    }

    fn constant_hierarchy(
        tree: &ClassTree,
        id: DefId,
    ) -> impl DoubleEndedIterator<Item = &ClassDef> {
        function_signatures::class_hierarchy(tree, id)
            .into_iter()
            .filter_map(|id| tree.get_class_by_def_id(id))
    }

    /// Resolve uses the inherited slot for a class-extends declaration.
    /// Looking up its short spelling in the derived class would select the
    /// redeclaration itself. Walk those resolved edges once and apply the
    /// most derived modifiers before evaluating dependent defaults (MLS §7).
    fn extract_inherited_constants(
        tree: &ClassTree,
        alias: &str,
        class: &ClassDef,
        ctx: &mut rumoca_eval_ast::eval::TypeCheckEvalContext,
    ) {
        let Some(id) = class.def_id.filter(|_| !class.extends.is_empty()) else {
            Self::extract_class_constants(alias, class, ctx);
            return;
        };
        let hierarchy: Vec<_> = Self::constant_hierarchy(tree, id).rev().collect();
        for owner in &hierarchy {
            for ext in &owner.extends {
                Self::extract_extends_modification_constants(alias, ext, ctx);
            }
        }
        for owner in hierarchy {
            Self::extract_class_constants(alias, owner, ctx);
        }
    }
}
