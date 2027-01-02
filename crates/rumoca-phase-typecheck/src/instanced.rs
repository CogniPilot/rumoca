use super::*;

impl TypeChecker {
    /// Type check an instanced model using the overlay for modification context.
    ///
    /// This builds an evaluation context from the overlay's parameter values
    /// and evaluates dimensions for components that have unevaluated dimensions.
    pub fn check_instanced(
        &mut self,
        tree: &ClassTree,
        overlay: &mut InstanceOverlay,
        model_name: &str,
    ) {
        let Some(type_table) = self.initialize_instanced_context(tree) else {
            return;
        };
        self.instance_scope_paths = rumoca_ir_ast::InstanceScopePaths::new(tree, overlay);
        self.eval_ctx.declared_dimensions = std::sync::Arc::new(
            rumoca_eval_ast::eval::DeclaredDimensions::from_instanced(tree, overlay),
        );
        let mut type_ids = self
            .type_ids_by_def_id
            .iter()
            .map(|(&def_id, &type_id)| (def_id, type_id))
            .collect::<Vec<_>>();
        type_ids.sort_unstable_by_key(|(def_id, _)| def_id.index());
        overlay.type_ids_by_def_id = type_ids.into_iter().collect();
        self.populate_overlay_type_roots(tree, overlay, &type_table);
        self.resolve_overlay_component_types(tree, overlay, &type_table);
        if !self.initialize_instanced_modifier_member_types(tree, overlay, model_name, &type_table)
        {
            return;
        }
        self.collect_overlay_eval_values(overlay);
        if !self.collect_instanced_eval_constants(tree, overlay, model_name) {
            return;
        }
        self.collect_instance_package_constant_imports(overlay);
        let record_aliases = Self::collect_record_aliases(overlay);

        // MLS §10.1: array dimensions must be evaluable at translation time.
        // Evaluate explicit and colon dimensions in one loop because they can
        // depend on each other through bindings and size(..) expressions.
        self.evaluate_all_dimensions_multi_pass(tree, overlay, &record_aliases);
        self.validate_dimensions(overlay);
        self.validate_expanded_connection_indices(overlay);
        self.validate_effective_unit_metadata(overlay);
        let previous_function_bindings = self.reachable_function_bindings.replace(Vec::new());
        let previous_constant_bindings = self.reachable_constant_bindings.replace(Vec::new());
        self.check_instanced_equations(tree, overlay, model_name, &type_table);
        // A constant's binding can call a function and a function can read a
        // constant, so both queues stay live until both are empty.
        let mut constants_checked = HashSet::new();
        let mut functions_checked = HashSet::new();
        while self
            .reachable_constant_bindings
            .as_ref()
            .is_some_and(|q| !q.is_empty())
            || self
                .reachable_function_bindings
                .as_ref()
                .is_some_and(|q| !q.is_empty())
        {
            self.check_reachable_constant_bindings(tree, &type_table, &mut constants_checked);
            self.check_reachable_function_bindings(tree, &type_table, &mut functions_checked);
        }
        self.reachable_constant_bindings = previous_constant_bindings;
        self.reachable_function_bindings = previous_function_bindings;
        if !self.has_errors() {
            self.finalize_effective_types(overlay, &type_table);
        }
        self.flush_eval_warnings();
    }

    /// MLS §19 applies to the evaluated effective unit string, not merely a
    /// string-literal token in the source. Inherited and outer modifications
    /// reach this boundary in their actual String value.
    fn validate_effective_unit_metadata(&mut self, overlay: &InstanceOverlay) {
        for component in overlay.components.values() {
            self.check_unit_attribute(component, "unit", component.unit.as_deref());
            self.check_unit_attribute(component, "displayUnit", component.display_unit.as_deref());
        }
    }

    fn check_unit_attribute(
        &mut self,
        component: &rumoca_ir_ast::InstanceData,
        name: &str,
        value: Option<&str>,
    ) {
        let Some(unit) = value else { return };
        if let Err(error) = crate::unit_syntax::validate_unit_expression(unit) {
            let Some(span) = self
                .diagnostic_location_span(&component.source_location, "effective unit metadata")
            else {
                return;
            };
            let mut diagnostic = TypeCheckError::phase_diagnostic(
                "ET010",
                format!("invalid {name} for `{}`: {error}", component.qualified_name),
                "component with invalid effective unit",
                span,
            )
            .to_diagnostic();
            if self.unit_metadata_policy == crate::UnitMetadataPolicy::Warn {
                diagnostic.severity = rumoca_core::DiagnosticSeverity::Warning;
            }
            self.diagnostics.emit(diagnostic);
        }
    }

    /// Instantiation replaces connect equations by endpoint paths. Check the
    /// original expanded array extents before Flatten can drop an invalid
    /// endpoint (MLS §10.5.1), even if the indexed element does not exist.
    fn validate_expanded_connection_indices(&mut self, overlay: &InstanceOverlay) {
        let extents = rumoca_ir_ast::instance::ConnectionIndexExtents::from_overlay(overlay);
        let direct = overlay
            .classes
            .values()
            .flat_map(|class| &class.connections)
            .filter(|connection| connection.family.is_none());
        // Compact families are admitted against the same extents at Flatten.
        for (endpoint, span) in direct.flat_map(|connection| {
            [
                (&connection.a, connection.span),
                (&connection.b, connection.span),
            ]
        }) {
            if let Err(error) = extents.validate(endpoint) {
                self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
                    "ET009",
                    format!("connect endpoint `{endpoint}`: {error}"),
                    "invalid connection endpoint",
                    span,
                ));
            }
        }
    }

    /// Mint one deterministic identity for each resolved nominal-type/shape pair.
    ///
    /// This is deliberately the final typecheck transition: equation checking
    /// still addresses the nominal `TypeTable`, while successful consumers see
    /// only concrete effective identities.
    fn finalize_effective_types(&mut self, overlay: &mut InstanceOverlay, type_table: &TypeTable) {
        overlay.effective_types.clear();
        overlay.enumeration_types.clear();
        let mut interned = HashMap::<EffectiveType, TypeId>::new();
        let mut catalog = rumoca_ir_ast::AstIndexMap::<TypeId, EffectiveType>::default();
        let mut assignments = Vec::with_capacity(overlay.components.len());
        let nominal_type_count = type_table.len();

        for (instance_id, data) in &overlay.components {
            let canonical_type = overlay
                .type_roots
                .get(&data.type_id)
                .copied()
                .unwrap_or(data.type_id);
            let effective =
                match EffectiveType::new(data.type_id, canonical_type, data.dims.clone()) {
                    Ok(effective) => effective,
                    Err(error) => {
                        self.emit_effective_type_error(data, error.to_string());
                        return;
                    }
                };
            let Some(effective_id) =
                intern_effective_type(effective, nominal_type_count, &mut interned, &mut catalog)
            else {
                self.emit_effective_type_error(
                    data,
                    "the effective type identity arena exceeded the u32 domain",
                );
                return;
            };
            assignments.push((*instance_id, effective_id));
            let Some(Type::Enumeration(enumeration)) = type_table.get(canonical_type) else {
                continue;
            };
            if !self.valid_enumeration_domain(data, enumeration) {
                return;
            }
            overlay.enumeration_types.insert(effective_id);
        }

        for (instance_id, effective_id) in assignments {
            let data = overlay
                .components
                .get_mut(&instance_id)
                .expect("effective type input came from this overlay");
            data.type_id = effective_id;
            let canonical_type = catalog[&effective_id].canonical_type();
            overlay.type_roots.insert(effective_id, canonical_type);
        }
        overlay.effective_types = catalog;
    }

    fn valid_enumeration_domain(
        &mut self,
        data: &rumoca_ir_ast::InstanceData,
        enumeration: &EnumerationType,
    ) -> bool {
        let Some(literals) = &enumeration.literals else {
            self.emit_effective_type_error(
                data,
                "enumeration(:) requires a concrete redeclaration",
            );
            return false;
        };
        if literals.is_empty() && !data.dims.contains(&0) {
            self.emit_effective_type_error(
                data,
                "non-empty component has no value in enumeration()",
            );
            return false;
        }
        true
    }

    fn emit_effective_type_error(
        &mut self,
        data: &rumoca_ir_ast::InstanceData,
        reason: impl Into<String>,
    ) {
        let Some(span) =
            self.diagnostic_location_span(&data.source_location, "effective type identity")
        else {
            return;
        };
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET000",
            format!(
                "cannot construct the effective type of `{}`: {}",
                data.qualified_name.to_flat_string(),
                reason.into()
            ),
            "concrete component type declared here",
            span,
        ));
    }

    fn initialize_instanced_context(&mut self, tree: &ClassTree) -> Option<TypeTable> {
        self.source_map = tree.source_map.clone();
        self.def_qualified_names = tree
            .def_map
            .iter()
            .map(|(def_id, name)| (*def_id, name.clone()))
            .collect();
        self.populate_nominal_class_context(tree);
        self.populate_operator_record_capabilities(tree);
        self.function_signatures = function_signatures::build_function_signatures(tree);
        self.call_type_overrides = function_signatures::CallTypeOverridesMemo::default();
        self.eval_ctx = rumoca_eval_ast::eval::TypeCheckEvalContext::new();
        self.eval_ctx.declared_constants = rumoca_ir_ast::DeclaredConstants::from_tree(tree);
        let (type_table, type_ids_by_def_id) = match self.build_type_context(tree) {
            Ok(context) => context,
            Err(error) => {
                self.emit_typecheck_error(*error);
                return None;
            }
        };
        self.type_ids_by_def_id = type_ids_by_def_id;
        self.rebuild_type_roots(tree, &type_table);
        self.index_resolved_declarations(tree, &type_table);
        self.component_modifier_targets = modifier_targets::build_component_modifier_targets(tree);
        Some(type_table)
    }

    fn initialize_instanced_modifier_member_types(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        model_name: &str,
        type_table: &TypeTable,
    ) -> bool {
        self.record_interfaces = crate::record_interfaces::build_record_interfaces(
            tree,
            type_table,
            &self.type_ids_by_def_id,
        );
        let root_def_ids =
            self.instanced_modifier_member_type_roots(tree, overlay, model_name, type_table);
        self.component_modifier_member_types =
            match modifier_targets::build_component_modifier_member_types_for_def_ids(
                tree,
                type_table,
                &self.type_ids_by_def_id,
                &self.source_map,
                root_def_ids,
            ) {
                Ok(member_types) => member_types,
                Err(error) => {
                    self.emit_typecheck_error(*error);
                    return false;
                }
            };
        true
    }

    fn instanced_modifier_member_type_roots(
        &self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        model_name: &str,
        type_table: &TypeTable,
    ) -> HashSet<DefId> {
        let mut roots = HashSet::new();
        if let Some(class) = tree.get_class_by_qualified_name(model_name)
            && let Some(def_id) = class.def_id
        {
            roots.insert(def_id);
        }
        for data in overlay.components.values() {
            if let Some(def_id) = data.type_def_id {
                roots.insert(def_id);
            }
            let root_type = self.resolve_type_root(type_table, data.type_id);
            if let Some(Type::Class(class_type)) = type_table.get(root_type) {
                roots.insert(class_type.def_id);
            }
        }
        self.expand_component_type_root_closure(tree, type_table, &mut roots);
        roots
    }

    pub(crate) fn expand_component_type_root_closure(
        &self,
        tree: &ClassTree,
        type_table: &TypeTable,
        roots: &mut HashSet<DefId>,
    ) {
        let mut pending = roots.iter().copied().collect::<Vec<_>>();
        while let Some(def_id) = pending.pop() {
            let Some(class) = tree.get_class_by_def_id(def_id) else {
                continue;
            };
            for extend in &class.extends {
                queue_new_type_root(extend.base_def_id, roots, &mut pending);
            }
            for component in class.components.values() {
                let type_name = component.type_name.to_string();
                let type_id = self.resolve_type_name(&type_name, component.type_def_id, type_table);
                let root_type = self.resolve_type_root(type_table, type_id);
                let component_def_id = match type_table.get(root_type) {
                    Some(Type::Class(class_type)) => Some(class_type.def_id),
                    _ => None,
                };
                queue_new_type_root(component_def_id, roots, &mut pending);
            }
            for nested in class.classes.values() {
                queue_new_type_root(nested.def_id, roots, &mut pending);
            }
        }
    }

    /// An Integer package constant a component's class reads by its short name
    /// (`nX` in `Medium.BaseProperties medium`) takes the value of the package that
    /// instance imports it from (Instantiate's resolved imports: the package
    /// an alias selects, with its extends modifiers, MLS 3.7 sections 7.1,
    /// 7.3), recorded under the component's scope. Without it, the read
    /// falls back to the declaring package's binding (`PartialMedium.nX`).
    /// A value the scope already holds (a member of the same name) is kept.
    fn collect_instance_package_constant_imports(&mut self, overlay: &InstanceOverlay) {
        let imported: Vec<(String, i64)> = overlay
            .classes
            .values()
            .filter(|class_instance| class_instance.owner_component_id.is_some())
            .map(|class_instance| {
                let scope = class_instance
                    .qualified_name
                    .to_component_path()
                    .to_flat_string();
                (scope, &class_instance.resolved_imports)
            })
            .filter(|(scope, _)| !scope.is_empty())
            .flat_map(|(scope, imports)| {
                imports
                    .iter()
                    .filter_map(|(short_name, target)| {
                        let value = *self.eval_ctx.integers.get(target.as_str())?;
                        Some((format!("{scope}.{short_name}"), value))
                    })
                    .collect::<Vec<_>>()
            })
            .collect();
        for (scoped, value) in imported {
            if !self.eval_ctx.integers.contains_key(scoped.as_str()) {
                self.eval_ctx.add_integer(&scoped, value);
            }
        }
    }

    fn collect_overlay_eval_values(&mut self, overlay: &InstanceOverlay) {
        // Uses scope-aware evaluation so `nout = max(size(deltaq,1))` in component
        // `kinematicPTP` can resolve `deltaq` as `kinematicPTP.deltaq`.
        for instance_data in overlay.components.values() {
            let path = instance_data.qualified_name.to_component_path();
            let name = path.to_flat_string();
            let Some((binding_scope, start_scope)) = self.instance_value_scope_names(instance_data)
            else {
                continue;
            };

            if let Some(ref binding) = instance_data.binding
                && let Some(value) = rumoca_eval_ast::eval::eval_integer_with_scope(
                    binding,
                    &self.eval_ctx,
                    &binding_scope,
                )
            {
                self.eval_ctx.add_integer(&name, value);
            } else if let Some(ref start) = instance_data.start
                && let Some(value) = rumoca_eval_ast::eval::eval_integer_with_scope(
                    start,
                    &self.eval_ctx,
                    &start_scope,
                )
            {
                self.eval_ctx.add_integer(&name, value);
            }

            if let Some(ref binding) = instance_data.binding
                && let Some(value) = rumoca_eval_ast::eval::eval_boolean_with_scope(
                    binding,
                    &self.eval_ctx,
                    &binding_scope,
                )
            {
                self.eval_ctx.booleans.insert(name.clone(), value);
            } else if let Some(ref start) = instance_data.start
                && let Some(value) = rumoca_eval_ast::eval::eval_boolean_with_scope(
                    start,
                    &self.eval_ctx,
                    &start_scope,
                )
            {
                self.eval_ctx.booleans.insert(name.clone(), value);
            }

            if let Some(ref binding) = instance_data.binding
                && let Some(value) = rumoca_eval_ast::eval::eval_real_with_scope(
                    binding,
                    &self.eval_ctx,
                    &binding_scope,
                )
            {
                self.eval_ctx.reals.insert(name.clone(), value);
            } else if let Some(ref start) = instance_data.start
                && let Some(value) =
                    rumoca_eval_ast::eval::eval_real_with_scope(start, &self.eval_ctx, &start_scope)
            {
                self.eval_ctx.reals.insert(name.clone(), value);
            }

            if let Some(ref binding) = instance_data.binding
                && let Some(value) = rumoca_eval_ast::eval::eval_enum_with_scope(
                    binding,
                    &self.eval_ctx,
                    &binding_scope,
                )
            {
                self.eval_ctx.enums.insert(name.clone(), value);
            } else if let Some(ref start) = instance_data.start
                && let Some(value) =
                    rumoca_eval_ast::eval::eval_enum_with_scope(start, &self.eval_ctx, &start_scope)
            {
                self.eval_ctx.enums.insert(name.clone(), value);
            }

            if !instance_data.dims.is_empty() {
                self.eval_ctx.add_dimensions(
                    &name,
                    instance_data.dims.iter().map(|&d| d as usize).collect(),
                );
            }
        }
    }

    fn collect_instanced_eval_constants(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        model_name: &str,
    ) -> bool {
        if let Err(error) = self.collect_enum_sizes(tree) {
            self.emit_typecheck_error(*error);
            return false;
        }
        Self::collect_model_extends_redeclare_constants(tree, model_name, &mut self.eval_ctx);
        Self::collect_nested_class_constants(tree, model_name, &mut self.eval_ctx);
        Self::collect_model_extends_redeclare_constants(tree, model_name, &mut self.eval_ctx);
        Self::collect_component_type_nested_constants(tree, overlay, &mut self.eval_ctx);
        Self::collect_function_defs(tree, &mut self.eval_ctx);
        Self::collect_instance_class_override_constants(tree, overlay, &mut self.eval_ctx);
        self.expose_constants_through_enclosing_packages(tree, overlay, model_name);
        true
    }

    /// Read each enclosing package's extends-modified constants as that package
    /// exposes them (MLS 7.2): the packages enclosing the component types first,
    /// the model's own enclosing package last so it takes precedence.
    fn expose_constants_through_enclosing_packages(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        model_name: &str,
    ) {
        let mut type_names: Vec<&str> = overlay
            .components
            .values()
            .filter_map(|data| tree.def_map.get(&data.type_def_id?).map(String::as_str))
            .collect();
        type_names.sort_unstable();
        type_names.dedup();
        for name in type_names.into_iter().chain([model_name]) {
            let Some(package) = tree
                .enclosing_class_names_of(name)
                .next()
                .and_then(|enclosing| tree.get_class_by_qualified_name(enclosing))
            else {
                continue;
            };
            self.eval_ctx.declared_constants =
                self.eval_ctx.declared_constants.exposed_by(tree, package);
        }
    }

    /// Check equation compatibility for a specific instanced model.
    fn check_instanced_equations(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        model_name: &str,
        type_table: &TypeTable,
    ) {
        let model_class = tree.get_class_by_qualified_name(model_name).or_else(|| {
            tree.get_class_by_qualified_name(crate::path_utils::class_name_leaf(model_name))
        });
        let Some(model_class) = model_class else {
            return;
        };

        let previous_declarations = std::mem::take(&mut self.current_declaration_semantics);
        let previous_semantics = std::mem::take(&mut self.current_instance_semantics);
        let prev_instance_scope = self.current_instance_scope.take();
        let previous_class_instance_id = self.current_class_instance_id.take();
        let prev_instance_domain_shape = std::mem::take(&mut self.current_instance_domain_shape);
        self.current_instance_semantics =
            InstanceSemanticScope::for_typecheck(overlay, self, type_table);

        if overlay.classes.is_empty() {
            self.check_declaration_only_overlay(tree, overlay, model_class, model_name, type_table);
        } else {
            let mut checked_declarations = HashSet::new();
            for class_data in overlay.classes.values() {
                self.check_instanced_class_instance(
                    tree,
                    overlay,
                    class_data,
                    type_table,
                    &mut checked_declarations,
                );
            }
        }
        self.check_instanced_bindings(tree, overlay, type_table);

        self.current_declaration_semantics = previous_declarations;
        self.current_instance_semantics = previous_semantics;
        self.current_instance_scope = prev_instance_scope;
        self.current_class_instance_id = previous_class_instance_id;
        self.current_instance_domain_shape = prev_instance_domain_shape;
    }

    fn check_instanced_class_instance(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        class_data: &rumoca_ir_ast::ClassInstanceData,
        type_table: &TypeTable,
        checked_declarations: &mut HashSet<(DefId, ComponentPath)>,
    ) {
        let instance_scope = class_data.qualified_name.to_component_path();
        let previous_scope = self.current_instance_scope.replace(instance_scope.clone());
        let previous_class_instance_id = self
            .current_class_instance_id
            .replace(class_data.instance_id);
        let previous_domain = std::mem::take(&mut self.current_instance_domain_shape);
        let previous_call_type_overrides = std::mem::take(&mut self.current_call_type_overrides);
        self.current_instance_domain_shape = overlay
            .components
            .values()
            .find(|data| data.qualified_name == class_data.qualified_name)
            .map(|data| data.dims.iter().map(|dim| *dim as usize).collect())
            .unwrap_or_default();
        self.current_call_type_overrides = class_data
            .class_def_id
            .map(|class_def_id| {
                self.call_type_overrides
                    .get(tree, class_def_id, Some(&class_data.class_overrides))
            })
            .unwrap_or_default();

        if let Some(class) = class_data
            .class_def_id
            .and_then(|class_def_id| tree.get_class_by_def_id(class_def_id))
        {
            self.check_instanced_class_declarations_and_bases(
                tree,
                class,
                class_data.instance_id,
                &instance_scope,
                type_table,
                checked_declarations,
            );
        }
        if let Some(endpoints) = overlay.connection_selections.get(&class_data.instance_id) {
            for endpoint in endpoints {
                let domains = self.component_subscript_domains(endpoint, type_table);
                crate::typechecker::traversal_adapter::walk_endpoint_subscripts(
                    self, endpoint, &domains, type_table,
                );
            }
        }
        self.check_instanced_class_body(class_data, type_table);

        self.current_instance_scope = previous_scope;
        self.current_class_instance_id = previous_class_instance_id;
        self.current_instance_domain_shape = previous_domain;
        self.current_call_type_overrides = previous_call_type_overrides;
    }

    fn check_instanced_class_body(
        &mut self,
        class_data: &rumoca_ir_ast::ClassInstanceData,
        type_table: &TypeTable,
    ) {
        for equation in &class_data.equations {
            walk_equation(self, &equation.equation, type_table);
        }
        for equation in &class_data.initial_equations {
            walk_equation(self, &equation.equation, type_table);
        }
        self.check_instanced_statement_sections(&class_data.algorithms, type_table);
        self.check_instanced_statement_sections(&class_data.initial_algorithms, type_table);
    }

    fn check_instanced_statement_sections(
        &mut self,
        sections: &[Vec<rumoca_ir_ast::InstanceStatement>],
        type_table: &TypeTable,
    ) {
        for statements in sections {
            for statement in statements {
                walk_statement(self, &statement.statement, type_table);
            }
        }
    }

    /// Some focused unit/API callers provide only component overlay rows and
    /// intentionally omit the instantiated class IR. Keep that reduced input
    /// useful, while production compilation always consumes the authoritative
    /// `overlay.classes` bodies above.
    fn check_declaration_only_overlay(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        model_class: &ClassDef,
        model_name: &str,
        type_table: &TypeTable,
    ) {
        let mut checked_instances = HashSet::new();
        let model_scope = ComponentPath::from_flat_path(model_name);
        self.check_declaration_body_and_bases(
            tree,
            model_class,
            &model_scope,
            type_table,
            &mut checked_instances,
        );

        for data in overlay
            .components
            .values()
            .filter(|data| !data.is_primitive)
        {
            let root_type = self.resolve_type_root(type_table, data.type_id);
            let Some(Type::Class(class_type)) = type_table.get(root_type) else {
                continue;
            };
            let Some(class) = tree.get_class_by_def_id(class_type.def_id) else {
                continue;
            };
            self.check_declaration_body_and_bases(
                tree,
                class,
                &data.qualified_name.to_component_path(),
                type_table,
                &mut checked_instances,
            );
        }
    }

    fn check_declaration_body_and_bases(
        &mut self,
        tree: &ClassTree,
        class: &ClassDef,
        instance_scope: &ComponentPath,
        type_table: &TypeTable,
        checked_instances: &mut HashSet<(DefId, ComponentPath)>,
    ) {
        let Some(class_def_id) = class.def_id else {
            return;
        };
        if !checked_instances.insert((class_def_id, instance_scope.clone())) {
            return;
        }
        for extend in &class.extends {
            let Some(base_def_id) = extend.base_def_id else {
                continue;
            };
            if let Some(base) = tree.get_class_by_def_id(base_def_id) {
                self.check_declaration_body_and_bases(
                    tree,
                    base,
                    instance_scope,
                    type_table,
                    checked_instances,
                );
            }
        }

        let previous_scope = self.current_instance_scope.replace(instance_scope.clone());
        let previous_call_type_overrides = std::mem::take(&mut self.current_call_type_overrides);
        self.current_call_type_overrides = self.call_type_overrides.get(tree, class_def_id, None);
        self.check_instanced_class_declaration(class, None, type_table);
        walk_equations(self, &class.equations, type_table);
        walk_equations(self, &class.initial_equations, type_table);
        for statements in &class.algorithms {
            walk_statements(self, statements, type_table);
        }
        for statements in &class.initial_algorithms {
            walk_statements(self, statements, type_table);
        }
        self.current_instance_scope = previous_scope;
        self.current_call_type_overrides = previous_call_type_overrides;
    }

    fn check_instanced_class_declarations_and_bases(
        &mut self,
        tree: &ClassTree,
        class: &ClassDef,
        class_instance_id: InstanceId,
        instance_scope: &ComponentPath,
        type_table: &TypeTable,
        checked_instances: &mut HashSet<(DefId, ComponentPath)>,
    ) {
        let Some(class_def_id) = class.def_id else {
            return;
        };
        if !checked_instances.insert((class_def_id, instance_scope.clone())) {
            return;
        }

        for extend in &class.extends {
            let Some(base_def_id) = extend.base_def_id else {
                continue;
            };
            if let Some(base) = tree.get_class_by_def_id(base_def_id) {
                self.check_instanced_class_declarations_and_bases(
                    tree,
                    base,
                    class_instance_id,
                    instance_scope,
                    type_table,
                    checked_instances,
                );
            }
        }

        self.check_instanced_class_declaration(class, Some(class_instance_id), type_table);
    }

    pub(crate) fn check_instanced_class_declaration(
        &mut self,
        class: &ClassDef,
        class_instance_id: Option<InstanceId>,
        type_table: &TypeTable,
    ) {
        for component in class.components.values() {
            let Some(def_id) = component.def_id else {
                continue;
            };
            let Some(type_id) =
                self.instanced_declaration_type(component, class_instance_id, type_table)
            else {
                continue;
            };
            self.current_declaration_semantics.insert(
                def_id,
                ComponentSemantics::from_declaration_with_type(component, type_id),
            );
        }
        for (name, component) in &class.components {
            let Some(type_id) =
                self.instanced_declaration_type(component, class_instance_id, type_table)
            else {
                continue;
            };
            self.validate_component_modifier_names(name, component, type_table, type_id);
        }
        self.check_component_modifier_types_in_class(class, type_table);
        self.validate_variability_constraints(class);
    }

    fn instanced_declaration_type(
        &mut self,
        component: &Component,
        class_instance_id: Option<InstanceId>,
        type_table: &TypeTable,
    ) -> Option<TypeId> {
        if let (Some(class_instance_id), Some(def_id)) = (class_instance_id, component.def_id) {
            match self
                .current_instance_semantics
                .lookup_declaration(class_instance_id, def_id)
            {
                SemanticLookup::Found(semantics) => return Some(semantics.type_id),
                SemanticLookup::Ambiguous => {
                    self.emit_ambiguous_occurrence_type(component, def_id);
                    return None;
                }
                SemanticLookup::Missing => {}
            }
            if component.type_def_id.is_none()
                && component.type_name.name.len() > 1
                && component.type_name.def_id.is_some()
            {
                return None;
            }
        }
        Some(self.resolve_type_name(
            &component.type_name.to_string(),
            component.type_def_id,
            type_table,
        ))
    }

    fn emit_ambiguous_occurrence_type(&mut self, component: &Component, def_id: DefId) {
        let Some(span) = self
            .diagnostic_location_span(&component.location, "ambiguous occurrence type identity")
        else {
            return;
        };
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET000",
            format!(
                "component declaration {:?} has heterogeneous types in one instance",
                def_id
            ),
            "component declaration has conflicting occurrence types",
            span,
        ));
    }

    fn check_instanced_bindings(
        &mut self,
        tree: &ClassTree,
        overlay: &InstanceOverlay,
        type_table: &TypeTable,
    ) {
        // Each class instance's path, derived once. Two instances of one path
        // keep the answers they had: the instance id is the last one's, the
        // call type overrides come from the first one's class.
        let mut class_instances_by_path = HashMap::with_capacity(overlay.classes.len());
        let mut first_class_by_path = HashMap::with_capacity(overlay.classes.len());
        for (&id, class_data) in &overlay.classes {
            let path = class_data.qualified_name.to_component_path();
            first_class_by_path
                .entry(path.clone())
                .or_insert(class_data);
            class_instances_by_path.insert(path, id);
        }
        for data in overlay.components.values() {
            let Some(binding) = data.binding.as_ref() else {
                continue;
            };
            // A modification-derived binding carries two intentional forms:
            // `binding` is the resolved semantic value used by later IR stages,
            // while `binding_source` is the expression as written in its
            // lexical source scope. Type checking must keep expression and
            // scope paired; checking a resolved outer value in the inner
            // source scope can capture a same-named scalar component.
            let binding_to_check = if data.binding_from_modification {
                data.binding_source.as_ref().unwrap_or(binding)
            } else {
                binding
            };
            // MLS §7.2.4: a modification binding is evaluated in the lexical
            // scope where the modifier was written, not in the modified
            // component's scope. Instantiation records that source scope so
            // type lookup cannot accidentally capture a same-named nested
            // component (for example `stack(stackData=stackData)`).
            let binding_scope = match self.instance_binding_scope(data) {
                Ok(scope) => scope,
                Err(fault) => {
                    self.emit_unknown_scope(data, fault);
                    continue;
                }
            };
            let previous_scope =
                std::mem::replace(&mut self.current_instance_scope, binding_scope.clone());
            // The binding's references resolve against the class instance of
            // the scope the modifier was written in, not the modified
            // component's owner: `ht(states = {medium.state})` names `medium`
            // of the enclosing instance, whose members carry that instance's
            // redeclared types.
            let binding_class_instance_id = if data.binding_from_modification {
                binding_scope
                    .as_ref()
                    .and_then(|scope| class_instances_by_path.get(scope).copied())
                    .or(data.owner_class_id)
            } else {
                data.owner_class_id
            };
            let previous_class_instance_id = std::mem::replace(
                &mut self.current_class_instance_id,
                binding_class_instance_id,
            );
            let previous_call_type_overrides =
                std::mem::take(&mut self.current_call_type_overrides);
            self.current_call_type_overrides = call_type_overrides_for_instance_scope(
                tree,
                &mut self.call_type_overrides,
                &first_class_by_path,
                &self.current_instance_scope,
            );
            self.check_binding_expression(
                data.type_id,
                binding_to_check,
                &data.source_location,
                type_table,
            );
            self.current_instance_scope = previous_scope;
            self.current_class_instance_id = previous_class_instance_id;
            self.current_call_type_overrides = previous_call_type_overrides;
        }
    }
}

fn allocate_effective_type_id(nominal_type_count: usize, effective_count: usize) -> Option<TypeId> {
    let index = nominal_type_count.checked_add(effective_count)?;
    let index = u32::try_from(index).ok()?;
    (index != TypeId::UNKNOWN.index()).then(|| TypeId::new(index))
}

fn intern_effective_type(
    effective: EffectiveType,
    nominal_type_count: usize,
    interned: &mut HashMap<EffectiveType, TypeId>,
    catalog: &mut rumoca_ir_ast::AstIndexMap<TypeId, EffectiveType>,
) -> Option<TypeId> {
    if let Some(id) = interned.get(&effective) {
        return Some(*id);
    }
    let id = allocate_effective_type_id(nominal_type_count, catalog.len())?;
    interned.insert(effective.clone(), id);
    catalog.insert(id, effective);
    Some(id)
}

pub(super) fn overlay_component_type_specializations(
    tree: &ClassTree,
    memo: &mut function_signatures::CallTypeOverridesMemo,
    overlay: &InstanceOverlay,
) -> HashMap<ComponentPath, function_signatures::CallTypeOverrides> {
    overlay
        .classes
        .values()
        .filter(|class_data| !class_data.class_overrides.is_empty())
        .filter_map(|class_data| {
            let class_def_id = class_data.class_def_id?;
            let overrides = memo.get(tree, class_def_id, Some(&class_data.class_overrides));
            Some((class_data.qualified_name.to_component_path(), overrides))
        })
        .collect()
}

pub(super) fn specialized_instance_type_def_id(
    data: &rumoca_ir_ast::InstanceData,
    specializations: &HashMap<ComponentPath, function_signatures::CallTypeOverrides>,
) -> Option<DefId> {
    let declaration_type = data.type_def_id?;
    let alias = data.type_reference_root_def_id?;
    let mut scope = data.qualified_name.to_component_path().parent();
    while let Some(current) = scope {
        if let Some(overrides) = specializations.get(&current)
            && let Some(effective) =
                overrides.specialized_declared_type_by_alias_def_id(alias, declaration_type)
        {
            return Some(effective);
        }
        scope = current.parent();
    }
    None
}

/// The call type overrides of the nearest enclosing scope of `scope` that is
/// a class instance's path, from the first class instance of that path; none
/// when that instance has no class definition.
fn call_type_overrides_for_instance_scope(
    tree: &ClassTree,
    memo: &mut function_signatures::CallTypeOverridesMemo,
    first_class_by_path: &HashMap<ComponentPath, &rumoca_ir_ast::ClassInstanceData>,
    scope: &Option<ComponentPath>,
) -> function_signatures::CallTypeOverrides {
    let Some(scope) = scope else {
        return function_signatures::CallTypeOverrides::default();
    };
    let mut candidate = Some(scope.clone());
    while let Some(path) = candidate {
        if let Some(class_data) = first_class_by_path.get(&path)
            && let Some(class_def_id) = class_data.class_def_id
        {
            return memo.get(tree, class_def_id, Some(&class_data.class_overrides));
        }
        candidate = path.parent();
    }
    function_signatures::CallTypeOverrides::default()
}

fn queue_new_type_root(
    candidate: Option<DefId>,
    roots: &mut HashSet<DefId>,
    pending: &mut Vec<DefId>,
) {
    let Some(def_id) = candidate else {
        return;
    };
    if roots.insert(def_id) {
        pending.push(def_id);
    }
}
