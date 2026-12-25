//! Component instance lowering: primitive components become flat variables
//! and record components become flat record instances, with override rewriting
//! applied to their modifier expressions.

use super::*;

/// Process a component instance to create a flat variable.
///
/// Only primitive types (Real, Integer, Boolean, String) become flat variables.
/// Class types (connectors, models, records) are containers and are skipped.
pub(crate) struct ComponentInstanceProcess<'a, 'tree> {
    pub(crate) flat: &'a mut Model,
    pub(crate) instance_data: &'a rumoca_ir_ast::InstanceData,
    pub(crate) effective_type_id: rumoca_core::TypeId,
    pub(crate) canonical_type_id: rumoca_core::TypeId,
    pub(crate) component_override_map: &'a ComponentOverrideMap,
    pub(crate) tree: &'a rumoca_ir_ast::ClassTree,
    pub(crate) class_index: &'a rumoca_ir_ast::ClassDefIndex<'tree>,
    pub(crate) import_cache: &'a mut ImportCaches,
    pub(crate) scope_index: &'a OverlayScopeIndex<'a>,
    pub(crate) component_members: &'a component_member_scope::ComponentMemberScopes,
    pub(crate) function_types: functions::FunctionTypeCatalog<'a>,
    /// The shared record calls made so far, across every component.
    pub(crate) shared_calls: &'a mut crate::shared_calls::SharedCalls,
}

/// Class-body occurrence that scopes the references in a modifier binding
/// (MLS §7.2.4).
///
/// A modification's right-hand side is written in the *modifier's* class body,
/// not in the body of the component it modifies: `stateGraphRoot(suspend =
/// anyTrue(suspend.reset))` names the `suspend` that the enclosing class owns.
/// `variables::qualify_variable_binding` already spells such a binding with the
/// modifier's instance path (`InstanceData::binding_source_scope`), so the
/// occurrence identity carried alongside that spelling must be the class body
/// standing at the same path — the declaring component's own body owns none of
/// what the modifier named.
///
/// Accepted: a variable whose binding did not come from a modification (answers
/// `None`, leaving the declaring body as the scope, which is where a
/// declaration binding is written); and a modifier binding whose recorded scope
/// is an instantiated class body, including the root model's empty path.
/// Rejected: a modifier binding whose recorded scope names no class body, which
/// would otherwise scope the reference to a body that cannot contain it.
/// A modifier binding with no recorded scope at all is already rejected by
/// `variables::qualify_variable_binding`, which needs the same scope to spell
/// the reference.
fn modifier_binding_scope(
    instance_data: &rumoca_ir_ast::InstanceData,
    scope_index: &OverlayScopeIndex<'_>,
    source_span: rumoca_core::Span,
) -> Result<Option<rumoca_core::InstanceId>, FlattenError> {
    if !instance_data.binding_from_modification {
        return Ok(None);
    }
    let Some(scope) = instance_data.binding_scope() else {
        return Ok(None);
    };
    let scope = scope_index.scope(scope)?;
    scope_index
        .class_occurrence(scope)
        .map(Some)
        .ok_or_else(|| {
            FlattenError::missing_source_scope(
                instance_data.qualified_name.to_flat_string(),
                format!(
                    "modifier binding written in `{}`",
                    scope.path().to_flat_string()
                ),
                source_span,
            )
        })
}

/// The class occurrence an attribute modifier of this component was written
/// in (MLS 3.7 §7.2: a modification's expression is resolved where the
/// modification is written, so `port_a(m_flow(min = if allowFlowReversal
/// ...))` in a two-port reads the two-port's `allowFlowReversal`). `None`
/// for an attribute written in the component's own declaration, or in a
/// class that has no instantiated occurrence (a short type definition such as
/// `type T = Real(min = 0)`), whose names were already resolved to constants;
/// those keep the declaring class's scope.
fn attribute_source_scope(
    instance_data: &rumoca_ir_ast::InstanceData,
    attribute: &str,
    scope_index: &OverlayScopeIndex<'_>,
) -> Result<Option<rumoca_core::InstanceId>, FlattenError> {
    let Some(scope) = instance_data.attribute_scope(attribute) else {
        return Ok(None);
    };
    Ok(scope_index.class_occurrence(scope_index.scope(scope)?))
}

/// Stamp each attribute expression of `flat_var` with the class occurrence its
/// modifier was written in, else the declaring class.
fn attach_attribute_scopes(
    flat_var: &mut rumoca_ir_flat::Variable,
    instance_data: &rumoca_ir_ast::InstanceData,
    scope_index: &OverlayScopeIndex<'_>,
    declaration_scope: rumoca_core::InstanceId,
) -> Result<(), FlattenError> {
    for (attribute, expression) in [
        ("start", &mut flat_var.start),
        ("min", &mut flat_var.min),
        ("max", &mut flat_var.max),
        ("nominal", &mut flat_var.nominal),
    ] {
        let Some(expression) = expression.as_mut() else {
            continue;
        };
        let scope = attribute_source_scope(instance_data, attribute, scope_index)?
            .unwrap_or(declaration_scope);
        attach_reference_scope(expression, scope)?;
    }
    Ok(())
}

pub(crate) fn process_component_instance(
    mut request: ComponentInstanceProcess<'_, '_>,
) -> Result<(), FlattenError> {
    // Skip if this is an empty path (root)
    let var_name = qualified_to_var_name(&request.instance_data.qualified_name);
    if var_name.as_str().is_empty() {
        return Ok(());
    }

    // Record fields are Flat variables; retain only their container's resolved
    // identity so downstream record equations can expand without name recovery.
    if !request.instance_data.is_primitive {
        return record_field_container(&mut request, var_name);
    }

    let import_context = variable_import_context_for_instance(
        request.instance_data,
        request.tree,
        request.class_index,
        request.import_cache,
        request.scope_index,
        request.component_override_map,
    )?;
    let declaration_scope = request
        .instance_data
        .owner_class_id
        .ok_or_else(|| FlattenError::internal("Flat variable has no instantiated class owner"))?;
    let binding_scope = modifier_binding_scope(
        request.instance_data,
        request.scope_index,
        variables::instance_source_span(request.instance_data, request.tree, "flat variable")?,
    )?
    .unwrap_or(declaration_scope);
    let instance_scope = request.instance_data.qualified_name.to_component_path();
    let receiver_scope = instance_scope
        .parent()
        .unwrap_or_else(rumoca_core::ComponentPath::root);
    let field_receiver = receiver_scope.to_flat_string();
    let mut shared_calls = crate::shared_calls::SharedCallSink {
        calls: request.shared_calls,
        entries: &mut request.flat.call_results,
        binding_scope,
        receiver_scope: field_receiver.clone(),
        field_path: instance_scope.clone(),
        created: Vec::new(),
    };
    let mut flat_var = variables::create_flat_variable(
        request.instance_data,
        request.effective_type_id,
        request.tree,
        request.class_index,
        &import_context,
        &mut shared_calls,
    )?;
    let created = shared_calls.created;
    if let Some(expression) = flat_var.binding.as_mut() {
        attach_reference_scope(expression, binding_scope)?;
    }
    attach_attribute_scopes(
        &mut flat_var,
        request.instance_data,
        request.scope_index,
        declaration_scope,
    )?;
    let (override_packages, override_functions) =
        override_context_for_component_path(&instance_scope, request.component_override_map);
    let rewrite_ctx = FunctionOverrideRewriteContext::new(
        request.tree,
        request.class_index,
        &override_packages,
        &override_functions,
    )
    .with_active_scope(receiver_scope)
    .with_component_member_scope(request.component_members)
    .with_component_overrides(request.component_override_map);
    rewrite_function_overrides_in_flat_variable(&mut flat_var, &rewrite_ctx)?;

    rewrite_created_calls(
        &mut request,
        &created,
        binding_scope,
        &field_receiver,
        &rewrite_ctx,
    )?;
    record_type_names(&mut request, &var_name)?;
    if request.instance_data.is_final {
        request
            .flat
            .variable_final_flags
            .insert(var_name.clone(), true);
    }
    request.flat.add_variable(var_name, flat_var);

    Ok(())
}

/// The output type name of a component's flat variable and, when the
/// declaration names a class, that declared class before short-class aliases
/// are resolved.
fn record_type_names(
    request: &mut ComponentInstanceProcess<'_, '_>,
    var_name: &rumoca_core::VarName,
) -> Result<(), FlattenError> {
    if let Some(type_name) = variables::declared_type_name(request.instance_data, request.tree) {
        request
            .flat
            .variable_declared_type_names
            .insert(var_name.clone(), type_name);
    }
    request.flat.variable_type_names.insert(
        var_name.clone(),
        variables::flat_output_type_name(
            request.instance_data,
            request.canonical_type_id,
            request.tree,
        )?,
    );
    Ok(())
}

/// Scope the shared calls this instance created like its binding, then apply
/// function overrides to them. A call made for the instance's own record uses
/// the instance's overrides; one a nested field created for its record uses
/// that record component's overrides.
fn rewrite_created_calls(
    request: &mut ComponentInstanceProcess<'_, '_>,
    created: &[rumoca_core::CallResultId],
    binding_scope: rumoca_core::InstanceId,
    field_receiver: &str,
    rewrite_ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    for id in created {
        if let Some(entry) = request.flat.call_results.get_mut(*id) {
            attach_reference_scope(&mut entry.call, binding_scope)?;
        }
    }
    for id in created {
        let Some(entry) = request.flat.call_results.get_mut(*id) else {
            continue;
        };
        if entry.record.as_str() == field_receiver {
            rewrite_function_overrides_in_expression_with_ctx(&mut entry.call, rewrite_ctx)?;
            continue;
        }
        // A nested field created its record's call: rewrite it with the
        // overrides of the record component the binding was written for.
        let owner = rumoca_core::ComponentPath::from_flat_path(entry.record.as_str());
        let (owner_packages, owner_functions) =
            override_context_for_component_path(&owner, request.component_override_map);
        let owner_ctx = FunctionOverrideRewriteContext::new(
            request.tree,
            request.class_index,
            &owner_packages,
            &owner_functions,
        )
        .with_active_scope(owner)
        .with_component_member_scope(request.component_members)
        .with_component_overrides(request.component_override_map);
        rewrite_function_overrides_in_expression_with_ctx(&mut entry.call, &owner_ctx)?;
    }
    Ok(())
}

/// Record a record component's resolved container identity and its record
/// type; its fields become Flat variables of their own.
fn record_field_container(
    request: &mut ComponentInstanceProcess<'_, '_>,
    var_name: rumoca_core::VarName,
) -> Result<(), FlattenError> {
    if let Some(record) = variables::create_record_instance(
        request.instance_data,
        request.tree,
        request.class_index,
        request.effective_type_id,
        request.canonical_type_id,
    )? {
        if !request.flat.record_types.contains_key(&record.type_def_id) {
            let record_type = variables::create_record_type(
                record.type_def_id,
                request.tree,
                request.class_index,
                request.function_types,
            )?;
            request
                .flat
                .record_types
                .insert(record.type_def_id, record_type);
        }
        request.flat.record_instances.insert(var_name, record);
    }
    Ok(())
}
