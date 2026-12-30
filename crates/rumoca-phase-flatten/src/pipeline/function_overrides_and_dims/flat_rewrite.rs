use super::*;
use crate::source_spans::required_location_span;

pub(crate) fn rewrite_function_overrides_in_when_equation_with_ctx(
    eq: &mut rumoca_ir_flat::WhenEquation,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    match eq {
        flat::WhenEquation::Assign { value, .. }
        | flat::WhenEquation::AssignElement { value, .. }
        | flat::WhenEquation::Reinit { value, .. } => {
            rewrite_function_overrides_in_expression_with_ctx(value, ctx)?;
        }
        flat::WhenEquation::Assert {
            condition,
            message,
            level,
            ..
        } => {
            rewrite_function_overrides_in_expression_with_ctx(condition, ctx)?;
            rewrite_function_overrides_in_expression_with_ctx(message, ctx)?;
            if let Some(level) = level {
                rewrite_function_overrides_in_expression_with_ctx(level, ctx)?;
            }
        }
        flat::WhenEquation::Terminate { message, .. } => {
            rewrite_function_overrides_in_expression_with_ctx(message, ctx)?;
        }
        flat::WhenEquation::Conditional {
            branches,
            else_branch,
            ..
        } => {
            for (condition, equations) in branches {
                rewrite_function_overrides_in_expression_with_ctx(condition, ctx)?;
                for nested_equation in equations {
                    rewrite_function_overrides_in_when_equation_with_ctx(nested_equation, ctx)?;
                }
            }
            if let Some(else_branch) = else_branch {
                for nested_equation in else_branch {
                    rewrite_function_overrides_in_when_equation_with_ctx(nested_equation, ctx)?;
                }
            }
        }
        flat::WhenEquation::Invoke { function, .. }
        | flat::WhenEquation::FunctionCallOutputs { function, .. } => {
            rewrite_function_overrides_in_expression_with_ctx(function, ctx)?;
        }
    }
    Ok(())
}

/// Scope of a flat when chain: the component path of the first variable it
/// assigns or reinitializes. When-chain equations belong to exactly one class
/// instance, so every target shares that instance's flat prefix; a chain with
/// no targeted variable rewrites under the root scope.
fn when_chain_scope_path(chain: &rumoca_ir_flat::WhenChain) -> ComponentPath {
    fn equation_target(eq: &rumoca_ir_flat::WhenEquation) -> Option<&rumoca_core::VarName> {
        match eq {
            flat::WhenEquation::Assign { target, .. } => Some(target),
            flat::WhenEquation::AssignElement { target, .. } => Some(target.var_name()),
            flat::WhenEquation::Reinit { state, .. } => Some(state),
            flat::WhenEquation::FunctionCallOutputs { outputs, .. } => outputs.first(),
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => branches
                .iter()
                .flat_map(|(_, equations)| equations.iter())
                .chain(else_branch.iter().flatten())
                .find_map(equation_target),
            flat::WhenEquation::Invoke { .. }
            | flat::WhenEquation::Assert { .. }
            | flat::WhenEquation::Terminate { .. } => None,
        }
    }
    chain
        .branches()
        .flat_map(|branch| branch.equations.iter())
        .find_map(equation_target)
        .map(|target| ComponentPath::from_flat_path(target.as_str()))
        .unwrap_or_else(ComponentPath::root)
}

fn rewrite_function_overrides_in_when_branch_with_ctx(
    branch: &mut rumoca_ir_flat::WhenBranch,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    rewrite_function_overrides_in_expression_with_ctx(&mut branch.condition, ctx)?;
    for equation in &mut branch.equations {
        rewrite_function_overrides_in_when_equation_with_ctx(equation, ctx)?;
    }
    Ok(())
}

pub(crate) fn rewrite_function_overrides_in_when_chain_with_ctx(
    chain: &mut rumoca_ir_flat::WhenChain,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    for branch in chain.branches_mut() {
        rewrite_function_overrides_in_when_branch_with_ctx(branch, ctx)?;
    }
    Ok(())
}

pub(crate) fn rewrite_function_overrides_in_statement_with_ctx(
    stmt: &mut rumoca_core::Statement,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    let mut rewriter = FunctionOverrideExpressionRewriter::new(ctx);
    *stmt = rewriter.rewrite_statement(stmt);
    rewriter.finish()
}

#[cfg(test)]
pub(crate) fn rewrite_function_overrides_in_expression(
    expr: &mut Expression,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    override_packages: &[OverrideTarget],
    override_functions: &OverrideFunctionMap,
) -> Result<(), FlattenError> {
    let ctx = FunctionOverrideRewriteContext::new(
        tree,
        class_index,
        override_packages,
        override_functions,
    );
    rewrite_function_overrides_in_expression_with_ctx(expr, &ctx)
}

pub(crate) fn rewrite_function_overrides_in_algorithm(
    algorithm: &mut Algorithm,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    for stmt in &mut algorithm.statements {
        rewrite_function_overrides_in_statement_with_ctx(stmt, ctx)?;
    }
    Ok(())
}

pub(crate) fn rewrite_function_overrides_in_flattened(
    flattened: &mut equations::FlattenedEquations,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    for equation in &mut flattened.equations {
        rewrite_function_overrides_in_expression_with_ctx(&mut equation.residual, ctx)?;
    }
    for family in &mut flattened.structured_equations {
        if let Some(template) = family.template.as_mut() {
            for expression in &mut template.body {
                rewrite_function_overrides_in_expression_with_ctx(expression, ctx)?;
            }
        }
    }
    for assert_eq in &mut flattened.assert_equations {
        rewrite_function_overrides_in_expression_with_ctx(&mut assert_eq.condition, ctx)?;
        rewrite_function_overrides_in_expression_with_ctx(&mut assert_eq.message, ctx)?;
        if let Some(level) = &mut assert_eq.level {
            rewrite_function_overrides_in_expression_with_ctx(level, ctx)?;
        }
    }
    for chain in &mut flattened.when_chains {
        rewrite_function_overrides_in_when_chain_with_ctx(chain, ctx)?;
    }
    Ok(())
}

pub(crate) fn rewrite_function_overrides_in_flat_variable(
    variable: &mut rumoca_ir_flat::Variable,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Result<(), FlattenError> {
    for expression in [
        &mut variable.binding,
        &mut variable.start,
        &mut variable.min,
        &mut variable.max,
        &mut variable.nominal,
    ]
    .into_iter()
    .flatten()
    {
        rewrite_function_overrides_in_expression_with_ctx(expression, ctx)?;
    }
    Ok(())
}

pub(super) fn flat_variable_needs_override_rewrite(variable: &rumoca_ir_flat::Variable) -> bool {
    variable.binding.is_some()
        || variable.start.is_some()
        || variable.min.is_some()
        || variable.max.is_some()
        || variable.nominal.is_some()
}

pub(crate) fn rewrite_function_overrides_in_flat_model(
    flat: &mut Model,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    component_override_map: &ComponentOverrideMap,
    component_members: &component_member_scope::ComponentMemberScopes,
) -> Result<(), FlattenError> {
    rewrite_function_overrides_in_flat_variables(
        flat,
        tree,
        class_index,
        component_override_map,
        component_members,
    )?;
    rewrite_function_overrides_in_equations(
        flat,
        tree,
        class_index,
        component_override_map,
        component_members,
    )?;
    let (override_packages, override_functions) =
        override_context_for_scope("", component_override_map);
    let root_ctx = FunctionOverrideRewriteContext::new(
        tree,
        class_index,
        &override_packages,
        &override_functions,
    )
    .with_component_member_scope(component_members)
    .with_component_overrides(component_override_map);
    for equation in &mut flat.initial_equations {
        rewrite_function_overrides_in_expression_with_ctx(&mut equation.residual, &root_ctx)?;
    }
    for family in &mut flat.initial_structured_equations {
        if let Some(template) = family.template.as_mut() {
            for expression in &mut template.body {
                rewrite_function_overrides_in_expression_with_ctx(expression, &root_ctx)?;
            }
        }
    }
    for assert_eq in &mut flat.assert_equations {
        rewrite_function_overrides_in_expression_with_ctx(&mut assert_eq.condition, &root_ctx)?;
        rewrite_function_overrides_in_expression_with_ctx(&mut assert_eq.message, &root_ctx)?;
        if let Some(level) = &mut assert_eq.level {
            rewrite_function_overrides_in_expression_with_ctx(level, &root_ctx)?;
        }
    }
    for assert_eq in &mut flat.initial_assert_equations {
        rewrite_function_overrides_in_expression_with_ctx(&mut assert_eq.condition, &root_ctx)?;
        rewrite_function_overrides_in_expression_with_ctx(&mut assert_eq.message, &root_ctx)?;
        if let Some(level) = &mut assert_eq.level {
            rewrite_function_overrides_in_expression_with_ctx(level, &root_ctx)?;
        }
    }
    for algorithm in &mut flat.algorithms {
        for stmt in &mut algorithm.statements {
            rewrite_function_overrides_in_statement_with_ctx(stmt, &root_ctx)?;
        }
    }
    for algorithm in &mut flat.initial_algorithms {
        for stmt in &mut algorithm.statements {
            rewrite_function_overrides_in_statement_with_ctx(stmt, &root_ctx)?;
        }
    }
    let mut when_contexts = rustc_hash::FxHashMap::<ComponentPath, OverrideContext>::default();
    for chain in &mut flat.when_chains {
        let scope_path = when_chain_scope_path(chain);
        let cache_key = override_context_cache_key(&scope_path, component_override_map);
        let (override_packages, override_functions) = when_contexts
            .entry(cache_key.clone())
            .or_insert_with_key(|scope| {
                override_context_for_component_path(scope, component_override_map)
            });
        let ctx = FunctionOverrideRewriteContext::new(
            tree,
            class_index,
            override_packages,
            override_functions,
        )
        .with_active_scope(scope_path.clone())
        .with_component_member_scope(component_members)
        .with_component_overrides(component_override_map);
        rewrite_function_overrides_in_when_chain_with_ctx(chain, &ctx)?;
    }
    rewrite_function_overrides_in_flat_functions(
        flat,
        tree,
        class_index,
        &override_packages,
        &override_functions,
    )?;
    Ok(())
}

fn rewrite_function_overrides_in_flat_variables(
    flat: &mut Model,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    component_override_map: &ComponentOverrideMap,
    component_members: &component_member_scope::ComponentMemberScopes,
) -> Result<(), FlattenError> {
    let mut contexts = rustc_hash::FxHashMap::<ComponentPath, OverrideContext>::default();
    for (name, variable) in &mut flat.variables {
        if !flat_variable_needs_override_rewrite(variable) {
            continue;
        }
        let scope_path = ComponentPath::from_flat_path(name.as_str());
        let cache_key = override_context_cache_key(&scope_path, component_override_map);
        let (override_packages, override_functions) = contexts
            .entry(cache_key.clone())
            .or_insert_with_key(|scope| {
                override_context_for_component_path(scope, component_override_map)
            });
        let active_scope = scope_path.parent().unwrap_or_else(|| cache_key.clone());
        let ctx = FunctionOverrideRewriteContext::new(
            tree,
            class_index,
            override_packages,
            override_functions,
        )
        .with_active_scope(active_scope)
        .with_component_member_scope(component_members)
        .with_component_overrides(component_override_map);
        rewrite_function_overrides_in_flat_variable(variable, &ctx)?;
    }
    // A shared call is read by fields of one record component, whose
    // overrides are the record's own (a field is primitive and adds none).
    for entry in flat.call_results.iter_mut() {
        let record_path = ComponentPath::from_flat_path(entry.record.as_str());
        let cache_key = override_context_cache_key(&record_path, component_override_map);
        let (override_packages, override_functions) =
            contexts.entry(cache_key).or_insert_with_key(|scope| {
                override_context_for_component_path(scope, component_override_map)
            });
        let ctx = FunctionOverrideRewriteContext::new(
            tree,
            class_index,
            override_packages,
            override_functions,
        )
        .with_active_scope(record_path)
        .with_component_member_scope(component_members)
        .with_component_overrides(component_override_map);
        rewrite_function_overrides_in_expression_with_ctx(&mut entry.call, &ctx)?;
    }
    Ok(())
}

fn rewrite_function_overrides_in_equations(
    flat: &mut Model,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    component_override_map: &ComponentOverrideMap,
    component_members: &component_member_scope::ComponentMemberScopes,
) -> Result<(), FlattenError> {
    let mut contexts = rustc_hash::FxHashMap::<ComponentPath, OverrideContext>::default();
    for equation in &mut flat.equations {
        let scope = equation
            .origin
            .binding_variable()
            .or_else(|| equation.origin.component_name())
            .unwrap_or("");
        let scope_path = ComponentPath::from_flat_path(scope);
        let cache_key = override_context_cache_key(&scope_path, component_override_map);
        let (override_packages, override_functions) = contexts
            .entry(cache_key.clone())
            .or_insert_with_key(|scope| {
                override_context_for_component_path(scope, component_override_map)
            });
        let ctx = FunctionOverrideRewriteContext::new(
            tree,
            class_index,
            override_packages,
            override_functions,
        )
        .with_active_scope(scope_path.clone())
        .with_component_member_scope(component_members)
        .with_component_overrides(component_override_map);
        rewrite_function_overrides_in_expression_with_ctx(&mut equation.residual, &ctx)?;
    }
    // A structured family's template is the canonical peer of its materialized
    // scalar rows. Apply the same exact, instance-scoped callable rewrite to
    // both representations so a compact consumer cannot observe the
    // pre-modification call signature after the scalar row has been rewritten.
    for family in &mut flat.structured_equations {
        let Some(template) = family.template.as_mut() else {
            continue;
        };
        let scope = family
            .origin
            .binding_variable()
            .or_else(|| family.origin.component_name())
            .unwrap_or("");
        let scope_path = ComponentPath::from_flat_path(scope);
        let cache_key = override_context_cache_key(&scope_path, component_override_map);
        let (override_packages, override_functions) = contexts
            .entry(cache_key.clone())
            .or_insert_with_key(|scope| {
                override_context_for_component_path(scope, component_override_map)
            });
        let ctx = FunctionOverrideRewriteContext::new(
            tree,
            class_index,
            override_packages,
            override_functions,
        )
        .with_active_scope(scope_path.clone())
        .with_component_member_scope(component_members)
        .with_component_overrides(component_override_map);
        for expression in &mut template.body {
            rewrite_function_overrides_in_expression_with_ctx(expression, &ctx)?;
        }
    }
    Ok(())
}

pub(crate) fn rewrite_function_extends_aliases_in_flat_functions(
    flat: &mut Model,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    for function in flat.functions.values_mut() {
        rewrite_function_extends_aliases_in_function(function, tree, class_index)?;
    }
    Ok(())
}

pub(super) fn rewrite_function_overrides_in_flat_functions(
    flat: &mut Model,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    active_override_packages: &[OverrideTarget],
    active_override_functions: &OverrideFunctionMap,
) -> Result<(), FlattenError> {
    for function in flat.functions.values_mut() {
        let mut override_packages = active_override_packages.to_vec();
        override_packages.extend(function_package_override_chain(
            function.name.as_str(),
            tree,
            class_index,
        )?);
        rewrite_function_overrides_in_function(
            function,
            tree,
            class_index,
            &override_packages,
            active_override_functions,
            None,
        )?;
    }
    Ok(())
}

pub(crate) fn rewrite_function_extends_aliases_in_function(
    function: &mut rumoca_core::Function,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    rewrite_function_in_selected_owners(function, tree, class_index, None)
}

pub(crate) fn rewrite_function_in_selected_owners(
    function: &mut rumoca_core::Function,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    selected: Option<&SelectedOwners>,
) -> Result<(), FlattenError> {
    let mut override_functions = OverrideFunctionMap::default();
    // Function algorithms are lowered directly from their declaration.
    // Resolve inherited slots against the collecting class before the first
    // override pass replaces them with their default implementation IDs.
    if let Some(owner) = function.def_id.and_then(|id| class_index.get(id)) {
        collect_extends_redeclare_aliases_for_class(
            tree,
            class_index,
            owner,
            function.name.as_str(),
            &mut override_functions,
        );
    }
    let body = SelectedOwners::for_body(selected, class_index, function, &mut override_functions)?;
    let override_packages =
        function_package_override_chain(function.name.as_str(), tree, class_index)?;
    rewrite_function_overrides_in_function(
        function,
        tree,
        class_index,
        &override_packages,
        &override_functions,
        body.as_ref().or(selected),
    )
}

pub(super) fn rewrite_function_overrides_in_function(
    function: &mut rumoca_core::Function,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    override_packages: &[OverrideTarget],
    override_functions: &OverrideFunctionMap,
    selected: Option<&SelectedOwners>,
) -> Result<(), FlattenError> {
    let lexical_package_def_id =
        function_lexical_package_def_id(function.name.as_str(), tree, class_index)?;
    let mut ctx = FunctionOverrideRewriteContext::new(
        tree,
        class_index,
        override_packages,
        override_functions,
    )
    .with_lexical_package_def_id(lexical_package_def_id)
    .with_local_def_ids(function_local_def_ids(function));
    ctx.selected_owners = selected;
    for param in function
        .inputs
        .iter_mut()
        .chain(function.outputs.iter_mut())
        .chain(function.locals.iter_mut())
    {
        if let Some(default_expr) = &mut param.default {
            rewrite_function_overrides_in_expression_with_ctx(default_expr, &ctx)?;
        }
    }
    for stmt in &mut function.body {
        rewrite_function_overrides_in_statement_with_ctx(stmt, &ctx)?;
    }
    rewrite_function_self_package_calls(function, tree, class_index)?;
    Ok(())
}

pub(super) fn rewrite_function_self_package_calls(
    function: &mut rumoca_core::Function,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    let chain = function_package_override_chain(function.name.as_str(), tree, class_index)?;
    let (package, outer) = match chain.into_iter().next() {
        Some(package) => (package, None),
        None => {
            match inherited_nested_package_exposure(function.name.as_str(), tree, class_index) {
                Some((package, outer)) => (package, Some(outer)),
                None => return Ok(()),
            }
        }
    };
    let ctx = FunctionSelfPackageRewriteContext {
        tree,
        class_index,
        caller_scope: format!("{}.{}", package.name, leaf_segment(function.name.as_str())),
        package,
        outer,
    };
    let mut rewriter = FunctionSelfPackageRewriter {
        ctx: &ctx,
        unselected: None,
    };
    for param in function
        .inputs
        .iter_mut()
        .chain(function.outputs.iter_mut())
        .chain(function.locals.iter_mut())
    {
        if let Some(default_expr) = &mut param.default {
            *default_expr = rewriter.rewrite_expression(default_expr);
        }
    }
    for stmt in &mut function.body {
        *stmt = rewriter.rewrite_statement(stmt);
    }
    match rewriter.unselected {
        Some((callee, span)) => Err(FlattenError::missing_function_selection_identity(
            callee,
            "the function is reached through an inherited nested package, and no member of the inheriting package could be selected for it",
            span,
        )),
        None => Ok(()),
    }
}

pub(super) struct FunctionSelfPackageRewriteContext<'a> {
    tree: &'a ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
    package: OverrideTarget,
    /// The package that inherits `package`, when the function is exposed
    /// through a nested package its exposing package inherits (`P.Decay.Inner`
    /// with `Decay extends Method` and `Inner` written in `Method`).
    outer: Option<OverrideTarget>,
    caller_scope: String,
}

/// `name` with its last part renamed to `leaf`: a redeclared function is
/// called under the name of the function that replaces it.
fn reference_with_leaf(
    name: &rumoca_core::Reference,
    leaf: &str,
) -> Option<rumoca_core::Reference> {
    let component_ref = name.component_ref()?;
    let mut parts = component_ref.parts().to_vec();
    parts.last_mut()?.ident = leaf.to_string();
    let renamed = component_ref.with_replaced_parts(parts).ok()?;
    let var_name = renamed.to_var_name().as_str().to_string();
    Some(
        name.with_rewritten_component_reference(var_name, renamed)
            .without_resolved_function(),
    )
}

/// The exposure of a function named through a nested package that the package
/// before it inherits: the nested package under its exposed name, and the
/// package that inherits it.
fn inherited_nested_package_exposure(
    function_name: &str,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Option<(OverrideTarget, OverrideTarget)> {
    let exposed_scope = enclosing_scope(function_name)?;
    // The inheriting package is the nearest enclosing scope that names a
    // class; the scopes between it and the function are inherited packages.
    let mut outer_scope = enclosing_scope(exposed_scope)?;
    while class_index.get_by_qualified_name(outer_scope).is_none() {
        outer_scope = enclosing_scope(outer_scope)?;
    }
    let outer_class = class_index.get_by_qualified_name(outer_scope)?;
    if outer_class.class_type != rumoca_core::ClassType::Package {
        return None;
    }
    let lexical_name = crate::functions::lexical_package_name(tree, class_index, exposed_scope)?;
    let nested_class = class_index.get_by_qualified_name(&lexical_name)?;
    let target = |name: &str, class_def: &rumoca_ir_ast::ClassDef| {
        Some(OverrideTarget {
            alias: leaf_segment(name).to_string(),
            name: name.to_string(),
            def_id: class_def.def_id?,
            class_type: class_def.class_type.clone(),
            active: false,
            modifier_args: Vec::new(),
            function_slot: FunctionSlot::Unrelated,
        })
    };
    Some((
        target(exposed_scope, nested_class)?,
        target(outer_scope, outer_class)?,
    ))
}

pub(super) struct FunctionSelfPackageRewriter<'a> {
    ctx: &'a FunctionSelfPackageRewriteContext<'a>,
    /// The first callee reached through an inherited nested package that
    /// could not be selected through the inheriting package. Keeping its base
    /// name would call the base package's function, so the function is
    /// refused instead.
    unselected: Option<(String, rumoca_core::Span)>,
}

impl ExpressionRewriter for FunctionSelfPackageRewriter<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        // A function name used as a value (a function argument, MLS §12.4.2)
        // is selected through the package exactly as a call's name is.
        if let Expression::VarRef {
            name,
            subscripts,
            span,
        } = expr
            && subscripts.is_empty()
            && self.names_function(name)
        {
            return Expression::VarRef {
                name: self
                    .exposed_callee(name, *span)
                    .unwrap_or_else(|| name.clone()),
                subscripts: Vec::new(),
                span: *span,
            };
        }
        let Expression::FunctionCall {
            name,
            args,
            is_constructor,
            span,
        } = expr
        else {
            return self.walk_expression(expr);
        };
        let name = if *is_constructor {
            name.clone()
        } else {
            self.exposed_callee(name, *span)
                .unwrap_or_else(|| name.clone())
        };
        Expression::FunctionCall {
            name,
            args: self.rewrite_expressions(args),
            is_constructor: *is_constructor,
            span: *span,
        }
    }
}

impl FunctionSelfPackageRewriter<'_> {
    /// Whether `name` resolved to a function declaration, so a reference to it
    /// is a function value rather than a variable.
    fn names_function(&self, name: &rumoca_core::Reference) -> bool {
        name.target_def_id()
            .and_then(|def_id| self.ctx.class_index.get(def_id))
            .is_some_and(|class_def| class_def.class_type == rumoca_core::ClassType::Function)
    }

    /// The callee this package exposes for `name`, when `name` is a member of
    /// the package chain the function was inherited through: an expression
    /// call and a call statement (a tuple call) select it alike.
    fn exposed_callee(
        &mut self,
        name: &rumoca_core::Reference,
        span: rumoca_core::Span,
    ) -> Option<rumoca_core::Reference> {
        if self.unqualified_inherited_member(name) {
            return self.exposed_member(name, span);
        }
        if !self.reference_belongs_to_override_tree(name) {
            return None;
        }
        if let Some(rewritten_name) = self.rewrite_nested_package_call(name) {
            return Some(rewritten_name);
        }
        if !self.reference_is_direct_override_member(name) {
            return None;
        }
        self.exposed_member(name, span)
    }

    /// A callee written without a package prefix (a call statement keeps its
    /// written name) whose declaration is a member of the package chain.
    fn unqualified_inherited_member(&self, name: &rumoca_core::Reference) -> bool {
        let Some([part]) = name
            .component_ref()
            .map(rumoca_core::ComponentReference::parts)
        else {
            return false;
        };
        self.ctx
            .class_index
            .parent_def_id(part.def_id)
            .filter(|owner| {
                *owner != self.ctx.package.def_id
                    && self.ctx.class_index.qualified_name(*owner)
                        != Some(self.ctx.package.name.as_str())
            })
            .is_some_and(|owner| {
                package_chain_contains_def_id(
                    self.ctx.tree,
                    self.ctx.class_index,
                    &self.ctx.package,
                    owner,
                )
            })
    }

    /// `name`'s leaf as this package exposes it, when that differs from `name`.
    fn exposed_member(
        &mut self,
        name: &rumoca_core::Reference,
        span: rumoca_core::Span,
    ) -> Option<rumoca_core::Reference> {
        let Some((resolved_name, target_def_id)) = resolve_function_in_package_chain_exposed(
            self.ctx.tree,
            self.ctx.class_index,
            &self.ctx.package,
            name.last_segment(),
        ) else {
            // The package chain holds no such function. Through an inherited
            // nested package the base name would then be kept, so the
            // function is refused like any other callee that is not selected.
            if self.ctx.outer.is_some() && self.unselected.is_none() {
                self.unselected = Some((name.as_str().to_string(), span));
            }
            return None;
        };
        if resolved_name == name.as_str() {
            return None;
        }
        if let Some(outer) = &self.ctx.outer {
            let selected = self.inherited_nested_member(name, outer, &resolved_name, target_def_id);
            if selected.is_none() && self.unselected.is_none() {
                self.unselected = Some((name.as_str().to_string(), span));
            }
            return selected;
        }
        Some(retarget_exposed_function_reference(
            name,
            resolved_name,
            &self.ctx.package.name,
            self.ctx.package.def_id,
            target_def_id,
            self.ctx.class_index,
        ))
    }

    /// The function a member of an inherited nested package names, seen
    /// through the package `outer` that inherits it.
    ///
    /// A redeclaration written in the nested package names its target in the
    /// scope of the package that declares the nested one (MLS §7.3). Where
    /// that target is a member of `outer`'s own chain, it is `outer`'s member,
    /// with `outer`'s redeclarations. A member of the nested package's chain
    /// stays under the nested package's exposed name. Any other function is
    /// the same function everywhere and keeps its own name.
    fn inherited_nested_member(
        &self,
        name: &rumoca_core::Reference,
        outer: &OverrideTarget,
        resolved_name: &str,
        target_def_id: rumoca_core::DefId,
    ) -> Option<rumoca_core::Reference> {
        let (tree, class_index) = (self.ctx.tree, self.ctx.class_index);
        let owner = class_index.parent_def_id(target_def_id)?;
        let leaf = class_index.local_name(target_def_id)?;
        if package_chain_contains_def_id(tree, class_index, outer, owner) {
            let (outer_name, outer_target) =
                resolve_function_in_package_chain_exposed(tree, class_index, outer, leaf)?;
            return Some(retarget_exposed_function_reference(
                &reference_with_leaf(name, leaf)?,
                outer_name,
                &outer.name,
                outer.def_id,
                outer_target,
                class_index,
            ));
        }
        if package_chain_contains_def_id(tree, class_index, &self.ctx.package, owner) {
            return self.nested_exposed_reference(name, outer, resolved_name, target_def_id);
        }
        let owner_name = class_index.qualified_name(owner)?;
        Some(retarget_exposed_function_reference(
            &reference_with_leaf(name, leaf)?,
            format!("{owner_name}.{leaf}"),
            owner_name,
            owner,
            target_def_id,
            class_index,
        ))
    }

    /// `name` as the member `resolved_name` of the inherited nested package:
    /// the inheriting package's own path, then the nested packages by their
    /// exposed names, then the member.
    fn nested_exposed_reference(
        &self,
        name: &rumoca_core::Reference,
        outer: &OverrideTarget,
        resolved_name: &str,
        target_def_id: rumoca_core::DefId,
    ) -> Option<rumoca_core::Reference> {
        let class_index = self.ctx.class_index;
        let component_ref = name.component_ref()?;
        let source_leaf = component_ref.parts().last()?;
        let part = |ident: &str, def_id| rumoca_core::ComponentRefPart {
            ident: ident.to_string(),
            span: source_leaf.span,
            subs: Vec::new(),
            def_id,
        };
        let mut parts = class_index
            .def_ancestry(outer.def_id)
            .into_iter()
            .map(|def_id| Some(part(class_index.local_name(def_id)?, def_id)))
            .collect::<Option<Vec<_>>>()?;
        // The nested packages are the classes below the one `outer` inherits
        // them from; an inherited package keeps its declared name. Each part
        // names its own class: the selection proof checks every prefix part
        // by its DefId (non-replaceable, or a selected alias).
        let nested = class_index.def_ancestry(self.ctx.package.def_id);
        let declared_in = nested.iter().rposition(|def_id| {
            package_chain_contains_def_id(self.ctx.tree, class_index, outer, *def_id)
        })?;
        for def_id in &nested[declared_in + 1..] {
            parts.push(part(class_index.local_name(*def_id)?, *def_id));
        }
        let mut leaf = source_leaf.clone();
        leaf.ident = leaf_segment(resolved_name).to_string();
        leaf.def_id = target_def_id;
        parts.push(leaf);
        let rewritten = component_ref.with_replaced_parts(parts).ok()?;
        (rewritten.to_var_name().as_str() == resolved_name).then(|| {
            name.with_rewritten_component_reference(resolved_name.to_string(), rewritten)
                .without_resolved_function()
        })
    }

    fn reference_belongs_to_override_tree(&self, name: &rumoca_core::Reference) -> bool {
        name.component_ref().is_some_and(|reference| {
            reference
                .component_scope()
                .prefix_parts()
                .iter()
                .any(|part| {
                    package_chain_contains_def_id(
                        self.ctx.tree,
                        self.ctx.class_index,
                        &self.ctx.package,
                        part.def_id,
                    )
                })
        })
    }

    fn reference_is_direct_override_member(&self, name: &rumoca_core::Reference) -> bool {
        name.component_ref()
            .and_then(|reference| reference.component_scope().prefix_parts().last())
            .is_some_and(|owner| {
                package_chain_contains_def_id(
                    self.ctx.tree,
                    self.ctx.class_index,
                    &self.ctx.package,
                    owner.def_id,
                )
            })
    }

    fn rewrite_nested_package_call(
        &self,
        name: &rumoca_core::Reference,
    ) -> Option<rumoca_core::Reference> {
        let component_ref = name.component_ref()?;
        let parts = component_ref.parts();
        for suffix_len in 2..parts.len() {
            let start = parts.len() - suffix_len;
            let relative = rumoca_core::ComponentPath::from_parts(
                parts[start..].iter().map(|part| part.ident.as_str()),
            )
            .to_flat_string();
            let Some(resolution) = crate::functions::resolve_function_class_with_scope(
                self.ctx.tree,
                self.ctx.class_index,
                &relative,
                Some(&self.ctx.caller_scope),
            ) else {
                continue;
            };
            let target_def_id = resolution.class_def.def_id?;
            let exposed_name = format!("{}.{}", self.ctx.package.name, relative);
            if exposed_name == name.as_str() {
                continue;
            }
            let package_slot = start.checked_sub(1)?;
            if !package_chain_contains_def_id(
                self.ctx.tree,
                self.ctx.class_index,
                &self.ctx.package,
                parts[package_slot].def_id,
            ) {
                continue;
            }
            let nested_package_count = suffix_len - 1;
            let mut selected_owners = Vec::with_capacity(nested_package_count);
            let mut owner = self.ctx.class_index.parent_def_id(target_def_id);
            while selected_owners.len() < nested_package_count {
                let owner_def_id = owner?;
                selected_owners.push(owner_def_id);
                owner = self.ctx.class_index.parent_def_id(owner_def_id);
            }
            selected_owners.reverse();

            let source_leaf = parts.last().expect("a callable reference has a leaf");
            let mut rewritten_parts = self
                .ctx
                .class_index
                .def_ancestry(self.ctx.package.def_id)
                .into_iter()
                .map(|def_id| {
                    Some(rumoca_core::ComponentRefPart {
                        ident: self.ctx.class_index.local_name(def_id)?.to_string(),
                        span: source_leaf.span,
                        subs: Vec::new(),
                        def_id,
                    })
                })
                .collect::<Option<Vec<_>>>()?;
            rewritten_parts.extend(
                parts[start..parts.len() - 1]
                    .iter()
                    .cloned()
                    .zip(selected_owners)
                    .map(|(mut part, owner_def_id)| {
                        part.def_id = owner_def_id;
                        part
                    }),
            );
            let mut leaf = source_leaf.clone();
            leaf.def_id = target_def_id;
            rewritten_parts.push(leaf);
            let rewritten = component_ref.with_replaced_parts(rewritten_parts).ok()?;
            if rewritten.to_var_name().as_str() != exposed_name {
                continue;
            }
            return Some(
                name.with_rewritten_component_reference(exposed_name, rewritten)
                    .without_resolved_function(),
            );
        }
        None
    }
}

impl StatementRewriter for FunctionSelfPackageRewriter<'_> {
    fn rewrite_statement(&mut self, statement: &rumoca_core::Statement) -> rumoca_core::Statement {
        let rewritten = self.walk_statement(statement);
        let rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        } = rewritten
        else {
            return rewritten;
        };
        rumoca_core::Statement::FunctionCall {
            comp: self.exposed_callee(&comp, span).unwrap_or(comp),
            args,
            outputs,
            span,
        }
    }
}

pub(super) fn function_lexical_package_def_id(
    function_name: &str,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<Option<rumoca_core::DefId>, FlattenError> {
    let Some(package_name) = enclosing_scope(function_name) else {
        return Ok(None);
    };
    let Some(class_def) = lexical_package_by_exposed_scope_name(class_index, package_name) else {
        return Ok(None);
    };
    class_def.def_id.map(Some).ok_or_else(|| {
        missing_resolved_class_metadata_for_class(
            package_name,
            "function lexical package lookup",
            tree,
            class_def,
        )
    })
}

pub(super) fn function_package_override_chain(
    function_name: &str,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Result<Vec<OverrideTarget>, FlattenError> {
    let Some(package_name) = enclosing_scope(function_name) else {
        return Ok(Vec::new());
    };
    let Some(class_def) = lexical_package_by_exposed_scope_name(class_index, package_name) else {
        return Ok(Vec::new());
    };
    let def_id = class_def.def_id.ok_or_else(|| {
        missing_resolved_class_metadata_for_class(
            package_name,
            "function package override lookup",
            tree,
            class_def,
        )
    })?;
    let name = class_index.qualified_name(def_id).ok_or_else(|| {
        missing_resolved_class_metadata_for_class(
            package_name,
            "function package override lookup",
            tree,
            class_def,
        )
    })?;
    Ok(vec![OverrideTarget {
        alias: leaf_segment(package_name).to_string(),
        name: name.to_string(),
        def_id,
        class_type: class_def.class_type.clone(),
        active: false,
        modifier_args: Vec::new(),
        function_slot: FunctionSlot::Unrelated,
    }])
}

fn class_by_exposed_scope_name<'tree>(
    class_index: &rumoca_ir_ast::ClassDefIndex<'tree>,
    exposed_name: &str,
) -> Option<&'tree rumoca_ir_ast::ClassDef> {
    if let Some(class_def) = class_index.get_by_qualified_name(exposed_name) {
        return Some(class_def);
    }
    let suffix = format!(".{exposed_name}");
    let mut matches = class_index.def_ids().filter_map(|def_id| {
        class_index
            .qualified_name(def_id)
            .is_some_and(|name| name.ends_with(&suffix))
            .then(|| class_index.get(def_id))
            .flatten()
    });
    let selected = matches.next()?;
    matches.next().is_none().then_some(selected)
}

/// The nearest enclosing package of a function exposure.
///
/// A function may be nested in a record or derived type (for example
/// `Quaternions.Orientation.equalityConstraint`). Its immediate owner is then
/// not a package and its `extends` clauses describe the value type, not package
/// inheritance. Walk the resolved owner chain to the first actual package so
/// function override selection never mistakes `extends Real[...]` for a
/// replaceable-package ancestry.
fn lexical_package_by_exposed_scope_name<'tree>(
    class_index: &rumoca_ir_ast::ClassDefIndex<'tree>,
    exposed_name: &str,
) -> Option<&'tree rumoca_ir_ast::ClassDef> {
    let mut class_def = class_by_exposed_scope_name(class_index, exposed_name)?;
    loop {
        if class_def.class_type == rumoca_core::ClassType::Package {
            return Some(class_def);
        }
        let owner = class_def
            .def_id
            .and_then(|def_id| class_index.parent_def_id(def_id))?;
        class_def = class_index.get(owner)?;
    }
}

fn missing_resolved_class_metadata_for_class(
    name: &str,
    context: &str,
    tree: &ClassTree,
    class_def: &rumoca_ir_ast::ClassDef,
) -> FlattenError {
    match required_location_span(&tree.source_map, &class_def.location, context) {
        Ok(span) => FlattenError::missing_resolved_class_metadata(name.to_string(), context, span),
        Err(error) => error,
    }
}
