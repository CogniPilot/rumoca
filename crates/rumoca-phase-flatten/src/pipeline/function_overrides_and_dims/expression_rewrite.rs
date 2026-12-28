use super::*;

pub(super) fn expression_contains_function_call(expr: &Expression) -> bool {
    match expr {
        Expression::FunctionCall { .. } | Expression::CallResult { .. } => true,
        Expression::StringConversion { value, format, .. } => {
            expression_contains_function_call(value)
                || format.operands().any(expression_contains_function_call)
        }
        Expression::Binary { lhs, rhs, .. } => {
            expression_contains_function_call(lhs) || expression_contains_function_call(rhs)
        }
        Expression::Unary { rhs, .. } => expression_contains_function_call(rhs),
        Expression::BuiltinCall { args, .. }
        | Expression::Array { elements: args, .. }
        | Expression::Tuple { elements: args, .. } => {
            args.iter().any(expression_contains_function_call)
        }
        Expression::If {
            branches,
            else_branch,
            ..
        } => {
            branches.iter().any(|(condition, value)| {
                expression_contains_function_call(condition)
                    || expression_contains_function_call(value)
            }) || expression_contains_function_call(else_branch)
        }
        Expression::Range {
            start, step, end, ..
        } => {
            expression_contains_function_call(start)
                || step
                    .as_deref()
                    .is_some_and(expression_contains_function_call)
                || expression_contains_function_call(end)
        }
        Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => {
            expression_contains_function_call(expr)
                || indices
                    .iter()
                    .any(|index| expression_contains_function_call(&index.range))
                || filter
                    .as_deref()
                    .is_some_and(expression_contains_function_call)
        }
        Expression::Index {
            base, subscripts, ..
        } => {
            expression_contains_function_call(base)
                || subscripts.iter().any(subscript_contains_function_call)
        }
        Expression::FieldAccess { base, .. } => expression_contains_function_call(base),
        Expression::VarRef { subscripts, .. } => {
            subscripts.iter().any(subscript_contains_function_call)
        }
        Expression::Literal { .. } | Expression::Empty { .. } => false,
    }
}

fn subscript_contains_function_call(subscript: &rumoca_core::Subscript) -> bool {
    match subscript {
        rumoca_core::Subscript::Expr { expr, .. } => expression_contains_function_call(expr),
        rumoca_core::Subscript::Index { .. } | rumoca_core::Subscript::Colon { .. } => false,
    }
}

pub(super) struct FunctionOverrideExpressionRewriter<'a> {
    ctx: &'a FunctionOverrideRewriteContext<'a>,
    active_comprehension_binders: Vec<rumoca_core::DefId>,
    error: Option<FlattenError>,
}

impl<'a> FunctionOverrideExpressionRewriter<'a> {
    pub(super) fn new(ctx: &'a FunctionOverrideRewriteContext<'a>) -> Self {
        Self {
            ctx,
            active_comprehension_binders: Vec::new(),
            error: None,
        }
    }

    pub(super) fn finish(self) -> Result<(), FlattenError> {
        match self.error {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    fn reference_is_active_comprehension_binder(&self, reference: &rumoca_core::Reference) -> bool {
        reference
            .target_def_id()
            .is_some_and(|id| self.active_comprehension_binders.contains(&id))
    }

    fn rewrite_variable_reference(&mut self, expr: &Expression) -> Option<Expression> {
        let Expression::VarRef {
            name,
            subscripts,
            span,
        } = expr
        else {
            return None;
        };
        let subscripts = self.rewrite_subscripts(subscripts);
        // Only an override projection renames a value reference. Every other
        // occurrence keeps the flat name its instantiation produced: the
        // declaration segments are relative to their declaring class, so
        // rebuilding a name from them would drop the instance prefix.
        let name = if self.reference_is_active_comprehension_binder(name)
            || reference_targets_function_local_def(name, self.ctx)
        {
            name.clone()
        } else {
            resolve_override_member_name(name, self.ctx).map_or_else(
                || name.clone(),
                |resolved| rewritten_value_reference(name, resolved),
            )
        };
        Some(Expression::VarRef {
            name,
            subscripts,
            span: *span,
        })
    }

    fn rewrite_function_call(&mut self, expr: &Expression) -> Option<Expression> {
        let Expression::FunctionCall {
            name,
            args,
            is_constructor,
            span,
        } = expr
        else {
            return None;
        };
        let args = self.rewrite_expressions(args);
        let (name, args) = self.select_call(name, args, *is_constructor, *span);
        Some(function_call(name, args, *is_constructor, *span))
    }

    /// A tuple assignment and a scalar call select the same redeclaration
    /// (MLS §7.3, §12.4.3). Their arguments have already been traversed.
    fn select_call(
        &mut self,
        name: &rumoca_core::Reference,
        args: Vec<Expression>,
        is_constructor: bool,
        span: rumoca_core::Span,
    ) -> (rumoca_core::Reference, Vec<Expression>) {
        let args = args
            .into_iter()
            .map(|arg| self.rewrite_function_value(arg))
            .collect::<Vec<_>>();
        if reference_targets_function_local_def(name, self.ctx) {
            return (name.clone(), args);
        }
        let exposed = self.exposed_callee(name);
        let name = exposed.as_ref().unwrap_or(name);
        let rewrite = match resolve_exact_function_rewrite(name, is_constructor, self.ctx, span) {
            Ok(Some(rewrite)) => rewrite,
            Ok(None) => return (name.clone(), args),
            Err(error) => {
                self.error.get_or_insert(error);
                return (name.clone(), args);
            }
        };
        self.rewrite_selected_call(name, args, is_constructor, span, &rewrite)
    }

    /// An argument naming a function (a function value for a functional
    /// input, MLS 12.4.2.1) selects its implementation the way a call's own
    /// name does: a replaceable function redeclared in this instance is the
    /// redeclaration, not the declaring class's default.
    fn rewrite_function_value(&mut self, arg: Expression) -> Expression {
        let Expression::VarRef {
            name,
            subscripts,
            span,
        } = &arg
        else {
            return arg;
        };
        let names_function = subscripts.is_empty()
            && !reference_targets_function_local_def(name, self.ctx)
            && name.target_def_id().is_some_and(|def_id| {
                self.ctx
                    .tree
                    .get_class_by_def_id(def_id)
                    .is_some_and(|class| class.class_type == rumoca_core::ClassType::Function)
            });
        if !names_function {
            return arg;
        }
        let exposed = self.exposed_callee(name);
        let name = exposed.as_ref().unwrap_or(name);
        match resolve_exact_function_rewrite(name, false, self.ctx, *span) {
            Ok(Some(rewrite)) => Expression::VarRef {
                name: rewritten_selected_function_reference(name, &rewrite, self.ctx.class_index),
                subscripts: Vec::new(),
                span: *span,
            },
            Ok(None) => arg,
            Err(error) => {
                self.error.get_or_insert(error);
                arg
            }
        }
    }

    fn exposed_callee(&self, name: &rumoca_core::Reference) -> Option<rumoca_core::Reference> {
        self.ctx
            .selected_packages?
            .expose_callee(self.ctx.tree, self.ctx.class_index, name)
    }

    fn rewrite_selected_call(
        &mut self,
        name: &rumoca_core::Reference,
        args: Vec<Expression>,
        is_constructor: bool,
        span: rumoca_core::Span,
        rewrite: &ResolvedFunctionRewrite,
    ) -> (rumoca_core::Reference, Vec<Expression>) {
        let args = if is_constructor {
            args
        } else {
            match append_replaceable_function_modifier_args(
                name,
                rewrite.selection,
                args.clone(),
                self.ctx,
                span,
            ) {
                Ok(args) => args,
                Err(error) => {
                    self.error.get_or_insert(error);
                    args
                }
            }
        };
        (
            rewritten_selected_function_reference(name, rewrite, self.ctx.class_index),
            args,
        )
    }
}

impl ExpressionRewriter for FunctionOverrideExpressionRewriter<'_> {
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
        if let Some(rewritten) = self.rewrite_variable_reference(expr) {
            return rewritten;
        }
        if let Some(rewritten) = self.rewrite_function_call(expr) {
            return rewritten;
        }
        self.walk_expression(expr)
    }

    fn walk_array_comprehension_expression(
        &mut self,
        expr: &Expression,
        indices: &[rumoca_core::ComprehensionIndex],
        filter: Option<&Expression>,
        span: rumoca_core::Span,
    ) -> Expression {
        let binder_depth = self.active_comprehension_binders.len();
        let mut rewritten_indices = indices.to_vec();
        for index in rewritten_indices.iter_mut().rev() {
            index.range = self.rewrite_expression(&index.range);
            if let rumoca_core::IndexBinderProvenance::Source(id) = index.binder {
                self.active_comprehension_binders.push(id);
            }
        }
        let rewritten_expr = Box::new(self.rewrite_expression(expr));
        let rewritten_filter = filter.map(|filter| Box::new(self.rewrite_expression(filter)));
        self.active_comprehension_binders.truncate(binder_depth);
        Expression::ArrayComprehension {
            expr: rewritten_expr,
            indices: rewritten_indices,
            filter: rewritten_filter,
            span,
        }
    }
}

impl StatementRewriter for FunctionOverrideExpressionRewriter<'_> {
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
        let (comp, args) = self.select_call(&comp, args, false, span);
        rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        }
    }
}

fn function_call(
    name: rumoca_core::Reference,
    args: Vec<Expression>,
    is_constructor: bool,
    span: rumoca_core::Span,
) -> Expression {
    Expression::FunctionCall {
        name,
        args,
        is_constructor,
        span,
    }
}

pub(super) fn function_local_def_ids(
    function: &rumoca_core::Function,
) -> FxHashSet<rumoca_core::DefId> {
    function
        .inputs
        .iter()
        .chain(function.outputs.iter())
        .chain(function.locals.iter())
        .filter_map(|param| param.def_id)
        .collect()
}

fn reference_targets_function_local_def(
    reference: &rumoca_core::Reference,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> bool {
    reference.component_ref().is_some_and(|component_ref| {
        component_ref
            .parts()
            .iter()
            .any(|part| ctx.local_def_ids.contains(&part.def_id))
    }) || reference
        .target_def_id()
        .is_some_and(|def_id| ctx.local_def_ids.contains(&def_id))
}

fn rewritten_value_reference(
    original: &rumoca_core::Reference,
    resolved_name: String,
) -> rumoca_core::Reference {
    original.with_var_name(rumoca_core::VarName::new(resolved_name))
}

fn rewritten_selected_function_reference(
    original: &rumoca_core::Reference,
    rewrite: &ResolvedFunctionRewrite,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> rumoca_core::Reference {
    let target_def_id = match rewrite.occurrence_identity {
        CallOccurrenceIdentity::SelectedImplementation => rewrite.selection.implementation,
        CallOccurrenceIdentity::ExposedDeclaration => rewrite.selection.exposure,
    };
    if rewrite.spell_exact_target
        && let Some(respelled) = retarget_qualified_function_reference(
            original,
            &rewrite.display_name,
            target_def_id,
            class_index,
        )
    {
        return respelled;
    }
    if let Some((package_name, package_def_id)) = &rewrite.exposed_package {
        return retarget_exposed_function_reference(
            original,
            rewrite.display_name.clone(),
            package_name,
            *package_def_id,
            target_def_id,
            class_index,
        );
    }
    retarget_function_reference_in_scope(
        original,
        rewrite.display_name.clone(),
        target_def_id,
        class_index,
    )
}

/// Retarget the leaf of `original` to `target_def_id`, keeping the lexical
/// scope of the exposure the source spelled.
///
/// A call to a short-class alias (`function f = Pkg.g`) selects the aliased
/// implementation but is rendered through the scope that declares the alias
/// (`Scope.f`). The structured path must spell that same name, so the enclosing
/// scopes of the exposure the source named are restated with their own exact
/// identities. Only an exact match of the rendered name is admitted.
fn retarget_function_reference_in_scope(
    original: &rumoca_core::Reference,
    resolved_name: String,
    target_def_id: rumoca_core::DefId,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> rumoca_core::Reference {
    let retargeted = retarget_function_reference(original, resolved_name.clone(), target_def_id);
    let Some(component_ref) = retargeted.component_ref() else {
        return retargeted;
    };
    if component_ref.to_var_name().as_str() == resolved_name {
        return retargeted;
    }
    let Some(exposure) = original
        .component_ref()
        .and_then(|original_ref| original_ref.parts().last())
    else {
        return retargeted;
    };
    let mut enclosing = Vec::new();
    let mut parent = class_index.parent_def_id(exposure.def_id);
    while let Some(parent_def_id) = parent {
        enclosing.push(parent_def_id);
        parent = class_index.parent_def_id(parent_def_id);
    }
    let Some(leaf) = component_ref.parts().last() else {
        return retargeted;
    };
    for depth in 1..=enclosing.len() {
        let mut parts = Vec::with_capacity(depth + 1);
        for def_id in enclosing[..depth].iter().rev() {
            let Some(scope) = class_index.get(*def_id) else {
                return retargeted;
            };
            parts.push(rumoca_core::ComponentRefPart {
                ident: scope.name.text.to_string(),
                span: leaf.span,
                subs: Vec::new(),
                def_id: *def_id,
            });
        }
        parts.push(leaf.clone());
        if let Ok(candidate) = component_ref.with_replaced_parts(parts)
            && candidate.to_var_name().as_str() == resolved_name
        {
            return retargeted.with_rewritten_component_reference(resolved_name, candidate);
        }
    }
    retargeted
}

/// Respell `original` as the qualified class path of `target_def_id`
/// (enclosing classes outermost first, each segment carrying its exact
/// `DefId`). Returns `None` unless the rebuilt spelling is exactly
/// `display_name`, so an inconsistent occurrence identity can never be
/// minted here.
fn retarget_qualified_function_reference(
    original: &rumoca_core::Reference,
    display_name: &str,
    target_def_id: rumoca_core::DefId,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> Option<rumoca_core::Reference> {
    let original_ref = original.component_ref()?;
    let leaf_span = original_ref.parts().last()?.span;
    let mut chain = vec![target_def_id];
    let mut parent = class_index.parent_def_id(target_def_id);
    while let Some(parent_def_id) = parent {
        chain.push(parent_def_id);
        parent = class_index.parent_def_id(parent_def_id);
    }
    chain.reverse();
    let mut parts = Vec::with_capacity(chain.len());
    for def_id in chain {
        let class_def = class_index.get(def_id)?;
        parts.push(rumoca_core::ComponentRefPart {
            ident: class_def.name.text.to_string(),
            span: leaf_span,
            subs: Vec::new(),
            def_id,
        });
    }
    let component_ref = original_ref.with_replaced_parts(parts).ok()?;
    if component_ref.to_var_name().as_str() != display_name {
        return None;
    }
    Some(
        original
            .with_rewritten_component_reference(display_name.to_string(), component_ref)
            .without_resolved_function(),
    )
}

pub(super) fn retarget_function_reference(
    original: &rumoca_core::Reference,
    resolved_name: String,
    target_def_id: rumoca_core::DefId,
) -> rumoca_core::Reference {
    let Some(component_ref) = original.component_ref() else {
        return original.with_var_name(rumoca_core::VarName::new(resolved_name));
    };
    let mut parts = component_ref.parts().to_vec();
    parts
        .last_mut()
        .expect("checked component references are nonempty")
        .def_id = target_def_id;
    let component_ref = component_ref
        .with_replaced_parts(parts)
        .expect("rewriting one exact target preserves a checked component reference");
    original
        .with_rewritten_component_reference(resolved_name, component_ref)
        .without_resolved_function()
}

pub(crate) fn retarget_exposed_function_reference(
    original: &rumoca_core::Reference,
    resolved_name: String,
    exposed_package_name: &str,
    exposed_package_def_id: rumoca_core::DefId,
    target_def_id: rumoca_core::DefId,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> rumoca_core::Reference {
    let Some(original_ref) = original.component_ref() else {
        return original.with_var_name(rumoca_core::VarName::new(resolved_name));
    };
    let Some(source_leaf) = original_ref.parts().last() else {
        return retarget_function_reference(original, resolved_name, target_def_id);
    };
    let Some(exposed_package) = class_index.get_by_qualified_name(exposed_package_name) else {
        return retarget_function_reference(original, resolved_name, target_def_id);
    };
    let mut package_parts = vec![rumoca_core::ComponentRefPart {
        ident: exposed_package.name.text.to_string(),
        span: source_leaf.span,
        subs: Vec::new(),
        def_id: exposed_package_def_id,
    }];
    let mut package_chain = Vec::new();
    let mut parent = class_index.parent_def_id(exposed_package_def_id);
    while let Some(parent_def_id) = parent {
        package_chain.push(parent_def_id);
        parent = class_index.parent_def_id(parent_def_id);
    }
    package_chain.reverse();
    for package_def_id in package_chain {
        let Some(package) = class_index.get(package_def_id) else {
            return retarget_function_reference(original, resolved_name, target_def_id);
        };
        package_parts.insert(
            package_parts.len() - 1,
            rumoca_core::ComponentRefPart {
                ident: package.name.text.to_string(),
                span: source_leaf.span,
                subs: Vec::new(),
                def_id: package_def_id,
            },
        );
    }
    let mut leaf = source_leaf.clone();
    leaf.def_id = target_def_id;
    for start in 0..package_parts.len() {
        let mut parts = package_parts[start..].to_vec();
        parts.push(leaf.clone());
        if let Ok(component_ref) = original_ref.with_replaced_parts(parts.clone())
            && component_ref.to_var_name().as_str() == resolved_name
        {
            return original
                .with_rewritten_component_reference(resolved_name, component_ref)
                .without_resolved_function();
        }
    }
    retarget_function_reference(original, resolved_name, target_def_id)
}
