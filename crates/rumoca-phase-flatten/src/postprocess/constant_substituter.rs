//! Fold known constants into flat expressions, statements, and subscripts.
//!
//! The substituter decides whether an occurrence may be replaced at all: a
//! reference that names a live flat variable, a function local, or an already
//! expanded component keeps its symbolic form, and a declaration default is
//! never folded over a member the flat model owns (MLS §7.2.4). Values come
//! from [`super::constant_lookup`]; the expansion chain in
//! [`super::constant_expansion`] turns a self-referential binding into a
//! diagnostic instead of unbounded recursion.

use super::constant_expansion::{
    ConstantExpansion, ConstantExpansionId, ConstantSubstitutionEnv, SemanticConstantId,
};
use super::constant_lookup::{
    constant_expr_preserves_array_shape, generated_constant_candidate_exists,
    named_constructor_arg, project_record_constant, record_member_constant_value,
    reference_key_has_array_shape, resolve_constant_field_access, resolve_constant_value_expr,
    resolve_constant_value_expr_for_ref, resolve_indexed_constant_field_access,
    resolve_inline_indexed_constant, resolve_projected_constant_path,
    resolve_varref_through_constant_aliases, scalar_parameter_literal, selected_source_constant,
    unmodified_source_constant,
};
use super::*;
use rumoca_core::{FallibleExpressionRewriter, FallibleStatementRewriter};

pub(crate) fn substitute_package_constant(
    name: &rumoca_core::Reference,
    subscripts: Vec<rumoca_core::Subscript>,
    span: rumoca_core::Span,
    ctx: &Context,
    package: crate::pipeline::PackageEnvironment<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    let env = ConstantSubstitutionEnv {
        ctx,
        live_vars: &rustc_hash::FxHashSet::default(),
        locals: binding_locals(),
        scope: "",
        prefer_scoped_parameters: false,
        expanding: None,
        exposures: &[],
        package: Some(package),
    };
    if subscripts.is_empty() {
        substitute_source_constant(name, span, env)
    } else {
        substitute_indexed_constant_var_ref(name, subscripts, span, env)
    }
}

pub(crate) fn substitute_known_constants_expr(
    expr: rumoca_core::Expression,
    ctx: &Context,
    live_vars: &rustc_hash::FxHashSet<String>,
    locals: &HashSet<String>,
    scope: &str,
) -> Result<rumoca_core::Expression, FlattenError> {
    substitute_known_constants_expr_with_options(expr, ctx, live_vars, locals, scope, false)
}

pub(super) fn substitute_known_constants_expr_with_options(
    expr: rumoca_core::Expression,
    ctx: &Context,
    live_vars: &rustc_hash::FxHashSet<String>,
    locals: &HashSet<String>,
    scope: &str,
    prefer_scoped_parameters: bool,
) -> Result<rumoca_core::Expression, FlattenError> {
    substitute_with_env(
        expr,
        ConstantSubstitutionEnv {
            ctx,
            live_vars,
            locals,
            scope,
            prefer_scoped_parameters,
            expanding: None,
            exposures: &[],
            package: None,
        },
    )
}

/// Fold known constants in `expr` while keeping the caller's in-progress
/// constant-expansion chain, so a binding that expands into itself is reported
/// instead of recursing forever.
fn substitute_with_env(
    expr: rumoca_core::Expression,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<rumoca_core::Expression, FlattenError> {
    KnownConstantSubstituter { env }.rewrite_expression(&expr)
}

struct KnownConstantSubstituter<'a> {
    env: ConstantSubstitutionEnv<'a>,
}

impl FallibleExpressionRewriter for KnownConstantSubstituter<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> Result<rumoca_core::Expression, Self::Error> {
        Ok(rumoca_core::Expression::CallResult { id, span })
    }
    type Error = FlattenError;

    fn rewrite_expression(
        &mut self,
        expr: &rumoca_core::Expression,
    ) -> Result<rumoca_core::Expression, Self::Error> {
        match expr {
            rumoca_core::Expression::VarRef {
                name,
                subscripts,
                span,
            } => self.rewrite_var_ref(name, subscripts, *span),
            rumoca_core::Expression::FieldAccess {
                base,
                field,
                field_def_id,
                span,
            } => self.rewrite_field_access(base, field, *field_def_id, *span),
            rumoca_core::Expression::If {
                branches,
                else_branch,
                span,
            } => self.rewrite_if(branches, else_branch, *span),
            rumoca_core::Expression::Index {
                base,
                subscripts,
                span,
            } => {
                let base = self.rewrite_expression(base)?;
                let subscripts = self.rewrite_subscripts(subscripts)?;
                if let Some(element) = select_constant_element(&base, &subscripts) {
                    return Ok(element.clone().with_span(*span));
                }
                Ok(rumoca_core::Expression::Index {
                    base: Box::new(base),
                    subscripts,
                    span: *span,
                })
            }
            other => self
                .walk_expression(other)
                .map(|expression| literal_string_relation(&expression).unwrap_or(expression)),
        }
    }

    fn rewrite_subscript(
        &mut self,
        subscript: &rumoca_core::Subscript,
    ) -> Result<rumoca_core::Subscript, Self::Error> {
        match subscript {
            rumoca_core::Subscript::Expr { expr, span } => Ok(rumoca_core::Subscript::Expr {
                expr: Box::new(self.rewrite_expression(expr)?),
                span: *span,
            }),
            other => Ok(other.clone()),
        }
    }
}

/// MLS §3.4/§3.5: a relation of literal String expressions is Boolean.
/// Selection/substitution establishes the exact elements first; the shared
/// interpreter owns operator semantics. Concatenations remain intact outside
/// the relation, preserving assertion-message operand projections.
pub(super) fn literal_string_relation(
    expression: &rumoca_core::Expression,
) -> Option<rumoca_core::Expression> {
    use rumoca_core::{Expression, Literal};
    use rumoca_eval_flat::constant::{EvalContext, Value, eval_expr};

    let Expression::Binary { op, lhs, rhs, span } = expression else {
        return None;
    };
    if !op.is_relational()
        || !is_literal_string_expression(lhs)
        || !is_literal_string_expression(rhs)
    {
        return None;
    }
    let Ok(Value::Bool(value)) = eval_expr(expression, &EvalContext::new()) else {
        return None;
    };
    Some(Expression::Literal {
        value: Literal::Boolean(value),
        span: *span,
    })
}

/// Recognize literal-only String syntax without evaluating live reads or calls.
fn is_literal_string_expression(expression: &rumoca_core::Expression) -> bool {
    use rumoca_core::{Expression, Literal, OpBinary};
    match expression {
        Expression::Literal {
            value: Literal::String(_),
            ..
        } => true,
        Expression::Binary {
            op: OpBinary::Add,
            lhs,
            rhs,
            ..
        } => is_literal_string_expression(lhs) && is_literal_string_expression(rhs),
        _ => false,
    }
}

impl KnownConstantSubstituter<'_> {
    /// Remove branches whose condition becomes constant after substitution.
    ///
    /// Loop expansion can settle a structural index only after the source
    /// conditional was lowered. MLS §11.2.3 evaluates at most one branch, so a
    /// dead branch must not retain references such as `a[i - 1]` when the
    /// specialized `i` selects an earlier branch. Unknown conditions remain in
    /// source order; a later proven-true condition becomes their exact else
    /// value because no following branch is reachable.
    fn rewrite_if(
        &mut self,
        branches: &[(rumoca_core::Expression, rumoca_core::Expression)],
        else_branch: &rumoca_core::Expression,
        span: rumoca_core::Span,
    ) -> Result<rumoca_core::Expression, FlattenError> {
        let evaluation = rumoca_eval_flat::constant::EvalContext::new();
        let mut retained = Vec::with_capacity(branches.len());
        for (condition, value) in branches {
            let condition = self.rewrite_expression(condition)?;
            let constant = rumoca_eval_flat::constant::eval_expr(&condition, &evaluation)
                .ok()
                .and_then(|value| value.as_bool());
            match constant {
                Some(false) => {}
                Some(true) if retained.is_empty() => return self.rewrite_expression(value),
                Some(true) => {
                    return Ok(rumoca_core::Expression::If {
                        branches: retained,
                        else_branch: Box::new(self.rewrite_expression(value)?),
                        span,
                    });
                }
                None => retained.push((condition, self.rewrite_expression(value)?)),
            }
        }
        let else_branch = self.rewrite_expression(else_branch)?;
        if retained.is_empty() {
            Ok(else_branch)
        } else {
            Ok(rumoca_core::Expression::If {
                branches: retained,
                else_branch: Box::new(else_branch),
                span,
            })
        }
    }

    fn rewrite_var_ref(
        &mut self,
        name: &rumoca_core::Reference,
        subscripts: &[rumoca_core::Subscript],
        span: rumoca_core::Span,
    ) -> Result<rumoca_core::Expression, FlattenError> {
        if subscripts.is_empty() {
            if let Some(replaced) = substitute_scalar_var_ref(name, span, self.env)? {
                return Ok(replaced);
            }
            return Ok(rumoca_core::Expression::VarRef {
                name: name.clone(),
                subscripts: vec![],
                span,
            });
        }

        let rewritten_subscripts = self.rewrite_subscripts(subscripts)?;
        if self.env.locals.contains(name.as_str()) {
            return Ok(rumoca_core::Expression::VarRef {
                name: name.clone(),
                subscripts: rewritten_subscripts,
                span,
            });
        }
        if let Some(replaced) =
            substitute_indexed_constant_var_ref(name, rewritten_subscripts.clone(), span, self.env)?
        {
            return Ok(replaced);
        }

        Ok(rumoca_core::Expression::VarRef {
            name: name.clone(),
            subscripts: rewritten_subscripts,
            span,
        })
    }

    fn rewrite_field_access(
        &mut self,
        base: &rumoca_core::Expression,
        field: &str,
        field_def_id: rumoca_core::DefId,
        span: rumoca_core::Span,
    ) -> Result<rumoca_core::Expression, FlattenError> {
        let rewritten_base = self.rewrite_expression(base)?;
        if let rumoca_core::Expression::FunctionCall {
            name,
            args,
            is_constructor: true,
            ..
        } = &rewritten_base
        {
            if let Some(named_arg) = named_constructor_arg(args, field) {
                return Ok(named_arg.clone().with_span(span));
            }
            if args.is_empty()
                && let Some(resolved) =
                    resolve_constant_field_access(name.as_str(), field, span, self.env.ctx)
            {
                return Ok(resolved);
            }
        }
        if let rumoca_core::Expression::Index {
            base, subscripts, ..
        } = &rewritten_base
            && let Some(resolved) = resolve_indexed_constant_field_access(
                base,
                subscripts,
                field,
                span,
                self.env.ctx,
                self.env.live_vars,
            )
        {
            return self.rewrite_expression(&resolved);
        }
        if let rumoca_core::Expression::VarRef {
            name, subscripts, ..
        } = &rewritten_base
            && subscripts.is_empty()
            && !self.env.live_vars.contains(name.as_str())
            && !flat_member_is_live(name.as_str(), field, self.env.live_vars)
            && !reference_root_is_local(name, self.env.locals)
            && name.is_generated()
            && let Some(resolved) =
                resolve_constant_field_access(name.as_str(), field, span, self.env.ctx)
        {
            return Ok(resolved);
        }
        Ok(rumoca_core::Expression::FieldAccess {
            base: Box::new(rewritten_base),
            field: field.to_string(),
            field_def_id,
            span,
        })
    }
}

/// True when `<base>.<field>` is itself a variable of the instantiated flat model.
///
/// That variable already carries the component modification, so the declaration
/// default recorded for the whole record `<base>` must not be folded in its
/// place (MLS §7.2.4).
fn flat_member_is_live(base: &str, field: &str, live_vars: &rustc_hash::FxHashSet<String>) -> bool {
    let mut member = String::with_capacity(base.len() + field.len() + 1);
    member.push_str(base);
    member.push('.');
    member.push_str(field);
    live_vars.contains(&member)
}

impl FallibleStatementRewriter for KnownConstantSubstituter<'_> {}

fn substitute_indexed_constant_var_ref(
    name: &rumoca_core::Reference,
    subscripts: Vec<rumoca_core::Subscript>,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    if env.live_vars.contains(name.as_str()) {
        return Ok(None);
    }

    let constant_expr = if name.is_generated() {
        let Some(value) = resolve_constant_value_expr(name.as_str(), env.ctx) else {
            return Ok(None);
        };
        substitute_resolved_generated_constant(name.as_str(), value, span, env)?
    } else if let Some(value) = substitute_source_constant(name, span, env)? {
        value
    } else {
        if name.target_def_id().is_none()
            && generated_constant_candidate_exists(name.as_str(), env.ctx, env.scope)
        {
            return Err(FlattenError::missing_source_context(format!(
                "non-generated indexed constant reference `{}` has no resolved declaration identity",
                name.as_str()
            )));
        }
        return Ok(None);
    };
    if let Some(element) = select_constant_element(&constant_expr, &subscripts) {
        return Ok(Some(element.clone().with_span(span)));
    }
    Ok(Some(rumoca_core::Expression::Index {
        base: Box::new(constant_expr),
        subscripts,
        span,
    }))
}

/// The element a compile-time subscript tuple selects from a constant `{...}`
/// array value (MLS §10.5): `{"a", "b"}[2]` is `"b"`. Only literal in-range
/// indices through nested `{...}` constructors select; anything else keeps the
/// indexed expression.
fn select_constant_element<'value>(
    value: &'value rumoca_core::Expression,
    subscripts: &[rumoca_core::Subscript],
) -> Option<&'value rumoca_core::Expression> {
    let Some((first, rest)) = subscripts.split_first() else {
        return Some(value);
    };
    let rumoca_core::Expression::Array {
        elements,
        kind: rumoca_core::ArrayConstructor::Array,
        ..
    } = value
    else {
        return None;
    };
    let index = match first {
        rumoca_core::Subscript::Index { value, .. } => *value,
        rumoca_core::Subscript::Expr { expr, .. } => match expr.as_ref() {
            rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Integer(value),
                ..
            } => *value,
            _ => return None,
        },
        rumoca_core::Subscript::Colon { .. } => return None,
    };
    let element = elements.get(usize::try_from(index).ok()?.checked_sub(1)?)?;
    select_constant_element(element, rest)
}

fn substitute_scalar_var_ref(
    name: &rumoca_core::Reference,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    let key = name.as_str();
    if env.live_vars.contains(key) || reference_root_is_local(name, env.locals) {
        return Ok(None);
    }
    if env.ctx.expanded_component_keys.contains(key) {
        return Ok(None);
    }
    if inline_index_base_is_live_or_local(key, env.live_vars, env.locals) {
        return Ok(None);
    }
    if name.is_generated() {
        return substitute_generated_scalar_var_ref(name, span, env);
    }
    if name.target_def_id().is_some() {
        return match substitute_source_constant(name, span, env)? {
            Some(value) => Ok(Some(value)),
            None => record_member_source_constant(name, span, env),
        };
    }
    if generated_constant_candidate_exists(key, env.ctx, env.scope) {
        return Err(FlattenError::missing_source_context(format!(
            "non-generated constant reference `{key}` has no resolved declaration identity"
        )));
    }
    Ok(None)
}

/// Scalar and indexed reads have the same precedence (MLS §7.2–7.3).
/// An outer package argument overrides even an inherited extends binding
/// already materialized under the component's flattened name.
fn substitute_source_constant(
    name: &rumoca_core::Reference,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    let (identity, value) = if let Some(package) = env.package
        && (env.expanding.is_none() || name.component_ref().is_some_and(|p| p.parts().len() == 1))
        && let Some(declaration) = name.target_def_id()
        && !name.span().is_some_and(|source| {
            env.ctx
                .imported_constants
                .contains_key(&(declaration, source))
        })
        && let Some((binding, value)) = package.value(env.ctx, declaration)
    {
        (
            SemanticConstantId::Exposure {
                binding,
                declaration,
            },
            value,
        )
    } else if let Some(binding) = selected_source_constant(name, env.ctx) {
        binding
    } else if let Some((key, value)) = modified_constant_value(name.as_str(), env) {
        return substitute_resolved_generated_constant(&key, value, span, env).map(Some);
    } else if let Some(binding) = resolve_exposed_source_constant(name, span, env)? {
        binding
    } else {
        return Ok(None);
    };
    Ok(Some(substitute_resolved_source_constant(
        name.as_str(),
        identity,
        value,
        span,
        env,
    )?))
}

fn substitute_generated_scalar_var_ref(
    name: &rumoca_core::Reference,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    let key = name.as_str();
    let has_array_shape = reference_key_has_array_shape(key, env.ctx, env.scope);
    if env.prefer_scoped_parameters
        && !env.scope.is_empty()
        && let Some(expr) = substitute_scoped_scalar_var_ref(key, span, env)?
    {
        return Ok(Some(expr));
    }
    if let Some(v) = resolve_constant_value_expr_for_ref(name, env.ctx) {
        if has_array_shape && !constant_expr_preserves_array_shape(v) {
            return Ok(None);
        }
        return Ok(Some(substitute_resolved_generated_constant(
            key, v, span, env,
        )?));
    }
    if !has_array_shape && let Some(literal) = scalar_parameter_literal(key, span, env.ctx) {
        return Ok(Some(literal));
    }
    if let Some(expr) = resolve_inline_indexed_constant(key, span, env.ctx)? {
        return Ok(Some(expr));
    }
    if let Some(expr) = resolve_projected_constant_path(key, span, env.ctx) {
        let identity = ConstantExpansionId::Generated(key);
        if env.is_expanding(identity) {
            return Err(FlattenError::cyclic_constant_binding(
                key,
                env.expansion_chain(key),
                span,
            ));
        }
        let frame = ConstantExpansion {
            identity,
            display: key,
            parent: env.expanding,
        };
        let inner = ConstantSubstitutionEnv {
            expanding: Some(&frame),
            ..env
        };
        return Ok(Some(substitute_with_env(expr, inner)?));
    }
    if !env.prefer_scoped_parameters
        && !env.scope.is_empty()
        && let Some(expr) = substitute_scoped_scalar_var_ref(key, span, env)?
    {
        return Ok(Some(expr));
    }

    substitute_alias_resolved_scalar_var_ref(key, span, env)
}

fn substitute_alias_resolved_scalar_var_ref(
    key: &str,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    let Some(resolved_key) = resolve_varref_through_constant_aliases(key, env.ctx, env.scope)
    else {
        return Ok(None);
    };
    if resolved_key == key {
        return Ok(None);
    }
    if let Some(v) = resolve_constant_value_expr(&resolved_key, env.ctx) {
        if reference_key_has_array_shape(&resolved_key, env.ctx, env.scope)
            && !constant_expr_preserves_array_shape(v)
        {
            return Ok(None);
        }
        return Ok(Some(substitute_resolved_generated_constant(
            &resolved_key,
            v,
            span,
            env,
        )?));
    }
    if !reference_key_has_array_shape(&resolved_key, env.ctx, env.scope)
        && let Some(literal) = scalar_parameter_literal(&resolved_key, span, env.ctx)
    {
        return Ok(Some(literal));
    }
    if let Some(expr) = resolve_inline_indexed_constant(&resolved_key, span, env.ctx)? {
        return Ok(Some(expr));
    }
    Ok(Some(rumoca_core::Expression::VarRef {
        name: rumoca_core::Reference::generated(resolved_key),
        subscripts: vec![],
        span,
    }))
}

fn substitute_resolved_generated_constant(
    key: &str,
    expr: &rumoca_core::Expression,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<rumoca_core::Expression, FlattenError> {
    let identity = ConstantExpansionId::Generated(key);
    if env.is_expanding(identity) {
        let cycle_name = env.expanding_display(identity).unwrap_or(key);
        return Err(FlattenError::cyclic_constant_binding(
            cycle_name,
            env.expansion_chain(key),
            span,
        ));
    }
    let declaration_scope = parent_component_scope(key);
    let scope = if declaration_scope.is_empty() {
        env.scope
    } else {
        &declaration_scope
    };
    let frame = ConstantExpansion {
        identity,
        display: key,
        parent: env.expanding,
    };
    let inner = ConstantSubstitutionEnv {
        locals: binding_locals(),
        scope,
        expanding: Some(&frame),
        ..env
    };
    substitute_with_env(expr.clone().with_span(span), inner)
}

/// The binding an extends modification of the exposing package gives the
/// constant `key` names, read in `env.scope` (MLS §7.2): the rendered
/// exposing-package key itself, or, for a reference written inside the
/// package (`tableDensity` in a sibling binding), its scoped candidates.
/// Only a simple name is looked up through the enclosing scopes (MLS 3.7
/// §5.3.1); a composite name such as `world.g` starts at the component its
/// first part names and never reaches a same-spelled constant of an
/// enclosing scope. Read inside an exposing package (`col.cooling.Medium`),
/// the enclosing scopes are that package's: the components that reach it
/// (`col.cooling`, `col`) are not, and their own `Medium` may bind the name
/// differently.
fn modified_constant_value<'e>(
    key: &str,
    env: ConstantSubstitutionEnv<'e>,
) -> Option<(String, &'e rumoca_core::Expression)> {
    let scoped = if !key.contains('.') {
        scoped_lookup_candidates_with_scope(key, env.scope)
    } else {
        Vec::new()
    };
    std::iter::once(key.to_string())
        .chain(
            scoped
                .into_iter()
                .filter(|(_, scope)| {
                    env.exposures.is_empty()
                        || !env.ctx.component_members.contains_component_path(
                            &rumoca_core::ComponentPath::from_flat_path(scope),
                        )
                })
                .map(|(candidate, _)| candidate),
        )
        .find(|candidate| env.ctx.modified_constant_keys.contains(candidate.as_str()))
        .and_then(|candidate| {
            let value = resolve_constant_value_expr(&candidate, env.ctx)?;
            Some((candidate, value))
        })
}

fn substitute_resolved_source_constant(
    display: &str,
    semantic_id: SemanticConstantId,
    expr: &rumoca_core::Expression,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<rumoca_core::Expression, FlattenError> {
    let identity = ConstantExpansionId::Semantic(semantic_id);
    if env.is_expanding(identity) {
        let cycle_name = env.expanding_display(identity).unwrap_or(display);
        return Err(FlattenError::cyclic_constant_binding(
            cycle_name,
            env.expansion_chain(display),
            span,
        ));
    }
    // The binding reads the package the constant is exposed through, so a
    // sibling constant it names resolves there (MLS §5.3.2).
    let exposing_scope = parent_component_scope(display);
    let frame = ConstantExpansion {
        identity,
        display,
        parent: env.expanding,
    };
    let inner = ConstantSubstitutionEnv {
        expanding: Some(&frame),
        locals: binding_locals(),
        scope: if exposing_scope.is_empty() {
            env.scope
        } else {
            &exposing_scope
        },
        // A declaration read as an element of the package that exposes it is
        // evaluated in that package: the names its binding reads resolve
        // there (MLS §7.3, §5.3), not in the declaring class.
        exposures: match semantic_id {
            SemanticConstantId::Exposure { binding, .. } => {
                std::slice::from_ref(binding.scope(env.ctx))
            }
            SemanticConstantId::Occurrence(_) | SemanticConstantId::Declaration(_) => env.exposures,
        },
        ..env
    };
    substitute_with_env(expr.clone().with_span(span), inner)
}

fn substitute_scoped_scalar_var_ref(
    key: &str,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    for (candidate, candidate_scope) in scoped_lookup_candidates_with_scope(key, env.scope) {
        if candidate == key {
            continue;
        }
        let candidate_has_array_shape =
            reference_key_has_array_shape(&candidate, env.ctx, &candidate_scope);
        if !candidate_has_array_shape
            && let Some(literal) = scalar_parameter_literal(&candidate, span, env.ctx)
        {
            return Ok(Some(literal));
        }
        if let Some(v) = resolve_constant_value_expr(&candidate, env.ctx) {
            if candidate_has_array_shape && !constant_expr_preserves_array_shape(v) {
                continue;
            }
            let candidate_env = env.with_scope(&candidate_scope);
            return Ok(Some(substitute_resolved_generated_constant(
                &candidate,
                v,
                span,
                candidate_env,
            )?));
        }
        if let Some(expr) = resolve_inline_indexed_constant(&candidate, span, env.ctx)? {
            return Ok(Some(expr));
        }
    }
    Ok(None)
}

fn inline_index_base_is_live_or_local(
    name: &str,
    live_vars: &rustc_hash::FxHashSet<String>,
    locals: &HashSet<String>,
) -> bool {
    let Some((base, _indices)) = split_inline_indexed_name(name) else {
        return false;
    };
    live_vars.contains(base) || locals.contains(base)
}

fn reference_root_is_local(name: &rumoca_core::Reference, locals: &HashSet<String>) -> bool {
    if let Some(component_ref) = name.component_ref()
        && let Some(root) = component_ref.parts().first()
    {
        return locals.contains(root.ident.as_str());
    }

    rumoca_core::first_path_segment_without_index(name.as_str())
        .is_some_and(|root| locals.contains(root))
}

pub(super) fn substitute_known_constants_statement(
    statement: &mut rumoca_core::Statement,
    ctx: &Context,
    live_vars: &rustc_hash::FxHashSet<String>,
    locals: &HashSet<String>,
    scope: &str,
) -> Result<(), FlattenError> {
    substitute_exposed_constants_statement(statement, ctx, live_vars, locals, scope, &[])
}

/// [`substitute_known_constants_statement`] inside a function body exposed
/// through `exposures` (see `function_exposures`).
pub(super) fn substitute_exposed_constants_statement(
    statement: &mut rumoca_core::Statement,
    ctx: &Context,
    live_vars: &rustc_hash::FxHashSet<String>,
    locals: &HashSet<String>,
    scope: &str,
    exposures: &[String],
) -> Result<(), FlattenError> {
    *statement = KnownConstantSubstituter {
        env: ConstantSubstitutionEnv {
            ctx,
            live_vars,
            locals,
            scope,
            prefer_scoped_parameters: false,
            expanding: None,
            exposures,
            package: None,
        },
    }
    .rewrite_statement(statement)?;
    Ok(())
}

/// Resolve a source constant reference, taking the value the packages that
/// expose the enclosing function give the declaration (MLS §7.3).
fn resolve_exposed_source_constant<'a>(
    name: &rumoca_core::Reference,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'a>,
) -> Result<Option<(SemanticConstantId, &'a rumoca_core::Expression)>, FlattenError> {
    // A written package prefix selects its own exposure. Qualification
    // preserves the source parts even for a bare name (MLS §5.3).
    if !env.exposures.is_empty()
        && let Some([.., prefix, _]) = name.component_ref().map(|path| path.parts())
        && env.ctx.package_def_ids.contains(&prefix.def_id)
    {
        return Ok(unmodified_source_constant(name, env.ctx));
    }
    if let Some(declaration) = name.target_def_id()
        && let Some(value) = super::function_exposures::exposed_constant_value(
            env.ctx,
            env.exposures,
            declaration,
            name.as_str(),
            span,
        )?
    {
        return Ok(Some((SemanticConstantId::Declaration(declaration), value)));
    }
    Ok(unmodified_source_constant(name, env.ctx))
}

/// Fold known constants in one expression of a function exposed through
/// `exposures` (see `function_exposures`).
pub(super) fn substitute_exposed_constants_expr(
    expr: rumoca_core::Expression,
    ctx: &Context,
    live_vars: &rustc_hash::FxHashSet<String>,
    locals: &HashSet<String>,
    scope: &str,
    exposures: &[String],
) -> Result<rumoca_core::Expression, FlattenError> {
    substitute_with_env(
        expr,
        ConstantSubstitutionEnv {
            ctx,
            live_vars,
            locals,
            scope,
            prefer_scoped_parameters: false,
            expanding: None,
            exposures,
            package: None,
        },
    )
}

/// Fold a member of a record constant (`data.R_s`, `Medium.data.R_s`).
///
/// The reference's target is the record field declaration, which has no value
/// of its own; MLS §12.6 gives the member the value of the matching field of
/// the record constant's binding. The record is found through the package slot
/// that exposes it, or as the innermost referenced component that is a
/// constant: as its instance's package binds it (MLS §7.2), then through the
/// function's exposing packages (MLS §7.3), then by its declaration.
fn record_member_source_constant(
    name: &rumoca_core::Reference,
    span: rumoca_core::Span,
    env: ConstantSubstitutionEnv<'_>,
) -> Result<Option<rumoca_core::Expression>, FlattenError> {
    if let Some((key, value)) = record_member_constant_value(name, env.ctx) {
        return substitute_resolved_generated_constant(&key, &value, span, env).map(Some);
    }
    let Some(parts) = name
        .component_ref()
        .map(rumoca_core::ComponentReference::parts)
    else {
        return Ok(None);
    };
    if parts.iter().any(|part| !part.subs.is_empty()) {
        return Ok(None);
    }
    for root in (0..parts.len().saturating_sub(1)).rev() {
        let declaration = parts[root].def_id;
        // MLS §7.2: this instance's record first, as an extends modification
        // of its package binds it (`extends Base(data = Datas.Air)`). Two
        // packages of one base share the declaration of `data`, not its value
        // (#751: air beside methane read as one gas).
        let instance_record = rumoca_core::ComponentPath::from_parts(
            parts[..=root].iter().map(|part| part.ident.as_str()),
        )
        .to_flat_string();
        let modified = modified_constant_value(&instance_record, env).map(|(_, value)| value);
        let exposed = super::function_exposures::exposed_constant_value(
            env.ctx,
            env.exposures,
            declaration,
            name.as_str(),
            span,
        )?;
        let Some(record) = modified
            .or(exposed)
            .or_else(|| env.ctx.declaration_constant_value(name, declaration))
        else {
            continue;
        };
        let Some(value) = project_record_constant(record, &parts[root + 1..], env.ctx) else {
            return Ok(None);
        };
        return substitute_resolved_generated_constant(name.as_str(), &value, span, env).map(Some);
    }
    Ok(None)
}

/// The function locals visible in an expanded constant binding: none.
///
/// A reference to a function local is never expanded (it keeps its symbolic
/// form above), so every binding this module expands belongs to a constant
/// declared outside the function. Its names resolve where it is declared
/// (MLS 3.7 §5.3), so a function local of the same name (`npol` in
/// `TableBased.specificEntropy`, shadowing the package constant a sibling
/// binding names) must not capture them.
fn binding_locals() -> &'static HashSet<String> {
    static NO_LOCALS: std::sync::LazyLock<HashSet<String>> = std::sync::LazyLock::new(HashSet::new);
    &NO_LOCALS
}
