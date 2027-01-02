//! Boolean expression evaluation for the flatten phase.
//!
//! This module handles evaluation of boolean expressions during flattening:
//! - Literal boolean evaluation
//! - Parameter-based boolean evaluation
//! - Structural parameter checking (MLS §18.3)
//! - Enum value comparison

use rumoca_ir_ast as ast;

use crate::Context;
use crate::equations::build_qualified_name;

struct FlattenScalarAdapter<'a> {
    ctx: Option<&'a Context>,
    structural_only: bool,
    /// Read only `final` and `Evaluate = true` parameters, so a value folded
    /// under it holds for every value any other parameter may take.
    evaluable_only: bool,
}

impl FlattenScalarAdapter<'_> {
    /// Whether this fold must not read the parameter `name`.
    fn refuses(&self, ctx: &Context, name: &str, prefix: &ast::QualifiedName) -> bool {
        (self.structural_only && scoped_set_contains(&ctx.non_structural_params, name, prefix))
            || (self.evaluable_only && !evaluable_parameter(ctx, name, prefix))
    }
}

/// Whether `name` is a constant or a `final`/`Evaluate = true` parameter: a
/// classified value that is not an ordinary (tunable) parameter. An
/// unclassified name is not one.
fn evaluable_parameter(ctx: &Context, name: &str, prefix: &ast::QualifiedName) -> bool {
    scoped_set_contains(&ctx.structural_params, name, prefix)
        && !scoped_set_contains(&ctx.tunable_params, name, prefix)
}

impl FlattenScalarAdapter<'_> {
    /// True when any operand names a parameter this fold must not read.
    fn refuses_non_structural(
        &self,
        operands: [&ast::Expression; 2],
        prefix: &ast::QualifiedName,
    ) -> bool {
        let Some(ctx) = self.ctx else {
            return false;
        };
        operands.into_iter().any(|operand| {
            ast::expression_component_path(operand)
                .is_some_and(|path| self.refuses(ctx, &path.to_flat_string(), prefix))
        })
    }
}

fn is_integer_conversion(ctx: Option<&Context>, function: &ast::ComponentReference) -> bool {
    ctx.is_some_and(|ctx| {
        ctx.predefined_intrinsics.is_predefined(
            rumoca_core::BuiltinFunction::Integer,
            function.target_def_id(),
        )
    })
}

impl rumoca_eval_ast::ast_scalar::AstScalarContext for FlattenScalarAdapter<'_> {
    fn lookup_integer(&self, expr: &ast::Expression, scope: &str, _depth: usize) -> Option<i64> {
        let ctx = self.ctx?;
        let name = ast::expression_component_path(expr)?.to_flat_string();
        let prefix = ast::QualifiedName::from_dotted(scope);
        if self.refuses(ctx, &name, &prefix) {
            return None;
        }
        scoped_lookup_integer_param(ctx, &name, &prefix)
    }

    fn lookup_real(&self, expr: &ast::Expression, scope: &str, _depth: usize) -> Option<f64> {
        let ctx = self.ctx?;
        let name = ast::expression_component_path(expr)?.to_flat_string();
        let prefix = ast::QualifiedName::from_dotted(scope);
        if self.refuses(ctx, &name, &prefix) {
            return None;
        }
        scoped_lookup_real_param(ctx, &name, &prefix)
            .or_else(|| scoped_lookup_integer_param(ctx, &name, &prefix).map(|value| value as f64))
    }

    fn lookup_boolean(&self, expr: &ast::Expression, scope: &str, _depth: usize) -> Option<bool> {
        let ctx = self.ctx?;
        let name = ast::expression_component_path(expr)?.to_flat_string();
        let prefix = ast::QualifiedName::from_dotted(scope);
        if self.refuses(ctx, &name, &prefix) {
            return None;
        }
        scoped_lookup_map(ctx.values.booleans(), &name, &prefix)
    }

    fn call_integer(
        &self,
        function: &ast::ComponentReference,
        args: &[ast::Expression],
        scope: &str,
        depth: usize,
        span: rumoca_core::Span,
    ) -> Option<i64> {
        // MLS §3.7.2. Keep the caller's lookup policy while evaluating the
        // operand, including a structural guard inside a when-equation.
        if is_integer_conversion(self.ctx, function) {
            let [arg] = args else { return None };
            let real = rumoca_eval_ast::ast_scalar::eval_real(arg, self, scope, depth)?;
            return self.coerce_integral_real(rumoca_core::modelica_integer_value(real), span);
        }
        let ctx = self.ctx?;
        if ctx
            .predefined_intrinsics
            .is_cardinality(function.target_def_id())
        {
            return lookup_cardinality(Some(ctx), args, &ast::QualifiedName::from_dotted(scope));
        }
        if self.structural_only {
            return None;
        }
        crate::eval_const_integer_function_with_scope(function, args, ctx, scope)
    }

    fn call_boolean(
        &self,
        function: &ast::ComponentReference,
        args: &[ast::Expression],
        scope: &str,
        _depth: usize,
        _span: rumoca_core::Span,
    ) -> Option<bool> {
        let prefix = ast::QualifiedName::from_dotted(scope);
        match self
            .ctx?
            .predefined_intrinsics
            .graph_operator(function.target_def_id())
        {
            Some("isRoot") => lookup_vcg_is_root(self.ctx, args, &prefix),
            Some("rooted") => lookup_vcg_rooted(self.ctx, args, &prefix),
            _ => None,
        }
    }

    fn call_real(
        &self,
        function: &ast::ComponentReference,
        args: &[ast::Expression],
        scope: &str,
        depth: usize,
        span: rumoca_core::Span,
    ) -> Option<f64> {
        if is_integer_conversion(self.ctx, function) {
            return self
                .call_integer(function, args, scope, depth, span)
                .map(|n| n as f64);
        }
        if self.structural_only {
            return None;
        }
        crate::eval_const_real_function_with_scope(function, args, self.ctx?, scope)
    }

    fn enum_equal(
        &self,
        lhs: &ast::Expression,
        rhs: &ast::Expression,
        scope: &str,
        _depth: usize,
    ) -> Option<bool> {
        let prefix = ast::QualifiedName::from_dotted(scope);
        // Same refusal as the scalar lookups: under `structural_only` a
        // non-structural parameter must not decide a structural fold, or a
        // conditional that has to survive to runtime is eliminated here.
        if self.refuses_non_structural([lhs, rhs], &prefix) {
            return None;
        }
        let lhs = try_resolve_enum_value(self.ctx, lhs, &prefix)?;
        let rhs = try_resolve_enum_value(self.ctx, rhs, &prefix)?;
        // Values of different enumeration types are a type error, never
        // `false`: the comparison stays undecided (MLS 3.7 §10.6.6).
        rumoca_core::enum_values_compare(&lhs, &rhs)
    }

    fn coerce_integral_real(&self, value: f64, _span: rumoca_core::Span) -> Option<i64> {
        (value >= i64::MIN as f64 && value < -(i64::MIN as f64)).then_some(value as i64)
    }

    fn integer_binary(
        &self,
        op: &rumoca_core::OpBinary,
        lhs: i64,
        rhs: i64,
        _span: rumoca_core::Span,
    ) -> Option<i64> {
        rumoca_core::eval_ast_integer_binary(op, lhs, rhs)
    }
}

pub(crate) fn try_eval_integer_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<i64> {
    rumoca_eval_ast::ast_scalar::eval_integer(
        expr,
        &FlattenScalarAdapter {
            ctx: Some(ctx),
            structural_only: false,
            evaluable_only: false,
        },
        scope,
        0,
    )
}

pub(crate) fn try_eval_real_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<f64> {
    rumoca_eval_ast::ast_scalar::eval_real(
        expr,
        &FlattenScalarAdapter {
            ctx: Some(ctx),
            structural_only: false,
            evaluable_only: false,
        },
        scope,
        0,
    )
}

pub(crate) fn try_eval_boolean_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<bool> {
    rumoca_eval_ast::ast_scalar::eval_boolean(
        expr,
        &FlattenScalarAdapter {
            ctx: Some(ctx),
            structural_only: false,
            evaluable_only: false,
        },
        scope,
        0,
    )
}

/// Try to evaluate an expression to a constant boolean for structural branch selection.
///
/// Per MLS §18.3, compile-time branch selection is only safe for structural
/// quantities (e.g., parameters marked `Evaluate=true`, `final` parameters, and
/// constants). Non-structural parameters must not be folded here.
///
/// Whether `expr` reads an ordinary parameter (fixed, without `Evaluate=true`
/// or `final`): a branch selection over it fixes that parameter, so it is
/// left to DAE construction (SPEC_0040 DAE-C22).
pub(crate) fn reads_tunable_parameter(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> bool {
    ast::collect_component_refs(expr)
        .iter()
        .any(|reference| scoped_set_contains(&ctx.tunable_params, &reference.to_string(), prefix))
}

/// The first non-evaluable parameter (MLS 3.7 section 4.5: `fixed = false`
/// or `Evaluate = false`) `expr` reads; a condition reading one is not
/// evaluable, so no branch is selected on it at translation.
pub(crate) fn non_evaluable_parameter_read(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<String> {
    ast::collect_component_refs(expr)
        .iter()
        .map(ToString::to_string)
        .find(|name| scoped_set_contains(&ctx.non_evaluable_params, name, prefix))
}

/// Whether `expr` reads any parameter, `final` and `Evaluate = true` ones
/// included: a `final` parameter bound to an ordinary one still carries that
/// parameter's value into a structural use (SPEC_0022 DECL-037), and DAE
/// construction closes the recorded reads over their bindings.
pub(crate) fn reads_parameter(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> bool {
    ast::collect_component_refs(expr).iter().any(|reference| {
        let name = reference.to_string();
        scoped_set_contains(&ctx.structural_params, &name, prefix)
            || scoped_set_contains(&ctx.non_structural_params, &name, prefix)
    })
}

/// Check if an expression only references structural parameters (Evaluate=true or final).
///
/// Returns true if:
/// - The expression is a literal (no variable references)
/// - All variable references are to structural parameters
///
/// This is used to determine if an expression is safe for compile-time evaluation
/// per MLS §18.3.
pub(crate) fn is_structural_expression(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> bool {
    match expr {
        // Literals are always safe
        ast::Expression::Terminal { .. } => true,

        // Check if component reference is a parameter with a known value
        ast::Expression::ComponentReference(cr) => {
            let cref_name = cr.to_string();

            // Parameters explicitly declared with `fixed=false` are
            // non-structural and must not be folded.
            if scoped_set_contains(&ctx.non_structural_params, &cref_name, prefix) {
                return false;
            }

            // Check if it's a structural parameter (Evaluate=true or final)
            if scoped_set_contains(&ctx.structural_params, &cref_name, prefix) {
                return true;
            }

            // Compile-time constants injected from package/class scopes are
            // structural by definition.
            if scoped_lookup_map(&ctx.constant_values, &cref_name, prefix).is_some() {
                return true;
            }

            // Fallback for constants/parameters injected from class/package scopes
            // that are tracked in scalar lookup maps.
            if scoped_lookup_integer_param(ctx, &cref_name, prefix).is_some()
                || scoped_lookup_map(ctx.values.booleans(), &cref_name, prefix).is_some()
                || scoped_lookup_map(ctx.values.enumerations(), &cref_name, prefix).is_some()
            {
                return true;
            }

            // Check if it's likely an enumeration literal (not a known parameter)
            // Enumeration literals like Types.FilterType.LowPass are constants
            // They have multiple parts and don't exist as parameters
            if cr.parts.len() > 1 {
                // If it has multiple parts and isn't a known parameter,
                // treat as constant (likely an enumeration literal)
                return true;
            }

            false
        }

        // Recursively check sub-expressions
        ast::Expression::Unary { rhs, .. } => is_structural_expression(ctx, rhs, prefix),

        ast::Expression::Parenthesized { inner, .. } => {
            is_structural_expression(ctx, inner, prefix)
        }

        ast::Expression::Binary { lhs, rhs, .. } => {
            is_structural_expression(ctx, lhs, prefix) && is_structural_expression(ctx, rhs, prefix)
        }

        // Connection graph functions and cardinality are structural (MLS §9.4, §3.7.2.3)
        // They determine connectivity which is known at compile time
        ast::Expression::FunctionCall { comp, .. } => {
            ctx.predefined_intrinsics
                .graph_operator(comp.target_def_id())
                .is_some()
                || ctx
                    .predefined_intrinsics
                    .is_cardinality(comp.target_def_id())
        }

        // Other expressions are not safe (other function calls, arrays, etc.)
        _ => false,
    }
}

/// [`try_eval_structural_boolean`] that reads only `final` and
/// `Evaluate = true` parameters: a value it returns holds for every value any
/// other parameter may take at run time, so folding it fixes none of them
/// (`x > -p or b` with an `Evaluate = true` parameter `b = true` is `true` for
/// every `p`).
pub(crate) fn try_eval_evaluable_boolean(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<bool> {
    rumoca_eval_ast::ast_scalar::eval_boolean(
        expr,
        &FlattenScalarAdapter {
            ctx: Some(ctx),
            structural_only: true,
            evaluable_only: true,
        },
        &prefix.to_flat_string(),
        0,
    )
}

/// Try to evaluate a boolean expression, but only if it uses structural parameters.
///
/// This is the safe version that respects the Evaluate=true annotation (MLS §18.3).
/// Lookup of a non-structural value refuses to fold at the point where evaluation
/// reaches it. This preserves Modelica short-circuit semantics: `false and p`
/// does not read a non-structural `p`, while `true and p` remains unknown.
///
/// Returns Some(value) if:
/// - ast::Expression is a literal
/// - ast::Expression only uses structural parameters and can be evaluated
///
/// Returns None if:
/// - ast::Expression uses non-structural parameters
/// - ast::Expression cannot be evaluated
pub(crate) fn try_eval_structural_boolean(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<bool> {
    rumoca_eval_ast::ast_scalar::eval_boolean(
        expr,
        &FlattenScalarAdapter {
            ctx: Some(ctx),
            structural_only: true,
            evaluable_only: false,
        },
        &prefix.to_flat_string(),
        0,
    )
}

/// Inner implementation for boolean evaluation.
pub(crate) fn try_eval_boolean_with_ctx_inner(
    expr: &ast::Expression,
    ctx: Option<&Context>,
    prefix: &ast::QualifiedName,
) -> Option<bool> {
    rumoca_eval_ast::ast_scalar::eval_boolean(
        expr,
        &FlattenScalarAdapter {
            ctx,
            structural_only: false,
            evaluable_only: false,
        },
        &prefix.to_flat_string(),
        0,
    )
}

/// Try to resolve an expression to an enumeration value string.
///
/// For enumeration literals like `Types.FilterType.LowPass`, returns the qualified name.
/// For parameter references, tries to look up their bound enumeration value.
pub(crate) fn try_resolve_enum_value(
    ctx: Option<&Context>,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<String> {
    match expr {
        ast::Expression::ComponentReference(cr) => {
            let qualified_name = build_qualified_name(prefix, cr);

            // Check if this is a parameter with a known enumeration value
            if let Some(ctx) = ctx
                && let Some(enum_val) = ctx.get_enum_param(&qualified_name)
            {
                return Some(enum_val);
            }
            if let Some(ctx) = ctx {
                let cref_name = cr.to_string();
                if let Some(enum_val) =
                    scoped_lookup_map(ctx.values.enumerations(), &cref_name, prefix)
                {
                    return Some(enum_val);
                }
            }
            if let Some(ctx) = ctx
                && cr.parts.len() >= 2
            {
                let tail_name = cr
                    .parts
                    .iter()
                    .skip(1)
                    .map(|p| p.ident.text.to_string())
                    .collect::<Vec<_>>()
                    .join(".");
                let alt_name = if prefix.parts.is_empty() {
                    tail_name.clone()
                } else {
                    format!("{prefix}.{tail_name}")
                };
                if let Some(enum_val) = ctx.get_enum_param(&alt_name) {
                    return Some(enum_val);
                }
            }

            // If it looks like an enumeration literal (multiple parts, not a known parameter),
            // return the qualified name directly
            if cr.parts.len() > 1 {
                // It's likely an enumeration literal like Types.FilterType.LowPass
                // Return just the CR parts (not the prefix)
                let literal_name: Vec<String> =
                    cr.parts.iter().map(|p| p.ident.text.to_string()).collect();
                return Some(literal_name.join("."));
            }

            None
        }
        _ => None,
    }
}

fn scoped_lookup_real_param(ctx: &Context, name: &str, prefix: &ast::QualifiedName) -> Option<f64> {
    let name_path = rumoca_core::ComponentPath::from_flat_path(name);
    let scope_path = prefix.to_component_path();
    for candidate in rumoca_core::scoped_component_path_candidates(&name_path, &scope_path) {
        if let Some(value) = lookup_real_exact_or_unindexed(ctx, &candidate) {
            return Some(value);
        }
    }
    lookup_real_exact_or_unindexed(ctx, name)
}

/// A Real read of an exact key or its unindexed forms. An Integer converts
/// (MLS 3.7 §10.6.13); it has no Real copy to read.
fn lookup_real_exact_or_unindexed(ctx: &Context, key: &str) -> Option<f64> {
    let value = |key: &str| {
        ctx.values
            .reals()
            .get(key)
            .copied()
            .or_else(|| ctx.values.integers().get(key).map(|value| *value as f64))
    };
    value(key).or_else(|| {
        crate::path_utils::unindexed_lookup_variants(key)
            .into_iter()
            .find_map(|candidate| value(&candidate))
    })
}

/// Evaluate an integer expression for comparison through the shared AST scalar
/// interpreter, retaining flatten's scoped lookup and cardinality policy.
pub(crate) fn try_eval_integer_for_comparison(
    ctx: Option<&Context>,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<i64> {
    rumoca_eval_ast::ast_scalar::eval_integer(
        expr,
        &FlattenScalarAdapter {
            ctx,
            structural_only: false,
            evaluable_only: false,
        },
        &prefix.to_flat_string(),
        0,
    )
}

/// Look up `cardinality(c)` in the pre-computed cardinality counts (MLS §3.7.2.3).
///
/// Qualifies the connector argument using the current prefix and looks up the count
/// in `ctx.cardinality_counts`. Returns 0 for connectors with no connections.
fn lookup_cardinality(
    ctx: Option<&Context>,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
) -> Option<i64> {
    let ctx = ctx?;
    let ast::Expression::ComponentReference(cr) = args.first()? else {
        return None;
    };
    let path = build_qualified_name(prefix, cr);
    // MLS §9.4.2: cardinality() returns 0 for unconnected connectors; missing
    // map entry means the connector has no connections recorded, which is 0.
    Some(*ctx.cardinality_counts.get(&path).unwrap_or(&0))
}

fn scoped_lookup_map<T: Clone>(
    map: &rustc_hash::FxHashMap<String, T>,
    name: &str,
    prefix: &ast::QualifiedName,
) -> Option<T> {
    let name_path = rumoca_core::ComponentPath::from_flat_path(name);
    let scope_path = prefix.to_component_path();
    for candidate in rumoca_core::scoped_component_path_candidates(&name_path, &scope_path) {
        if let Some(value) = lookup_map_exact_or_unindexed(map, &candidate) {
            return Some(value.clone());
        }
    }
    lookup_map_exact_or_unindexed(map, name).cloned()
}

fn scoped_lookup_integer_param(
    ctx: &Context,
    name: &str,
    prefix: &ast::QualifiedName,
) -> Option<i64> {
    let name_path = rumoca_core::ComponentPath::from_flat_path(name);
    let scope_path = prefix.to_component_path();
    for candidate in rumoca_core::scoped_component_path_candidates(&name_path, &scope_path) {
        if let Some(value) = lookup_integer_exact_or_unindexed(ctx, &candidate) {
            return Some(value);
        }
    }
    lookup_integer_exact_or_unindexed(ctx, name)
}

fn lookup_integer_exact_or_unindexed(ctx: &Context, key: &str) -> Option<i64> {
    if let Some(value) = ctx.get_integer_param(key) {
        return Some(value);
    }
    for candidate in crate::path_utils::unindexed_lookup_variants(key) {
        if let Some(value) = ctx.get_integer_param(&candidate) {
            return Some(value);
        }
    }
    None
}

fn lookup_map_exact_or_unindexed<'a, T>(
    map: &'a rustc_hash::FxHashMap<String, T>,
    key: &str,
) -> Option<&'a T> {
    if let Some(value) = map.get(key) {
        return Some(value);
    }
    for candidate in crate::path_utils::unindexed_lookup_variants(key) {
        if let Some(value) = map.get(&candidate) {
            return Some(value);
        }
    }
    None
}

fn scoped_set_contains(
    set: &std::collections::HashSet<String>,
    name: &str,
    prefix: &ast::QualifiedName,
) -> bool {
    let name_path = rumoca_core::ComponentPath::from_flat_path(name);
    let scope_path = prefix.to_component_path();
    for candidate in rumoca_core::scoped_component_path_candidates(&name_path, &scope_path) {
        if set_contains_exact_or_unindexed(set, &candidate) {
            return true;
        }
    }
    set_contains_exact_or_unindexed(set, name)
}

fn set_contains_exact_or_unindexed(set: &std::collections::HashSet<String>, key: &str) -> bool {
    if set.contains(key) {
        return true;
    }
    crate::path_utils::unindexed_lookup_variants(key)
        .iter()
        .any(|candidate| set.contains(candidate))
}

/// Look up `Connections.isRoot(R)` in the VCG map (MLS §9.4).
///
/// Qualifies the argument using the current prefix and looks up the result
/// in `ctx.vcg_is_root`. Falls back to `Some(true)` when no VCG data exists
/// (preserves previous behavior for models without overconstrained connectors).
fn lookup_vcg_is_root(
    ctx: Option<&Context>,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
) -> Option<bool> {
    let ctx = ctx?;
    let path = extract_vcg_arg_path(ctx, args, prefix)?;
    match ctx.vcg_is_root.get(&path) {
        Some(&val) => Some(val),
        None => Some(true), // Fallback for models without VCG data
    }
}

/// Look up `Connections.rooted(R)` in the VCG map (MLS §9.4).
///
/// Qualifies the argument using the current prefix and looks up the result
/// in `ctx.vcg_rooted`. Falls back to `Some(false)` when no VCG data exists
/// (preserves previous behavior for models without overconstrained connectors).
fn lookup_vcg_rooted(
    ctx: Option<&Context>,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
) -> Option<bool> {
    let ctx = ctx?;
    let path = extract_vcg_arg_path(ctx, args, prefix)?;
    match ctx.vcg_rooted.get(&path) {
        Some(&val) => Some(val),
        None => Some(false), // Fallback for models without VCG data
    }
}

/// Extract the qualified path from the first argument of a VCG function call.
///
/// `Connections.isRoot(frame_a.R)` with prefix "body" → "body.frame_a.R"
fn extract_vcg_arg_path(
    ctx: &Context,
    args: &[ast::Expression],
    prefix: &ast::QualifiedName,
) -> Option<String> {
    match args.first()? {
        ast::Expression::ComponentReference(cr) => Some(crate::vcg::node_name(ctx, prefix, cr)),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashSet;
    use std::sync::Arc;

    use super::*;
    use rumoca_ir_ast as ast;
    use rustc_hash::FxHashMap;

    fn prefix_with_subscript_dot() -> ast::QualifiedName {
        let mut prefix = ast::QualifiedName::new();
        prefix.push("pkg".to_string(), vec![]);
        prefix.push("arr[data.medium]".to_string(), vec![]);
        prefix
    }

    #[test]
    fn scoped_lookup_map_ignores_dot_inside_subscript_scope() {
        let mut map = FxHashMap::default();
        map.insert("pkg.arr[data.value".to_string(), 99);
        map.insert("pkg.value".to_string(), 7);

        let resolved = scoped_lookup_map(&map, "value", &prefix_with_subscript_dot());
        assert_eq!(resolved, Some(7));
    }

    #[test]
    fn scoped_lookup_map_uses_unindexed_array_element_scope() {
        let mut map = FxHashMap::default();
        map.insert("adaptor.filter.transferFunction.nx".to_string(), 1);

        let prefix = ast::QualifiedName::from_dotted("adaptor.filter[1].transferFunction[1]");
        let resolved = scoped_lookup_map(&map, "nx", &prefix);
        assert_eq!(resolved, Some(1));
    }

    #[test]
    fn scoped_lookup_map_prefers_indexed_scope_override() {
        let mut map = FxHashMap::default();
        map.insert("adaptor.filter.transferFunction.nx".to_string(), 1);
        map.insert("adaptor.filter[1].transferFunction[1].nx".to_string(), 0);

        let prefix = ast::QualifiedName::from_dotted("adaptor.filter[1].transferFunction[1]");
        let resolved = scoped_lookup_map(&map, "nx", &prefix);
        assert_eq!(resolved, Some(0));
    }

    #[test]
    fn scoped_set_contains_ignores_dot_inside_subscript_scope() {
        let set = HashSet::from(["pkg.arr[data.flag".to_string()]);
        assert!(
            !scoped_set_contains(&set, "flag", &prefix_with_subscript_dot()),
            "dot inside bracketed subscripts must not create a valid parent scope"
        );
    }

    fn token(text: &str) -> rumoca_core::Token {
        rumoca_core::Token {
            text: Arc::from(text.to_string()),
            ..rumoca_core::Token::default()
        }
    }

    fn comp_ref(path: &str) -> ast::ComponentReference {
        ast::ComponentReference {
            local: false,
            parts: crate::path_utils::segments(path)
                .into_iter()
                .enumerate()
                .map(|(index, part)| ast::ComponentRefPart {
                    ident: token(part),
                    subs: None,
                    def_id: Some(rumoca_core::DefId::new(u64::from(11_001 + index as u32))),
                })
                .collect(),
            span: rumoca_core::Span::DUMMY,
            qualified_display_name: None,
        }
    }

    fn cref_expr(path: &str) -> ast::Expression {
        ast::Expression::ComponentReference(comp_ref(path))
    }

    fn eq_expr(lhs: ast::Expression, rhs: ast::Expression) -> ast::Expression {
        ast::Expression::Binary {
            op: rumoca_core::OpBinary::Eq,
            lhs: Arc::new(lhs),
            rhs: Arc::new(rhs),
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn int_expr(value: i64) -> ast::Expression {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token: token(&value.to_string()),
            span: rumoca_core::Span::DUMMY,
        }
    }

    fn bool_expr(value: bool) -> ast::Expression {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::Bool,
            token: token(if value { "true" } else { "false" }),
            span: rumoca_core::Span::DUMMY,
        }
    }

    #[test]
    fn integer_comparison_uses_unindexed_integral_real_scope() {
        let mut ctx = Context::new();
        ctx.values
            .reals_mut()
            .insert("adaptor.filter.transferFunction[1].nx".to_string(), 1.0);

        let prefix = ast::QualifiedName::from_dotted("adaptor.filter[1].transferFunction[1]");
        let expr = eq_expr(cref_expr("nx"), int_expr(0));
        let value = try_eval_boolean_with_ctx_inner(&expr, Some(&ctx), &prefix);
        assert_eq!(value, Some(false));
    }

    #[test]
    fn enum_equality_accepts_suffix_qualification() {
        let mut ctx = Context::new();
        ctx.values.enumerations_mut().insert(
            "controllerType".to_string(),
            "Modelica.Blocks.Types.SimpleController.PI".to_string(),
        );

        let expr = eq_expr(
            cref_expr("controllerType"),
            cref_expr("SimpleController.PI"),
        );
        let value = try_eval_boolean_with_ctx_inner(&expr, Some(&ctx), &ast::QualifiedName::new());
        assert_eq!(value, Some(true));
    }

    #[test]
    fn enum_equality_accepts_shared_type_literal_tail() {
        let mut ctx = Context::new();
        ctx.values.enumerations_mut().insert(
            "frameResolve".to_string(),
            "sensor_frame_a2.MultiBody.Types.ResolveInFrameA.frame_resolve".to_string(),
        );

        let expr = eq_expr(
            cref_expr("frameResolve"),
            cref_expr("Modelica.Mechanics.MultiBody.Types.ResolveInFrameA.frame_resolve"),
        );
        let value = try_eval_boolean_with_ctx_inner(&expr, Some(&ctx), &ast::QualifiedName::new());
        assert_eq!(value, Some(true));
    }

    #[test]
    fn enum_equality_of_different_enum_types_is_not_decided() {
        let mut ctx = Context::new();
        ctx.values.enumerations_mut().insert(
            "mode".to_string(),
            "Modelica.Blocks.Types.Init.PI".to_string(),
        );

        let expr = eq_expr(
            cref_expr("mode"),
            cref_expr("Modelica.Blocks.Types.SimpleController.PI"),
        );
        let value = try_eval_boolean_with_ctx_inner(&expr, Some(&ctx), &ast::QualifiedName::new());
        assert_eq!(value, None, "a type error, never `false` (MLS 3.7 §10.6.6)");
    }

    #[test]
    fn non_structural_boolean_parameter_is_not_structural() {
        let mut ctx = Context::new();
        ctx.values.booleans_mut().insert("cp".to_string(), false);
        ctx.non_structural_params.insert("cp".to_string());

        let expr = cref_expr("cp");
        assert!(
            !is_structural_expression(&ctx, &expr, &ast::QualifiedName::new()),
            "plain known boolean parameter must not be treated as structural"
        );
        assert_eq!(
            try_eval_structural_boolean(&ctx, &expr, &ast::QualifiedName::new()),
            None
        );
    }

    #[test]
    fn structural_short_circuit_does_not_read_non_structural_rhs() {
        let mut ctx = Context::new();
        ctx.values.booleans_mut().insert("p".to_string(), true);
        ctx.non_structural_params.insert("p".to_string());
        let and = |lhs, rhs| ast::Expression::Binary {
            op: rumoca_core::OpBinary::And,
            lhs: Arc::new(lhs),
            rhs: Arc::new(rhs),
            span: rumoca_core::Span::DUMMY,
        };

        assert_eq!(
            try_eval_structural_boolean(
                &ctx,
                &and(bool_expr(false), cref_expr("p")),
                &ast::QualifiedName::new(),
            ),
            Some(false),
        );
        assert_eq!(
            try_eval_structural_boolean(
                &ctx,
                &and(bool_expr(true), cref_expr("p")),
                &ast::QualifiedName::new(),
            ),
            None,
        );
    }

    #[test]
    fn structural_parameter_can_be_evaluated_for_branch_selection() {
        let mut ctx = Context::new();
        ctx.values.booleans_mut().insert("cp".to_string(), false);
        ctx.structural_params.insert("cp".to_string());

        let expr = cref_expr("cp");
        assert!(is_structural_expression(
            &ctx,
            &expr,
            &ast::QualifiedName::new()
        ));
        assert_eq!(
            try_eval_structural_boolean(&ctx, &expr, &ast::QualifiedName::new()),
            Some(false)
        );
    }

    #[test]
    fn known_constant_boolean_from_lookup_is_structural() {
        let mut ctx = Context::new();
        ctx.values
            .booleans_mut()
            .insert("fixedX".to_string(), false);

        let expr = cref_expr("fixedX");
        assert!(is_structural_expression(
            &ctx,
            &expr,
            &ast::QualifiedName::new()
        ));
        assert_eq!(
            try_eval_structural_boolean(&ctx, &expr, &ast::QualifiedName::new()),
            Some(false)
        );
    }

    /// A Real read converts an Integer (MLS 3.7 §10.6.13), which has no Real
    /// copy.
    #[test]
    fn a_real_lookup_reads_an_integer() {
        let mut ctx = Context::new();
        ctx.values.integers_mut().insert("pipe.n".to_string(), 3);
        assert_eq!(lookup_real_exact_or_unindexed(&ctx, "pipe.n"), Some(3.0));
        assert_eq!(lookup_real_exact_or_unindexed(&ctx, "pipe[2].n"), Some(3.0));
    }
}
