//! AST expression evaluation for the instantiate phase.
//!
//! This module handles evaluation of expressions during instantiation:
//! - Boolean conditions for conditional components (MLS §4.8)
//! - Integer expressions for array dimensions (MLS §10.1)
//! - Enum comparisons for parameter-based conditions
//! - StateSelect parsing from annotations

mod array_indices;
mod boolean_attribute;
mod class_lookup;
mod component_params;
mod enum_literal;
mod function_eval;
mod indexed_binding;
mod record_integers;
mod scoped_condition;
#[cfg(test)]
mod short_function_name_tests;

use crate::ast_scalar::{self, AstScalarContext};
use rumoca_core::{
    IntegerBinaryOperator, eval_integer_binary as eval_common_integer_binary,
    eval_integer_div_builtin,
};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;
use rustc_hash::FxHashMap;
use std::borrow::Cow;

pub use array_indices::{ArrayIndexTuples, array_index_tuples, generate_array_indices};
pub use boolean_attribute::{eval_boolean_attribute_values, try_eval_uniform_boolean_attribute};
use class_lookup::{resolve_class_constant_binding, resolve_component_ref_from_record_defaults};
pub(super) use component_params::{
    component_expr_for_structural_eval, component_ref_to_dotted_no_subscripts,
    enclosing_scope_candidates,
};
pub use component_params::{
    eval_state_select_expr, eval_state_select_expr_with_source_scope, expr_to_string,
    extract_binding, extract_bool_params_with_mods, extract_int_params_with_mods,
    extract_real_params_with_mods, parse_state_select, propagate_record_alias_integer_params,
    propagate_scoped_record_alias_integer_params, try_eval_string_expr,
    try_eval_string_expr_with_source_scope,
};
pub use function_eval::{evaluate_array_dimensions, try_eval_integer_shape_expr};
use scoped_condition::eval_scoped_string_condition_with_depth;

/// Maximum combined recursion depth for instantiation-time evaluation.
///
/// Integer, Boolean, enumeration, and condition evaluators recurse into one
/// another and share one depth count, so they share one bound: a condition
/// reached from an array dimension continues the dimension's depth.
const MAX_EXPR_EVAL_DEPTH: usize = 20;

/// A class's effective components (own and inherited), shared: a resolver may
/// hand the same answer to every question about one class.
pub type ClassComponents = std::rc::Rc<IndexMap<String, ast::Component>>;

/// Resolves the effective components of a class of the tree, inherited ones
/// included.
pub type ClassComponentsFn = fn(&ast::ClassTree, &ast::ClassDef) -> ClassComponents;

#[derive(Clone, Copy)]
struct InstanceIntegers<'a> {
    scope: &'a ast::QualifiedName,
    values: &'a FxHashMap<String, i64>,
}

/// What evaluation asks of the phase that runs it: a class's effective
/// components, and the path of the scope a modification was written in.
#[derive(Clone, Copy)]
pub struct Resolvers<'a> {
    class_components: ClassComponentsFn,
    scope_paths: &'a dyn ast::ScopePaths,
    instance_integers: Option<InstanceIntegers<'a>>,
    outer_values: OuterValues<'a>,
    component_owner: Option<ast::BodyId>,
}

impl<'a> Resolvers<'a> {
    pub fn new(class_components: ClassComponentsFn, scope_paths: &'a dyn ast::ScopePaths) -> Self {
        Self {
            class_components,
            scope_paths,
            instance_integers: None,
            outer_values: OuterValues::default(),
            component_owner: None,
        }
    }

    /// Parameter and constant values already established in enclosing instances.
    #[must_use]
    pub fn with_instance_integers(
        mut self,
        scope: &'a ast::QualifiedName,
        values: &'a FxHashMap<String, i64>,
    ) -> Self {
        self.instance_integers = Some(InstanceIntegers { scope, values });
        self
    }

    /// The occurrence whose effective declarations and modifications the
    /// evaluator is inspecting.
    #[must_use]
    pub fn with_component_owner(mut self, owner: Option<ast::BodyId>) -> Self {
        self.component_owner = owner;
        self
    }

    /// The class's resolved inner instance values (MLS §5.4).
    #[must_use]
    pub fn with_outer_values(mut self, values: OuterValues<'a>) -> Self {
        self.outer_values = values;
        self
    }

    /// The effective components of `class`. Implementations return the
    /// class's own components when inherited expansion is unavailable.
    pub fn class_components(
        &self,
        tree: &ast::ClassTree,
        class: &ast::ClassDef,
    ) -> ClassComponents {
        (self.class_components)(tree, class)
    }

    /// The path names are built under in `scope`. A scope the phase does not
    /// know is an error, never a reason to read another scope.
    pub fn scope_path(
        &self,
        scope: ast::SourceScope,
    ) -> Result<ast::QualifiedName, ast::UnknownScope> {
        ast::scope_path(self.scope_paths, scope)
    }
}

impl ast::ScopePaths for Resolvers<'_> {
    fn body_path(&self, body: ast::BodyId) -> Option<ast::QualifiedName> {
        self.scope_paths.body_path(body)
    }

    fn class_path(&self, class: rumoca_core::DefId) -> Option<ast::QualifiedName> {
        self.scope_paths.class_path(class)
    }
}

/// Scope paths for evaluation outside any instantiation: no body is known,
/// and no class either. Only for evaluating expressions that carry no
/// written scope.
pub struct NoScopePaths;

impl ast::ScopePaths for NoScopePaths {
    fn body_path(&self, _body: ast::BodyId) -> Option<ast::QualifiedName> {
        None
    }

    fn class_path(&self, _class: rumoca_core::DefId) -> Option<ast::QualifiedName> {
        None
    }
}

/// Context for instantiation-phase AST expression evaluation.
pub struct InstantiateEvalCtx<'a> {
    pub tree: &'a ast::ClassTree,
    pub mod_env: &'a ast::ModificationEnvironment,
    pub effective_components: &'a IndexMap<String, ast::Component>,
    /// What evaluation asks of the running phase: the effective components of
    /// any class (its own ones when inherited components cannot be expanded),
    /// and the path of each scope a modification was written in.
    pub resolvers: Resolvers<'a>,
}

#[derive(Copy, Clone)]
struct ConditionEvalEnv<'a> {
    mod_env: &'a ast::ModificationEnvironment,
    effective_components: &'a IndexMap<String, ast::Component>,
    tree: &'a ast::ClassTree,
    resolvers: Resolvers<'a>,
}

impl ConditionEvalEnv<'_> {
    /// Read the outer occurrence before consulting the class default.
    fn outer_boolean(self, expression: &ast::Expression) -> Option<bool> {
        let values = self.resolvers.outer_values.bools?;
        let ast::Expression::ComponentReference(reference) = expression else {
            return None;
        };
        lookup_local_scalar(reference, values)
    }
}

/// Look up a class by name in the class tree.
///
/// Uses O(1) lookup via the name_map (populated during resolve phase).
fn find_class_in_tree<'a>(tree: &'a ast::ClassTree, name: &str) -> Option<&'a ast::ClassDef> {
    if let Some(&def_id) = tree.name_map.get(name) {
        return tree.get_class_by_def_id(def_id);
    }

    if let Some(class) = tree.definitions.classes.get(name) {
        return Some(class);
    }

    None
}

/// Convert a boolean literal expression to its value.
pub fn expr_to_bool(expr: &ast::Expression) -> Option<bool> {
    match expr {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::Bool,
            token,
            ..
        } => match &*token.text {
            "true" => Some(true),
            "false" => Some(false),
            _ => None,
        },
        _ => None,
    }
}

/// Try to evaluate a boolean literal expression.
fn try_eval_bool_literal(expr: &ast::Expression) -> Option<bool> {
    match expr {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::Bool,
            token,
            ..
        } => match token.text.as_ref() {
            "true" => Some(true),
            "false" => Some(false),
            _ => None,
        },
        _ => None,
    }
}

/// Evaluate a conditional component's condition (MLS §4.8).
///
/// Tries to evaluate the condition expression to a boolean at instantiation time.
/// Returns:
/// - Some(true): condition is true, component should be instantiated
/// - Some(false): condition is false, component should be skipped
/// - None: condition cannot be evaluated from current parameter/modifier context,
///   and instantiation proceeds conservatively.
///
/// The condition is typically a simple boolean parameter reference like `useSupport`.
/// Disabled component paths are recorded in `overlay.disabled_components` so the
/// flatten phase can filter out connections and equations involving them.
pub fn evaluate_component_condition(
    ctx: &InstantiateEvalCtx,
    condition: &ast::Expression,
) -> Option<bool> {
    evaluate_component_condition_with_outer_values(ctx, condition, ctx.resolvers.outer_values)
}

/// Values reached through a class's `outer` references (MLS §5.4).
///
/// An `outer` element denotes the nearest enclosing `inner` element of the same
/// name, so a condition such as `world.enableAnimation and sphereDiameter > 0`
/// cannot be answered from the declaring class alone. The instantiate phase
/// resolves those references against the matching `inner` instance and passes the
/// values here, keyed by the dotted path as written in the condition.
#[derive(Clone, Copy, Default)]
pub struct OuterValues<'a> {
    pub bools: Option<&'a FxHashMap<String, bool>>,
    pub reals: Option<&'a FxHashMap<String, f64>>,
}

impl<'a> OuterValues<'a> {
    /// Borrow both maps, dropping the empty ones so lookups stay on the fast path.
    #[must_use]
    pub fn new(bools: &'a FxHashMap<String, bool>, reals: &'a FxHashMap<String, f64>) -> Self {
        Self {
            bools: (!bools.is_empty()).then_some(bools),
            reals: (!reals.is_empty()).then_some(reals),
        }
    }
}

/// Evaluate a conditional component's condition with pre-resolved reference values.
///
/// See [`OuterValues`] for what `outer_values` carries; everything else evaluates
/// exactly as in [`evaluate_component_condition`].
pub fn evaluate_component_condition_with_outer_values(
    ctx: &InstantiateEvalCtx,
    condition: &ast::Expression,
    outer_values: OuterValues<'_>,
) -> Option<bool> {
    evaluate_component_condition_with_depth(
        condition,
        ctx.mod_env,
        ctx.effective_components,
        ctx.tree,
        ctx.resolvers.with_outer_values(outer_values),
        0,
    )
}

fn evaluate_component_condition_with_depth(
    condition: &ast::Expression,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    depth: usize,
) -> Option<bool> {
    if depth > MAX_EXPR_EVAL_DEPTH {
        return None;
    }
    let adapter = InstantiateScalarAdapter {
        env: IntegerEvalEnv {
            mod_env,
            effective_components,
            tree,
            resolvers,
        },
        local_ints: None,
        local_bools: resolvers.outer_values.bools,
        local_reals: resolvers.outer_values.reals,
    };
    ast_scalar::eval_boolean(condition, &adapter, "", depth)
}

/// Evaluate a parameter reference in a condition.
fn eval_param_ref(
    comp_ref: &ast::ComponentReference,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    depth: usize,
) -> Option<bool> {
    // Build qualified path for multi-part references (e.g., smpmData.useDamperCage)
    let param_path = build_qualified_path(comp_ref);

    if let Some(mod_value) = mod_env.get(&param_path) {
        if let Some(val) = expr_to_bool(&mod_value.value) {
            return Some(val);
        }
        if let Some(source_scope) = mod_value.written_scope() {
            // An unknown scope is a fault the phase records; reading another
            // scope instead would give a wrong value with no error.
            let scope_prefix = resolvers.scope_path(source_scope).ok()?;
            if let Some(val) = eval_scoped_string_condition_with_depth(
                &mod_value.value,
                ConditionEvalEnv {
                    mod_env,
                    effective_components,
                    tree,
                    resolvers,
                },
                Some(&scope_prefix),
                depth + 1,
            ) {
                return Some(val);
            }
        }
        // Recursively evaluate only if mod_env value is a ast::ComponentReference
        // (another parameter ref like smpmData.useDamperCage → false)
        if matches!(&mod_value.value, ast::Expression::ComponentReference(_))
            && let Some(val) = evaluate_component_condition_with_depth(
                &mod_value.value,
                mod_env,
                effective_components,
                tree,
                resolvers,
                depth + 1,
            )
        {
            return Some(val);
        }
        return None;
    }

    // Look up the parameter's declared value from effective components
    // (single-part only). MLS §4.9: a component without a binding has no value
    // here — its `start` attribute is an initial guess, not an answer — so an
    // undecidable condition stays `None`.
    if comp_ref.parts.len() == 1 {
        let param_name = comp_ref.parts[0].ident.text.as_ref();
        let sibling = effective_components.get(param_name)?;
        let value_expr = component_expr_for_structural_eval(sibling)?;
        // Try simple boolean extraction first
        if let Some(val) = expr_to_bool(value_expr) {
            return Some(val);
        }
        // Try recursive evaluation for expressions like controllerType == PI
        return evaluate_component_condition_with_depth(
            value_expr,
            mod_env,
            effective_components,
            tree,
            resolvers,
            depth + 1,
        );
    }

    // Qualified references keep the declaration scope of the value they find.
    // This matters for a record field such as `settings.connect3` whose binding
    // reads its sibling `layout`: evaluating that binding in the model scope
    // would silently lose the record-member lookup required by MLS §5.3/§7.2.
    let env = ConditionEvalEnv {
        mod_env,
        effective_components,
        tree,
        resolvers,
    };
    let (binding, binding_scope) = resolve_component_ref_expr(
        comp_ref,
        mod_env,
        effective_components,
        tree,
        resolvers,
        None,
    )?;
    eval_scoped_string_condition_with_depth(&binding, env, binding_scope.as_ref(), depth + 1)
}

/// Build a ast::QualifiedName from a ast::ComponentReference's parts.
fn build_qualified_path(comp_ref: &ast::ComponentReference) -> ast::QualifiedName {
    if comp_ref.parts.len() == 1 {
        ast::QualifiedName::from_ident(&comp_ref.parts[0].ident.text)
    } else {
        let dotted = comp_ref
            .parts
            .iter()
            .map(|p| p.ident.text.as_ref())
            .collect::<Vec<_>>()
            .join(".");
        ast::QualifiedName::from_dotted(&dotted)
    }
}

/// Evaluate an enum equality comparison like `controllerType == SimpleController.PI`.
///
/// Returns Some(true) if values are equal, Some(false) if not equal, None if cannot evaluate.
fn evaluate_enum_equality_with_depth(
    lhs: &ast::Expression,
    rhs: &ast::Expression,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    depth: usize,
) -> Option<bool> {
    // Prevent deep recursion
    if depth > MAX_EXPR_EVAL_DEPTH {
        return None;
    }

    // Get values from both sides (could be enum literals or parameter references).
    // If a side stays as an unresolved component reference, keep comparison unknown.
    let lhs_val = enum_value_for_comparison_with_depth(
        lhs,
        mod_env,
        effective_components,
        tree,
        resolvers,
        None,
        depth,
    );
    let rhs_val = enum_value_for_comparison_with_depth(
        rhs,
        mod_env,
        effective_components,
        tree,
        resolvers,
        None,
        depth,
    );

    match (lhs_val, rhs_val) {
        (Some(l), Some(r)) => {
            // Compare enum values, handling qualified name differences
            // "Modelica.Blocks.Types.SimpleController.PI" should match "SimpleController.PI"
            Some(enum_values_equal(&l, &r))
        }
        _ => None,
    }
}

fn enum_value_for_comparison_with_depth(
    expr: &ast::Expression,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    scope_prefix: Option<&ast::QualifiedName>,
    depth: usize,
) -> Option<String> {
    // MLS §4.8: a compile-time condition may only use values that are actually
    // known here. `get_enum_value_with_depth` already declines a reference it
    // could not resolve to a String literal or an enumeration literal, so no
    // further filtering of "looks unresolved" spellings is needed.
    get_enum_value_with_depth(
        expr,
        mod_env,
        effective_components,
        tree,
        resolvers,
        scope_prefix,
        depth,
    )
    .map(ResolvedValueText::into_text)
}

/// A value this phase resolved to a comparable spelling.
///
/// The two cases are kept apart because they are not interchangeable: an
/// enumeration literal is a value of its enumeration type (MLS §4.8.5.1) and
/// must never be rewritten into a `String` modifier, while a `String` literal
/// (MLS §4.9) may be. Collapsing them to one `String` is what let a rendered
/// reference be substituted where a string value was expected.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum ResolvedValueText {
    StringLiteral(String),
    EnumerationLiteral(String),
}

impl ResolvedValueText {
    fn into_text(self) -> String {
        match self {
            ResolvedValueText::StringLiteral(text)
            | ResolvedValueText::EnumerationLiteral(text) => text,
        }
    }

    pub(super) fn into_string_literal(self) -> Option<String> {
        match self {
            ResolvedValueText::StringLiteral(text) => Some(text),
            ResolvedValueText::EnumerationLiteral(_) => None,
        }
    }
}

/// Check if two enum values are equal, handling qualified enum spellings.
///
/// Enum values can be:
/// - Fully qualified: "Modelica.Blocks.Types.SimpleController.PI"
/// - Short form: "SimpleController.PI"
/// - Just the value: "PI" (rare but possible)
///
fn enum_values_equal(a: &str, b: &str) -> bool {
    rumoca_core::enum_values_equal(a, b)
}

/// Get an enum or string value from an expression.
///
/// Handles:
/// - String literals
/// - Enumeration literals (e.g., `SimpleController.PI`), recognized against the
///   class tree rather than by their spelling (MLS §4.8.5.1)
/// - References that resolve to one of the above
///
/// A reference this phase cannot resolve is *unknown*: it is never answered
/// with its own rendered name (SPEC_0008 — no invented values).
fn get_enum_value_with_depth(
    expr: &ast::Expression,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    scope_prefix: Option<&ast::QualifiedName>,
    depth: usize,
) -> Option<ResolvedValueText> {
    // Prevent deep recursion
    if depth > MAX_EXPR_EVAL_DEPTH {
        return None;
    }

    match expr {
        // String literal: "D", "Y", etc.
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::String,
            token,
            ..
        } => Some(ResolvedValueText::StringLiteral(token.text.to_string())),
        ast::Expression::ComponentReference(comp_ref) => resolve_component_ref_expr(
            comp_ref,
            mod_env,
            effective_components,
            tree,
            resolvers,
            scope_prefix,
        )
        .and_then(|(resolved_expr, next_scope)| {
            get_enum_value_with_depth(
                &resolved_expr,
                mod_env,
                effective_components,
                tree,
                resolvers,
                next_scope.as_ref(),
                depth + 1,
            )
        })
        .or_else(|| {
            enum_literal::enumeration_literal_path(comp_ref, tree)
                .map(ResolvedValueText::EnumerationLiteral)
        })
        .or_else(|| {
            // Fixed declarations unaffected by package modifications have one
            // value by declaration identity, independent of spelling.
            let constants = ast::DeclaredConstants::from_tree(tree);
            let binding = constants.binding_of(comp_ref)?;
            get_enum_value_with_depth(
                binding,
                mod_env,
                effective_components,
                tree,
                resolvers,
                scope_prefix,
                depth + 1,
            )
        }),
        ast::Expression::Binary {
            op: rumoca_core::OpBinary::Add | rumoca_core::OpBinary::AddElem,
            lhs,
            rhs,
            ..
        } => {
            let eval = |expr| {
                get_enum_value_with_depth(
                    expr,
                    mod_env,
                    effective_components,
                    tree,
                    resolvers,
                    scope_prefix,
                    depth + 1,
                )?
                .into_string_literal()
            };
            Some(ResolvedValueText::StringLiteral(
                eval(lhs)?.to_string() + &eval(rhs)?,
            ))
        }
        ast::Expression::Parenthesized { inner, .. } => get_enum_value_with_depth(
            inner,
            mod_env,
            effective_components,
            tree,
            resolvers,
            scope_prefix,
            depth + 1,
        ),
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            let env = ConditionEvalEnv {
                mod_env,
                effective_components,
                tree,
                resolvers,
            };
            eval_if_enum_value(branches, else_branch, env, scope_prefix, depth + 1)
        }
        _ => None,
    }
}

fn eval_if_enum_value(
    branches: &[(ast::Expression, ast::Expression)],
    else_branch: &ast::Expression,
    env: ConditionEvalEnv<'_>,
    scope_prefix: Option<&ast::QualifiedName>,
    depth: usize,
) -> Option<ResolvedValueText> {
    for (cond, branch_expr) in branches {
        match eval_scoped_string_condition_with_depth(cond, env, scope_prefix, depth) {
            Some(true) => {
                return get_enum_value_with_depth(
                    branch_expr,
                    env.mod_env,
                    env.effective_components,
                    env.tree,
                    env.resolvers,
                    scope_prefix,
                    depth,
                );
            }
            Some(false) => continue,
            None => return None,
        }
    }
    get_enum_value_with_depth(
        else_branch,
        env.mod_env,
        env.effective_components,
        env.tree,
        env.resolvers,
        scope_prefix,
        depth,
    )
}

fn resolve_component_ref_expr(
    comp_ref: &ast::ComponentReference,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    scope_prefix: Option<&ast::QualifiedName>,
) -> Option<(ast::Expression, Option<ast::QualifiedName>)> {
    if comp_ref.parts.is_empty() || comp_ref.parts.iter().any(|part| part.subs.is_some()) {
        return None;
    }
    let path = ast::QualifiedName::from_component_reference(comp_ref);
    let candidate_paths = candidate_paths_for_ref(comp_ref, &path, scope_prefix, resolvers).ok()?;

    lookup_exact_component_ref(
        comp_ref.target_def_id(),
        candidate_paths.as_slice(),
        mod_env,
        effective_components,
        resolvers,
    )
    .ok()?
    .or_else(|| {
        resolve_component_ref_from_record_defaults(comp_ref, effective_components, tree, resolvers)
            .map(|expr| (expr, path.parent().filter(|p| !p.is_empty())))
    })
    .or_else(|| {
        if comp_ref.parts.len() != 1 {
            return None;
        }
        let prefix = scope_prefix?;
        let scoped_expr = resolve_scoped_record_field_expr(
            simple_component_name(prefix)?,
            path.last_name()?,
            effective_components,
            tree,
        )?;
        Some((scoped_expr, Some(prefix.clone())))
    })
    .or_else(|| {
        resolve_class_redeclare_field_expr(comp_ref, mod_env, tree, resolvers)
            .map(|expr| (expr, None))
    })
    .or_else(|| resolve_class_constant_binding(comp_ref, tree, resolvers).map(|expr| (expr, None)))
}

fn resolve_class_redeclare_field_expr(
    comp_ref: &ast::ComponentReference,
    mod_env: &ast::ModificationEnvironment,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
) -> Option<ast::Expression> {
    if comp_ref.parts.len() != 2
        || comp_ref
            .parts
            .iter()
            .any(|part| part.subs.as_ref().is_some_and(|subs| !subs.is_empty()))
    {
        return None;
    }

    let root_name = comp_ref.parts[0].ident.text.as_ref();
    let field_name = comp_ref.parts[1].ident.text.as_ref();
    let root_mod = mod_env.get(&ast::QualifiedName::from_ident(root_name))?;
    let target_cref = match &root_mod.value {
        ast::Expression::ClassModification { target, .. } => target,
        ast::Expression::ComponentReference(cref) => cref,
        _ => return None,
    };

    let forwarding_self_redeclare = target_cref.parts.len() == 1
        && target_cref.parts[0].subs.is_none()
        && target_cref.parts[0].ident.text.as_ref() == root_name;
    if forwarding_self_redeclare {
        return None;
    }

    let target_class = resolve_class_from_cref(tree, target_cref)?;
    let effective_components = resolvers.class_components(tree, target_class);
    let field_component = effective_components.get(field_name)?;
    component_expr_for_structural_eval(field_component).cloned()
}

// MLS §7.2. A modifier value is read in the body where it was
// written. Only a reference whose complete parent path reaches the
// selected body denotes one of its local declarations.
fn candidate_paths_for_ref(
    reference: &ast::ComponentReference,
    path: &ast::QualifiedName,
    written: Option<&ast::QualifiedName>,
    resolvers: Resolvers<'_>,
) -> Result<Vec<ast::QualifiedName>, ast::UnknownScope> {
    let mut paths = Vec::with_capacity(2);
    if let Some(written) = written {
        if !path.is_dotted() {
            paths.push(written.join(path));
        } else if !reference.local
            && let Some(body) = resolvers.component_owner
            && let Some(parent) = path.parent()
            && written.join(&parent) == resolvers.scope_path(ast::SourceScope::Occurrence(body))?
            && let Some(name) = path.last_name()
        {
            return Ok(vec![ast::QualifiedName::from_ident(name)]);
        }
    }
    paths.push(path.clone());
    Ok(paths)
}

/// The value an exact candidate path names, with the scope it is read in.
/// `Err` when a modification names a scope the phase does not know: the
/// caller must stop, not try another source.
fn lookup_exact_component_ref(
    target: Option<rumoca_core::DefId>,
    candidate_paths: &[ast::QualifiedName],
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    resolvers: Resolvers<'_>,
) -> Result<Option<(ast::Expression, Option<ast::QualifiedName>)>, ast::UnknownScope> {
    for candidate in candidate_paths {
        // MLS §7.2.4: a modifier may read an enclosing declaration that
        // shares a name with a local member. Neither that member nor its
        // applied modifications can provide the enclosing value.
        let component =
            simple_component_name(candidate).and_then(|name| effective_components.get(name));
        if let Some((requested, local)) = target.zip(component.and_then(|c| c.def_id))
            && requested != local
        {
            continue;
        }
        if let Some(mod_value) = mod_env.get(candidate)
            && !transparent_self_modifier(candidate, &mod_value.value)
        {
            // No written scope: the modifier is read where its target lives.
            let scope = match mod_value.written_scope() {
                Some(scope) => Some(resolvers.scope_path(scope)?),
                None => candidate.parent().filter(|p| !p.is_empty()),
            };
            return Ok(Some((mod_value.value.clone(), scope)));
        }
        if let Some(comp) = component {
            return Ok(component_expr_for_structural_eval(comp)
                .map(|expr| (expr.clone(), candidate.parent().filter(|p| !p.is_empty()))));
        }
    }
    Ok(None)
}

fn simple_component_name(path: &ast::QualifiedName) -> Option<&str> {
    let [(name, subs)] = path.parts.as_slice() else {
        return None;
    };
    subs.is_empty().then_some(name.as_str())
}

fn transparent_self_modifier(candidate: &ast::QualifiedName, value: &ast::Expression) -> bool {
    let ast::Expression::ComponentReference(comp_ref) = value else {
        return false;
    };
    if comp_ref.parts.len() != 1 || comp_ref.parts[0].subs.is_some() {
        return false;
    }
    candidate.last_name() == Some(comp_ref.parts[0].ident.text.as_ref())
}

fn resolve_scoped_record_field_expr(
    scope_prefix: &str,
    field_name: &str,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
) -> Option<ast::Expression> {
    let scope_comp = effective_components.get(scope_prefix)?;
    if let Some(expr) = scope_comp.modifications.get(field_name) {
        return Some(expr.clone());
    }
    let type_def_id = scope_comp.type_def_id?;
    let class = tree.get_class_by_def_id(type_def_id)?;
    let field = class.components.get(field_name)?;
    component_expr_for_structural_eval(field).cloned()
}

#[derive(Copy, Clone)]
pub(super) struct IntegerEvalEnv<'a> {
    mod_env: &'a ast::ModificationEnvironment,
    effective_components: &'a IndexMap<String, ast::Component>,
    tree: &'a ast::ClassTree,
    resolvers: Resolvers<'a>,
}

struct InstantiateScalarAdapter<'a> {
    env: IntegerEvalEnv<'a>,
    local_ints: Option<&'a FxHashMap<String, i64>>,
    local_bools: Option<&'a FxHashMap<String, bool>>,
    local_reals: Option<&'a FxHashMap<String, f64>>,
}

/// Resolve a reference to the declaration-side expression that defines it.
///
/// MLS §4.4.4 / §7.2: a parameter's value is written either as an applied
/// modification or as the declaration binding, and MLS §5.3 makes an unqualified
/// name visible from the enclosing scopes as well. MLS §5.3.2 additionally makes a
/// qualified name denote a class-level constant (`Modelica.Constants.eps`). This
/// walks exactly those places and returns the expression found; a reference with
/// subscripts names one array element and is left unresolved rather than answered
/// with the whole array (SPEC_0008).
fn resolve_scalar_declaration_expr<'a>(
    comp_ref: &ast::ComponentReference,
    env: IntegerEvalEnv<'a>,
) -> Option<Cow<'a, ast::Expression>> {
    if comp_ref
        .parts
        .iter()
        .any(|part| part.subs.as_ref().is_some_and(|subs| !subs.is_empty()))
    {
        return None;
    }

    let mut param_path = ast::QualifiedName::new();
    for part in &comp_ref.parts {
        param_path.push(part.ident.text.to_string(), Vec::new());
    }
    if let Some(mod_value) = env.mod_env.get(&param_path) {
        return Some(Cow::Borrowed(&mod_value.value));
    }

    let dotted = comp_ref
        .parts
        .iter()
        .map(|p| p.ident.text.as_ref())
        .collect::<Vec<_>>()
        .join(".");
    if let Some(component) = env.effective_components.get(dotted.as_str()) {
        return component_expr_for_structural_eval(component).map(Cow::Borrowed);
    }

    for candidate in enclosing_scope_candidates(dotted.as_str()) {
        let qualified = ast::QualifiedName::from_dotted(&candidate);
        if let Some(mod_value) = env.mod_env.get(&qualified) {
            return Some(Cow::Borrowed(&mod_value.value));
        }
        if let Some(component) = env.effective_components.get(candidate.as_str()) {
            return component_expr_for_structural_eval(component).map(Cow::Borrowed);
        }
    }

    // MLS §5.3.2: a qualified name may denote a constant declared by a class or
    // package (`Modelica.Constants.eps`) rather than a component of this scope.
    // MLS §7.1/§7.2: it may equally name a field of a record component, whose
    // value comes from the record's modification or its declared default. The
    // Boolean and Integer paths already resolve both; a Real parameter
    // expression that compares against one needs the same reach.
    resolve_class_redeclare_field_expr(comp_ref, env.mod_env, env.tree, env.resolvers)
        .or_else(|| resolve_class_constant_binding(comp_ref, env.tree, env.resolvers))
        .or_else(|| {
            resolve_component_ref_from_record_defaults(
                comp_ref,
                env.effective_components,
                env.tree,
                env.resolvers,
            )
        })
        .map(Cow::Owned)
}

impl AstScalarContext for InstantiateScalarAdapter<'_> {
    fn expression_depth_limit(&self) -> Option<usize> {
        Some(MAX_EXPR_EVAL_DEPTH)
    }

    fn lookup_integer(&self, expr: &ast::Expression, _scope: &str, depth: usize) -> Option<i64> {
        match expr {
            ast::Expression::ComponentReference(reference) => {
                eval_integer_component_ref(reference, self.env, depth, self.local_ints)
            }
            ast::Expression::ArrayIndex {
                base, subscripts, ..
            } => indexed_binding::INTEGER.array_index(base, subscripts, self, depth),
            _ => None,
        }
    }

    /// Fold a Real-valued reference (MLS §4.4.5 parameter expression).
    ///
    /// A conditional component's condition may compare a Real parameter, as in
    /// `Parts.Body`'s `world.enableAnimation and animation and sphereDiameter > 0`.
    /// Values pre-resolved through an `outer` reference (MLS §5.4) win, otherwise
    /// the reference is followed to its declaration binding and folded there.
    fn lookup_real(&self, expr: &ast::Expression, scope: &str, depth: usize) -> Option<f64> {
        let ast::Expression::ComponentReference(reference) = expr else {
            return None;
        };
        if let Some(values) = self.local_reals
            && let Some(value) = lookup_local_scalar(reference, values)
        {
            return Some(value);
        }
        // Integer-valued parameter declarations and pure function calls are
        // promoted when they occur in a Real expression (MLS §10.6.2).  Ask
        // the Integer evaluator first: it only returns a value when the full
        // declaration expression is exact, while `/` inside the surrounding
        // Real expression remains Real division.
        if let Some(value) = eval_integer_component_ref(reference, self.env, depth, self.local_ints)
        {
            return Some(value as f64);
        }
        let declaration = resolve_scalar_declaration_expr(reference, self.env)?;
        ast_scalar::eval_real(declaration.as_ref(), self, scope, depth)
    }

    fn lookup_boolean(&self, expr: &ast::Expression, _scope: &str, depth: usize) -> Option<bool> {
        let reference = match expr {
            ast::Expression::ArrayIndex {
                base, subscripts, ..
            } => {
                return indexed_binding::BOOLEAN.array_index(base, subscripts, self, depth);
            }
            ast::Expression::ComponentReference(reference) => reference,
            _ => return None,
        };
        if reference.parts.iter().any(|part| part.subs.is_some()) {
            return indexed_binding::BOOLEAN.reference(reference, self, depth);
        }
        self.local_bools
            .and_then(|values| lookup_local_scalar(reference, values))
            .or_else(|| {
                eval_param_ref(
                    reference,
                    self.env.mod_env,
                    self.env.effective_components,
                    self.env.tree,
                    self.env.resolvers,
                    depth,
                )
            })
    }

    fn call_integer(
        &self,
        function: &ast::ComponentReference,
        args: &[ast::Expression],
        scope: &str,
        depth: usize,
        _span: rumoca_core::Span,
    ) -> Option<i64> {
        if predefined_integer_call(function, self.env.tree) == Some("integer")
            && let [argument] = args
        {
            let value = ast_scalar::eval_real(argument, self, scope, depth)?;
            let value = rumoca_core::modelica_integer_value(value);
            if value.is_finite() && value >= i64::MIN as f64 && value < -(i64::MIN as f64) {
                return Some(value as i64);
            }
            return None;
        }
        eval_integer_function_call(function, args, self.env, depth, self.local_ints)
    }

    fn call_boolean(
        &self,
        function: &ast::ComponentReference,
        args: &[ast::Expression],
        _scope: &str,
        depth: usize,
        _span: rumoca_core::Span,
    ) -> Option<bool> {
        eval_bool_function_call(
            function,
            args,
            self.env,
            depth,
            self.local_ints,
            self.local_bools,
        )
    }

    fn call_real(
        &self,
        function: &ast::ComponentReference,
        args: &[ast::Expression],
        _scope: &str,
        depth: usize,
        _span: rumoca_core::Span,
    ) -> Option<f64> {
        // A structurally evaluated Integer result is a valid Real operand by
        // MLS §10.6.2.  The Integer evaluator remains the certificate here: it
        // rejects functions whose result cannot be established exactly, so
        // this promotion cannot turn an undecidable Real call into a value.
        eval_integer_function_call(function, args, self.env, depth, self.local_ints)
            .map(|value| value as f64)
    }

    fn enum_equal(
        &self,
        lhs: &ast::Expression,
        rhs: &ast::Expression,
        _scope: &str,
        depth: usize,
    ) -> Option<bool> {
        evaluate_enum_equality_with_depth(
            lhs,
            rhs,
            self.env.mod_env,
            self.env.effective_components,
            self.env.tree,
            self.env.resolvers,
            depth,
        )
    }

    fn integer_binary(
        &self,
        op: &rumoca_core::OpBinary,
        lhs: i64,
        rhs: i64,
        _span: rumoca_core::Span,
    ) -> Option<i64> {
        eval_integer_binary(op, lhs, rhs)
    }
}

/// Fold a Real-valued parameter expression at instantiation time (MLS §4.4.5).
///
/// Returns `None` when the expression is not a Real parameter expression this
/// phase can decide, or when it folds to a non-finite value; nothing is invented
/// for the undecided case (SPEC_0008).
pub fn try_eval_real_expr(ctx: &InstantiateEvalCtx, expr: &ast::Expression) -> Option<f64> {
    try_eval_real_expr_with_known(ctx, expr, &FxHashMap::default())
}

/// [`try_eval_real_expr`], with references that already have a settled value
/// answered from `known` instead of from their declaration (MLS §7.2).
pub fn try_eval_real_expr_with_known(
    ctx: &InstantiateEvalCtx,
    expr: &ast::Expression,
    known: &FxHashMap<String, f64>,
) -> Option<f64> {
    let InstantiateEvalCtx {
        tree,
        mod_env,
        effective_components,
        resolvers,
    } = ctx;
    let adapter = InstantiateScalarAdapter {
        env: IntegerEvalEnv {
            mod_env,
            effective_components,
            tree,
            resolvers: *resolvers,
        },
        local_ints: None,
        local_bools: None,
        local_reals: (!known.is_empty()).then_some(known),
    };
    ast_scalar::eval_real(expr, &adapter, "", 0).filter(|value| value.is_finite())
}

/// Try to evaluate an integer expression for array dimension expansion.
/// Used to expand array components during instantiation (MLS §10.1).
pub fn try_eval_integer_expr(ctx: &InstantiateEvalCtx, expr: &ast::Expression) -> Option<i64> {
    let InstantiateEvalCtx {
        tree,
        mod_env,
        effective_components,
        resolvers,
    } = ctx;
    try_eval_integer_expr_with_depth_and_locals(
        expr,
        mod_env,
        effective_components,
        tree,
        *resolvers,
        0,
        None,
    )
}

fn try_eval_integer_expr_with_depth(
    expr: &ast::Expression,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    depth: usize,
) -> Option<i64> {
    try_eval_integer_expr_with_depth_and_locals(
        expr,
        mod_env,
        effective_components,
        tree,
        resolvers,
        depth,
        None,
    )
}

fn try_eval_integer_expr_with_depth_and_locals(
    expr: &ast::Expression,
    mod_env: &ast::ModificationEnvironment,
    effective_components: &IndexMap<String, ast::Component>,
    tree: &ast::ClassTree,
    resolvers: Resolvers<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
) -> Option<i64> {
    if depth > MAX_EXPR_EVAL_DEPTH {
        return None;
    }
    let adapter = InstantiateScalarAdapter {
        env: IntegerEvalEnv {
            mod_env,
            effective_components,
            tree,
            resolvers,
        },
        local_ints,
        local_bools: None,
        local_reals: None,
    };
    ast_scalar::eval_integer(expr, &adapter, "", depth)
}

pub(super) fn try_eval_bool_expr_with_local_values(
    expr: &ast::Expression,
    env: IntegerEvalEnv<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
    local_bools: Option<&FxHashMap<String, bool>>,
) -> Option<bool> {
    if depth > MAX_EXPR_EVAL_DEPTH {
        return None;
    }
    let adapter = InstantiateScalarAdapter {
        env,
        local_ints,
        local_bools,
        local_reals: None,
    };
    ast_scalar::eval_boolean(expr, &adapter, "", depth)
}

fn eval_bool_function_call(
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    env: IntegerEvalEnv<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
    local_bools: Option<&FxHashMap<String, bool>>,
) -> Option<bool> {
    let func_name = comp
        .parts
        .iter()
        .map(|p| p.ident.text.as_ref())
        .collect::<Vec<_>>()
        .join(".");
    let qualified_name = comp
        .root_def_id()
        .and_then(|did| env.tree.def_map.get(&did))
        .map(String::as_str);

    let function_def = lookup_function_definition(&func_name, qualified_name, env.tree)?;
    function_eval::eval_user_defined_bool_function(
        function_def,
        args,
        env,
        depth,
        local_ints,
        local_bools,
    )
}

fn eval_integer_component_ref(
    comp_ref: &ast::ComponentReference,
    env: IntegerEvalEnv<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
) -> Option<i64> {
    if comp_ref.parts.iter().any(|part| part.subs.is_some()) {
        return indexed_binding::INTEGER.reference(
            comp_ref,
            &InstantiateScalarAdapter {
                env,
                local_ints,
                local_bools: None,
                local_reals: None,
            },
            depth,
        );
    }
    let recurse = |expr| {
        try_eval_integer_expr_with_depth_and_locals(
            expr,
            env.mod_env,
            env.effective_components,
            env.tree,
            env.resolvers,
            depth + 1,
            local_ints,
        )
    };

    if let Some(local_values) = local_ints
        && let Some(value) = lookup_local_scalar(comp_ref, local_values)
    {
        return Some(value);
    }

    if let Some(binding) = class_lookup::integer_binding(comp_ref, env) {
        return binding.evaluate(recurse);
    }

    if let Some(value) = eval_integer_class_redeclare_field_ref(comp_ref, env, depth, local_ints) {
        return Some(value);
    }

    if let Some(value) = eval_integer_class_constant_ref(comp_ref, env, depth, local_ints) {
        return Some(value);
    }

    // Resolve record field references from defaults/modifications in the
    // component's declared type scope (e.g., `data.mSystems`, `data.mBasic`).
    eval_integer_record_field_ref(comp_ref, env, depth)
}

fn eval_integer_class_constant_ref(
    comp_ref: &ast::ComponentReference,
    env: IntegerEvalEnv<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
) -> Option<i64> {
    if comp_ref.parts.len() < 2
        || comp_ref
            .parts
            .iter()
            .any(|part| part.subs.as_ref().is_some_and(|subs| !subs.is_empty()))
    {
        return None;
    }

    let field_name = comp_ref.parts.last()?.ident.text.as_ref();
    let class_path = comp_ref.parts[..comp_ref.parts.len() - 1]
        .iter()
        .map(|part| part.ident.text.as_ref())
        .collect::<Vec<_>>()
        .join(".");
    let class = env.tree.get_class_by_qualified_name(&class_path)?;
    let effective_components = env.resolvers.class_components(env.tree, class);
    let field_component = effective_components.get(field_name)?;
    if !matches!(
        field_component.variability,
        rumoca_core::Variability::Constant(_) | rumoca_core::Variability::Parameter(_)
    ) {
        return None;
    }
    let value_expr = component_expr_for_structural_eval(field_component)?;

    try_eval_integer_expr_with_depth_and_locals(
        value_expr,
        env.mod_env,
        &effective_components,
        env.tree,
        env.resolvers,
        depth + 1,
        local_ints,
    )
}

/// Evaluate `Pkg.field` references when `Pkg` is a class/package redeclare in mod_env.
///
/// MLS §7.3: class/package redeclare modifiers inside component scopes can forward to
/// enclosing overrides (`redeclare package Medium = Medium`). Dimension expressions like
/// `Medium.nC` must resolve against the effective redeclared package, not the local default.
fn eval_integer_class_redeclare_field_ref(
    comp_ref: &ast::ComponentReference,
    env: IntegerEvalEnv<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
) -> Option<i64> {
    if comp_ref.parts.len() != 2 || comp_ref.parts.iter().any(|part| part.subs.is_some()) {
        return None;
    }

    let root_name = comp_ref.parts[0].ident.text.as_ref();
    let field_name = comp_ref.parts[1].ident.text.as_ref();
    let root_mod = env
        .mod_env
        .get(&ast::QualifiedName::from_ident(root_name))?;

    let target_cref = match &root_mod.value {
        ast::Expression::ClassModification { target, .. } => target,
        ast::Expression::ComponentReference(cref) => cref,
        _ => return None,
    };

    // MLS §7.3: `redeclare package Medium = Medium` is a forwarding redeclare.
    // Do not collapse this to the local default package at template time;
    // keep shape evaluation unresolved so instantiation can apply enclosing
    // overrides (e.g., `Source s(redeclare package Medium = MediumCO2)`).
    let forwarding_self_redeclare = target_cref.parts.len() == 1
        && target_cref.parts[0].subs.is_none()
        && target_cref.parts[0].ident.text.as_ref() == root_name;
    if forwarding_self_redeclare {
        return None;
    }

    let target_class = resolve_class_from_cref(env.tree, target_cref)?;
    let effective_components = env.resolvers.class_components(env.tree, target_class);
    let field_component = effective_components.get(field_name)?;
    let value_expr = component_expr_for_structural_eval(field_component)?;

    try_eval_integer_expr_with_depth_and_locals(
        value_expr,
        env.mod_env,
        &effective_components,
        env.tree,
        env.resolvers,
        depth + 1,
        local_ints,
    )
}

fn resolve_class_from_cref<'a>(
    tree: &'a ast::ClassTree,
    cref: &ast::ComponentReference,
) -> Option<&'a ast::ClassDef> {
    if let Some(def_id) = cref.root_def_id()
        && let Some(class) = tree.get_class_by_def_id(def_id)
    {
        return Some(class);
    }

    let qualified = cref
        .parts
        .iter()
        .map(|p| p.ident.text.as_ref())
        .collect::<Vec<_>>()
        .join(".");

    tree.get_class_by_qualified_name(&qualified)
        .or_else(|| find_class_in_tree(tree, &qualified))
}

/// Evaluate integer-valued record field references in component scope.
///
/// Supports direct record-field paths like `rec.n` where `rec` is a component
/// and `n` is a field parameter in the record type. Field expressions are
/// evaluated in declaration order so later fields can reference earlier ones
/// (e.g., `mBasic = integer(m / mSystems)`).
fn eval_integer_record_field_ref(
    comp_ref: &ast::ComponentReference,
    env: IntegerEvalEnv<'_>,
    depth: usize,
) -> Option<i64> {
    if comp_ref.parts.len() != 2 || comp_ref.parts.iter().any(|part| part.subs.is_some()) {
        return None;
    }

    let root_name = comp_ref.parts[0].ident.text.as_ref();
    let field_name = comp_ref.parts[1].ident.text.as_ref();

    // Prefer explicit outer modifications first. These can resolve field values
    // even when record-type metadata is unavailable in the local component map.
    match resolve_record_field_override_from_mod_env(root_name, field_name, env, depth) {
        RecordFieldOverride::Value(value) => return Some(value),
        // Multiple matching overrides (or unevaluable override expressions)
        // are ambiguous here. Keep expression unresolved instead of forcing
        // a potentially stale record default.
        RecordFieldOverride::Ambiguous => return None,
        RecordFieldOverride::NoMatch => {}
    }

    let root_comp = env.effective_components.get(root_name)?;
    let record_class = record_class_for_component(env.tree, root_comp)?;
    if record_class.class_type != rumoca_core::ClassType::Record {
        return None;
    }

    // MLS §§7.2, 12.6: a whole-record binding owns its field values, including
    // constructor arguments. Declaration defaults cannot replace that binding.
    if root_comp.modifications.get(field_name).is_none() {
        let modifier = env.mod_env.get(&ast::QualifiedName::from_ident(root_name));
        if let Some(value) = modifier
            .and_then(|binding| record_integers::scoped_field(binding, field_name, env.resolvers))
        {
            return Some(value);
        }
        if let Some(binding) = modifier
            .map(|value| &value.value)
            .or(root_comp.binding.as_ref())
        {
            return record_integers::eval_bound_field(binding, &comp_ref.parts[1], env, depth + 1);
        }
    }

    // MLS §7.1: the record's fields include the inherited ones, so iterate its
    // effective components rather than only what the class declares itself.
    let record_fields = env.resolvers.class_components(env.tree, record_class);
    let mut local_values: FxHashMap<String, i64> = FxHashMap::default();
    for (name, field_comp) in record_fields.iter() {
        let field_mod = root_comp.modifications.get(name);
        let extends_override = record_extends_field_override(record_class, name);
        let field_expr = field_mod
            .or(extends_override)
            .or_else(|| component_expr_for_structural_eval(field_comp));

        if let Some(expr) = field_expr
            && let Some(value) = try_eval_integer_expr_with_depth_and_locals(
                expr,
                env.mod_env,
                env.effective_components,
                env.tree,
                env.resolvers,
                depth + 1,
                Some(&local_values),
            )
        {
            local_values.insert(name.clone(), value);
        }

        if name == field_name {
            if let Some(value) = local_values.get(name) {
                return Some(*value);
            }
            let field_expr = field_expr?;
            return try_eval_integer_expr_with_depth_and_locals(
                field_expr,
                env.mod_env,
                env.effective_components,
                env.tree,
                env.resolvers,
                depth + 1,
                Some(&local_values),
            );
        }
    }

    None
}

fn record_class_for_component<'a>(
    tree: &'a ast::ClassTree,
    component: &ast::Component,
) -> Option<&'a ast::ClassDef> {
    if let Some(type_def_id) = component.type_def_id
        && let Some(class) = tree.get_class_by_def_id(type_def_id)
    {
        return Some(class);
    }

    let type_name = component.type_name.to_string();
    find_class_in_tree(tree, &type_name).or_else(|| lookup_unique_class_suffix(tree, &type_name))
}

fn lookup_unique_class_suffix<'a>(
    tree: &'a ast::ClassTree,
    type_name: &str,
) -> Option<&'a ast::ClassDef> {
    let suffix = format!(".{type_name}");
    let mut matches = tree
        .name_map
        .keys()
        .filter(|qualified| qualified.as_str() == type_name || qualified.ends_with(&suffix))
        .filter_map(|qualified| tree.get_class_by_qualified_name(qualified));
    let first = matches.next()?;
    matches.next().is_none().then_some(first)
}

fn record_extends_field_override<'a>(
    record_class: &'a ast::ClassDef,
    field_name: &str,
) -> Option<&'a ast::Expression> {
    let mut field_expr = None;

    for extend in &record_class.extends {
        for modification in &extend.modifications {
            if modification.redeclare {
                continue;
            }
            match &modification.expr {
                ast::Expression::Modification { target, value, .. }
                    if target.parts.len() == 1
                        && target.parts[0].ident.text.as_ref() == field_name
                        && !matches!(value.as_ref(), ast::Expression::Empty { .. }) =>
                {
                    field_expr = Some(value.as_ref());
                }
                ast::Expression::NamedArgument { name, value, .. }
                    if name.text.as_ref() == field_name
                        && !matches!(value.as_ref(), ast::Expression::Empty { .. }) =>
                {
                    field_expr = Some(value.as_ref());
                }
                _ => {}
            }
        }
    }

    field_expr
}

enum RecordFieldOverride {
    NoMatch,
    Value(i64),
    Ambiguous,
}

fn resolve_record_field_override_from_mod_env(
    root_name: &str,
    field_name: &str,
    env: IntegerEvalEnv<'_>,
    depth: usize,
) -> RecordFieldOverride {
    let dotted = format!("{root_name}.{field_name}");
    let mut saw_match = false;
    let mut resolved_value = None;

    for (qn, mod_value) in &env.mod_env.active {
        let qn_dotted = qn
            .parts
            .iter()
            .map(|(name, _)| name.as_str())
            .collect::<Vec<_>>()
            .join(".");

        // MLS §7.2: field overrides may be stored either as dotted field keys
        // (`rec.n = ...`) or as a root class-modification (`rec(n = ...)`).
        let candidate_expr = if qn_dotted == dotted {
            Some(&mod_value.value)
        } else if qn_dotted == root_name {
            extract_field_override_from_class_modification(&mod_value.value, field_name)
        } else {
            None
        };

        let Some(expr) = candidate_expr else {
            continue;
        };

        saw_match = true;
        let Some(value) = try_eval_integer_expr_with_depth_and_locals(
            expr,
            env.mod_env,
            env.effective_components,
            env.tree,
            env.resolvers,
            depth + 1,
            None,
        ) else {
            return RecordFieldOverride::Ambiguous;
        };

        if let Some(existing) = resolved_value
            && existing != value
        {
            return RecordFieldOverride::Ambiguous;
        }
        resolved_value = Some(value);
    }

    if let Some(value) = resolved_value {
        RecordFieldOverride::Value(value)
    } else if saw_match {
        RecordFieldOverride::Ambiguous
    } else {
        RecordFieldOverride::NoMatch
    }
}

fn extract_field_override_from_class_modification<'a>(
    expr: &'a ast::Expression,
    field_name: &str,
) -> Option<&'a ast::Expression> {
    let ast::Expression::ClassModification { modifications, .. } = expr else {
        return None;
    };

    let mut resolved = None;
    for modification in modifications {
        let candidate = match modification {
            ast::Expression::NamedArgument { name, value, .. }
                if name.text.as_ref() == field_name
                    && !matches!(value.as_ref(), ast::Expression::Empty { .. }) =>
            {
                Some(value.as_ref())
            }
            ast::Expression::Modification { target, value, .. }
                if target.parts.len() == 1
                    && target.parts[0].ident.text.as_ref() == field_name
                    && !matches!(value.as_ref(), ast::Expression::Empty { .. }) =>
            {
                Some(value.as_ref())
            }
            _ => None,
        };

        if let Some(candidate_expr) = candidate
            && resolved.replace(candidate_expr).is_some()
        {
            return None;
        }
    }

    resolved
}

fn eval_integer_binary(op: &rumoca_core::OpBinary, lhs: i64, rhs: i64) -> Option<i64> {
    let operator = match op {
        rumoca_core::OpBinary::Add => IntegerBinaryOperator::Add,
        rumoca_core::OpBinary::Sub => IntegerBinaryOperator::Sub,
        rumoca_core::OpBinary::Mul => IntegerBinaryOperator::Mul,
        rumoca_core::OpBinary::Div => IntegerBinaryOperator::Div,
        _ => return None,
    };
    eval_common_integer_binary(operator, lhs, rhs)
}

/// Look up a subscript-free reference in a caller-supplied value map.
///
/// A subscripted reference names one element of an array and the map is keyed by
/// scalar path, so it is left unresolved rather than answered with the array's
/// entry (SPEC_0008).
fn lookup_local_scalar<T: Copy>(
    comp_ref: &ast::ComponentReference,
    local_values: &FxHashMap<String, T>,
) -> Option<T> {
    if comp_ref.parts.iter().any(|part| part.subs.is_some()) {
        return None;
    }
    let dotted = comp_ref
        .parts
        .iter()
        .map(|p| p.ident.text.as_ref())
        .collect::<Vec<_>>()
        .join(".");
    local_values.get(&dotted).copied()
}

fn predefined_integer_call<'a>(
    comp: &'a ast::ComponentReference,
    tree: &ast::ClassTree,
) -> Option<&'a str> {
    let [part] = comp.parts.as_slice() else {
        return None;
    };
    let target = comp.target_def_id()?;
    let name = part.ident.text.as_ref();
    let builtin = tree
        .scope_tree
        .predefined_member(&rumoca_core::ComponentPath::from_flat_path(name))?;
    (builtin == target).then_some(name)
}

/// Evaluate a function call to an integer value during instantiation.
///
/// Handles Modelica builtins (integer, mod, div, abs) and user-defined pure
/// functions by looking them up in the ast::ClassTree and evaluating with rumoca_eval_const.
fn eval_integer_function_call(
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    env: IntegerEvalEnv<'_>,
    depth: usize,
    local_ints: Option<&FxHashMap<String, i64>>,
) -> Option<i64> {
    let recurse = |e| {
        try_eval_integer_expr_with_depth_and_locals(
            e,
            env.mod_env,
            env.effective_components,
            env.tree,
            env.resolvers,
            depth + 1,
            local_ints,
        )
    };

    // Dispatch only when Resolve selected that predefined declaration.
    // In particular .div and a local div can occur in the same expression.
    match (predefined_integer_call(comp, env.tree), args) {
        (Some("integer"), [arg]) => return recurse(arg),
        (Some("abs"), [arg]) => return recurse(arg)?.checked_abs(),
        (Some("mod"), [x, y]) => {
            return rumoca_core::eval_integer_mod_builtin(recurse(x)?, recurse(y)?);
        }
        (Some("div"), [x, y]) => return eval_integer_div_builtin(recurse(x)?, recurse(y)?),
        (Some("min"), [x, y]) => return Some(recurse(x)?.min(recurse(y)?)),
        (Some("max"), [x, y]) => return Some(recurse(x)?.max(recurse(y)?)),
        _ => {}
    }
    let function_def = if let Some(target) = comp.target_def_id() {
        env.tree
            .get_class_by_def_id(target)
            .filter(|class| class.class_type == rumoca_core::ClassType::Function)?
    } else {
        // Unresolved synthetic calls may reference a unique user definition.
        let name = comp
            .parts
            .iter()
            .map(|part| part.ident.text.as_ref())
            .collect::<Vec<_>>()
            .join(".");
        lookup_function_definition(&name, None, env.tree)?
    };
    eval_user_defined_integer_function(function_def, args, env, depth, local_ints)
}

fn lookup_function_definition<'a>(
    func_name: &str,
    qualified_name: Option<&str>,
    tree: &'a ast::ClassTree,
) -> Option<&'a ast::ClassDef> {
    if let Some(name) = qualified_name
        && let Some(class) = tree.get_class_by_qualified_name(name)
        && class.class_type == rumoca_core::ClassType::Function
    {
        return Some(class);
    }

    if let Some(class) = tree.get_class_by_qualified_name(func_name)
        && class.class_type == rumoca_core::ClassType::Function
    {
        return Some(class);
    }

    lookup_unique_short_function_name(func_name, tree)
}

fn lookup_unique_short_function_name<'a>(
    func_name: &str,
    tree: &'a ast::ClassTree,
) -> Option<&'a ast::ClassDef> {
    if func_name.contains('.') {
        return None;
    }

    let mut matches = tree
        .def_map
        .with_leaf_name(func_name)
        .iter()
        .filter_map(|def_id| tree.def_map.get(def_id))
        .filter_map(|qualified| tree.get_class_by_qualified_name(qualified))
        .filter(|class| class.class_type == rumoca_core::ClassType::Function);
    let first = matches.next()?;
    matches.next().is_none().then_some(first)
}

fn eval_user_defined_integer_function(
    function_def: &ast::ClassDef,
    args: &[ast::Expression],
    env: IntegerEvalEnv<'_>,
    depth: usize,
    caller_locals: Option<&FxHashMap<String, i64>>,
) -> Option<i64> {
    function_eval::eval_user_defined_integer_function(function_def, args, env, depth, caller_locals)
}
