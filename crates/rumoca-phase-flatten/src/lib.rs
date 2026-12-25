//! Flatten phase for the Rumoca compiler.
//!
//! This crate implements the flattening pass that converts an ast::InstancedTree to a flat::Model.
//! It produces a flat equation system with globally unique variable names (MLS §5.6).
//!
//! # Overview
//!
//! Flattening is responsible for:
//! - Converting hierarchical instance tree to flat variables
//! - Generating globally unique variable names from resolved instance paths
//! - Expanding connection equations per MLS §9
//! - Converting equations to residual form (0 = residual)
//! - Preserving algorithm sections per SPEC_0007 and MLS §11
//!
//! # Tracing (SPEC_0008)
//!
//! Enable the `tracing` feature for detailed diagnostic output:
//! ```bash
//! cargo run -p rumoca --features tracing -- compile model.mo --model MyModel --trace=flatten
//! ```
//!
//! # Example
//!
//! ```ignore
//! use rumoca_phase_flatten::flatten;
//!
//! let instanced: ast::InstancedTree = instantiate(typed, "MyModel")?;
//! let flat: flat::Model = flatten(instanced)?;
//! ```

mod algorithms;
mod alias_paths;
mod array_comprehension;
mod ast_lower;
mod boolean_eval;
mod connections;
mod connections_builtin;
mod constant_extraction;
#[cfg(test)]
mod context_suffix_tests;
mod continuous_algebraic;
mod enum_literals;
mod equations;
mod errors;
mod function_lowering;
mod function_precollect;
mod functions;
mod name_simplify;
mod operator_records;
mod outer_refs;
mod param_variability;
mod path_utils;
mod pipeline;
mod postprocess;
pub mod qualify;
pub(crate) mod record_constant_arrays;
#[cfg(test)]
mod reference_contract_tests;
mod resource_roots;
mod shared_calls;
mod simulation_terminals;
mod source_spans;
mod static_subscripts;
mod target_closure;
#[cfg(test)]
mod test_support;
mod variables;
mod vcg;
mod when_equations;
mod zero_sized_arrays;

use std::collections::HashSet;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Duration;

use indexmap::IndexMap;
use rumoca_core::{ExpressionVisitor, Reference};
use rumoca_core::{OptionalTimer, Span, maybe_elapsed_duration, maybe_start_timer};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

pub use target_closure::TargetClosure;

use constant_extraction::*;
use source_spans::required_location_span;

pub use errors::{FlattenError, FlattenResult};

pub fn ast_expression_to_string(expr: &ast::Expression) -> Option<String> {
    rumoca_eval_ast::eval_instantiate::expr_to_string(expr)
}

type ClassDef = ast::ClassDef;
type ClassInstanceData = ast::ClassInstanceData;
type ClassTree = ast::ClassTree;
type InstanceOverlay = ast::InstanceOverlay;
type InstanceStatement = ast::InstanceStatement;
type OpUnary = rumoca_core::OpUnary;
type QualifiedName = ast::QualifiedName;
type Algorithm = flat::Algorithm;
type Expression = rumoca_core::Expression;
type Function = rumoca_core::Function;
type Literal = rumoca_core::Literal;
type Model = flat::Model;
type Subscript = rumoca_core::Subscript;
type VarName = rumoca_core::VarName;

pub(crate) type ResolveDefMap = rumoca_ir_ast::AstIndexMap<rumoca_core::DefId, String>;

pub(crate) use function_precollect::{
    compute_cardinality_counts, extract_simple_path, pre_collect_functions,
};
use pipeline::*;
use postprocess::*;
use record_constant_arrays::{
    component_type_is_record, component_type_may_be_enumeration,
    synthesize_component_modification_binding, try_extract_record_array_constructor_constant,
};
use rumoca_eval_flat::phase_constant::{
    ParamEvalContext, ParamEvaluator, eval_user_func_real, infer_array_dimensions,
    infer_array_dimensions_full_with_functions, looks_like_enum_literal_path,
    try_eval_flat_expr_enum, try_eval_relative_integer_with_context, try_infer_better_dims,
};

/// Options controlling flatten strictness.
#[derive(Debug, Clone, Copy)]
pub struct FlattenOptions {
    /// Whether to enforce connection type/dimension validation.
    pub strict_connection_validation: bool,
    /// Whether to shorten flat variable names after flattening.
    ///
    /// MLS §5.6 requires globally unique names but does not require shortening.
    /// The default keeps source-like instance paths for diagnostics, simulation
    /// results, and stable public compiler output.
    pub simplify_variable_names: bool,
    /// Whether `for`/array equations are fully materialized into per-element scalar
    /// equations during flattening.
    ///
    /// The default (`false`) is family-native lowering: a regular state-derivative
    /// elementwise family (`der(x[...]) = stencil`) materializes full bodies only
    /// for its corner cells (base + one neighbor per binder); interior cells get a
    /// cheap placeholder body, and downstream phases reconstruct their
    /// incidence/strides/values from the corners. This avoids the O(cells)
    /// memory/time of building and carrying the unrolled interior bodies. Setting
    /// `true` forces full materialization -- retained as a debug toggle, which also
    /// exercises the corner-vs-full equivalence assertions.
    pub materialize_structured_families: bool,
}

/// Policy for mismatched non-empty connector quantity metadata.
///
/// The default and all existing flatten entry points remain strict. The
/// warning mode is available only through the explicit policy-aware entry
/// point, which returns its diagnostics alongside either a flat model or a
/// later flatten failure.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum ConnectorQuantityPolicy {
    /// Unequal non-empty quantities are an incompatible-connector error
    /// (MLS §9.2).
    #[default]
    Strict,
    /// Unequal non-empty quantities are an EF037 warning.
    Warn,
}

/// Structured source-backed warning for one connector quantity mismatch.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConnectorQuantityWarning {
    pub variable_a: String,
    pub variable_b: String,
    pub quantity_a: String,
    pub quantity_b: String,
    pub unit_a: Option<String>,
    pub unit_b: Option<String>,
    pub connection_span: Span,
    pub declaration_span_a: Span,
    pub declaration_span_b: Span,
}

impl ConnectorQuantityWarning {
    /// Stable flatten diagnostic code for a tolerated quantity mismatch.
    pub const CODE: &str = "EF037";

    /// Convert this structured warning to the generic phase diagnostic shape.
    pub fn diagnostic(&self) -> rumoca_core::Diagnostic {
        let unit_a = self.unit_a.as_deref().unwrap_or("<unspecified>");
        let unit_b = self.unit_b.as_deref().unwrap_or("<unspecified>");
        let mut diagnostic = rumoca_core::Diagnostic::warning(
            Self::CODE,
            "connected variables have different non-empty quantity metadata; accepted by connector quantity policy 'warn'",
            rumoca_core::PrimaryLabel::new(self.connection_span)
                .with_message("connector quantity mismatch accepted by explicit warning policy"),
        );
        diagnostic.labels.push(
            rumoca_core::Label::secondary(self.declaration_span_a).with_message(format!(
                "{}: quantity={} unit={unit_a}",
                self.variable_a, self.quantity_a
            )),
        );
        diagnostic.labels.push(
            rumoca_core::Label::secondary(self.declaration_span_b).with_message(format!(
                "{}: quantity={} unit={unit_b}",
                self.variable_b, self.quantity_b
            )),
        );
        diagnostic
    }
}

impl Default for FlattenOptions {
    fn default() -> Self {
        Self {
            strict_connection_validation: true,
            simplify_variable_names: false,
            materialize_structured_families: false,
        }
    }
}

/// Aggregate timing for a flatten subpass across all flattened models.
#[derive(Debug, Clone, Copy, Default)]
pub struct FlattenPhaseTimingStat {
    /// Number of times this subpass executed.
    pub calls: u64,
    /// Total wall-clock time spent in this subpass.
    pub total_nanos: u64,
}

impl FlattenPhaseTimingStat {
    pub fn total_seconds(self) -> f64 {
        self.total_nanos as f64 / 1_000_000_000.0
    }
}

/// Snapshot of flatten subpass timing accumulators.
#[derive(Debug, Clone, Copy, Default)]
pub struct FlattenPhaseTimingSnapshot {
    pub connections: FlattenPhaseTimingStat,
    pub eval_fallback: FlattenPhaseTimingStat,
}

static CONNECTIONS_TOTAL_NANOS: AtomicU64 = AtomicU64::new(0);
static CONNECTIONS_CALLS: AtomicU64 = AtomicU64::new(0);
static EVAL_FALLBACK_TOTAL_NANOS: AtomicU64 = AtomicU64::new(0);
static EVAL_FALLBACK_CALLS: AtomicU64 = AtomicU64::new(0);

fn duration_to_nanos(duration: Duration) -> u64 {
    let nanos = duration.as_nanos();
    if nanos > u128::from(u64::MAX) {
        u64::MAX
    } else {
        nanos as u64
    }
}

fn timing_stat(total_nanos: &AtomicU64, calls: &AtomicU64) -> FlattenPhaseTimingStat {
    FlattenPhaseTimingStat {
        calls: calls.load(Ordering::Relaxed),
        total_nanos: total_nanos.load(Ordering::Relaxed),
    }
}

pub(crate) fn record_connections_timing(duration: Duration) {
    let nanos = duration_to_nanos(duration);
    CONNECTIONS_TOTAL_NANOS.fetch_add(nanos, Ordering::Relaxed);
    CONNECTIONS_CALLS.fetch_add(1, Ordering::Relaxed);
}

pub(crate) fn record_eval_fallback_timing(duration: Duration) {
    let nanos = duration_to_nanos(duration);
    EVAL_FALLBACK_TOTAL_NANOS.fetch_add(nanos, Ordering::Relaxed);
    EVAL_FALLBACK_CALLS.fetch_add(1, Ordering::Relaxed);
}

#[inline]
pub(crate) fn maybe_record_connections_timing(start: OptionalTimer) {
    if let Some(elapsed) = maybe_elapsed_duration(start) {
        record_connections_timing(elapsed);
    }
}

#[inline]
pub(crate) fn maybe_record_eval_fallback_timing(start: OptionalTimer) {
    if let Some(elapsed) = maybe_elapsed_duration(start) {
        record_eval_fallback_timing(elapsed);
    }
}

/// Reset global flatten subpass timing accumulators.
pub fn reset_flatten_phase_timing_stats() {
    CONNECTIONS_TOTAL_NANOS.store(0, Ordering::Relaxed);
    CONNECTIONS_CALLS.store(0, Ordering::Relaxed);
    EVAL_FALLBACK_TOTAL_NANOS.store(0, Ordering::Relaxed);
    EVAL_FALLBACK_CALLS.store(0, Ordering::Relaxed);
}

/// Snapshot global flatten subpass timing accumulators.
pub fn flatten_phase_timing_stats() -> FlattenPhaseTimingSnapshot {
    let connections = timing_stat(&CONNECTIONS_TOTAL_NANOS, &CONNECTIONS_CALLS);
    let eval_fallback = timing_stat(&EVAL_FALLBACK_TOTAL_NANOS, &EVAL_FALLBACK_CALLS);
    FlattenPhaseTimingSnapshot {
        connections,
        eval_fallback,
    }
}

/// Check if a qualified name belongs to a disabled conditional component (MLS §4.8).
fn is_in_disabled_component(
    qn: &ast::QualifiedName,
    disabled_components: &indexmap::IndexSet<rumoca_core::ComponentPath>,
) -> bool {
    for disabled in disabled_components {
        if qn.starts_with_component_path(disabled) {
            return true;
        }
    }
    false
}

/// Choose the better (more complete) of two optional dimension vectors.
fn best_dims(a: Option<&Vec<i64>>, b: Option<&Vec<i64>>) -> Option<Vec<i64>> {
    match (a, b) {
        (Some(av), Some(bv)) => Some(if dims_are_better(bv, av) {
            bv.clone()
        } else {
            av.clone()
        }),
        (Some(av), None) => Some(av.clone()),
        (None, Some(bv)) => Some(bv.clone()),
        (None, None) => None,
    }
}

fn dims_are_better(candidate: &[i64], existing: &[i64]) -> bool {
    if candidate.len() > existing.len() {
        return true;
    }
    if candidate.len() != existing.len() {
        return false;
    }

    let candidate_specificity = dimension_specificity(candidate);
    let existing_specificity = dimension_specificity(existing);
    if candidate_specificity != existing_specificity {
        return candidate_specificity > existing_specificity;
    }

    concrete_dim_product(candidate).is_some_and(|candidate_size| {
        concrete_dim_product(existing).is_some_and(|existing_size| candidate_size > existing_size)
    })
}

fn dimension_specificity(dims: &[i64]) -> usize {
    dims.iter().filter(|dim| **dim > 0).count()
}

fn concrete_dim_product(dims: &[i64]) -> Option<i64> {
    dims.iter().try_fold(1i64, |acc, dim| {
        (*dim > 0).then(|| acc.saturating_mul(*dim))
    })
}

/// Flatten an ast::InstancedTree into a flat::Model.
///
/// This is the main entry point for the flatten phase.
///
/// # Arguments
///
/// * `instanced` - The instantiated tree from the instantiate phase
///
/// # Returns
///
/// A `flat::Model` with globally unique variable names and flat equations.
pub fn flatten(instanced: ast::InstancedTree) -> Result<flat::Model, FlattenError> {
    flatten_ref_with_options(
        instanced.inner(),
        instanced.overlay(),
        "",
        FlattenOptions::default(),
    )
}

/// Flatten a model from tree and overlay references.
///
/// This is more efficient for batch compilation as it doesn't require
/// ownership of the tree or overlay.
///
/// # Arguments
///
/// * `tree` - Reference to the class tree
/// * `overlay` - Reference to the instance overlay
///
/// # Returns
///
/// A `flat::Model` with globally unique variable names and flat equations.
pub fn flatten_ref(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
    model_name: &str,
) -> Result<flat::Model, FlattenError> {
    flatten_ref_with_options(tree, overlay, model_name, FlattenOptions::default())
}

/// Flatten a model from references with configurable strictness.
pub fn flatten_ref_with_options(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
    model_name: &str,
    options: FlattenOptions,
) -> Result<flat::Model, FlattenError> {
    flatten_ref_in_closure(
        tree,
        overlay,
        model_name,
        options,
        &TargetClosure::whole_tree(),
    )
}

/// Flatten a model whose type tables are restricted to `closure`.
///
/// The flat model carries the type identities, enumeration declarations and
/// enumeration literals of the closure classes only, so it does not depend on
/// unrelated classes of the resolved tree.
pub fn flatten_ref_in_closure(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
    model_name: &str,
    options: FlattenOptions,
    closure: &TargetClosure,
) -> Result<flat::Model, FlattenError> {
    flatten_ref_in_closure_with_connector_quantity_policy(
        tree,
        overlay,
        model_name,
        options,
        closure,
        ConnectorQuantityPolicy::Strict,
    )
    .0
}

/// Flatten the whole tree with an explicit connector quantity compatibility
/// policy.
///
/// Warnings are returned even when flattening later fails, so callers can
/// report compatibility diagnostics without hiding other connection gates.
pub fn flatten_ref_with_connector_quantity_policy(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
    model_name: &str,
    options: FlattenOptions,
    connector_quantity_policy: ConnectorQuantityPolicy,
) -> (
    Result<flat::Model, FlattenError>,
    Vec<ConnectorQuantityWarning>,
) {
    flatten_ref_in_closure_with_connector_quantity_policy(
        tree,
        overlay,
        model_name,
        options,
        &TargetClosure::whole_tree(),
        connector_quantity_policy,
    )
}

/// [`flatten_ref_in_closure`] with an explicit connector quantity
/// compatibility policy; see [`flatten_ref_with_connector_quantity_policy`].
pub fn flatten_ref_in_closure_with_connector_quantity_policy(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
    model_name: &str,
    options: FlattenOptions,
    closure: &TargetClosure,
    connector_quantity_policy: ConnectorQuantityPolicy,
) -> (
    Result<flat::Model, FlattenError>,
    Vec<ConnectorQuantityWarning>,
) {
    let mut connector_quantity_warnings = Vec::new();
    let result = flatten_ref_with_connector_quantity_policy_and_warnings(
        tree,
        overlay,
        model_name,
        options,
        closure,
        connector_quantity_policy,
        &mut connector_quantity_warnings,
    );
    (result, connector_quantity_warnings)
}

fn flatten_ref_with_connector_quantity_policy_and_warnings(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
    model_name: &str,
    options: FlattenOptions,
    closure: &TargetClosure,
    connector_quantity_policy: ConnectorQuantityPolicy,
    connector_quantity_warnings: &mut Vec<ConnectorQuantityWarning>,
) -> Result<flat::Model, FlattenError> {
    let mut ctx = Context::new();
    ctx.declared_dimensions = std::sync::Arc::new(
        rumoca_eval_ast::eval::DeclaredDimensions::from_instanced(tree, overlay),
    );
    ctx.resource_roots = resource_roots::resource_roots(tree);
    ctx.declared_enumeration_literals = enum_literals::declared_enumeration_literals(tree);
    ctx.materialize_structured_families = options.materialize_structured_families;
    if !model_name.is_empty() {
        ctx.simulated_root_name = Some(crate::path_utils::leaf_segment(model_name).to_string());
    }
    let class_index = ast::ClassDefIndex::from_tree(tree);
    ctx.predefined_string_declaration = class_index.predefined().string();
    ctx.predefined_intrinsics = class_index.predefined().intrinsics();
    ctx.class_def_ids = std::sync::Arc::new(class_index.def_ids().collect());
    ctx.package_def_ids = std::sync::Arc::new(
        class_index
            .def_ids()
            .filter(|&def_id| {
                class_index
                    .get(def_id)
                    .is_some_and(|class| class.class_type == rumoca_core::ClassType::Package)
            })
            .collect(),
    );
    ctx.concrete_package_names = std::sync::Arc::new(
        ctx.package_def_ids
            .iter()
            .filter(|&&def_id| class_index.get(def_id).is_some_and(|class| !class.partial))
            .filter_map(|&def_id| class_index.qualified_name(def_id).map(str::to_string))
            .collect(),
    );
    ctx.target_def_names = tree
        .def_map
        .iter()
        .map(|(id, name)| (*id, name.clone()))
        .collect();
    ctx.seed_declared_types(tree, &class_index);
    ctx.seed_record_constructor_inputs(&class_index);
    ctx.seed_component_member_scopes(overlay);
    ctx.component_type_alias_packages =
        pipeline::component_type_alias_packages(overlay, tree, &class_index, &ctx.package_def_ids)?;
    let mut flat = flat::Model::new();
    flat.predefined_string_declaration = ctx.predefined_string_declaration;
    flat.predefined_types = flat::PredefinedTypeIds {
        real: tree.type_table.real(),
        integer: tree.type_table.integer(),
        boolean: tree.type_table.boolean(),
        string: tree.type_table.string(),
        clock: tree.type_table.clock(),
    };
    let component_override_map =
        build_component_override_map(overlay, tree, &class_index, model_name)?;

    initialize_flat_metadata(&mut flat, overlay, closure);
    // Built once: it walks the whole class tree for its class paths.
    let scope_index = pipeline::OverlayScopeIndex::new(tree, overlay);
    process_component_instances_for_flatten(
        &mut flat,
        &scope_index,
        &component_override_map,
        tree,
        &class_index,
        &ctx.component_members,
    )?;
    let flatten_graph = prepare_context_for_equation_flattening(
        &mut ctx,
        &mut flat,
        &scope_index,
        tree,
        &class_index,
        model_name,
        &component_override_map,
    )?;
    process_class_instances_for_flatten(
        &mut ctx,
        &mut flat,
        overlay,
        &component_override_map,
        tree,
        &class_index,
    )?;
    finalize_flat_model(FinalizeFlatModelInput {
        ctx: &mut ctx,
        flat: &mut flat,
        overlay,
        tree,
        class_index: &class_index,
        model_name,
        closure,
        options,
        connector_quantity: ConnectorQuantityCheck {
            policy: connector_quantity_policy,
            warnings: connector_quantity_warnings,
        },
        flatten_graph: &flatten_graph,
        component_override_map: &component_override_map,
    })?;

    reject_nonuniform_parameter_fixed(&flat)?;
    flat.terminal_declarations = simulation_terminals::collect(&flat, overlay, &class_index);

    Ok(flat)
}

/// Reject a parameter or constant whose `fixed` array elements disagree.
///
/// Per-element `fixed` is representable for continuous coordinates because each
/// state scalar is pinned independently (MLS §8.6). A parameter's `fixed`,
/// however, selects one initialization role for the whole declaration: every
/// downstream reader (`unbound_fixed_parameters`, the deferred-parameter and
/// constant folds, and the initial-parameter projection) asks a single
/// question of it. Reducing a non-uniform array to one Boolean would silently
/// misclassify the differing elements, so this is refused explicitly at the
/// phase that finalizes the resolved attribute.
fn reject_nonuniform_parameter_fixed(flat: &flat::Model) -> Result<(), FlattenError> {
    for variable in flat.variables.values() {
        if !matches!(
            variable.variability,
            rumoca_core::Variability::Parameter(_) | rumoca_core::Variability::Constant(_)
        ) {
            continue;
        }
        let Some(values) = variable.fixed.as_ref() else {
            continue;
        };
        let first = values.first().copied();
        if values.iter().any(|value| Some(*value) != first) {
            let rendered = values
                .iter()
                .map(|value| if *value { "true" } else { "false" })
                .collect::<Vec<_>>()
                .join(", ");
            return Err(FlattenError::NonUniformParameterFixed {
                name: variable.name.to_string(),
                values: format!("{{{rendered}}}"),
                span: variable.source_span,
            });
        }
    }
    Ok(())
}

/// Connection-set construction is intentionally scalar today, but the
/// instantiate IR keeps regular vectorized connects compact and authoritative
/// (SPEC_0032 §1). Each consumer boundary derives the scalar projection view
/// on demand through `rumoca_eval_ast::connection::scalar_connection_view`
/// instead of materializing a second copy of the whole overlay.
/// Only classes that actually carry a compact family pay for a materialized
/// scalar list; everything else borrows the stored slice.
pub(crate) fn scalar_connections_of(
    class_data: &ast::ClassInstanceData,
) -> Result<std::borrow::Cow<'_, [ast::InstanceConnection]>, FlattenError> {
    if !class_data
        .connections
        .iter()
        .any(|connection| connection.family.is_some())
    {
        return Ok(std::borrow::Cow::Borrowed(&class_data.connections));
    }
    let mut connections = Vec::new();
    for member in rumoca_eval_ast::connection::scalar_connection_view(&class_data.connections) {
        connections.push(member.map_err(structured_connection_error)?.into_owned());
    }
    Ok(std::borrow::Cow::Owned(connections))
}

pub(crate) fn structured_connection_error(reason: String) -> FlattenError {
    FlattenError::internal(format!("invalid structured connection: {reason}"))
}

fn seed_flat_functions_from_context(ctx: &Context, flat: &mut flat::Model) {
    for func in ctx.functions.values() {
        if !flat.functions.contains_key(&func.name) {
            flat.add_function(func.clone());
        }
    }
}

#[cfg(test)]
mod seed_function_tests {
    use super::*;

    #[test]
    fn precollected_function_seed_assigns_identity_before_canonicalization() {
        let mut ctx = Context::new();
        let mut function = rumoca_core::Function::new("Pkg.f", rumoca_core::Span::DUMMY);
        function.body.push(rumoca_core::Statement::Return {
            span: rumoca_core::Span::DUMMY,
        });
        ctx.functions.insert("Pkg.f".to_string(), function);
        let mut flat = flat::Model::new();
        flat.add_equation(flat::Equation::new(
            rumoca_core::Expression::FunctionCall {
                name: rumoca_core::Reference::new("Pkg.f"),
                args: Vec::new(),
                is_constructor: false,
                span: rumoca_core::Span::DUMMY,
            },
            rumoca_core::Span::DUMMY,
            flat::EquationOrigin::ComponentEquation {
                component: "test".to_string(),
            },
        ));

        seed_flat_functions_from_context(&ctx, &mut flat);
        let tree = ast::ClassTree::new();
        let class_index = ast::ClassDefIndex::from_tree(&tree);
        functions::canonicalize_collected_function_calls(&mut flat, &class_index)
            .expect("precollected function identity should canonicalize");

        let instance_id = flat.functions[&rumoca_core::VarName::new("Pkg.f")]
            .instance_id
            .expect("seeded function identity");
        let rumoca_core::Expression::FunctionCall { name, .. } = &flat.equations[0].residual else {
            panic!("expected function call");
        };
        assert_eq!(
            name.resolved_function()
                .map(|resolved| resolved.instance_id),
            Some(instance_id)
        );
    }
}

fn collect_enum_literal_ordinals(
    tree: &ast::ClassTree,
    closure: &TargetClosure,
) -> IndexMap<String, i64> {
    let mut ordinals = IndexMap::new();
    for (enum_name, literals) in [
        (
            "StateSelect",
            &["never", "avoid", "default", "prefer", "always"][..],
        ),
        ("AssertionLevel", &["warning", "error"][..]),
    ] {
        for (idx, literal) in literals.iter().enumerate() {
            insert_enum_literal_ordinal_aliases(
                &mut ordinals,
                enum_name,
                enum_name,
                literal,
                (idx + 1) as i64,
            );
        }
    }
    for (def_id, qualified_name) in &tree.def_map {
        if !closure.contains(*def_id) {
            continue;
        }
        let Some(class_def) = tree.get_class_by_def_id(*def_id) else {
            continue;
        };
        if class_def.enum_literals.is_empty() {
            continue;
        }
        let short_name = crate::path_utils::leaf_segment(qualified_name);
        for (idx, literal) in class_def.enum_literals.iter().enumerate() {
            let ordinal = (idx + 1) as i64;
            let ident = literal.ident.text.clone();
            insert_enum_literal_ordinal_aliases(
                &mut ordinals,
                qualified_name,
                short_name,
                &ident,
                ordinal,
            );
        }
    }
    ordinals
}

fn insert_enum_literal_ordinal_aliases(
    ordinals: &mut IndexMap<String, i64>,
    qualified_enum_name: &str,
    short_enum_name: &str,
    literal: &str,
    ordinal: i64,
) {
    for literal_alias in enum_literal_name_aliases(literal) {
        ordinals.insert(format!("{qualified_enum_name}.{literal_alias}"), ordinal);
        ordinals
            .entry(format!("{short_enum_name}.{literal_alias}"))
            .or_insert(ordinal);
    }
}

fn enum_literal_name_aliases(literal: &str) -> Vec<String> {
    if literal.len() >= 2 && literal.starts_with('\'') && literal.ends_with('\'') {
        let unquoted = &literal[1..literal.len() - 1];
        vec![literal.to_string(), unquoted.to_string()]
    } else {
        vec![literal.to_string(), format!("'{literal}'")]
    }
}

/// Extract record aliases from the instance overlay (MLS §7.2.3).
///
/// When a component has a VarRef binding (like `battery2.cellData = cellData2`),
/// this creates an alias that allows resolving field access like
/// `battery2.cellData.nRC` to `cellData2.nRC`.
///
/// This must be called before build_parameter_lookup because record aliases
/// are NOT in the flat::Model (records are expanded into fields).
///
/// IMPORTANT: Alias targets must be fully qualified. When the binding is from a
/// modification (e.g., `cellData=stackData.cellData`), the target path is relative
/// to the scope where the modification was written, which is the grandparent scope
/// of the component (MLS §7.2.4).
fn extract_record_aliases(
    ctx: &mut Context,
    scope_index: &crate::pipeline::OverlayScopeIndex<'_>,
    tree: &ast::ClassTree,
) -> Result<(), FlattenError> {
    let overlay = scope_index.overlay();
    for (_def_id, instance_data) in &overlay.components {
        // Record-alias canonicalization is only valid for non-primitive component
        // containers (records/connectors/classes). Primitive scalar bindings like
        // `output Real y = x` are value bindings, not prefix aliases.
        if instance_data.is_primitive {
            continue;
        }
        // Check if this component has a binding that's a simple path
        let Some(binding) = &instance_data.binding else {
            continue;
        };

        // Extract the path from the binding (supports both ComponentReference and FieldAccess)
        let Some(alias_target_unqualified) = extract_simple_path(binding) else {
            continue;
        };

        let alias_source = instance_data.qualified_name.to_component_path();
        let alias_target_unqualified =
            rumoca_core::ComponentPath::from_flat_path(&alias_target_unqualified);

        // Qualify the alias target based on whether it's from a modification binding.
        // For modification bindings, the target is relative to the grandparent scope
        // (where the modification was written). For declaration bindings, it's relative
        // to the parent scope (sibling variables).
        let alias_target = if instance_data.binding_from_modification {
            // Modification bindings: qualify from modifier lexical scope.
            let source_scope =
                variables::modification_binding_prefix_pub(instance_data, tree, scope_index)?;
            if source_scope.is_empty() {
                alias_target_unqualified
            } else {
                source_scope
                    .to_component_path()
                    .join(&alias_target_unqualified)
            }
        } else {
            // Declaration bindings: qualify with parent prefix (sibling scope)
            let parent = variables::parent_prefix_pub(&instance_data.qualified_name);
            if parent.is_empty() {
                alias_target_unqualified
            } else {
                parent.to_component_path().join(&alias_target_unqualified)
            }
        };

        // Add the alias if it's not self-referential
        if alias_source != alias_target {
            ctx.record_aliases.insert(alias_source, alias_target);
        }
    }

    // Compute transitive closure of aliases (MLS §7.2.3)
    // If A -> B and B -> C, we should have A -> C for efficient resolution.
    compute_transitive_alias_closure(&mut ctx.record_aliases);
    Ok(())
}

/// Compute transitive closure of record aliases (MLS §7.2.3).
///
/// If we have aliases A -> B and B -> C, we want to resolve A directly to C
/// for more efficient lookups. This also handles chains like:
/// - stack.cell.cellData -> stack.stackData.cellData
/// - stack.stackData.cellData -> stackData.cellData
/// - stackData.cellData -> cellDataOriginal
///
/// Result: stack.cell.cellData -> cellDataOriginal
///
/// Also synthesizes missing intermediate aliases. If we have:
/// - stack.cell.cell.cellData -> stack.cell.stackData.cellData
/// - stack.stackData -> stackData
///
/// Then we infer: stack.cell.stackData -> stack.stackData
fn compute_transitive_alias_closure(
    aliases: &mut rustc_hash::FxHashMap<rumoca_core::ComponentPath, rumoca_core::ComponentPath>,
) {
    synthesize_intermediate_aliases(aliases);
    compute_closure_iterations(aliases, 20);
}

/// Find parent path alias for a prefix (e.g., "stack.cell.stackData" -> "stack.stackData").
fn find_parent_alias(
    prefix: &rumoca_core::ComponentPath,
    aliases: &rustc_hash::FxHashMap<rumoca_core::ComponentPath, rumoca_core::ComponentPath>,
) -> Option<rumoca_core::ComponentPath> {
    let prefix_parts = prefix.parts();
    if prefix_parts.len() < 3 {
        return None;
    }
    let component_name = prefix_parts.last()?;
    for skip in 1..prefix_parts.len() - 1 {
        let parent = prefix_parts
            .iter()
            .take(prefix_parts.len() - 1 - skip)
            .chain(std::iter::once(component_name))
            .cloned();
        let parent_path = rumoca_core::ComponentPath::from_parts(parent);
        if aliases.contains_key(&parent_path) {
            return Some(parent_path);
        }
    }
    None
}

/// Try to find a synthetic alias for a single prefix.
fn find_synthetic_alias(
    prefix: &rumoca_core::ComponentPath,
    aliases: &rustc_hash::FxHashMap<rumoca_core::ComponentPath, rumoca_core::ComponentPath>,
) -> Option<rumoca_core::ComponentPath> {
    find_parent_alias(prefix, aliases)
}

/// Synthesize missing intermediate aliases for unresolvable prefixes.
fn synthesize_intermediate_aliases(
    aliases: &mut rustc_hash::FxHashMap<rumoca_core::ComponentPath, rumoca_core::ComponentPath>,
) {
    let mut synthetic: Vec<(rumoca_core::ComponentPath, rumoca_core::ComponentPath)> = Vec::new();
    for target in aliases.values() {
        for i in (2..target.len()).rev() {
            let prefix = target.prefix(i).expect("prefix index is in range");
            let already_exists =
                aliases.contains_key(&prefix) || synthetic.iter().any(|(s, _)| s == &prefix);
            if already_exists {
                continue;
            }
            if let Some(parent_path) = find_synthetic_alias(&prefix, aliases) {
                synthetic.push((prefix, parent_path));
                break;
            }
        }
    }
    aliases.extend(synthetic);
}

/// Resolve an alias target through the chain of aliases.
fn resolve_alias_chain(
    target: &rumoca_core::ComponentPath,
    source: &rumoca_core::ComponentPath,
    aliases: &rustc_hash::FxHashMap<rumoca_core::ComponentPath, rumoca_core::ComponentPath>,
) -> Option<rumoca_core::ComponentPath> {
    let mut current = target.clone();
    for _ in 0..10 {
        if let Some(resolved) =
            alias_paths::resolve_component_alias_once(&current, Some(source), aliases)
        {
            current = resolved;
            continue;
        }
        break;
    }
    (&current != target && &current != source).then_some(current)
}

/// Compute transitive closure through iterative resolution.
fn compute_closure_iterations(
    aliases: &mut rustc_hash::FxHashMap<rumoca_core::ComponentPath, rumoca_core::ComponentPath>,
    max_iter: usize,
) {
    for _ in 0..max_iter {
        let updates: Vec<(rumoca_core::ComponentPath, rumoca_core::ComponentPath)> = aliases
            .iter()
            .filter_map(|(source, target)| {
                resolve_alias_chain(target, source, aliases).map(|new| (source.clone(), new))
            })
            .collect();
        if updates.is_empty() {
            break;
        }
        aliases.extend(updates);
    }
}

/// Resolve constant values from the ast::ClassTree into the evaluation context.
///
/// Looks up constants like `Modelica.Constants.eps` by navigating the ast::ClassTree:
/// the package path (e.g., "Modelica.Constants") is looked up as a class, then
/// each component with a literal binding is extracted and added to the eval context.
///
/// This replaces hardcoded constant values with values from the actual parsed library.
/// Build a prefixed name: `prefix.name` or just `name` if prefix is empty.
fn make_prefixed_name(prefix: &str, name: &str) -> String {
    if prefix.is_empty() {
        name.to_string()
    } else {
        format!("{}.{}", prefix, name)
    }
}

/// Insert a value under both the full_name and the unprefixed name.
fn insert_with_prefix<V: Clone>(
    map: &mut rustc_hash::FxHashMap<String, V>,
    prefix: &str,
    name: &str,
    full_name: &str,
    value: V,
) {
    insert_with_prefix_exposure(
        map,
        exposes_unprefixed_prefix(prefix),
        name,
        full_name,
        value,
    );
}

fn exposes_unprefixed_prefix(prefix: &str) -> bool {
    !prefix.is_empty()
        && !crate::path_utils::is_nested_name(prefix)
        && prefix.chars().next().is_some_and(char::is_uppercase)
}

fn insert_with_prefix_exposure<V: Clone>(
    map: &mut rustc_hash::FxHashMap<String, V>,
    expose_unprefixed: bool,
    name: &str,
    full_name: &str,
    value: V,
) {
    map.insert(full_name.to_string(), value.clone());
    if expose_unprefixed {
        map.entry(name.to_string()).or_insert(value);
    }
}

#[cfg(test)]
mod insert_with_prefix_tests {
    use rustc_hash::FxHashMap;

    use super::insert_with_prefix;

    #[test]
    fn exposes_unprefixed_for_single_prefix_with_dot_inside_subscript_expression() {
        let mut map = FxHashMap::default();
        insert_with_prefix(
            &mut map,
            "Alias[data.medium]",
            "nX",
            "Alias[data.medium].nX",
            7_i64,
        );
        assert_eq!(map.get("nX"), Some(&7));
    }

    #[test]
    fn does_not_expose_unprefixed_for_true_dotted_prefix() {
        let mut map = FxHashMap::default();
        insert_with_prefix(
            &mut map,
            "Outer.Alias[data.medium]",
            "nX",
            "Outer.Alias[data.medium].nX",
            7_i64,
        );
        assert_eq!(map.get("nX"), None);
    }
}

#[cfg(test)]
mod nested_class_constant_scope_tests {
    use super::*;
    use std::sync::Arc;

    fn token(text: &str) -> rumoca_core::Token {
        rumoca_core::Token {
            text: Arc::from(text.to_string()),
            ..rumoca_core::Token::default()
        }
    }

    fn test_span() -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("nested_class_constant_scope_test.mo"),
            10,
            40,
        )
    }

    fn unsigned_integer(text: &str) -> ast::Expression {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token: token(text),
            span: test_span(),
        }
    }

    fn component_ref_expr(path: &[&str], def_id: rumoca_core::DefId) -> ast::Expression {
        let final_index = path.len().saturating_sub(1);
        ast::Expression::ComponentReference(ast::ComponentReference {
            local: false,
            parts: path
                .iter()
                .enumerate()
                .map(|(index, part)| ast::ComponentRefPart {
                    ident: token(part),
                    subs: None,
                    def_id: Some(if index == final_index {
                        def_id
                    } else {
                        rumoca_core::DefId::new(u64::from(20_001 + index as u32))
                    }),
                })
                .collect(),
            span: test_span(),
            qualified_display_name: None,
        })
    }

    #[test]
    fn component_dimension_refs_collect_package_constant_scopes_by_def_id() {
        let nstate_def = rumoca_core::DefId::new(42);
        let mut def_map = crate::ResolveDefMap::default();
        def_map.insert(
            nstate_def,
            "Modelica.Math.Random.Generators.Xorshift128plus.nState".to_string(),
        );
        let mut overlay = ast::InstanceOverlay::default();
        overlay.components.insert(
            rumoca_core::InstanceId::new(1),
            ast::InstanceData {
                dims_expr: vec![ast::Subscript::Expression(component_ref_expr(
                    &["generator", "nState"],
                    nstate_def,
                ))],
                ..Default::default()
            },
        );
        let mut scopes = HashSet::new();
        collect_dimension_referenced_class_scopes(
            &overlay,
            &HashSet::new(),
            &def_map,
            ast::PredefinedIntrinsicIds::default(),
            &mut scopes,
        )
        .expect("dimension references should lower for class-scope collection");

        assert!(scopes.contains("Modelica.Math.Random.Generators.Xorshift128plus"));
    }

    #[test]
    fn extract_nested_class_constants_skips_non_package_nested_classes() {
        let tree = ast::ClassTree::new();
        let class_index = ast::ClassDefIndex::from_tree(&tree);
        let mut ctx = Context::new();
        let n_x = rumoca_core::DefId::new(1);
        ctx.declared_types.insert(
            n_x,
            pipeline::DeclaredType::Scalar(rumoca_eval_flat::constant::DeclaredScalar::Integer),
        );

        let mut outer = ast::ClassDef {
            name: token("Outer"),
            class_type: rumoca_core::ClassType::Model,
            ..Default::default()
        };

        let mut package_alias = ast::ClassDef {
            name: token("PkgAlias"),
            class_type: rumoca_core::ClassType::Package,
            ..Default::default()
        };
        package_alias.components.insert(
            "nX".to_string(),
            ast::Component {
                name: "nX".to_string(),
                def_id: Some(n_x),
                type_name: ast::Name::from_string("Integer"),
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(unsigned_integer("2")),
                has_explicit_binding: true,
                ..ast::Component::empty_with_span(test_span())
            },
        );
        outer.classes.insert("PkgAlias".to_string(), package_alias);

        let mut non_package_class = ast::ClassDef {
            name: token("CCCV_Cell"),
            class_type: rumoca_core::ClassType::Model,
            ..Default::default()
        };
        let mut leaked_component = ast::Component {
            name: "cellData".to_string(),
            type_name: ast::Name::from_string(
                "Modelica.Electrical.Batteries.ParameterRecords.ExampleData",
            ),
            variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
            ..ast::Component::empty_with_span(test_span())
        };
        leaked_component
            .modifications
            .insert("Qnom".to_string(), unsigned_integer("18000"));
        non_package_class
            .components
            .insert("cellData".to_string(), leaked_component);
        outer
            .classes
            .insert("CCCV_Cell".to_string(), non_package_class);

        extract_nested_class_constants(&tree, &class_index, &outer, "Outer", &mut ctx);

        assert_eq!(ctx.values.integers().get("PkgAlias.nX"), Some(&2));
        assert_eq!(ctx.values.integers().get("nX"), Some(&2));
        assert!(
            !ctx.constant_values.keys().any(|key| {
                key == "cellData"
                    || key == "CCCV_Cell.cellData"
                    || key.starts_with("CCCV_Cell.cellData.")
            }),
            "non-package nested classes must not inject cellData constants: {:?}",
            ctx.constant_values.keys().collect::<Vec<_>>()
        );
    }

    #[test]
    fn extract_nested_class_constants_includes_nested_records_with_qualified_prefix() {
        let tree = ast::ClassTree::new();
        let class_index = ast::ClassDefIndex::from_tree(&tree);
        let mut ctx = Context::new();

        let mut outer = ast::ClassDef {
            name: token("BaseIF97"),
            class_type: rumoca_core::ClassType::Package,
            ..Default::default()
        };

        let mut data = ast::ClassDef {
            name: token("data"),
            class_type: rumoca_core::ClassType::Record,
            ..Default::default()
        };
        data.components.insert(
            "n".to_string(),
            ast::Component {
                name: "n".to_string(),
                type_name: ast::Name::from_string("Real"),
                def_id: ctx.declared_for_test(
                    9001,
                    crate::pipeline::DeclaredType::Scalar(
                        rumoca_eval_flat::constant::DeclaredScalar::Real,
                    ),
                ),
                variability: rumoca_core::Variability::Constant(rumoca_core::Token::default()),
                binding: Some(ast::Expression::Array {
                    elements: vec![
                        unsigned_integer("1"),
                        unsigned_integer("2"),
                        unsigned_integer("3"),
                        unsigned_integer("4"),
                        unsigned_integer("5"),
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                }),
                has_explicit_binding: true,
                ..ast::Component::empty_with_span(test_span())
            },
        );
        outer.classes.insert("data".to_string(), data);

        extract_nested_class_constants_with_prefix(
            &tree,
            &class_index,
            &outer,
            "Modelica.Media.Water.IF97_Utilities.BaseIF97",
            "Modelica.Media.Water.IF97_Utilities.BaseIF97",
            &mut ctx,
        );

        assert!(
            ctx.constant_values
                .contains_key("Modelica.Media.Water.IF97_Utilities.BaseIF97.data.n")
        );
        assert!(ctx.constant_values.contains_key("data.n"));
    }

    #[test]
    fn extract_referenced_nested_class_constants_includes_nested_models_with_qualified_prefix() {
        let tree = ast::ClassTree::new();
        let class_index = ast::ClassDefIndex::from_tree(&tree);
        let mut ctx = Context::new();

        let mut outer = ast::ClassDef {
            name: token("Glycol47"),
            class_type: rumoca_core::ClassType::Package,
            ..Default::default()
        };

        let mut base_properties = ast::ClassDef {
            name: token("BaseProperties"),
            class_type: rumoca_core::ClassType::Model,
            ..Default::default()
        };
        base_properties.components.insert(
            "T_start".to_string(),
            ast::Component {
                name: "T_start".to_string(),
                type_name: ast::Name::from_string("Real"),
                def_id: ctx.declared_for_test(
                    9002,
                    crate::pipeline::DeclaredType::Scalar(
                        rumoca_eval_flat::constant::DeclaredScalar::Real,
                    ),
                ),
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(unsigned_integer("298")),
                has_explicit_binding: true,
                ..ast::Component::empty_with_span(test_span())
            },
        );
        outer
            .classes
            .insert("BaseProperties".to_string(), base_properties);
        let mut internal = ast::ClassDef {
            name: token("Internal"),
            class_type: rumoca_core::ClassType::Model,
            ..Default::default()
        };
        internal.components.insert(
            "leaked".to_string(),
            ast::Component {
                name: "leaked".to_string(),
                type_name: ast::Name::from_string("Real"),
                def_id: ctx.declared_for_test(
                    9006,
                    crate::pipeline::DeclaredType::Scalar(
                        rumoca_eval_flat::constant::DeclaredScalar::Real,
                    ),
                ),
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(unsigned_integer("1")),
                has_explicit_binding: true,
                ..ast::Component::empty_with_span(test_span())
            },
        );
        outer.classes.insert("Internal".to_string(), internal);

        extract_referenced_nested_class_constants_with_prefix(
            &tree,
            &class_index,
            &outer,
            "Modelica.Media.Incompressible.Examples.Glycol47",
            "Modelica.Media.Incompressible.Examples.Glycol47",
            &HashSet::from([
                ("Modelica.Media.Incompressible.Examples.Glycol47.BaseProperties".to_string()),
            ]),
            &mut ctx,
        );

        assert!(ctx.constant_values.contains_key(
            "Modelica.Media.Incompressible.Examples.Glycol47.BaseProperties.T_start"
        ));
        assert!(
            !ctx.constant_values.contains_key("BaseProperties.T_start"),
            "referenced nested classes should not leak bare names into the global context"
        );
        assert!(
            !ctx.constant_values
                .contains_key("Modelica.Media.Incompressible.Examples.Glycol47.Internal.leaked"),
            "unreferenced nested classes should not be walked from referenced package scopes"
        );
    }

    #[test]
    fn extract_referenced_nested_class_constants_uses_inherited_nested_models() {
        let mut ctx = Context::new();
        let table_based_def = rumoca_core::DefId::new(1);
        let mut table_based = ast::ClassDef {
            name: token("TableBased"),
            class_type: rumoca_core::ClassType::Package,
            def_id: Some(table_based_def),
            ..Default::default()
        };
        let mut base_properties = ast::ClassDef {
            name: token("BaseProperties"),
            class_type: rumoca_core::ClassType::Model,
            ..Default::default()
        };
        base_properties.components.insert(
            "T_start".to_string(),
            ast::Component {
                name: "T_start".to_string(),
                type_name: ast::Name::from_string("Real"),
                def_id: ctx.declared_for_test(
                    9003,
                    crate::pipeline::DeclaredType::Scalar(
                        rumoca_eval_flat::constant::DeclaredScalar::Real,
                    ),
                ),
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(unsigned_integer("298")),
                has_explicit_binding: true,
                ..ast::Component::empty_with_span(test_span())
            },
        );
        table_based
            .classes
            .insert("BaseProperties".to_string(), base_properties);

        let mut glycol = ast::ClassDef {
            name: token("Glycol47"),
            class_type: rumoca_core::ClassType::Package,
            ..Default::default()
        };
        glycol.extends.push(ast::Extend {
            base_name: ast::Name::from_string("TableBased"),
            base_def_id: Some(table_based_def),
            location: rumoca_core::Location::default(),
            modifications: vec![],
            break_names: vec![],
            is_protected: false,
            annotation: vec![],
        });

        let mut tree = ast::ClassTree::new();
        tree.definitions
            .classes
            .insert("TableBased".to_string(), table_based);
        tree.def_map
            .insert(table_based_def, "TableBased".to_string());
        tree.name_map
            .insert("TableBased".to_string(), table_based_def);
        let class_index = ast::ClassDefIndex::from_tree(&tree);

        extract_referenced_nested_class_constants_with_prefix(
            &tree,
            &class_index,
            &glycol,
            "Modelica.Media.Incompressible.Examples.Glycol47",
            "Modelica.Media.Incompressible.Examples.Glycol47",
            &HashSet::from([
                ("Modelica.Media.Incompressible.Examples.Glycol47.BaseProperties".to_string()),
            ]),
            &mut ctx,
        );

        assert!(ctx.constant_values.contains_key(
            "Modelica.Media.Incompressible.Examples.Glycol47.BaseProperties.T_start"
        ));
    }
}

fn inject_enclosing_class_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    model_name: &str,
    ctx: &mut Context,
) -> Result<(), FlattenError> {
    let Some(model_def_id) = class_index.def_id_by_qualified_name(model_name) else {
        return Err(missing_resolved_class_metadata_for_class_name(
            tree,
            class_index,
            model_name,
            "enclosing class constant injection",
        ));
    };
    let Some(parent_def_id) = class_index.parent_def_id(model_def_id) else {
        return Ok(());
    };
    let Some(enclosing_name) = class_index.qualified_name(parent_def_id) else {
        return Err(missing_resolved_class_metadata_for_def_id(
            tree,
            class_index,
            parent_def_id,
            model_name,
            "enclosing class constant injection parent scope",
        ));
    };
    let ancestors = collect_ancestor_classes_with_index(tree, class_index, enclosing_name);
    if ancestors.is_empty() {
        return Ok(());
    }
    for ancestor in &ancestors {
        extract_nested_class_constants(tree, class_index, ancestor, enclosing_name, ctx);
    }
    extract_ancestor_constants_multi_pass(tree, class_index, enclosing_name, &ancestors, ctx)
}

fn missing_resolved_class_metadata_for_class_name(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    name: &str,
    context: &str,
) -> FlattenError {
    let Some(class_def) = class_index.get_by_qualified_name(name) else {
        return FlattenError::missing_source_context(format!(
            "cannot report missing resolved class metadata for `{name}` during {context}: class definition not found"
        ));
    };
    missing_resolved_class_metadata_for_class(tree, name, context, class_def)
}

fn missing_resolved_class_metadata_for_def_id(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    def_id: rumoca_core::DefId,
    name: &str,
    context: &str,
) -> FlattenError {
    let Some(class_def) = class_index.get(def_id) else {
        return FlattenError::missing_source_context(format!(
            "cannot report missing resolved class metadata for `{name}` during {context}: class definition for {def_id:?} not found"
        ));
    };
    missing_resolved_class_metadata_for_class(tree, name, context, class_def)
}

fn missing_resolved_class_metadata_for_class(
    tree: &ast::ClassTree,
    name: &str,
    context: &str,
    class_def: &ast::ClassDef,
) -> FlattenError {
    match required_location_span(&tree.source_map, &class_def.location, context) {
        Ok(span) => FlattenError::missing_resolved_class_metadata(name, context, span),
        Err(error) => error,
    }
}
