//! Instantiation phase for the Rumoca compiler.
//!
//! This crate implements the instantiation pass that converts a
//! `rumoca_phase_resolve::ResolvedTree` to an `ast::InstancedTree`.
//! It finds the root model, applies modifications recursively, evaluates structural
//! parameters, and builds the instance overlay.
//!
//! # Overview
//!
//! Instantiation is responsible for:
//! - Finding the root model to instantiate
//! - Processing extends clauses (inheritance) - MLS §7.1
//! - Applying modifications (parameter values, redeclarations) - MLS §7.2, §7.3
//! - Evaluating structural parameters to determine array sizes
//! - Building the instance overlay with qualified names
//! - Resolving inner/outer component references - MLS §5.4
//! - Extracting connections for later expansion - MLS §9
//!
//! # MLS Compliance
//!
//! See the `inheritance` module for detailed MLS §7 compliance status.
//!
//! Key features implemented:
//! - **MLS §5.4**: Inner/outer component resolution with type compatibility
//! - **MLS §7.1**: Extends clause processing with inheritance caching
//! - **MLS §7.2**: Modification environment (outer overrides inner)
//! - **MLS §7.3**: Redeclaration validation (replaceable/final)
//! - **MLS §7.4**: Selective extension (`break` names)
//!
//! # Example
//!
//! ```ignore
//! use rumoca_phase_instantiate::instantiate;
//!
//! let resolved: rumoca_phase_resolve::ResolvedTree = resolve(parsed)?;
//! let instanced: ast::InstancedTree = instantiate(resolved, "MyModel")?;
//! ```

mod array_expansion;
mod attributes;
mod component_loop;
mod component_provenance;
mod component_redeclarations;
mod conditional_components;
mod connections;
mod dims;
mod entry;
mod errors;
mod evaluate_annotation;
#[cfg(test)]
mod final_modifier_tests;
mod inheritance;
mod inner_outer;
mod instance_sections;
mod mod_env;
mod nested_scope;
mod package_constant_imports;
mod path_utils;
mod plug_compat;
mod source_scope;
mod templates;
mod traversal_adapter;
mod type_lookup;
mod type_overrides;
mod written_levels;

pub(crate) use entry::description_tokens_to_string;
pub use entry::{
    instantiate, instantiate_model, instantiate_model_with_options, instantiate_model_with_outcome,
    instantiate_model_with_outcome_options, instantiate_with_options,
};

use rumoca_eval_ast::eval_instantiate::{
    InstantiateEvalCtx, OuterValues, array_index_tuples, evaluate_array_dimensions,
    evaluate_component_condition_with_outer_values, extract_binding, extract_bool_params_with_mods,
    extract_int_params_with_mods, extract_real_params_with_mods,
    propagate_record_alias_integer_params, propagate_scoped_record_alias_integer_params,
    try_eval_real_expr,
};

use rumoca_core::Diagnostics;
use rumoca_core::{DefId, Span, TypeId};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;
use rumoca_phase_resolve::ResolvedTree;

use array_expansion::{ArrayExpansionScope, expand_array_component};
use attributes::*;
use component_loop::{
    ComponentImports, component_flow_stream, component_type_id, instantiate_effective_components,
};
use conditional_components::{ConditionScope, mark_disabled_component_if_needed};
use dims::{
    qualify_shape_subscripts_imports, resolve_component_dimensions, resolve_type_alias_dimensions,
};
use evaluate_annotation::{EvaluateMark, evaluate_annotation};
#[cfg(test)]
pub(crate) use inner_outer::inner_visible_to_outer;
pub(crate) use inner_outer::{
    SyntheticInnerError, handle_inner_outer, preregister_class_inners, retry_with_synthetic_inners,
};
use instance_sections::{
    algorithms_to_instance, equations_to_instance_cloned,
    equations_to_instance_without_connections, parameter_branch_selections,
};
use mod_env::{
    PopulateModEnvInput, RecordBindingProjection, class_type_overrides,
    populate_modification_environment, propagate_record_binding_to_fields,
};
use nested_scope::{
    NestedClassTypeSelection, collect_shifted_parent_mod_keys, collect_targeted_mod_keys,
    prepare_nested_class_modifiers, resolve_component_nested_type_overrides,
    retained_field_modifiers, shift_modifications_down,
};
use package_constant_imports::{
    resolved_imports_with_active_package_constants,
    resolved_imports_with_enclosing_package_constants,
};
use source_scope::{
    SourceScopeIndex, class_declaration_source_scope, component_declaration_source_scope,
    expression_source_scope, register_zero_sized_array_component,
};
use templates::get_or_compute_template;
#[cfg(test)]
use type_lookup::is_type_compatible;
use type_lookup::{
    TypeInfo, is_type_compatible_with_def_id, lookup_type_info, resolve_primitive_type_id,
};
use type_overrides::{
    DynamicExpressionTargetBatch, SelectedComponentTypes, TypeOverrideMap, apply_type_override,
    resolve_dynamic_equation_targets, resolve_dynamic_expression_targets,
    resolve_dynamic_statement_targets, resolve_post_materialization_component_targets,
};

pub use component_provenance::component_provenance;
pub use connections::{ConnectionParams, extract_connections, filter_out_connections};
pub use errors::{InstantiateError, InstantiateResult, InstantiateWarning, InstantiationOutcome};
pub use inheritance::resolve_effective_components_for_eval;
pub use inheritance::{
    InheritanceCache, InheritedContent, SubtypeCache, class_extends, class_extends_cached,
    find_class_in_tree, get_effective_components, get_effective_components_with_cache,
    get_effective_equations, get_effective_equations_with_cache, is_type_subtype,
    is_type_subtype_cached, location_to_span, process_extends, process_extends_with_cache,
    type_names_match,
};
pub use templates::{ClassTemplate, ClassTemplateCache};
pub use written_levels::StartSource;
use written_levels::{WrittenValues, written_levels};

/// Extracted attribute values from a component's modifications.
#[derive(Debug, Clone, Default)]
pub struct ExtractedAttributes {
    pub start: Option<ast::Expression>,
    pub start_is_explicit: bool,
    /// Who wrote the start (MLS §8.6.2).
    pub start_source: StartSource,
    /// The level of the modifier that set the binding, when a modifier did.
    pub binding_modifier_level: Option<u32>,
    pub fixed: Option<Vec<bool>>,
    pub min: Option<ast::Expression>,
    pub max: Option<ast::Expression>,
    pub nominal: Option<ast::Expression>,
    pub source_scopes: IndexMap<String, ast::QualifiedName>,
    pub quantity: Option<String>,
    pub unit: Option<String>,
    pub display_unit: Option<String>,
    pub state_select: rumoca_core::StateSelect,
}

/// Information about a missing inner declaration, collected during instantiation.
/// Used to synthesize default inner declarations for retry (MLS §5.4).
#[derive(Debug, Clone)]
struct MissingInnerInfo {
    name: String,
    type_name: String,
    type_def_id: Option<DefId>,
    span: Span,
    source_location: rumoca_core::Location,
    outer_path: ast::QualifiedName,
    is_inner_outer: bool,
}

/// An inner declaration for inner/outer resolution (MLS §5.4).
#[derive(Debug, Clone)]
struct InnerDeclaration {
    /// Qualified name of the inner component in the instance tree.
    qualified_name: ast::QualifiedName,
    /// Type name of the inner component (for error messages).
    type_name: String,
    /// DefId of the inner component's type (for O(1) comparison).
    type_def_id: Option<DefId>,
}

/// Default path depth limit used to prevent stack overflow from malformed input.
/// Conservative because each level creates multiple Rust stack frames.
pub const DEFAULT_INSTANTIATION_DEPTH_LIMIT: usize = 30;

/// Rendered scope path of the simulated root (MLS §5.3).
///
/// Instance scope paths are rendered as dot-joined component paths, so the
/// root scope — the scope of a component declared directly in the simulated
/// model — renders as the empty path.
const ROOT_SCOPE_PATH: &str = "";

#[derive(Debug, Clone)]
pub struct InstantiateOptions {
    pub depth_limit: usize,
    /// Synthetic root modifications (`parameter = <literal>`) injected into the
    /// root model's modification environment before instantiation. This is how
    /// structural parameter overrides re-evaluate array dimensions and
    /// conditional-component activation — the modification flows down to nested
    /// components via the normal `shift_modifications_down` mechanism, exactly as
    /// a source-level modification would. Empty by default.
    pub root_modifications: Vec<(ast::QualifiedName, ast::ModificationValue)>,
    /// Instantiate homogeneous arrays of structured components once and derive
    /// the remaining domain points from that template (SPEC_0032 §1).
    ///
    /// Enabled by default. Turning it off forces the element-by-element
    /// expansion and exists so differential tests can prove the two paths
    /// produce identical overlays.
    pub compact_component_families: bool,
}

impl Default for InstantiateOptions {
    fn default() -> Self {
        Self {
            depth_limit: DEFAULT_INSTANTIATION_DEPTH_LIMIT,
            root_modifications: Vec::new(),
            compact_component_families: true,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum InstantiationFrameKey {
    Def(DefId),
}

#[derive(Clone, Debug)]
struct InstantiationFrame {
    key: InstantiationFrameKey,
    class_name: String,
    instance_path: String,
}

#[derive(Clone, Debug, Default)]
struct ScopeFrame {
    variability: Option<rumoca_core::Variability>,
    /// MLS section 18.6: the `Evaluate` decision of the component, own or
    /// inherited from an enclosing one, which applies to everything
    /// instantiated beneath it, record members included.
    evaluate: EvaluateMark,
    is_final: bool,
    final_modifier_paths: Vec<ast::QualifiedName>,
    causality: Option<rumoca_core::Causality>,
    flow: bool,
    stream: bool,
    expandable: bool,
    overconstrained: Option<(usize, String)>,
    protected: bool,
}

struct ScopeFrameInput<'a> {
    variability: &'a rumoca_core::Variability,
    evaluate: EvaluateMark,
    is_final: bool,
    final_modifier_paths: Vec<ast::QualifiedName>,
    causality: &'a rumoca_core::Causality,
    flow: bool,
    stream: bool,
    expandable: bool,
    overconstrained_eq_size: Option<usize>,
    protected: bool,
}

impl ScopeFrame {
    fn inherited_from_component(
        input: ScopeFrameInput<'_>,
        context_path: &ast::QualifiedName,
    ) -> Self {
        let variability = matches!(
            input.variability,
            rumoca_core::Variability::Parameter(_) | rumoca_core::Variability::Constant(_)
        )
        .then(|| input.variability.clone());
        let causality = matches!(
            input.causality,
            rumoca_core::Causality::Input(_) | rumoca_core::Causality::Output(_)
        )
        .then(|| input.causality.clone());
        let overconstrained = input
            .overconstrained_eq_size
            .map(|size| (size, context_path.to_flat_string()));

        Self {
            variability,
            evaluate: input.evaluate,
            is_final: input.is_final,
            final_modifier_paths: input.final_modifier_paths,
            causality,
            flow: input.flow,
            stream: input.stream,
            expandable: input.expandable,
            overconstrained,
            protected: input.protected,
        }
    }
}

/// Context for instantiation.
pub struct InstantiateContext {
    /// Diagnostics collector.
    pub diags: Diagnostics,
    /// MLS 3.7 §12.6: the record constructor table, issued once from each
    /// record class's effective components before the model is instantiated.
    pub(crate) record_constructors: ast::RecordConstructorTable,
    /// Current context path during instantiation.
    context_path: Vec<(String, Vec<i64>)>,
    /// Resolve identity for each corresponding component-path segment.
    ///
    /// Non-component path probes may temporarily leave an entry unresolved,
    /// but `instantiate_component` must prove the current segment before it can
    /// construct instance data.
    context_path_def_ids: Vec<Option<rumoca_core::DefId>>,
    /// Next available instance ID.
    next_instance_id: u32,
    /// Modification environment for the current scope.
    mod_env: ast::ModificationEnvironment,
    component_redeclarations: component_redeclarations::ComponentRedeclarations,
    has_unapplied_redeclare: bool,
    /// Inner declarations visible in the current scope (MLS §5.4).
    /// Maps component name to inner declaration info.
    /// Stack-based: each entry contains the inner declarations at that scope level.
    inner_scopes: Vec<IndexMap<String, InnerDeclaration>>,
    /// Missing inner declarations encountered during instantiation (MLS §5.4).
    /// These are outer components without matching inner declarations.
    /// Collected with type info for synthetic inner synthesis.
    missing_inners: Vec<MissingInnerInfo>,
    /// Per-scope inherited prefixes and connector metadata.
    scope_frames: Vec<ScopeFrame>,
    /// Cache for class templates to avoid recomputation.
    /// When instantiating the same class multiple times (e.g., Resistor r[100]),
    /// we cache the template and only apply per-instance modifications.
    template_cache: ClassTemplateCache,
    /// Integer parameter values discovered during instantiation, keyed by
    /// qualified path (e.g., `cellData.nRC`).
    known_int_params: rustc_hash::FxHashMap<String, i64>,
    /// Boolean parameter values discovered during instantiation, keyed by
    /// qualified instance path (e.g., `world.driveTrainMechanics3D`).
    /// MLS §5.4 outer references in conditional-component conditions are
    /// resolved against this map through the matching inner instance path.
    known_bool_params: rustc_hash::FxHashMap<String, bool>,
    /// Real parameter values of pre-scanned `inner` instances, keyed by qualified
    /// instance path (e.g., `world.defaultBodyDiameter`). MLS §4.4.5 conditions
    /// that compare a Real parameter reached through an `outer` reference are
    /// resolved against this map (MLS §5.4).
    known_real_params: rustc_hash::FxHashMap<String, f64>,
    /// Whether partial class components are allowed in the current instantiation.
    /// This is true when the selected root model is declared partial.
    allow_partial_instantiation: bool,
    /// Instantiation behavior configured by the session or direct phase caller.
    options: InstantiateOptions,
    /// Stable identity stack for detecting recursive class/type instantiation.
    active_instantiations: Vec<InstantiationFrame>,
    /// Source declaration scopes keyed by resolved DefId.
    source_scope_index: SourceScopeIndex,
    /// Active package/type redeclarations inherited from enclosing component scopes.
    active_type_overrides: Vec<TypeOverrideMap>,
    active_package_constant_aliases: Vec<(String, DefId)>,
    /// Monotonic count of `inner`/`outer` registrations performed so far
    /// (MLS §5.4). Compact component-array replication is only sound when a
    /// template element performed none, because inner/outer resolution is
    /// path-dependent and cannot be derived by reindexing.
    inner_outer_events: usize,
}

impl InstantiateContext {
    /// Check if instantiation depth is too deep (prevents stack overflow).
    fn validate_depth_limit(
        &self,
        class: &ast::ClassDef,
        source_map: &rumoca_core::SourceMap,
    ) -> InstantiateResult<()> {
        let depth = self.context_path.len();
        if depth <= self.options.depth_limit {
            return Ok(());
        }

        Err(Box::new(InstantiateError::instantiation_depth_limit(
            self.current_path().to_string(),
            depth,
            self.options.depth_limit,
            location_to_span(
                &class.name.location,
                source_map,
                "instantiation depth class name",
            )?,
        )))
    }

    /// Create a new instantiate context.
    pub fn new() -> Self {
        Self::with_options(InstantiateOptions::default())
    }

    /// Create a new instantiate context with caller-supplied options.
    pub fn with_options(options: InstantiateOptions) -> Self {
        Self {
            diags: Diagnostics::new(),
            record_constructors: ast::RecordConstructorTable::default(),
            context_path: Vec::new(),
            context_path_def_ids: Vec::new(),
            next_instance_id: 0,
            mod_env: ast::ModificationEnvironment::new(),
            component_redeclarations: component_redeclarations::ComponentRedeclarations::default(),
            has_unapplied_redeclare: false,
            inner_scopes: vec![IndexMap::default()],
            missing_inners: Vec::new(),
            scope_frames: vec![ScopeFrame::default()],
            template_cache: ClassTemplateCache::default(),
            known_int_params: rustc_hash::FxHashMap::default(),
            known_bool_params: rustc_hash::FxHashMap::default(),
            known_real_params: rustc_hash::FxHashMap::default(),
            allow_partial_instantiation: false,
            options,
            active_instantiations: Vec::new(),
            source_scope_index: SourceScopeIndex::default(),
            active_type_overrides: Vec::new(),
            active_package_constant_aliases: Vec::new(),
            inner_outer_events: 0,
        }
    }

    fn index_source_scopes(&mut self, tree: &ast::ClassTree) {
        self.source_scope_index = SourceScopeIndex::from_tree(tree);
    }

    fn class_frame_key(class: &ast::ClassDef) -> Option<InstantiationFrameKey> {
        class.def_id.map(InstantiationFrameKey::Def)
    }

    fn enter_instantiation_class(
        &mut self,
        class: &ast::ClassDef,
        source_map: &rumoca_core::SourceMap,
    ) -> InstantiateResult<()> {
        let Some(key) = Self::class_frame_key(class) else {
            return Ok(());
        };

        let class_name = class.name.text.to_string();
        let current_path = self.current_path().to_string();
        if let Some(cycle_start) = self
            .active_instantiations
            .iter()
            .position(|frame| frame.key == key)
        {
            let mut cycle: Vec<String> = self.active_instantiations[cycle_start..]
                .iter()
                .map(|frame| format!("{} ({})", frame.class_name, frame.instance_path))
                .collect();
            cycle.push(format!("{class_name} ({current_path})"));
            return Err(Box::new(InstantiateError::instantiation_cycle(
                cycle.join(" -> "),
                location_to_span(
                    &class.name.location,
                    source_map,
                    "instantiation cycle class name",
                )?,
            )));
        }

        self.active_instantiations.push(InstantiationFrame {
            key,
            class_name,
            instance_path: current_path,
        });
        Ok(())
    }

    fn exit_instantiation_class(&mut self, class: &ast::ClassDef) {
        if Self::class_frame_key(class).is_some() {
            self.active_instantiations.pop();
        }
    }

    /// Configure whether partial class components may be instantiated.
    fn set_allow_partial_instantiation(&mut self, allow: bool) {
        self.allow_partial_instantiation = allow;
    }

    /// Register integer parameters discovered for a class scope.
    fn register_known_int_params(
        &mut self,
        scope: &ast::QualifiedName,
        local: &rustc_hash::FxHashMap<String, i64>,
    ) {
        let scope_prefix = scope.to_flat_string();
        for (k, v) in local {
            if !scope_prefix.is_empty() {
                self.known_int_params
                    .insert(format!("{scope_prefix}.{k}"), *v);
            } else {
                self.known_int_params.insert(k.clone(), *v);
            }
        }
    }

    /// Build a connection integer-parameter map by combining globally known and local values.
    fn merged_int_params_for_connections(
        &self,
        local: &rustc_hash::FxHashMap<String, i64>,
    ) -> rustc_hash::FxHashMap<String, i64> {
        let mut merged = self.known_int_params.clone();
        for (k, v) in local {
            merged.insert(k.clone(), *v);
        }
        merged
    }

    /// Record the effective value of an instantiated structural integer.
    ///
    /// Class-level parameter extraction seeds declaration defaults before child
    /// components are instantiated. Re-evaluating the concrete instance binding
    /// here replaces that seed at the earliest point where modifier source scope
    /// and projected record fields are both known.
    fn register_known_integer_instance(&mut self, data: &ast::InstanceData) {
        if !data.is_discrete_type
            || !matches!(
                data.variability,
                rumoca_core::Variability::Parameter(_) | rumoca_core::Variability::Constant(_)
            )
        {
            return;
        }
        let Some(binding) = data.binding.as_ref() else {
            return;
        };
        let declared_scope = if data.binding_from_modification {
            data.binding_source_scope
                .as_ref()
                .map(ast::QualifiedName::to_flat_string)
        } else {
            data.qualified_name
                .to_component_path()
                .parent()
                .map(|path| path.to_flat_string())
        };
        // A component declared directly in the simulated root has no parent
        // scope; MLS §5.3 lookup for it starts at the root, whose rendered
        // scope path is empty. This is the root scope, not a silent default.
        let scope = declared_scope.unwrap_or_else(|| ROOT_SCOPE_PATH.to_string());
        let mut eval_ctx = rumoca_eval_ast::eval::TypeCheckEvalContext::new();
        eval_ctx.integers.extend(
            self.known_int_params
                .iter()
                .map(|(name, value)| (name.clone(), *value)),
        );
        let Some(value) =
            rumoca_eval_ast::eval::eval_integer_with_scope(binding, &eval_ctx, &scope)
        else {
            return;
        };
        self.known_int_params
            .insert(data.qualified_name.to_flat_string(), value);
    }

    /// Check if we're inside a flow record.
    fn inherited_flow(&self) -> bool {
        self.scope_frames.iter().rev().any(|frame| frame.flow)
    }

    /// Check if we're inside a stream record.
    fn inherited_stream(&self) -> bool {
        self.scope_frames.iter().rev().any(|frame| frame.stream)
    }

    /// Check if we're inside an expandable connector.
    fn is_in_expandable_connector(&self) -> bool {
        self.scope_frames.iter().any(|frame| frame.expandable)
    }

    /// Check if we're inside an overconstrained connector.
    fn is_in_overconstrained(&self) -> bool {
        self.scope_frames
            .iter()
            .any(|frame| frame.overconstrained.is_some())
    }

    /// Return the equalityConstraint output size from the innermost OC scope.
    fn overconstrained_eq_size(&self) -> Option<usize> {
        self.scope_frames
            .iter()
            .rev()
            .find_map(|frame| frame.overconstrained.as_ref().map(|(n, _)| *n))
    }

    /// Return the OC record path from the innermost OC scope.
    fn overconstrained_record_path(&self) -> Option<String> {
        self.scope_frames
            .iter()
            .rev()
            .find_map(|frame| frame.overconstrained.as_ref().map(|(_, path)| path.clone()))
    }

    /// Check if we're inside a protected component.
    fn is_in_protected(&self) -> bool {
        self.scope_frames.iter().any(|frame| frame.protected)
    }

    /// Get the inherited variability from the stack.
    /// Returns the most restrictive variability (parameter or constant).
    fn inherited_variability(&self) -> Option<&rumoca_core::Variability> {
        self.scope_frames
            .iter()
            .rev()
            .find_map(|frame| frame.variability.as_ref())
    }

    /// Get the inherited causality from the stack.
    /// MLS §4.4.2.2: Record fields inherit input/output causality from parent.
    fn inherited_causality(&self) -> Option<&rumoca_core::Causality> {
        self.scope_frames
            .iter()
            .rev()
            .find_map(|frame| frame.causality.as_ref())
    }

    /// The `Evaluate` decision of the innermost enclosing component that has
    /// one. MLS §18.6: evaluating a record-typed parameter during translation,
    /// or refusing to, applies to the whole component, so its members inherit
    /// the mark.
    fn inherited_evaluate(&self) -> EvaluateMark {
        self.scope_frames
            .iter()
            .rev()
            .map(|frame| frame.evaluate)
            .find(|mark| *mark != EvaluateMark::Unmarked)
            .unwrap_or_default()
    }

    fn inherited_final(&self) -> bool {
        self.scope_frames.iter().any(|frame| frame.is_final)
    }

    fn final_modifier_paths(&self) -> &[ast::QualifiedName] {
        self.scope_frames
            .last()
            .map_or(&[], |frame| frame.final_modifier_paths.as_slice())
    }

    fn has_final_modifier(&self, component_name: &str) -> bool {
        self.final_modifier_paths().iter().any(|path| {
            matches!(path.parts.as_slice(), [(name, subscripts)]
                if name == component_name && subscripts.is_empty())
        })
    }

    /// Push inherited scope metadata for nested class instantiation.
    /// MLS §4.4.2.1: Record fields inherit variability
    /// MLS §4.4.2.2: Record fields inherit causality
    /// MLS §9.3: Record fields inherit flow/stream
    /// MLS §9.1.3: Track expandable connector membership
    /// MLS §9.4: Track overconstrained connector scopes
    fn push_scope_frame(&mut self, input: ScopeFrameInput<'_>) {
        let current_path = self.current_path();
        self.scope_frames
            .push(ScopeFrame::inherited_from_component(input, &current_path));
    }

    /// Pop inherited scope metadata.
    fn pop_scope_frame(&mut self) {
        debug_assert!(self.scope_frames.len() > 1);
        if self.scope_frames.len() > 1 {
            self.scope_frames.pop();
        }
    }

    /// Record a missing inner declaration (outer without matching inner).
    fn record_missing_inner(&mut self, missing: MissingInnerInfo) {
        let already_recorded = self
            .missing_inners
            .iter()
            .any(|mi| mi.name == missing.name && mi.outer_path == missing.outer_path);
        if !already_recorded {
            self.missing_inners.push(missing);
        }
    }

    /// Check if there are any missing inner declarations.
    pub fn has_missing_inners(&self) -> bool {
        !self.missing_inners.is_empty()
    }

    /// Get the missing inner declaration info (with type data).
    fn missing_inner_infos(&self) -> &[MissingInnerInfo] {
        &self.missing_inners
    }

    /// Get the list of missing inner declaration names (for public API compatibility).
    pub fn missing_inner_names(&self) -> Vec<String> {
        let mut names = Vec::new();
        for mi in &self.missing_inners {
            if !names.contains(&mi.name) {
                names.push(mi.name.clone());
            }
        }
        names
    }

    /// Get missing inner source spans.
    pub fn missing_inner_spans(&self) -> Vec<Span> {
        self.missing_inners.iter().map(|mi| mi.span).collect()
    }

    /// Get the current qualified path.
    pub fn current_path(&self) -> ast::QualifiedName {
        ast::QualifiedName {
            parts: self.context_path.clone(),
        }
    }

    /// Push a name onto the context path.
    pub fn push_path(&mut self, name: &str) {
        self.push_path_part(name, Vec::new());
    }

    /// Push a structured path part onto the context path.
    pub fn push_path_part(&mut self, name: &str, subscripts: Vec<i64>) {
        self.context_path.push((name.to_string(), subscripts));
        self.context_path_def_ids.push(None);
    }

    /// Pop a name from the context path.
    pub fn pop_path(&mut self) {
        self.context_path.pop();
        self.context_path_def_ids.pop();
    }

    fn prove_current_path_identity(&mut self, def_id: rumoca_core::DefId) {
        *self
            .context_path_def_ids
            .last_mut()
            .expect("component instantiation always has a current path segment") = Some(def_id);
    }

    fn current_component_reference(
        &self,
        provenance: rumoca_core::ProvenanceSpan,
    ) -> Result<rumoca_core::ComponentReference, rumoca_core::ComponentReferenceError> {
        let span = provenance.span();
        let parts =
            self.context_path
                .iter()
                .zip(&self.context_path_def_ids)
                .enumerate()
                .map(|(part_index, ((ident, subscripts), def_id))| {
                    let def_id = def_id.ok_or(
                        rumoca_core::ComponentReferenceError::MissingPartIdentity { part_index },
                    )?;
                    Ok(rumoca_core::ComponentRefPart {
                        ident: ident.clone(),
                        span,
                        subs: subscripts
                            .iter()
                            .map(|subscript| {
                                rumoca_core::Subscript::generated_index_with_provenance(
                                    *subscript, provenance,
                                )
                            })
                            .collect(),
                        def_id,
                    })
                })
                .collect::<Result<Vec<_>, _>>()?;
        rumoca_core::ComponentReference::construct(false, span, parts)
    }

    /// Allocate a new unique instance ID.
    pub fn alloc_id(&mut self) -> u32 {
        let id = self.next_instance_id;
        self.next_instance_id += 1;
        id
    }

    /// Get the modification environment.
    pub fn mod_env(&self) -> &ast::ModificationEnvironment {
        &self.mod_env
    }

    /// Get a mutable reference to the modification environment.
    pub fn mod_env_mut(&mut self) -> &mut ast::ModificationEnvironment {
        &mut self.mod_env
    }

    fn active_type_override_map(&self) -> TypeOverrideMap {
        let mut overrides = TypeOverrideMap::new();
        for scoped_overrides in &self.active_type_overrides {
            overrides.extend_from(scoped_overrides);
        }
        overrides
    }

    fn active_package_constant_aliases(&self) -> Vec<(String, DefId)> {
        self.active_package_constant_aliases.clone()
    }

    /// Push a new inner scope when entering a class/component.
    ///
    /// MLS §5.4: Inner declarations are visible in nested scopes.
    fn push_inner_scope(&mut self) {
        self.inner_scopes.push(IndexMap::default());
    }

    /// Pop the current inner scope when leaving a class/component.
    fn pop_inner_scope(&mut self) {
        self.inner_scopes.pop();
    }

    /// Register an inner declaration in the current scope.
    ///
    /// MLS §5.4: Components declared with `inner` provide instances for `outer` references.
    fn register_inner(
        &mut self,
        name: &str,
        qualified_name: ast::QualifiedName,
        type_name: &str,
        type_def_id: Option<DefId>,
    ) {
        let decl = InnerDeclaration {
            qualified_name,
            type_name: type_name.to_string(),
            type_def_id,
        };
        self.register_inner_decl(name, decl);
    }

    fn register_inner_decl(&mut self, name: &str, decl: InnerDeclaration) {
        if let Some(scope) = self.inner_scopes.last_mut() {
            scope.insert(name.to_string(), decl);
        }
    }

    /// Register a synthetic inner declaration in the root scope (index 0).
    ///
    /// MLS §5.4: Used for synthetic inner synthesis — registers the inner in
    /// the outermost scope so all nested outers can find it.
    fn register_inner_in_root(
        &mut self,
        name: &str,
        qualified_name: ast::QualifiedName,
        type_name: &str,
        type_def_id: Option<DefId>,
    ) {
        if let Some(root_scope) = self.inner_scopes.first_mut() {
            root_scope.insert(
                name.to_string(),
                InnerDeclaration {
                    qualified_name,
                    type_name: type_name.to_string(),
                    type_def_id,
                },
            );
        }
    }

    /// Look up an inner declaration by name, searching all enclosing scopes.
    ///
    /// MLS §5.4: An outer element references the closest inner element with the same name.
    /// Search starts from the innermost scope and works outward.
    fn find_inner(&self, name: &str) -> Option<&InnerDeclaration> {
        // Search from innermost to outermost scope
        for scope in self.inner_scopes.iter().rev() {
            if let Some(inner) = scope.get(name) {
                return Some(inner);
            }
        }
        None
    }

    /// Find an inner declaration, skipping the innermost scope.
    /// Used for `inner outer` components that need to find the PARENT's inner,
    /// not their own inner declaration (which would be self-referential).
    fn find_parent_inner(&self, name: &str) -> Option<&InnerDeclaration> {
        // Skip the innermost scope (index len-1), search from second-innermost
        for scope in self.inner_scopes.iter().rev().skip(1) {
            if let Some(inner) = scope.get(name) {
                return Some(inner);
            }
        }
        None
    }
}

impl Default for InstantiateContext {
    fn default() -> Self {
        Self::new()
    }
}

fn extract_instance_connections(
    tree: &ast::ClassTree,
    effective_components: &IndexMap<String, ast::Component>,
    ctx: &InstantiateContext,
    equations: &[ast::Equation],
    prefix: &ast::QualifiedName,
    params: &connections::ConnectionParams,
) -> InstantiateResult<Vec<ast::InstanceConnection>> {
    let eval = InstantiateEvalCtx {
        tree,
        mod_env: ctx.mod_env(),
        effective_components,
        resolve_class_components: resolve_effective_components_for_eval,
    };
    let rank = |names: &[&str]| declared_component_rank(tree, effective_components, names);
    connections::extract_connections_with_evaluator(
        equations,
        prefix,
        params,
        &tree.source_map,
        &|expression| rumoca_eval_ast::eval_instantiate::try_eval_integer_expr(&eval, expression),
        &rank,
    )
}

/// The number of array dimensions declared on the component `names` reaches
/// from `components` (a class's effective components), following each part
/// into its type. None when a part does not resolve.
fn declared_component_rank(
    tree: &ast::ClassTree,
    components: &IndexMap<String, ast::Component>,
    names: &[&str],
) -> Option<usize> {
    let (last, path) = names.split_last()?;
    let mut nested: Option<IndexMap<String, ast::Component>> = None;
    for name in path {
        let type_def_id = nested
            .as_ref()
            .unwrap_or(components)
            .get(*name)?
            .type_def_id?;
        let class = tree.get_class_by_def_id(type_def_id)?;
        nested = Some(inheritance::get_effective_components(tree, class).ok()?);
    }
    let component = nested.as_ref().unwrap_or(components).get(*last)?;
    // Its own subscripts, plus those its type carries (`type Vec = Real[3]`,
    // or an array connector alias).
    let own = component.shape_expr.len().max(component.shape.len());
    let alias = dims::collect_type_alias_subscripts(
        tree,
        component
            .type_def_id
            .and_then(|def_id| tree.get_class_by_def_id(def_id)),
    )
    .len();
    Some(own + alias)
}

/// Instantiate a class and all its components.
fn instantiate_class(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    owner_component_id: Option<rumoca_core::InstanceId>,
    reserved_instance_id: Option<rumoca_core::InstanceId>,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
) -> InstantiateResult<()> {
    ctx.validate_depth_limit(class, &tree.source_map)?;
    ctx.enter_instantiation_class(class, &tree.source_map)?;
    ctx.push_inner_scope(); // Push a new inner scope for this class (MLS §5.4)
    let result = (|| {
        let instance_id = reserved_instance_id.unwrap_or_else(|| overlay.alloc_id());
        let qualified_name = ctx.current_path();
        // Get or compute the class template (cached to avoid recomputing inheritance)
        // For example, if we have `Resistor r[100]`, we compute the template once and
        // reuse it for all 100 instances, only applying per-instance modifications.
        let template = get_or_compute_template(tree, class, &mut ctx.template_cache)?;
        // Borrow cached template structures directly to avoid per-instance deep clones.
        let effective_components = ctx
            .component_redeclarations
            .apply(&template.effective_components);
        let effective_components = effective_components.as_ref();
        let all_equations = &template.effective_equations;
        let active_package_constant_aliases = ctx.active_package_constant_aliases();
        let component_imports = resolved_imports_with_active_package_constants(
            tree,
            &template.resolved_imports,
            &active_package_constant_aliases,
        );
        let resolved_imports =
            resolved_imports_with_enclosing_package_constants(tree, class, &component_imports);
        // MLS §7.3: Build type override map for replaceable type redeclarations.
        // When a record type like ThermodynamicState is redeclared in the enclosing
        // package, components referencing the old type need to use the redeclared version.
        let type_overrides =
            class_type_overrides(tree, class, effective_components, &resolved_imports, ctx)?;
        let class_overrides = type_overrides.class_overrides(tree);

        // Extract boolean parameter values for conditional connection evaluation
        // This enables proper handling of patterns like:
        // if use_numberPort then connect(numberPort, showNumber); else ... end if;
        // Check both the component definitions and the modification environment
        let bool_params = extract_bool_params_with_mods(effective_components, ctx.mod_env());
        // MLS §5.4: record this scope's booleans so `outer` references from nested
        // classes can be resolved back to the matching `inner` instance.
        ctx.register_known_bool_params(&qualified_name, &bool_params);

        // MLS §5.4/§4.5: `inner` elements are visible to the entire class that
        // declares them, independently of where in the class they appear, so make
        // them resolvable before the first component is instantiated.
        preregister_class_inners(tree, effective_components, ctx)?;

        // Extract integer parameter values for for-loop range evaluation
        // This enables proper handling of patterns like:
        // for k in 1:m loop connect(plug_p.pin[k], resistor[k].p); end for;
        let eval_ctx = InstantiateEvalCtx {
            tree,
            mod_env: ctx.mod_env(),
            effective_components,
            resolve_class_components: resolve_effective_components_for_eval,
        };
        let int_params = extract_int_params_with_mods(&eval_ctx);
        ctx.register_known_int_params(&qualified_name, &int_params);

        // Instantiate each effective component (MLS §4.8 conditional components)
        // Components with conditions are only instantiated if the condition evaluates to true.
        // When a conditional component is disabled, we skip it entirely - its variables and
        // equations should not exist in the flat model.
        // MLS §10.1: Array components of structured types are expanded to indexed instances.
        instantiate_effective_components(
            tree,
            effective_components,
            &type_overrides,
            instance_id,
            ctx,
            overlay,
            ComponentImports {
                qualification: &component_imports,
                attributes: &resolved_imports,
            },
        )?;

        // Rebuild merged integer params after nested component instantiation so
        // record-field integers (e.g., cellData.nRC) are available for top-level
        // for-loop and if-equation connection extraction.
        let mut conn_int_params = ctx.merged_int_params_for_connections(&int_params);
        propagate_record_alias_integer_params(&mut conn_int_params, ctx.mod_env());
        propagate_scoped_record_alias_integer_params(
            &mut conn_int_params,
            ctx.mod_env(),
            &qualified_name,
        );
        let conn_params = connections::ConnectionParams {
            bools: bool_params,
            integers: conn_int_params,
        };

        // Extract connections from all equations (including conditional connections)
        let connections = extract_instance_connections(
            tree,
            effective_components,
            ctx,
            all_equations,
            &qualified_name,
            &conn_params,
        )?;

        // MLS §7.3: a reference rooted in a replaceable component (`b.v`) has an
        // instance-dependent member set, so Resolve deferred its tail. The
        // component occurrences of this class instance were just materialized,
        // so their selected types now prove those members exactly.
        let selected_component_types = SelectedComponentTypes::of_scope(overlay, instance_id);
        let sections = class_instance_sections(
            tree,
            ctx,
            &template,
            &qualified_name,
            &type_overrides,
            &selected_component_types,
        )?;

        let class_data = ast::ClassInstanceData {
            instance_id,
            owner_component_id,
            class_def_id: class.def_id,
            qualified_name: qualified_name.clone(),
            source_scope: class_declaration_source_scope(ctx, class),
            source_scope_id: class.scope_id,
            class_overrides,
            equations: sections.equations,
            initial_equations: sections.initial_equations,
            algorithms: sections.algorithms,
            initial_algorithms: sections.initial_algorithms,
            connections,
            resolved_imports,
            parameter_branch_selections: sections.parameter_branch_selections,
        };
        overlay.add_class(class_data);

        Ok(())
    })();

    ctx.pop_inner_scope();
    ctx.exit_instantiation_class(class);

    result
}

/// Instance-tree sections converted from one class template.
struct ClassSections {
    equations: Vec<ast::InstanceEquation>,
    parameter_branch_selections: Vec<ast::InstanceBranchSelection>,
    initial_equations: Vec<ast::InstanceEquation>,
    algorithms: Vec<Vec<ast::InstanceStatement>>,
    initial_algorithms: Vec<Vec<ast::InstanceStatement>>,
}

/// Convert a class template's equation and algorithm sections to instance form.
fn class_instance_sections(
    tree: &ast::ClassTree,
    ctx: &InstantiateContext,
    template: &templates::ClassTemplate,
    qualified_name: &ast::QualifiedName,
    type_overrides: &TypeOverrideMap,
    selected_component_types: &SelectedComponentTypes<'_>,
) -> InstantiateResult<ClassSections> {
    let source_map = &tree.source_map;
    let eval_ctx = InstantiateEvalCtx {
        tree,
        mod_env: ctx.mod_env(),
        effective_components: &template.effective_components,
        resolve_class_components: resolve_effective_components_for_eval,
    };
    // Convert regular equations in one pass without intermediate equation vectors.
    let mut sections = ClassSections {
        parameter_branch_selections: parameter_branch_selections(
            &template.effective_equations,
            qualified_name,
            source_map,
            Some(&eval_ctx),
        )?
        .into_iter()
        .chain(parameter_branch_selections(
            &template.initial_equations,
            qualified_name,
            source_map,
            Some(&eval_ctx),
        )?)
        .collect(),
        equations: equations_to_instance_without_connections(
            ctx,
            &template.effective_equations,
            qualified_name,
            source_map,
            Some(&eval_ctx),
        )?,
        initial_equations: equations_to_instance_cloned(
            ctx,
            &template.initial_equations,
            qualified_name,
            source_map,
            Some(&eval_ctx),
        )?,
        algorithms: algorithms_to_instance(ctx, &template.algorithms, qualified_name, source_map)?,
        initial_algorithms: algorithms_to_instance(
            ctx,
            &template.initial_algorithms,
            qualified_name,
            source_map,
        )?,
    };
    resolve_dynamic_section_targets(
        tree,
        type_overrides,
        selected_component_types,
        &mut sections,
    )?;
    Ok(sections)
}

fn resolve_dynamic_section_targets(
    tree: &ast::ClassTree,
    type_overrides: &TypeOverrideMap,
    selected_component_types: &SelectedComponentTypes<'_>,
    sections: &mut ClassSections,
) -> InstantiateResult<()> {
    for equation in sections
        .equations
        .iter_mut()
        .chain(&mut sections.initial_equations)
    {
        equation.equation = resolve_dynamic_equation_targets(
            tree,
            type_overrides,
            selected_component_types,
            std::mem::take(&mut equation.equation),
        )?;
    }
    for statement in sections
        .algorithms
        .iter_mut()
        .chain(&mut sections.initial_algorithms)
        .flatten()
    {
        statement.statement = resolve_dynamic_statement_targets(
            tree,
            type_overrides,
            selected_component_types,
            std::mem::take(&mut statement.statement),
        )?;
    }
    Ok(())
}

struct InstanceDataBuild<'a> {
    instance_id: rumoca_core::InstanceId,
    owner_class_id: Option<rumoca_core::InstanceId>,
    qualified_name: ast::QualifiedName,
    dims: Vec<i64>,
    dims_expr: Vec<rumoca_ir_ast::Subscript>,
    type_name: String,
    type_def_id: Option<DefId>,
    type_reference_root_def_id: Option<DefId>,
    declaration_source_scope: Option<ast::QualifiedName>,
    class_overrides: ast::ClassOverrideMap,
    has_forwarding_class_redeclare: bool,
    effective_variability: rumoca_core::Variability,
    causality: rumoca_core::Causality,
    flow: bool,
    stream: bool,
    attrs: ExtractedAttributes,
    binding: Option<ast::Expression>,
    binding_source: Option<ast::Expression>,
    binding_source_scope: Option<ast::QualifiedName>,
    binding_from_modification: bool,
    type_id: TypeId,
    is_primitive: bool,
    is_discrete_type: bool,
    evaluate: EvaluateMark,
    is_final: bool,
    source_map: &'a rumoca_core::SourceMap,
    ctx: &'a InstantiateContext,
    comp: &'a ast::Component,
    class_def: Option<&'a ast::ClassDef>,
}

fn build_instance_data(
    args: InstanceDataBuild<'_>,
) -> InstantiateResult<(
    ast::InstanceData,
    Option<ast::Expression>,
    Option<ast::Expression>,
)> {
    let binding_for_record_expansion = args.binding.clone();
    let binding_source_for_record_expansion = args.binding_source.clone();
    let component_span = location_to_span(
        &args.comp.location,
        args.source_map,
        "instance component reference",
    )?;
    let component_ref = args
        .ctx
        .current_component_reference(require_component_ref_provenance(
            component_span,
            "instance component reference",
        )?)
        .map_err(|_| {
            Box::new(InstantiateError::missing_resolved_identity(
                args.qualified_name.to_flat_string(),
                component_span,
            ))
        })?;
    let (start_origin, binding_level) = written_levels(
        &args.qualified_name,
        WrittenValues::of(&args.attrs, args.binding.as_ref()),
    );
    let instance_data = ast::InstanceData {
        instance_id: args.instance_id,
        owner_class_id: args.owner_class_id,
        component_ref: Some(component_ref),
        qualified_name: args.qualified_name,
        source_location: args.comp.location.clone(),
        dims: args.dims,
        dims_expr: args.dims_expr,
        type_id: args.type_id,
        type_name: args.type_name,
        // Keep partial first-segment anchors (e.g. `Medium` in
        // `Medium.AbsolutePressure`) so instanced typecheck can resolve dotted
        // type names using lexical package anchors.
        type_def_id: args.type_def_id.or(args.comp.type_name.def_id),
        type_reference_root_def_id: args.type_reference_root_def_id,
        declaration_source_scope: args.declaration_source_scope,
        class_overrides: args.class_overrides,
        has_forwarding_class_redeclare: args.has_forwarding_class_redeclare,
        has_unapplied_redeclare: args.ctx.has_unapplied_redeclare
            || component_redeclarations::has_unapplied_redeclare(args.comp),
        // Type prefixes (MLS §4.4.2, SPEC_0022 §3.19-3.20)
        variability: args.effective_variability.clone(),
        causality: args.causality.clone(),
        flow: args.flow,
        stream: args.stream,
        // Attributes
        start_origin,
        start: args.attrs.start,
        fixed: args.attrs.fixed,
        min: args.attrs.min,
        max: args.attrs.max,
        nominal: args.attrs.nominal,
        quantity: args.attrs.quantity,
        unit: args.attrs.unit,
        display_unit: args.attrs.display_unit,
        description: description_tokens_to_string(&args.comp.description),
        state_select: args.attrs.state_select,
        binding_level,
        binding: args.binding,
        binding_source: args.binding_source,
        binding_source_scope: args.binding_source_scope,
        attribute_source_scopes: args.attrs.source_scopes,
        binding_from_modification: args.binding_from_modification,
        is_primitive: args.is_primitive,
        is_discrete_type: args.is_discrete_type,
        from_expandable_connector: args.ctx.is_in_expandable_connector(),
        evaluate: args.evaluate.evaluates(),
        evaluate_refused: args.evaluate.refused(),
        is_final: args.is_final,
        is_overconstrained: args.ctx.is_in_overconstrained(),
        is_protected: args.comp.is_protected || args.ctx.is_in_protected(),
        is_connector_type: args
            .class_def
            .map(|c| matches!(c.class_type, rumoca_core::ClassType::Connector))
            .unwrap_or(false),
        is_expandable_connector_type: args.class_def.is_some_and(|class| class.expandable),
        oc_record_path: if args.ctx.is_in_overconstrained() {
            args.ctx.overconstrained_record_path()
        } else {
            None
        },
        oc_eq_constraint_size: args.ctx.overconstrained_eq_size(),
    };

    Ok((
        instance_data,
        binding_for_record_expansion,
        binding_source_for_record_expansion,
    ))
}

fn require_component_ref_provenance(
    span: rumoca_core::Span,
    context: &'static str,
) -> InstantiateResult<rumoca_core::ProvenanceSpan> {
    span.require_provenance(context).map_err(|err| {
        Box::new(InstantiateError::missing_source_context(err.to_string())) as Box<InstantiateError>
    })
}

fn resolve_component_causality(
    comp: &ast::Component,
    class_def: Option<&ast::ClassDef>,
    inherited_causality: Option<&rumoca_core::Causality>,
) -> rumoca_core::Causality {
    // MLS §4.4.2.2: record fields inherit input/output from the enclosing component.
    // Connector aliases like `RealInput = input Real` also propagate causality.
    if !matches!(comp.causality, rumoca_core::Causality::Empty) {
        return comp.causality.clone();
    }

    inherited_causality.cloned().unwrap_or_else(|| {
        class_def
            .map(|c| c.causality.clone())
            .unwrap_or_else(|| comp.causality.clone())
    })
}

fn resolve_effective_variability(
    comp: &ast::Component,
    inherited_variability: Option<&rumoca_core::Variability>,
) -> rumoca_core::Variability {
    // MLS §4.4.2.1: fields of parameter/constant records inherit variability.
    if matches!(comp.variability, rumoca_core::Variability::Empty) {
        inherited_variability
            .cloned()
            .unwrap_or_else(|| comp.variability.clone())
    } else {
        comp.variability.clone()
    }
}

fn validate_partial_component_instantiation(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    class_def: Option<&ast::ClassDef>,
    qualified_name: &ast::QualifiedName,
    type_name: &str,
    allow_partial_instantiation: bool,
) -> InstantiateResult<()> {
    // MLS §5.4: an `outer` element may be of a partial class; it is not
    // instantiated (see `instantiate_nested_component_if_needed`), and an
    // inner synthesized for it is refused when its class is partial.
    if allow_partial_instantiation || comp.outer && !comp.inner {
        return Ok(());
    }

    let instantiates_partial = class_def.is_some_and(|class| {
        !matches!(
            class.class_type,
            rumoca_core::ClassType::Package | rumoca_core::ClassType::Function
        ) && class.partial
    });
    if !instantiates_partial {
        return Ok(());
    }

    let span = location_to_span(&comp.location, &tree.source_map, "partial component")?;
    Err(Box::new(InstantiateError::partial_class_instantiation(
        qualified_name.to_flat_string(),
        type_name.to_string(),
        span,
    )))
}

#[derive(Clone, Copy)]
struct ComponentInstantiationScope<'a> {
    owner_class_id: Option<rumoca_core::InstanceId>,
    effective_components: &'a IndexMap<String, ast::Component>,
    type_overrides: &'a TypeOverrideMap,
    imports: ComponentImports<'a>,
}

// SPEC_0021: Exception - component instantiation is the phase entry point that
// coordinates the independently extracted type, binding, shape, and nesting helpers.
// SPEC_0021: Exception - cohesive exhaustive flow stays contiguous so ordering remains auditable.
#[allow(clippy::too_many_lines)]
fn instantiate_component(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    scope: ComponentInstantiationScope<'_>,
) -> InstantiateResult<()> {
    let type_name = comp.type_name.to_string();
    let component_span = location_to_span(
        &comp.location,
        &tree.source_map,
        "resolved component identity",
    )?;
    let component_def_id = comp.def_id.ok_or_else(|| {
        Box::new(InstantiateError::missing_resolved_identity(
            comp.name.as_str(),
            component_span,
        ))
    })?;
    ctx.prove_current_path_identity(component_def_id);
    let instance_id = overlay.alloc_id();
    let qualified_name = ctx.current_path();
    handle_inner_outer(tree, comp, ctx, overlay, &qualified_name, &type_name)?;
    let type_info = validated_component_type_info(tree, comp, ctx, &qualified_name, &type_name)?;
    validate_final_type_attribute_overrides(tree, type_info.class_def, comp, ctx.mod_env())?;
    let ComponentBindingInfo {
        mut attrs,
        type_attribute_shapes,
        binding,
        binding_source,
        binding_source_scope,
        binding_from_modification,
        binding_is_each,
    } = prepare_component_binding_info(
        tree,
        comp,
        ctx,
        scope.effective_components,
        scope.type_overrides,
        &type_info,
        scope.imports.attributes,
    )?;
    let TypeInfo {
        class_def,
        is_primitive,
        is_discrete: is_discrete_type,
    } = type_info;
    let (flow, stream) = component_flow_stream(comp, ctx);
    let (dims, dims_expr) = resolve_component_shape(tree, comp, ctx, overlay, class_def, &scope)?;
    broadcast_type_attribute_values(&type_attribute_shapes, &dims, &mut attrs);
    let type_id = component_type_id(tree, &type_name, class_def, is_primitive);
    let declaration_source_scope = component_declaration_source_scope(ctx, comp);
    let binding_scope_for_record_expansion = binding_scope_for_record_expansion(
        &qualified_name,
        binding_from_modification,
        binding_source_scope.as_ref(),
    );
    let causality = resolve_component_causality(comp, class_def, ctx.inherited_causality());
    let is_final = comp.is_final
        || ctx.inherited_final()
        || ctx.has_final_modifier(&comp.name)
        || ctx
            .mod_env()
            .get(&ast::QualifiedName::from_ident(&comp.name))
            .is_some_and(|modifier| modifier.final_);
    let evaluate = EvaluateMark::resolve(
        evaluate_annotation(comp),
        is_final,
        ctx.inherited_evaluate(),
    );
    let effective_variability = resolve_effective_variability(comp, ctx.inherited_variability());
    let (class_overrides, has_forwarding_class_redeclare, nested_type_overrides) =
        resolve_component_nested_type_overrides(
            tree,
            comp,
            class_def,
            ctx.mod_env(),
            scope.type_overrides,
        )?;

    let (instance_data, binding_for_record_expansion, binding_source_for_record_expansion) =
        build_instance_data(InstanceDataBuild {
            instance_id,
            owner_class_id: scope.owner_class_id,
            qualified_name,
            dims,
            dims_expr,
            type_name: type_name.clone(),
            type_def_id: comp.type_def_id,
            type_reference_root_def_id: (comp.type_name.name.len() > 1)
                .then_some(comp.type_name.def_id)
                .flatten()
                .filter(|root_def_id| Some(*root_def_id) != comp.type_def_id),
            declaration_source_scope: declaration_source_scope.clone(),
            class_overrides: class_overrides.clone(),
            has_forwarding_class_redeclare,
            effective_variability: effective_variability.clone(),
            causality: causality.clone(),
            flow,
            stream,
            attrs,
            binding,
            binding_source,
            binding_source_scope: binding_source_scope.clone(),
            binding_from_modification,
            type_id,
            is_primitive,
            is_discrete_type,
            evaluate,
            is_final,
            source_map: &tree.source_map,
            ctx,
            comp,
            class_def,
        })?;
    let binding_level_for_record_expansion = instance_data.binding_level;

    if binding_is_each {
        overlay
            .each_modifier_bindings
            .insert(instance_data.qualified_name.to_component_path());
    }
    ctx.register_known_integer_instance(&instance_data);
    let empty_array = instance_data.dims.contains(&0);
    overlay.add_component(instance_data);

    // MLS §10.7 / SPEC_0032 §1: retain the declaration of an empty array,
    // but never instantiate a scalar body or fields for its absent elements.
    if empty_array {
        return Ok(());
    }

    // The occurrence uses the selection from its enclosing class. The
    // nested override map can add lexical package exposures for its members.
    let selected_class_modifiers = scope
        .effective_components
        .get(&comp.name)
        .filter(|declaration| declaration.def_id == Some(component_def_id))
        .and_then(|declaration| declaration.type_def_id)
        .filter(|alias| scope.type_overrides.target_for_alias_def_id(*alias) == comp.type_def_id)
        .and_then(|alias| scope.type_overrides.class_modifier_values(alias));
    instantiate_nested_component_if_needed(
        tree,
        ctx,
        overlay,
        NestedComponentRequest {
            instance_id,
            comp,
            class_def,
            is_primitive,
            is_final,
            evaluate,
            effective_variability: &effective_variability,
            causality: &causality,
            flow,
            stream,
            binding_for_record_expansion: binding_for_record_expansion.as_ref(),
            binding_source_for_record_expansion: binding_source_for_record_expansion.as_ref(),
            binding_scope_for_record_expansion: binding_scope_for_record_expansion.as_ref(),
            binding_level_for_record_expansion,
            binding_is_each,
            binding_from_modification,
            effective_components: scope.effective_components,
            nested_types: NestedClassTypeSelection {
                overrides: &nested_type_overrides,
                redeclarations: &class_overrides,
                selected_class_modifiers,
            },
            modifier_imports: scope.imports.attributes,
        },
    )?;

    Ok(())
}

fn validated_component_type_info<'a>(
    tree: &'a ast::ClassTree,
    comp: &ast::Component,
    ctx: &InstantiateContext,
    qualified_name: &ast::QualifiedName,
    type_name: &str,
) -> InstantiateResult<TypeInfo<'a>> {
    let type_info = lookup_type_info(tree, comp, type_name)?;
    validate_partial_component_instantiation(
        tree,
        comp,
        type_info.class_def,
        qualified_name,
        type_name,
        ctx.allow_partial_instantiation,
    )?;
    Ok(type_info)
}

fn resolve_component_shape(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    ctx: &InstantiateContext,
    overlay: &ast::InstanceOverlay,
    class_def: Option<&ast::ClassDef>,
    scope: &ComponentInstantiationScope<'_>,
) -> InstantiateResult<(Vec<i64>, Vec<ast::Subscript>)> {
    let type_dims =
        resolve_type_alias_dimensions(tree, class_def, ctx.mod_env(), scope.effective_components)?;
    let (mut dims, mut dims_expr) = resolve_component_dimensions(
        comp,
        &type_dims,
        ctx.mod_env(),
        scope.effective_components,
        tree,
        scope.imports.qualification,
    );
    // Like the declaration-side bindings and attributes: a member of a
    // replaceable class is only proved once its selection is known.
    let selected_component_types = SelectedComponentTypes::default();
    let mut batch =
        DynamicExpressionTargetBatch::new(tree, scope.type_overrides, &selected_component_types);
    batch.transform_subscripts(&mut dims_expr);
    let dims_expr = batch.finish(dims_expr)?;
    // MLS §10.7: the component loop already established this empty domain.
    // Preserve it even when symbolic extents are deferred for typecheck, and
    // retain dims_expr so that typecheck still verifies the final modifiers.
    if let Some(empty_dims) = overlay
        .array_parent_dims
        .get(&ctx.current_path().to_component_path())
        .filter(|dims| dims.contains(&0))
    {
        dims = empty_dims.clone();
        dims.extend_from_slice(&type_dims);
    }
    Ok((dims, dims_expr))
}

struct ComponentBindingInfo {
    attrs: ExtractedAttributes,
    type_attribute_shapes: TypeAttributeShapes,
    binding: Option<ast::Expression>,
    binding_source: Option<ast::Expression>,
    binding_source_scope: Option<ast::QualifiedName>,
    binding_from_modification: bool,
    binding_is_each: bool,
}

fn prepare_component_binding_info(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    ctx: &mut InstantiateContext,
    effective_components: &IndexMap<String, ast::Component>,
    type_overrides: &TypeOverrideMap,
    type_info: &TypeInfo<'_>,
    imports: &[(String, String)],
) -> InstantiateResult<ComponentBindingInfo> {
    let is_discrete_type = type_info.is_discrete;
    let eval_ctx = InstantiateEvalCtx {
        tree,
        mod_env: ctx.mod_env(),
        effective_components,
        resolve_class_components: resolve_effective_components_for_eval,
    };
    let ComponentAttrsAndBinding {
        mut attrs,
        mut binding,
        mut binding_source,
        binding_source_scope,
        binding_from_modification,
        binding_is_each,
    } = extract_component_attrs_and_binding(comp, ctx.mod_env(), &eval_ctx, imports)?;
    let type_attribute_shapes = if type_info.is_primitive {
        let merge = TypeAttributeMerge {
            ctx,
            comp,
            class_def: type_info.class_def,
            eval_ctx: &eval_ctx,
        };
        merge_type_hierarchy_attributes(&merge, &mut attrs)?
    } else {
        TypeAttributeShapes::default()
    };
    // Sibling component occurrences of this class are still being materialized,
    // so only class-alias selections can be proved for declaration-side
    // expressions here. A member that stays unproven keeps its absent identity
    // and is reported at the Flat boundary rather than guessed.
    let selected_component_types = SelectedComponentTypes::default();
    for expression in [
        &mut binding,
        &mut binding_source,
        &mut attrs.start,
        &mut attrs.min,
        &mut attrs.max,
        &mut attrs.nominal,
    ] {
        if let Some(value) = expression.take() {
            *expression = Some(resolve_dynamic_expression_targets(
                tree,
                type_overrides,
                &selected_component_types,
                value,
            )?);
        }
    }
    infer_local_attribute_source_scopes(ctx, comp, &mut attrs);
    let start_from_declaration_binding =
        !binding_from_modification && binding.is_some() && attrs.start == binding;
    if !binding_from_modification
        && declaration_binding_allows_structural_resolution(comp, is_discrete_type)
        && let Some(declaration_binding) = binding.as_ref()
    {
        let resolved_binding = mod_env::resolve_declaration_binding_expr(
            declaration_binding,
            ctx.mod_env(),
            effective_components,
            tree,
        )?;
        if resolved_binding != *declaration_binding {
            binding_source.get_or_insert_with(|| declaration_binding.clone());
        }
        if start_from_declaration_binding {
            attrs.start = Some(resolved_binding.clone());
        }
        binding = Some(resolved_binding);
    }
    Ok(ComponentBindingInfo {
        attrs,
        type_attribute_shapes,
        binding,
        binding_source,
        binding_source_scope,
        binding_from_modification,
        binding_is_each,
    })
}

fn declaration_binding_allows_structural_resolution(
    comp: &ast::Component,
    is_discrete_type: bool,
) -> bool {
    matches!(
        comp.variability,
        rumoca_core::Variability::Parameter(_) | rumoca_core::Variability::Constant(_)
    ) || comp.is_structural
        || is_discrete_type
}

struct NestedComponentRequest<'a> {
    instance_id: rumoca_core::InstanceId,
    comp: &'a ast::Component,
    class_def: Option<&'a ast::ClassDef>,
    is_primitive: bool,
    is_final: bool,
    evaluate: EvaluateMark,
    effective_variability: &'a rumoca_core::Variability,
    causality: &'a rumoca_core::Causality,
    flow: bool,
    stream: bool,
    binding_for_record_expansion: Option<&'a ast::Expression>,
    binding_source_for_record_expansion: Option<&'a ast::Expression>,
    binding_scope_for_record_expansion: Option<&'a ast::QualifiedName>,
    binding_level_for_record_expansion: Option<u32>,
    binding_is_each: bool,
    /// The binding is an enclosing modifier, not the declaration's own.
    binding_from_modification: bool,
    effective_components: &'a IndexMap<String, ast::Component>,
    nested_types: NestedClassTypeSelection<'a>,
    /// Import aliases of the class that wrote these modifications (MLS §13.2),
    /// used to qualify unqualified names in modifier expressions.
    modifier_imports: &'a [(String, String)],
}

fn instantiate_nested_component_if_needed(
    tree: &ast::ClassTree,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    request: NestedComponentRequest<'_>,
) -> InstantiateResult<()> {
    if request.is_primitive || request.comp.outer && !request.comp.inner {
        return Ok(());
    }
    let Some(nested_class) = request.class_def else {
        return Ok(());
    };
    instantiate_nested_class(
        tree,
        ctx,
        overlay,
        NestedInstantiationInput {
            instance_id: request.instance_id,
            nested_class,
            comp: request.comp,
            is_final: request.is_final,
            evaluate: request.evaluate,
            effective_variability: request.effective_variability,
            causality: request.causality,
            flow: request.flow,
            stream: request.stream,
            // A record binding and the level it was set on come as one pair:
            // an instance has a binding level exactly when it has a binding.
            record_binding: request
                .binding_for_record_expansion
                .zip(request.binding_level_for_record_expansion)
                .map(|(value, level)| RecordBindingProjection {
                    value,
                    source: request.binding_source_for_record_expansion,
                    source_scope: request.binding_scope_for_record_expansion.cloned(),
                    level,
                    each: request.binding_is_each,
                }),
            record_binding_from_modification: request.binding_from_modification,
            effective_components: request.effective_components,
            nested_types: request.nested_types,
            modifier_imports: request.modifier_imports,
        },
    )
}

fn binding_scope_for_record_expansion(
    qualified_name: &ast::QualifiedName,
    binding_from_modification: bool,
    binding_source_scope: Option<&ast::QualifiedName>,
) -> Option<ast::QualifiedName> {
    if binding_from_modification {
        return binding_source_scope.cloned();
    }

    Some(parent_instance_scope(qualified_name))
}

fn parent_instance_scope(qualified_name: &ast::QualifiedName) -> ast::QualifiedName {
    if qualified_name.parts.len() <= 1 {
        ast::QualifiedName::new()
    } else {
        ast::QualifiedName {
            parts: qualified_name.parts[..qualified_name.parts.len() - 1].to_vec(),
        }
    }
}

/// Handle nested class instantiation: set up modification environment,
/// push inheritance flags, instantiate the class, and clean up.
struct NestedInstantiationInput<'a> {
    instance_id: rumoca_core::InstanceId,
    nested_class: &'a ast::ClassDef,
    comp: &'a ast::Component,
    is_final: bool,
    evaluate: EvaluateMark,
    effective_variability: &'a rumoca_core::Variability,
    causality: &'a rumoca_core::Causality,
    flow: bool,
    stream: bool,
    record_binding: Option<RecordBindingProjection<'a>>,
    /// The record binding is an enclosing modifier, not the declaration's own.
    record_binding_from_modification: bool,
    effective_components: &'a IndexMap<String, ast::Component>,
    nested_types: NestedClassTypeSelection<'a>,
    /// Import aliases of the class that wrote these modifications (MLS §13.2).
    modifier_imports: &'a [(String, String)],
}

fn instantiate_nested_class(
    tree: &ast::ClassTree,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    input: NestedInstantiationInput<'_>,
) -> InstantiateResult<()> {
    let NestedInstantiationInput {
        instance_id,
        nested_class,
        comp,
        is_final,
        evaluate,
        effective_variability,
        causality,
        flow,
        stream,
        record_binding,
        record_binding_from_modification,
        effective_components,
        nested_types,
        modifier_imports,
    } = input;

    // Snapshot mod_env before modifications so we can restore it after.
    // MLS §7.2: Modifications added for this nested component (via shift_modifications_down,
    // populate_modification_environment, and propagate_record_binding_to_fields) are scoped
    // to this component's instantiation. Parent-scope entries with names that coincidentally
    // match nested class component names must NOT leak through (e.g., parent has parameter `T`
    // and nested HeatPort connector also has field `T`).
    let component_redeclarations =
        component_redeclarations::ComponentRedeclarations::from_component(
            tree,
            comp,
            nested_class,
            effective_components,
            ctx,
            modifier_imports,
        )?;
    let mod_env_snapshot = ctx.mod_env().active.clone();
    let shifted_parent_keys = collect_shifted_parent_mod_keys(comp, &mod_env_snapshot);
    let targeted_keys =
        collect_targeted_mod_keys(comp, &mod_env_snapshot, nested_types.redeclarations);

    shift_modifications_down(ctx, &comp.name);

    let selected_class_modifiers = populate_modification_environment(
        ctx,
        tree,
        PopulateModEnvInput {
            comp,
            effective_components,
            target_class: Some(nested_class),
            class_overrides: nested_types.redeclarations,
            parent_snapshot: &mod_env_snapshot,
            shifted_parent_keys: &shifted_parent_keys,
            modifier_imports,
        },
    )?;

    let record_projected_keys = if let Some(binding) = record_binding {
        let retained = retained_field_modifiers(
            record_binding_from_modification,
            &shifted_parent_keys,
            &targeted_keys,
        );
        propagate_record_binding_to_fields(tree, ctx, binding, nested_class, retained)?
    } else {
        IndexMap::default()
    };

    let final_modifier_paths = nested_types.final_paths(ctx.final_modifier_paths(), &comp.name);
    let type_overrides = prepare_nested_class_modifiers(
        ctx,
        comp,
        nested_types,
        &mod_env_snapshot,
        &targeted_keys,
        &record_projected_keys,
        (tree, nested_class, selected_class_modifiers),
    )?;

    let eq_size = inheritance::equality_constraint_output_size(nested_class);

    ctx.push_scope_frame(ScopeFrameInput {
        variability: effective_variability,
        evaluate,
        is_final,
        final_modifier_paths,
        causality,
        flow,
        stream,
        expandable: nested_class.expandable,
        overconstrained_eq_size: eq_size,
        protected: comp.is_protected,
    });

    let active_package_alias = active_package_constant_alias(comp, &type_overrides);
    if let Some(alias) = active_package_alias.as_ref() {
        ctx.active_package_constant_aliases.push(alias.clone());
    }
    ctx.active_type_overrides.push(type_overrides);
    let parent_redeclarations =
        std::mem::replace(&mut ctx.component_redeclarations, component_redeclarations);
    let parent_unapplied = ctx.has_unapplied_redeclare;
    ctx.has_unapplied_redeclare |= component_redeclarations::has_unapplied_redeclare(comp);
    let result = instantiate_class(tree, nested_class, Some(instance_id), None, ctx, overlay);
    ctx.has_unapplied_redeclare = parent_unapplied;
    ctx.component_redeclarations = parent_redeclarations;
    ctx.active_type_overrides.pop();
    if active_package_alias.is_some() {
        ctx.active_package_constant_aliases.pop();
    }
    ctx.pop_scope_frame();

    // Restore mod_env to pre-modification state, preserving outer scope modifications
    ctx.mod_env_mut().active = mod_env_snapshot;
    result?;

    Ok(())
}

fn active_package_constant_alias(
    comp: &ast::Component,
    type_overrides: &TypeOverrideMap,
) -> Option<(String, DefId)> {
    let alias = comp.type_name.name.first()?.text.as_ref();
    let target_def_id = type_overrides.target_for_alias_name(alias)?;
    Some((alias.to_string(), target_def_id))
}

#[cfg(test)]
mod conditional_outer_tests;
#[cfg(test)]
mod conditional_scope_tests;
#[cfg(test)]
mod connection_index_tests;
#[cfg(test)]
mod tests;
