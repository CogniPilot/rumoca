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
mod component;
mod component_loop;
mod component_provenance;
mod component_redeclarations;
mod conditional_components;
#[cfg(test)]
mod conditional_outer_tests;
#[cfg(test)]
mod conditional_scope_tests;
#[cfg(test)]
mod connection_index_tests;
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
mod scope_paths;
mod source_scope;
mod templates;
#[cfg(test)]
mod tests;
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
    InstantiateEvalCtx, OuterValues, Resolvers, array_index_tuples, evaluate_array_dimensions,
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
#[cfg(test)]
use attributes::*;
#[cfg(test)]
use component::prepare_component_binding_info;
use component::{ComponentInstantiationScope, instantiate_component};
use component_loop::{ComponentImports, instantiate_effective_components};
use conditional_components::{ConditionScope, mark_disabled_component_if_needed};
use dims::qualify_shape_subscripts_imports;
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
use mod_env::class_type_overrides;
use package_constant_imports::{
    resolved_imports_with_active_package_constants,
    resolved_imports_with_enclosing_package_constants,
};
use scope_paths::binding_scope_for_record_expansion;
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
    resolve_dynamic_expression_targets, resolve_post_materialization_component_targets,
};

pub use component_provenance::{component_provenance, visit_component_classes};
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
    /// Rank before broadcasting over the component’s leading dimensions.
    pub ranks: IndexMap<String, usize>,
    pub source_scopes: IndexMap<String, ast::SourceScope>,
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
    /// Every class body allocated so far, by id, and the ones being built.
    bodies: scope_paths::BodyRegistry,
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
            bodies: scope_paths::BodyRegistry::default(),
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
            // An unknown scope is kept as a fault by the scope paths, and
            // the class is refused; nothing is registered from it.
            data.binding_scope()
                .and_then(|scope| ast::scope_path(&self.scope_paths(), scope).ok())
                .map(|path| path.to_flat_string())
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
    let scope_paths = ctx.scope_paths();
    let eval = InstantiateEvalCtx {
        tree,
        mod_env: ctx.mod_env(),
        effective_components,
        resolvers: Resolvers::new(resolve_effective_components_for_eval, &scope_paths),
    };
    let rank =
        |names: &[&str]| connections::declared_component_rank(tree, effective_components, names);
    let integer = |expression: &ast::Expression| {
        rumoca_eval_ast::eval_instantiate::try_eval_integer_expr(&eval, expression)
    };
    connections::extract_connections_with_evaluator(
        equations,
        prefix,
        params,
        &tree.source_map,
        &integer,
        &rank,
        &|names, axis| {
            connections::declared_component_extent(
                tree,
                effective_components,
                names,
                axis,
                &integer,
            )
        },
    )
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
    let result: InstantiateResult<()> = (|| {
        let instance_id = reserved_instance_id.unwrap_or_else(|| overlay.alloc_id());
        let qualified_name = ctx.current_path();
        ctx.open_body(ast::BodyId(instance_id), qualified_name.clone());
        // Instances share inherited declarations. Apply each instance's
        // redeclarations without changing the template seen by its siblings.
        let template = get_or_compute_template(tree, class, &mut ctx.template_cache)?;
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
        let class_overrides = type_overrides.class_overrides(tree, ast::BodyId(instance_id));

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
        let scope_paths = ctx.scope_paths();
        let eval_ctx = InstantiateEvalCtx {
            tree,
            mod_env: ctx.mod_env(),
            effective_components,
            resolvers: Resolvers::new(resolve_effective_components_for_eval, &scope_paths),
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
            &ctx.scope_paths(),
        )?;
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
        overlay.add_class_with_selections(class_data, sections.connection_selections);

        Ok(())
    })();

    ctx.finish_class_body(class, result)
}

/// Instance-tree sections converted from one class template.
struct ClassSections {
    connection_selections: Vec<ast::ComponentReference>,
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
    let scope_paths = ctx.scope_paths();
    let eval_ctx = InstantiateEvalCtx {
        tree,
        mod_env: ctx.mod_env(),
        effective_components: &template.effective_components,
        resolvers: Resolvers::new(resolve_effective_components_for_eval, &scope_paths),
    };
    // Convert regular equations in one pass without intermediate equation vectors.
    let mut connection_selections = Vec::new();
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
            &mut connection_selections,
        )?,
        connection_selections,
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
    let mut batch =
        DynamicExpressionTargetBatch::new(tree, type_overrides, selected_component_types);
    for equation in sections
        .equations
        .iter_mut()
        .chain(&mut sections.initial_equations)
    {
        equation.equation = batch.transform_equation(std::mem::take(&mut equation.equation));
    }
    for statement in sections
        .algorithms
        .iter_mut()
        .chain(&mut sections.initial_algorithms)
        .flatten()
    {
        statement.statement = batch.transform_statement(std::mem::take(&mut statement.statement));
    }
    batch.finish(())
}
