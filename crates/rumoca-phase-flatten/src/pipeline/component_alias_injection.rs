use super::class_modifiers::forwarded_modifiers;
use super::*;
use crate::path_utils::{root_split, segments as path_segments_of};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct ComponentStaticConstantKey {
    class_def_id: rumoca_core::DefId,
    /// The package the component's type is spelled through, which gives the
    /// class's package constants their values (see
    /// [`spelled_package_class_context`]).
    constant_package: Option<rumoca_core::DefId>,
}

enum ComponentStaticConstantCacheEntry {
    Cacheable(ScopedConstantDelta),
    Uncacheable,
}

#[derive(Default)]
struct ScopedKeySnapshot {
    parameter_values: rustc_hash::FxHashSet<String>,
    real_parameter_values: rustc_hash::FxHashSet<String>,
    boolean_parameter_values: rustc_hash::FxHashSet<String>,
    enum_parameter_values: rustc_hash::FxHashSet<String>,
    constant_values: rustc_hash::FxHashSet<String>,
    array_dimensions: rustc_hash::FxHashSet<String>,
    modified_constant_keys: rustc_hash::FxHashSet<String>,
}

impl ScopedKeySnapshot {
    fn capture(ctx: &Context, scope: &str) -> Self {
        Self {
            parameter_values: scoped_keys(ctx.values.integers(), scope),
            real_parameter_values: scoped_keys(ctx.values.reals(), scope),
            boolean_parameter_values: scoped_keys(ctx.values.booleans(), scope),
            enum_parameter_values: scoped_keys(ctx.values.enumerations(), scope),
            constant_values: scoped_keys(&ctx.constant_values, scope),
            array_dimensions: scoped_keys(ctx.values.dimensions(), scope),
            modified_constant_keys: ctx
                .modified_constant_keys
                .iter()
                .filter(|key| is_scoped_key(key, scope))
                .cloned()
                .collect(),
        }
    }
}

#[derive(Clone, Default)]
struct ScopedConstantDelta {
    parameter_values: Vec<(String, i64)>,
    real_parameter_values: Vec<(String, f64)>,
    boolean_parameter_values: Vec<(String, bool)>,
    enum_parameter_values: Vec<(String, String)>,
    constant_values: Vec<(String, rumoca_core::Expression)>,
    array_dimensions: Vec<(String, Vec<i64>)>,
    modified_constant_keys: Vec<String>,
}

impl ScopedConstantDelta {
    fn capture(ctx: &Context, scope: &str, before: &ScopedKeySnapshot) -> Option<Self> {
        let delta = Self {
            parameter_values: capture_map_delta(
                ctx.values.integers(),
                scope,
                &before.parameter_values,
            ),
            real_parameter_values: capture_map_delta(
                ctx.values.reals(),
                scope,
                &before.real_parameter_values,
            ),
            boolean_parameter_values: capture_map_delta(
                ctx.values.booleans(),
                scope,
                &before.boolean_parameter_values,
            ),
            enum_parameter_values: capture_string_map_delta(
                ctx.values.enumerations(),
                scope,
                &before.enum_parameter_values,
            ),
            constant_values: capture_expression_map_delta(
                &ctx.constant_values,
                scope,
                &before.constant_values,
            )?,
            array_dimensions: capture_map_delta(
                ctx.values.dimensions(),
                scope,
                &before.array_dimensions,
            ),
            modified_constant_keys: ctx
                .modified_constant_keys
                .iter()
                .filter(|key| {
                    is_scoped_key(key, scope) && !before.modified_constant_keys.contains(*key)
                })
                .map(|key| scoped_key_suffix(key, scope).to_string())
                .collect(),
        };
        Some(delta)
    }

    fn replay(&self, scope: &str, ctx: &mut Context) {
        replay_map_delta(
            &self.parameter_values,
            scope,
            &ctx.flat_parameter_constant_keys,
            ctx.values.integers_mut(),
        );
        replay_map_delta(
            &self.real_parameter_values,
            scope,
            &ctx.flat_parameter_constant_keys,
            ctx.values.reals_mut(),
        );
        replay_map_delta(
            &self.boolean_parameter_values,
            scope,
            &ctx.flat_parameter_constant_keys,
            ctx.values.booleans_mut(),
        );
        replay_map_delta(
            &self.enum_parameter_values,
            scope,
            &ctx.flat_parameter_constant_keys,
            ctx.values.enumerations_mut(),
        );
        replay_map_delta(
            &self.constant_values,
            scope,
            &ctx.flat_parameter_constant_keys,
            &mut ctx.constant_values,
        );
        replay_map_delta(
            &self.array_dimensions,
            scope,
            &ctx.flat_parameter_constant_keys,
            ctx.values.dimensions_mut(),
        );
        for suffix in &self.modified_constant_keys {
            ctx.modified_constant_keys
                .insert(rebase_scoped_key(scope, suffix));
        }
    }
}

fn scoped_keys<V>(
    map: &rustc_hash::FxHashMap<String, V>,
    scope: &str,
) -> rustc_hash::FxHashSet<String> {
    map.keys()
        .filter(|key| is_scoped_key(key, scope))
        .cloned()
        .collect()
}

fn is_scoped_key(key: &str, scope: &str) -> bool {
    key == scope
        || key
            .strip_prefix(scope)
            .is_some_and(|suffix| suffix.starts_with('.'))
}

fn scoped_key_suffix<'a>(key: &'a str, scope: &str) -> &'a str {
    key.strip_prefix(scope)
        .expect("scoped delta key must use the captured scope prefix")
}

fn rebase_scoped_key(scope: &str, suffix: &str) -> String {
    let mut key = String::with_capacity(scope.len() + suffix.len());
    key.push_str(scope);
    key.push_str(suffix);
    key
}

fn capture_map_delta<V: Clone>(
    map: &rustc_hash::FxHashMap<String, V>,
    scope: &str,
    before: &rustc_hash::FxHashSet<String>,
) -> Vec<(String, V)> {
    map.iter()
        .filter(|(key, _)| is_scoped_key(key, scope) && !before.contains(*key))
        .map(|(key, value)| (scoped_key_suffix(key, scope).to_string(), value.clone()))
        .collect()
}

fn capture_string_map_delta(
    map: &rustc_hash::FxHashMap<String, String>,
    scope: &str,
    before: &rustc_hash::FxHashSet<String>,
) -> Vec<(String, String)> {
    map.iter()
        .filter(|(key, value)| {
            is_scoped_key(key, scope)
                && !before.contains(*key)
                && !string_mentions_scope(value, scope)
        })
        .map(|(key, value)| (scoped_key_suffix(key, scope).to_string(), value.clone()))
        .collect()
}

fn capture_expression_map_delta(
    map: &rustc_hash::FxHashMap<String, rumoca_core::Expression>,
    scope: &str,
    before: &rustc_hash::FxHashSet<String>,
) -> Option<Vec<(String, rumoca_core::Expression)>> {
    let mut delta = Vec::new();
    for (key, value) in map {
        if !is_scoped_key(key, scope) || before.contains(key) {
            continue;
        }
        if expression_mentions_scope(value, scope) {
            return None;
        }
        delta.push((scoped_key_suffix(key, scope).to_string(), value.clone()));
    }
    Some(delta)
}

fn replay_map_delta<V: Clone>(
    delta: &[(String, V)],
    scope: &str,
    flat_parameter_constant_keys: &rustc_hash::FxHashSet<String>,
    map: &mut rustc_hash::FxHashMap<String, V>,
) {
    for (suffix, value) in delta {
        let key = rebase_scoped_key(scope, suffix);
        if flat_parameter_constant_keys.contains(&key) {
            continue;
        }
        map.entry(key).or_insert_with(|| value.clone());
    }
}

fn string_mentions_scope(value: &str, scope: &str) -> bool {
    is_scoped_key(value, scope)
}

fn expression_mentions_scope(expr: &rumoca_core::Expression, scope: &str) -> bool {
    struct PrefixChecker<'a> {
        scope: &'a str,
        found: bool,
    }

    impl rumoca_core::ExpressionVisitor for PrefixChecker<'_> {
        /// Context constant maps hold expressions lowered from declarations,
        /// never a model's shared call.
        fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}

        fn visit_var_ref(
            &mut self,
            name: &rumoca_core::Reference,
            subscripts: &[rumoca_core::Subscript],
        ) {
            if string_mentions_scope(name.as_str(), self.scope) {
                self.found = true;
                return;
            }
            self.walk_var_ref(name, subscripts);
        }

        fn visit_function_call(
            &mut self,
            name: &rumoca_core::Reference,
            args: &[rumoca_core::Expression],
            is_constructor: bool,
        ) {
            if string_mentions_scope(name.as_str(), self.scope) {
                self.found = true;
                return;
            }
            self.walk_function_call(name, args, is_constructor);
        }
    }

    let mut checker = PrefixChecker {
        scope,
        found: false,
    };
    rumoca_core::ExpressionVisitor::visit_expression(&mut checker, expr);
    checker.found
}

/// Inject nested package constants for every instantiated component scope.
///
/// Equations flattened under a component prefix (e.g., `tank`) can reference
/// nested package constants unqualified (`nX`) or qualified (`Medium.nX`).
/// This pass mirrors model-level nested constant extraction and emits scoped keys
/// like `tank.nX` and `tank.Medium.nX`.
pub(crate) fn inject_component_instance_nested_class_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    overlay: &InstanceOverlay,
    ctx: &mut Context,
) -> Result<(), FlattenError> {
    const MAX_PASSES: usize = 5;
    let component_scopes = component_scopes_from_overlay(overlay);
    refuse_unknown_declaration_classes(class_index, &component_scopes)?;
    let component_index = component_index_from_scopes(&component_scopes);
    let mut static_cache: rustc_hash::FxHashMap<
        ComponentStaticConstantKey,
        ComponentStaticConstantCacheEntry,
    > = rustc_hash::FxHashMap::default();
    for _ in 0..MAX_PASSES {
        let mut cache_rejected = 0usize;
        let mut uncached = 0usize;
        let mut specialized_delta = 0usize;
        let prev = component_constant_footprint(ctx);
        apply_inherited_package_modifiers(tree, class_index, overlay, ctx);

        for (comp_scope_path, comp_scope, comp) in &component_scopes {
            // Only a class instance introduces a scope. A primitive still
            // participates in resolving its parent's selected package below.
            if comp_scope.is_empty() || comp.is_primitive {
                continue;
            }
            let type_name = comp.type_name.to_string();

            let class_def = comp
                .type_def_id
                .and_then(|def_id| class_index.get(def_id))
                .or_else(|| resolve_class_in_scope_indexed(class_index, &type_name, comp_scope).0)
                .or_else(|| class_index.get_by_qualified_name(&type_name));
            let Some(class_def) = class_def else {
                continue;
            };

            // Resolve relative names using the component class context, not the
            // instance path (e.g. `sweptVolume`), which has no package nesting.
            let class_context = class_def
                .def_id
                .and_then(|id| tree.def_map.get(&id).cloned())
                .unwrap_or_else(|| type_name.clone());

            // Scan the full inheritance chain so package aliases/constants
            // declared in base classes are visible in component scope.
            // Process base->derived so derived declarations/redeclarations win.
            let mut classes_to_scan =
                collect_ancestor_classes_with_index(tree, class_index, &class_context);
            if classes_to_scan.is_empty() {
                classes_to_scan.push(class_def);
            }

            let static_result =
                inject_cached_component_static_constants(ComponentStaticInjectCtx {
                    tree,
                    class_index,
                    comp,
                    overlay,
                    class_def,
                    classes_to_scan: &classes_to_scan,
                    class_context: &class_context,
                    comp_scope,
                    static_cache: &mut static_cache,
                    ctx,
                });
            cache_rejected += static_result.cache_rejected;
            let static_injected = static_result.injected;
            if !static_injected {
                uncached += 1;
                inject_component_static_constants(
                    tree,
                    class_index,
                    (overlay, comp),
                    &classes_to_scan,
                    &class_context,
                    comp_scope,
                    ctx,
                );
            }

            for scan_class in classes_to_scan.into_iter().rev() {
                let scan_context = scan_class
                    .def_id
                    .and_then(|id| tree.def_map.get(&id).cloned())
                    .unwrap_or_else(|| class_context.clone());
                let before_specialized = component_constant_footprint(ctx);
                inject_alias_constants_from_specialized_child_components(
                    SpecializedChildAliasCtx {
                        tree,
                        class_index,
                        component_index: &component_index,
                        comp_scope_path,
                        comp_scope,
                        scan_class,
                        scan_context: &scan_context,
                        ctx,
                    },
                );
                specialized_delta +=
                    component_constant_footprint(ctx).saturating_sub(before_specialized);
            }
        }

        let new = component_constant_footprint(ctx);
        if new == prev {
            break;
        }
        if cache_rejected == 0 && uncached == 0 && specialized_delta == 0 {
            break;
        }
    }
    Ok(())
}

/// A component declared in a class the class tree does not hold is a fault in
/// Instantiate. It is refused here, by name, before any constant is injected,
/// so below this point a declaration scope without a name means only that the
/// declaration recorded none.
fn refuse_unknown_declaration_classes(
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    component_scopes: &[ComponentScopeEntry<'_>],
) -> Result<(), FlattenError> {
    for (_, comp_scope, comp) in component_scopes {
        if let Some(class) = comp.declaration_scope()
            && class_index.qualified_name(class).is_none()
        {
            return Err(FlattenError::missing_source_context(format!(
                "component `{comp_scope}` is declared in {}, a class the class tree does not hold",
                rumoca_ir_ast::UnknownScope(rumoca_ir_ast::SourceScope::Lexical(class))
            )));
        }
    }
    Ok(())
}

type ComponentScopeEntry<'a> = (
    rumoca_core::ComponentPath,
    String,
    &'a rumoca_ir_ast::InstanceData,
);

/// Every component scope that holds values of its own. An `outer` element is
/// its `inner` element (MLS §5.4): its declaring class's defaults are not its
/// values, so nothing is injected under its path.
fn component_scopes_from_overlay(overlay: &InstanceOverlay) -> Vec<ComponentScopeEntry<'_>> {
    overlay
        .components
        .values()
        .filter_map(|comp| {
            let scope_path = comp.qualified_name.to_component_path();
            let is_outer = overlay
                .outer_prefix_to_inner
                .keys()
                .any(|outer| scope_path.strip_prefix(outer).is_some());
            if is_outer {
                return None;
            }
            let scope = scope_path.to_flat_string();
            Some((scope_path, scope, comp))
        })
        .collect()
}

fn component_index_from_scopes<'a>(
    component_scopes: &'a [ComponentScopeEntry<'a>],
) -> rustc_hash::FxHashMap<rumoca_core::ComponentPath, &'a rumoca_ir_ast::InstanceData> {
    component_scopes
        .iter()
        .map(|(scope_path, _, comp)| (scope_path.clone(), *comp))
        .collect()
}

struct ComponentStaticInjectCtx<'a, 'tree> {
    overlay: &'a InstanceOverlay,
    tree: &'a ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'tree>,
    comp: &'a rumoca_ir_ast::InstanceData,
    class_def: &'a ClassDef,
    classes_to_scan: &'a [&'a ClassDef],
    class_context: &'a str,
    comp_scope: &'a str,
    static_cache: &'a mut rustc_hash::FxHashMap<
        ComponentStaticConstantKey,
        ComponentStaticConstantCacheEntry,
    >,
    ctx: &'a mut Context,
}

struct StaticInjectResult {
    injected: bool,
    cache_rejected: usize,
}

fn inject_cached_component_static_constants(
    mut request: ComponentStaticInjectCtx<'_, '_>,
) -> StaticInjectResult {
    let constant_package = request
        .ctx
        .component_constant_package(request.comp.instance_id);
    let Some(cache_key) =
        component_static_cache_key(request.comp, request.class_def, constant_package)
    else {
        return StaticInjectResult {
            injected: false,
            cache_rejected: 0,
        };
    };
    if let Some(result) = replay_component_static_cache(&mut request, cache_key) {
        return result;
    }
    let before = ScopedKeySnapshot::capture(request.ctx, request.comp_scope);
    inject_component_static_constants(
        request.tree,
        request.class_index,
        (request.overlay, request.comp),
        request.classes_to_scan,
        request.class_context,
        request.comp_scope,
        request.ctx,
    );
    cache_component_static_delta(request, cache_key, &before)
}

fn component_static_cache_key(
    comp: &rumoca_ir_ast::InstanceData,
    class_def: &ClassDef,
    constant_package: Option<rumoca_core::DefId>,
) -> Option<ComponentStaticConstantKey> {
    if comp.class_overrides.is_empty() && !component_scope_has_array_index(comp) {
        class_def
            .def_id
            .map(|class_def_id| ComponentStaticConstantKey {
                class_def_id,
                constant_package,
            })
    } else {
        None
    }
}

fn component_scope_has_array_index(comp: &rumoca_ir_ast::InstanceData) -> bool {
    comp.qualified_name.parts.iter().any(|(name, subs)| {
        !subs.is_empty() || rumoca_core::split_trailing_subscript_suffix(name).is_some()
    })
}

fn replay_component_static_cache(
    request: &mut ComponentStaticInjectCtx<'_, '_>,
    cache_key: ComponentStaticConstantKey,
) -> Option<StaticInjectResult> {
    match request.static_cache.get(&cache_key)? {
        ComponentStaticConstantCacheEntry::Cacheable(delta) => {
            delta.replay(request.comp_scope, &mut *request.ctx);
            Some(StaticInjectResult {
                injected: true,
                cache_rejected: 0,
            })
        }
        ComponentStaticConstantCacheEntry::Uncacheable => Some(StaticInjectResult {
            injected: false,
            cache_rejected: 1,
        }),
    }
}

fn cache_component_static_delta(
    request: ComponentStaticInjectCtx<'_, '_>,
    cache_key: ComponentStaticConstantKey,
    before: &ScopedKeySnapshot,
) -> StaticInjectResult {
    if let Some(delta) = ScopedConstantDelta::capture(request.ctx, request.comp_scope, before) {
        request.static_cache.insert(
            cache_key,
            ComponentStaticConstantCacheEntry::Cacheable(delta),
        );
        StaticInjectResult {
            injected: true,
            cache_rejected: 0,
        }
    } else {
        request
            .static_cache
            .insert(cache_key, ComponentStaticConstantCacheEntry::Uncacheable);
        StaticInjectResult {
            injected: true,
            cache_rejected: 1,
        }
    }
}

fn component_constant_footprint(ctx: &Context) -> usize {
    ctx.values.integers().len()
        + ctx.values.dimensions().len()
        + ctx.values.booleans().len()
        + ctx.values.reals().len()
        + ctx.values.enumerations().len()
        + ctx.constant_values.len()
}

fn inject_component_static_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    (overlay, comp): (&InstanceOverlay, &rumoca_ir_ast::InstanceData),
    classes_to_scan: &[&ClassDef],
    class_context: &str,
    comp_scope: &str,
    ctx: &mut Context,
) {
    inject_component_declared_class_overrides(
        tree,
        class_index,
        overlay,
        comp_scope,
        comp,
        class_context,
        ctx,
    );
    let enclosing_context = spelled_package_class_context(comp, class_context, ctx);
    inject_component_enclosing_class_constants(
        tree,
        class_index,
        comp_scope,
        enclosing_context.as_deref().unwrap_or(class_context),
        ctx,
    );

    // MLS 3.7 §7.3: a redeclared element replaces its declaration in this
    // instance, so the declaration's default package never holds values here.
    let redeclared: Vec<&str> = comp
        .class_overrides
        .values()
        .map(|class_override| class_override.alias.as_str())
        .collect();
    for scan_class in classes_to_scan.iter().rev().copied() {
        let scan_context = scan_class
            .def_id
            .and_then(|id| tree.def_map.get(&id).cloned())
            .unwrap_or_else(|| class_context.to_string());
        inject_scan_class_static_constants(
            tree,
            class_index,
            (comp_scope, &redeclared),
            scan_class,
            &scan_context,
            ctx,
        );
    }
    // The selected replacement is the outer declaration for this component
    // instance. Re-apply its complete inherited environment after the
    // component class's defaults so the replacement wins with normal MLS
    // outer-over-inner precedence.
    inject_component_declared_class_overrides(
        tree,
        class_index,
        overlay,
        comp_scope,
        comp,
        class_context,
        ctx,
    );
}

/// The class context whose enclosing package gives a component's class its
/// package constants, when the component's type is spelled through a package
/// that inherits the class rather than the one declaring it
/// (`PureMedium.BaseProperties` with `package PureMedium extends
/// PartialMedium(nS = 1)`): that package's extends modifiers apply (MLS 3.7
/// sections 7.1, 7.3).
fn spelled_package_class_context(
    comp: &rumoca_ir_ast::InstanceData,
    class_context: &str,
    ctx: &Context,
) -> Option<String> {
    let package = ctx.component_constant_package(comp.instance_id)?;
    let package_name = ctx.target_def_names.get(&package)?;
    let declaring_package = crate::path_utils::enclosing_scope(class_context)?;
    (package_name != declaring_package).then(|| {
        format!(
            "{package_name}.{}",
            crate::path_utils::leaf_segment(class_context)
        )
    })
}

/// The constants a component's class (`scan_class`, one of its ancestors)
/// declares, in the component's scope. Its nested classes the component
/// `redeclared` are skipped: their declared defaults would overwrite the
/// replacement's constants, which the class overrides inject.
fn inject_scan_class_static_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    (comp_scope, redeclared): (&str, &[&str]),
    scan_class: &ClassDef,
    scan_context: &str,
    ctx: &mut Context,
) {
    inject_class_extends_constants(tree, class_index, comp_scope, scan_class, scan_context, ctx);

    for (nested_name, nested_class) in &scan_class.classes {
        if redeclared.contains(&nested_name.as_str()) {
            continue;
        }
        let nested_scope = format!("{comp_scope}.{nested_name}");
        inject_nested_class_constants(
            tree,
            class_index,
            &nested_scope,
            nested_class,
            scan_context,
            ctx,
        );
    }

    for (alias_name, alias_comp) in &scan_class.components {
        inject_alias_component_package_constants(
            tree,
            class_index,
            comp_scope,
            alias_name,
            alias_comp,
            scan_context,
            ctx,
        );
    }
}

fn inject_component_declared_class_overrides(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    overlay: &InstanceOverlay,
    comp_scope: &str,
    comp: &rumoca_ir_ast::InstanceData,
    resolve_context: &str,
    ctx: &mut Context,
) {
    let active_alias = active_component_alias(&comp.type_name);
    // Unknown declaration classes were refused on entry; `None` here is a
    // declaration that recorded no scope.
    let modifier_context = comp
        .declaration_scope()
        .and_then(|class| class_index.qualified_name(class))
        .map(str::to_string)
        .unwrap_or_else(|| resolve_context.to_string());
    let written = comp
        .owner_class_id
        .and_then(|id| overlay.classes.get(&id))
        .map(|body| body.qualified_name.to_flat_string())
        .unwrap_or_default();
    let request = ComponentClassOverrideInject {
        tree,
        class_index,
        comp_scope,
        component_instance_id: comp.instance_id,
        overlay,
        owner_class: comp.owner_class_id,
        written: &written,
        active_alias,
        modifier_context: &modifier_context,
    };

    for class_override in comp.class_overrides.values() {
        inject_component_declared_class_override(&request, class_override, ctx);
    }
}

struct ComponentClassOverrideInject<'a, 'tree> {
    tree: &'a ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'tree>,
    comp_scope: &'a str,
    component_instance_id: rumoca_core::InstanceId,
    overlay: &'a InstanceOverlay,
    owner_class: Option<rumoca_core::InstanceId>,
    written: &'a str,
    active_alias: Option<&'a str>,
    modifier_context: &'a str,
}

/// Applies the package selection layers of this component's override (its own
/// modifier and those it forwards) to the alias scope, under both spellings of
/// the alias. The nearest modification has precedence (MLS §7.2.3).
fn apply_package_selection_layers(
    request: &ComponentClassOverrideInject<'_, '_>,
    class_override: &rumoca_ir_ast::ClassOverride,
    alias_scope: &str,
    ctx: &mut Context,
) {
    let alias_name = &class_override.alias;
    let lowered_alias_name = lower_initial(alias_name);
    let layers = forwarded_modifiers(request.overlay, request.owner_class, class_override)
        .map(|layer| {
            let context = layer
                .declaration
                .and_then(|id| request.class_index.qualified_name(id))
                .unwrap_or(request.modifier_context);
            (
                layer.selection,
                context,
                layer.body.qualified_name.to_flat_string(),
            )
        })
        .collect::<Vec<_>>();
    for (layer, modifier_context, written) in layers.into_iter().rev().chain([(
        class_override,
        request.modifier_context,
        request.written.to_owned(),
    )]) {
        apply_class_override_constant_modifiers(
            request.tree,
            request.class_index,
            alias_scope,
            (
                request.component_instance_id,
                Some(class_override.alias_def_id),
            ),
            layer,
            (modifier_context, &written),
            ctx,
        );
        if lowered_alias_name != *alias_name {
            let lowered_alias_scope = format!("{}.{lowered_alias_name}", request.comp_scope);
            apply_class_override_constant_modifiers(
                request.tree,
                request.class_index,
                &lowered_alias_scope,
                (request.component_instance_id, None),
                layer,
                (modifier_context, &written),
                ctx,
            );
        }
    }
}

fn inject_component_declared_class_override(
    request: &ComponentClassOverrideInject<'_, '_>,
    class_override: &rumoca_ir_ast::ClassOverride,
    ctx: &mut Context,
) {
    let alias_name = &class_override.alias;
    let def_id = class_override.target_def_id;
    let Some(alias_class) = request.class_index.get(def_id) else {
        return;
    };
    if !matches!(alias_class.class_type, rumoca_core::ClassType::Package) {
        return;
    }

    let alias_resolve_context = request
        .tree
        .def_map
        .get(&def_id)
        .map(String::as_str)
        .unwrap_or("");
    let alias_scope = format!("{}.{alias_name}", request.comp_scope);
    extract_constants_from_class_with_prefix_and_imports(
        request.tree,
        request.class_index,
        &alias_scope,
        alias_class,
        alias_resolve_context,
        ctx,
    );
    let lowered_alias_name = lower_initial(alias_name);
    if lowered_alias_name != *alias_name {
        let lowered_alias_scope = format!("{}.{lowered_alias_name}", request.comp_scope);
        extract_constants_from_class_with_prefix_and_imports(
            request.tree,
            request.class_index,
            &lowered_alias_scope,
            alias_class,
            alias_resolve_context,
            ctx,
        );
        for ext in &alias_class.extends {
            apply_extends_constants_for_scope(
                request.tree,
                request.class_index,
                &lowered_alias_scope,
                (alias_class, ext),
                alias_resolve_context,
                ctx,
            );
        }
    }
    for ext in &alias_class.extends {
        apply_extends_constants_for_scope(
            request.tree,
            request.class_index,
            &alias_scope,
            (alias_class, ext),
            alias_resolve_context,
            ctx,
        );
    }
    extract_class_occurrence_modifiers(
        request.tree,
        request.class_index,
        request.comp_scope,
        alias_resolve_context,
        request.component_instance_id,
        ctx,
    );
    apply_package_selection_layers(request, class_override, &alias_scope, ctx);

    // Only expose unqualified component-scope constants (`comp_scope.nX`) for
    // the alias actually used by this component's declared type. This avoids
    // collisions from unrelated package aliases that happen to define the same
    // constant names (e.g., fixedX, nX) in different media packages.
    if request.active_alias != Some(alias_name.as_str()) {
        return;
    }

    inject_active_component_class_override(
        request,
        class_override,
        alias_class,
        alias_resolve_context,
        ctx,
    );
}

fn inject_active_component_class_override(
    request: &ComponentClassOverrideInject<'_, '_>,
    class_override: &rumoca_ir_ast::ClassOverride,
    alias_class: &ClassDef,
    alias_resolve_context: &str,
    ctx: &mut Context,
) {
    extract_constants_from_class_with_prefix_and_imports(
        request.tree,
        request.class_index,
        request.comp_scope,
        alias_class,
        alias_resolve_context,
        ctx,
    );
    for ext in &alias_class.extends {
        apply_extends_constants_for_scope(
            request.tree,
            request.class_index,
            request.comp_scope,
            (alias_class, ext),
            alias_resolve_context,
            ctx,
        );
    }
    apply_class_override_constant_modifiers(
        request.tree,
        request.class_index,
        request.comp_scope,
        (request.component_instance_id, None),
        class_override,
        (request.modifier_context, request.written),
        ctx,
    );
}

fn lower_initial(name: &str) -> String {
    let mut chars = name.chars();
    let Some(first) = chars.next() else {
        return String::new();
    };
    let mut lowered = first.to_lowercase().collect::<String>();
    lowered.push_str(chars.as_str());
    lowered
}

/// A package redeclared on an extends clause belongs to the inheriting
/// class occurrence. This includes the root model, which has no component.
fn apply_inherited_package_modifiers(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    overlay: &InstanceOverlay,
    ctx: &mut Context,
) {
    for body in overlay.classes.values() {
        let owner = body.owner_component_id.unwrap_or(body.instance_id);
        for selection in body.class_overrides.values() {
            if selection.modifier_args.is_empty()
                || !ctx.package_def_ids.contains(&selection.target_def_id)
            {
                continue;
            }
            let scope = body.qualified_name.child(&selection.alias).to_flat_string();
            let context = body
                .class_def_id
                .and_then(|id| class_index.qualified_name(id))
                .unwrap_or_default();
            apply_class_override_constant_modifiers(
                tree,
                class_index,
                &scope,
                (owner, Some(selection.alias_def_id)),
                selection,
                (context, &body.qualified_name.to_flat_string()),
                ctx,
            );
        }
    }
}

/// Apply the class modification following a component-local redeclare to the
/// constants already injected for that selected package.
///
/// MLS §7.2/§7.3 (INST-001/002) requires the modifier expression to be
/// interpreted where the component declaration occurs, while the resulting
/// value belongs only to this component instance. Reusing the scoped extends
/// modifier extractor gives the same outer-over-inner precedence without
/// changing the shared replacement `ClassDef`.
fn apply_class_override_constant_modifiers(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    scope: &str,
    (owner, slot): (rumoca_core::InstanceId, Option<rumoca_core::DefId>),
    class_override: &rumoca_ir_ast::ClassOverride,
    (modifier_context, written): (&str, &str),
    ctx: &mut Context,
) {
    for modifier in &class_override.modifier_args {
        if let Some((declaration, value)) = extract_extends_modification_expr(
            tree,
            class_index,
            (scope, None),
            modifier,
            modifier_context,
            written,
            ctx,
        ) {
            if let Some(slot) = slot {
                ctx.modified_package_scopes
                    .entry((owner, slot))
                    .or_insert_with(|| ModifiedPackage {
                        target: class_override.target_def_id,
                        scope: scope.to_owned(),
                        declarations: Default::default(),
                    })
                    .declarations
                    .insert(declaration);
                ctx.constant_values_by_scope
                    .insert((scope.to_owned(), declaration), value.clone());
            }
            ctx.constant_values_by_occurrence
                .insert(ConstantOccurrenceId::new(owner, declaration), value);
        }
    }
}

pub(crate) fn active_component_alias(type_name: &str) -> Option<&str> {
    crate::path_utils::first_path_segment_without_index(type_name).filter(|name| !name.is_empty())
}

fn class_override_by_alias<'a>(
    overrides: &'a rumoca_ir_ast::ClassOverrideMap,
    alias: &str,
) -> Option<&'a rumoca_ir_ast::ClassOverride> {
    overrides
        .values()
        .find(|class_override| class_override.alias == alias)
}

/// The context names in class `class_def` resolve in: its qualified name.
fn ancestor_resolve_context(tree: &ClassTree, class_def: &ClassDef, fallback: &str) -> String {
    class_def
        .def_id
        .and_then(|id| tree.def_map.get(&id).cloned())
        .unwrap_or_else(|| fallback.to_string())
}

pub(crate) fn inject_component_enclosing_class_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    comp_scope: &str,
    class_context: &str,
    ctx: &mut Context,
) {
    let Some(enclosing_name) = crate::path_utils::enclosing_scope(class_context) else {
        return;
    };
    let ancestors = collect_ancestor_classes_with_index(tree, class_index, enclosing_name);
    if ancestors.is_empty() {
        return;
    }

    const MAX_PASSES: usize = 5;
    for _pass in 0..MAX_PASSES {
        let prev = component_constant_footprint(ctx);

        // MLS 3.7 section 7.2.4: the outer modification wins. Only the
        // package's own extends clauses are outer; each one's chain walk gives
        // its bases' clauses only the constants no outer clause modified
        // (`final smoothModel = true` over a base's `smoothModel = false`, a
        // whole `data = Air` over a base's `data(MM = 3)`). A base clause
        // applied as an outer one would replace the package's own.
        let package = ancestors[0];
        let package_context = ancestor_resolve_context(tree, package, enclosing_name);
        for ext in &package.extends {
            apply_extends_constants_for_scope(
                tree,
                class_index,
                comp_scope,
                (package, ext),
                &package_context,
                ctx,
            );
        }
        // A declaration gives only a constant no modification gave a value,
        // so the order of the classes does not matter here.
        for ancestor in &ancestors {
            let resolve_context = ancestor_resolve_context(tree, ancestor, enclosing_name);
            extract_constants_from_class_with_prefix_and_imports(
                tree,
                class_index,
                comp_scope,
                ancestor,
                &resolve_context,
                ctx,
            );
        }

        if component_constant_footprint(ctx) == prev {
            break;
        }
    }
}

/// Inject alias package constants by matching declared child component types
/// against their instantiated specialized types in the overlay.
///
/// MLS §7.3: component-level redeclare package modifiers specialize nested
/// package aliases for that component instance. Flatten branch selection must
/// observe these effective alias constants (e.g., `Medium.ThermoStates`).
pub(crate) struct SpecializedChildAliasCtx<'a, 'tree> {
    tree: &'a ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'tree>,
    component_index:
        &'a rustc_hash::FxHashMap<rumoca_core::ComponentPath, &'a rumoca_ir_ast::InstanceData>,
    comp_scope_path: &'a rumoca_core::ComponentPath,
    comp_scope: &'a str,
    scan_class: &'a ClassDef,
    scan_context: &'a str,
    ctx: &'a mut Context,
}

pub(crate) fn inject_alias_constants_from_specialized_child_components(
    request: SpecializedChildAliasCtx<'_, '_>,
) {
    let parent_class_overrides = request
        .component_index
        .get(request.comp_scope_path)
        .map(|inst| &inst.class_overrides);

    let mut previous: Option<(String, rumoca_core::DefId)> = None;
    for (child_name, child_comp) in &request.scan_class.components {
        let declared_type = child_comp.type_name.to_string();
        let Some((alias, tail)) = split_alias_declared_type(&declared_type) else {
            continue;
        };
        let child_path = request
            .comp_scope_path
            .join_part_slice(std::slice::from_ref(child_name));
        let Some(&child) = request.component_index.get(&child_path) else {
            continue;
        };
        let selected = parent_class_overrides
            .and_then(|overrides| class_override_by_alias(overrides, alias))
            .map(|class_override| class_override.target_def_id);
        let Some((package, context)) = specialized_child_package(
            request.tree,
            request.class_index,
            request.scan_context,
            child,
            tail,
            selected,
        ) else {
            continue;
        };
        // The parent and its alias expose a single selected package across
        // consecutive siblings. A different selection must write both again.
        let shared = previous
            .as_ref()
            .is_some_and(|(name, id)| name == alias && Some(*id) == package.def_id);
        if !shared {
            previous = package.def_id.map(|id| (alias.to_owned(), id));
        }
        if shared && child.is_primitive {
            continue;
        }
        // An explicit selection already populated the alias, including its
        // outer modifiers. Replaying the package defaults here would undo
        // those modifiers when a child uses the alias (MLS §7.2–7.3).
        let populated = selected.is_some() && selected == package.def_id;
        let alias_scope =
            (!shared && !populated).then(|| format!("{}.{alias}", request.comp_scope));
        let child_scope = (!child.is_primitive).then(|| child_path.to_flat_string());
        let scopes = [
            alias_scope.as_deref(),
            (!shared).then_some(request.comp_scope),
            child_scope.as_deref(),
        ];
        inject_alias_package_constants(
            &mut *request.ctx,
            request.tree,
            request.class_index,
            scopes,
            package,
            &context,
        );
    }
}

/// MLS §7.3: the parent's explicit replacement selects the package even
/// when the child still names a member inherited from its base class.
fn specialized_child_package<'a>(
    tree: &ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
    scan_context: &str,
    child: &rumoca_ir_ast::InstanceData,
    tail: &str,
    selected: Option<rumoca_core::DefId>,
) -> Option<(&'a ClassDef, String)> {
    if let Some(package) = selected.and_then(|id| class_index.get(id))
        && package.class_type == rumoca_core::ClassType::Package
    {
        return Some((
            package,
            ancestor_resolve_context(tree, package, scan_context),
        ));
    }
    let actual = child
        .type_def_id
        .and_then(|id| tree.def_map.get(&id))
        .unwrap_or(&child.type_name);
    let name = strip_declared_suffix(actual, tail)?;
    let package = resolve_class_in_scope_indexed(class_index, &name, scan_context).0?;
    (package.class_type == rumoca_core::ClassType::Package)
        .then(|| (package, ancestor_resolve_context(tree, package, &name)))
}

fn inject_alias_package_constants(
    ctx: &mut Context,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    scopes: [Option<&str>; 3],
    package: &ClassDef,
    package_context: &str,
) {
    for scope in scopes.into_iter().flatten() {
        extract_constants_from_class_with_prefix_and_imports(
            tree,
            class_index,
            scope,
            package,
            package_context,
            ctx,
        );
    }
    for ext in &package.extends {
        for scope in scopes.into_iter().flatten() {
            apply_extends_constants_for_scope(
                tree,
                class_index,
                scope,
                (package, ext),
                package_context,
                ctx,
            );
        }
    }
}

pub(crate) fn split_alias_declared_type(type_name: &str) -> Option<(&str, &str)> {
    let (alias_name, declared_tail) = root_split(type_name)?;
    if alias_name.starts_with(char::is_uppercase) && !declared_tail.is_empty() {
        Some((alias_name, declared_tail))
    } else {
        None
    }
}

pub(crate) fn strip_declared_suffix(actual_type: &str, declared_tail: &str) -> Option<String> {
    let actual_parts = path_segments_of(actual_type);
    let declared_parts = path_segments_of(declared_tail);
    if declared_parts.is_empty()
        || actual_parts.len() <= declared_parts.len()
        || actual_parts[actual_parts.len() - declared_parts.len()..] != declared_parts[..]
    {
        return None;
    }

    let package_parts = &actual_parts[..actual_parts.len() - declared_parts.len()];
    if package_parts.is_empty() {
        None
    } else {
        Some(package_parts.join("."))
    }
}

#[cfg(test)]
mod active_component_alias_tests {
    use super::active_component_alias;

    #[test]
    fn resolves_first_segment_for_dotted_type_name() {
        assert_eq!(
            active_component_alias("Medium.BaseProperties"),
            Some("Medium")
        );
    }

    #[test]
    fn ignores_dot_inside_subscript_expression() {
        assert_eq!(
            active_component_alias("Medium[data.medium].BaseProperties"),
            Some("Medium")
        );
    }

    #[test]
    fn returns_none_for_empty_name() {
        assert_eq!(active_component_alias(""), None);
    }
}

#[cfg(test)]
mod strip_declared_suffix_tests {
    use super::strip_declared_suffix;

    #[test]
    fn returns_package_prefix_for_whole_segment_tail_match() {
        assert_eq!(
            strip_declared_suffix("Modelica.Media.Air.BaseProperties", "BaseProperties"),
            Some("Modelica.Media.Air".to_string())
        );
        assert_eq!(
            strip_declared_suffix("Modelica.Media.Air.BaseProperties", "Air.BaseProperties"),
            Some("Modelica.Media".to_string())
        );
    }

    #[test]
    fn rejects_byte_suffix_match_without_segment_boundary() {
        assert_eq!(
            strip_declared_suffix("Pkg.MediumBaseProperties", "BaseProperties"),
            None
        );
        assert_eq!(
            strip_declared_suffix("Pkg.BaseProperties", "Air.BaseProperties"),
            None
        );
    }

    #[test]
    fn preserves_dots_inside_subscript_segments() {
        assert_eq!(
            strip_declared_suffix("Pkg[data.medium].Air.BaseProperties", "Air.BaseProperties"),
            Some("Pkg[data.medium]".to_string())
        );
    }
}

#[cfg(test)]
mod component_redeclare_tests {
    use rumoca_core::{Expression, Literal, VarName};
    use rumoca_ir_ast as ast;
    use rumoca_ir_flat as flat;

    const SOURCE: &str = r"
package Constraint
  constant Real k = 10.0;
  type Value = Real;
  model Cell
    Real z = k;
  end Cell;
end Constraint;

package Good
  extends Constraint(k = 20.0);
end Good;

model Inner
  replaceable package Medium = Constraint
    constrainedby Constraint;
  Real y = Medium.k;
end Inner;

model ExtendsUse
  extends Inner(redeclare package Medium = Good);
end ExtendsUse;

model ComponentUse
  Inner i(redeclare package Medium = Good);
end ComponentUse;

model ComponentModifierUse
  Inner a(redeclare package Medium = Good(k = 25.0));
  Inner b(redeclare package Medium = Good(k = 30.0));
  Inner unmodified(redeclare package Medium = Good);
end ComponentModifierUse;

model Mixed
  replaceable package Medium = Constraint constrainedby Constraint;
  Medium.Value x = Medium.k;
  Medium.Value y = Medium.k;
  Medium.Cell child;
end Mixed;

model MixedUse
  Mixed a(redeclare package Medium = Good);
  Mixed b;
end MixedUse;
";

    fn flatten_source(model: &str) -> flat::Model {
        let instanced = instantiate_source(model);
        let ast::InstancedTree { tree, mut overlay } = instanced;
        rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, model)
            .expect("fixture should typecheck");
        crate::flatten_ref(&tree, &overlay, model).expect("fixture should flatten")
    }

    fn instantiate_source(model: &str) -> ast::InstancedTree {
        let file_name = "<component_redeclare_flatten_test>";
        let stored =
            rumoca_phase_parse::parse_to_ast(SOURCE, file_name).expect("fixture should parse");
        let mut tree = ast::ClassTree::from_parsed(stored);
        tree.source_map.add(file_name, SOURCE);
        let resolved = rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree))
            .expect("fixture should resolve");
        rumoca_phase_instantiate::instantiate(resolved, model).expect("fixture should instantiate")
    }

    fn real_binding(model: &flat::Model, name: &str) -> f64 {
        let variable = model
            .variables
            .get(&VarName::new(name))
            .unwrap_or_else(|| panic!("missing flat variable {name}"));
        match variable.binding.as_ref() {
            Some(Expression::Literal {
                value: Literal::Real(value),
                ..
            }) => *value,
            binding => panic!("expected real literal binding for {name}, got {binding:?}"),
        }
    }

    #[test]
    fn component_and_extends_redeclare_apply_the_same_target_modification_environment() {
        let component = flatten_source("ComponentUse");
        let extends = flatten_source("ExtendsUse");

        assert_eq!(real_binding(&component, "i.y"), 20.0);
        assert_eq!(real_binding(&extends, "y"), 20.0);
    }

    #[test]
    fn primitive_siblings_share_the_parent_package_and_keep_nested_instance_scopes() {
        let model = flatten_source("MixedUse");
        for (parent, expected) in [("a", 20.0), ("b", 10.0)] {
            for field in ["x", "y", "child.z"] {
                assert_eq!(real_binding(&model, &format!("{parent}.{field}")), expected);
            }
        }
    }

    #[test]
    fn component_redeclare_modifiers_are_isolated_to_each_package_instance() {
        let instanced = instantiate_source("ComponentModifierUse");
        let instance = |name: &str| {
            instanced
                .overlay()
                .components
                .values()
                .find(|component| component.qualified_name.to_flat_string() == name)
                .unwrap_or_else(|| panic!("missing instance component {name}"))
        };
        let class_override = |name: &str| {
            instance(name)
                .class_overrides
                .values()
                .find(|class_override| class_override.alias == "Medium")
                .unwrap_or_else(|| panic!("missing Medium override for {name}"))
        };
        let a_override = class_override("a");
        let b_override = class_override("b");
        assert_eq!(a_override.target_def_id, b_override.target_def_id);
        let modifier_target = |class_override: &ast::ClassOverride| {
            let ast::Expression::Modification { target, .. } = &class_override.modifier_args[0]
            else {
                panic!("expected exact class override modification");
            };
            target
                .target_def_id()
                .expect("class override modifier must have an exact declaration target")
        };
        assert_eq!(modifier_target(a_override), modifier_target(b_override));

        let a_y = instance("a.y");
        let b_y = instance("b.y");
        assert_ne!(a_y.owner_class_id, b_y.owner_class_id);
        let binding_target = |component: &ast::InstanceData| {
            let ast::Expression::ComponentReference(reference) = component
                .binding_source
                .as_ref()
                .or(component.binding.as_ref())
                .expect("declaration binding source")
            else {
                panic!("expected component-reference declaration binding");
            };
            reference
                .target_def_id()
                .expect("dynamic binding must have an exact concrete declaration target")
        };
        assert_eq!(binding_target(a_y), modifier_target(a_override));
        assert_eq!(binding_target(b_y), modifier_target(b_override));

        let ast::InstancedTree { tree, mut overlay } = instanced;
        rumoca_phase_typecheck::typecheck_instanced(&tree, &mut overlay, "ComponentModifierUse")
            .expect("fixture should typecheck");
        let model = crate::flatten_ref(&tree, &overlay, "ComponentModifierUse")
            .expect("fixture should flatten");

        assert_eq!(real_binding(&model, "a.y"), 25.0);
        assert_eq!(real_binding(&model, "b.y"), 30.0);
        assert_eq!(real_binding(&model, "unmodified.y"), 20.0);
    }

    /// A package's `final smoothModel = true` replaces what its bases set
    /// (`WaterIF97_base extends PartialTwoPhaseMedium(smoothModel = false)`):
    /// only the package's own extends clauses are outer modifications, and
    /// a base's clause gives only what they left unmodified (MLS 3.7 section
    /// 7.2.4).
    #[test]
    fn enclosing_package_modifiers_replace_their_bases_defaults() {
        const CHAIN: &str = r"
package P
  partial package PartialTwoPhase
    constant Boolean smoothModel = false;
    model State
    end State;
  end PartialTwoPhase;
  package TwoPhaseBase
    extends PartialTwoPhase(smoothModel = false);
  end TwoPhaseBase;
  package OnePhase
    extends TwoPhaseBase(final smoothModel = true);
  end OnePhase;
end P;
";
        let file_name = "<enclosing_package_order_test>";
        let stored = rumoca_phase_parse::parse_to_ast(CHAIN, file_name).expect("chain parses");
        let mut tree = ast::ClassTree::from_parsed(stored);
        tree.source_map.add(file_name, CHAIN);
        let tree = rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree))
            .expect("chain resolves")
            .into_inner();
        let class_index = ast::ClassDefIndex::from_tree(&tree);
        let mut ctx = crate::Context::new();
        ctx.seed_declared_types(&tree, &class_index);

        super::inject_component_enclosing_class_constants(
            &tree,
            &class_index,
            "medium",
            "P.OnePhase.State",
            &mut ctx,
        );
        assert_eq!(
            ctx.values.booleans().get("medium.smoothModel"),
            Some(&true),
            "PartialTwoPhase's default replaced OnePhase's final modifier"
        );
    }
}
