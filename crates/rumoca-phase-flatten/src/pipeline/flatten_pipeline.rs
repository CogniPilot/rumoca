use super::*;
use crate::TargetClosure;
use crate::source_spans::required_location_span;
use std::sync::Arc;

pub(crate) struct FlattenGraphData {
    pub(crate) vcg_data: vcg::VcgPreScanData,
    pub(crate) optional_edges: Vec<(String, String)>,
    /// The one selected MLS §9.4 spanning forest; `Connections.rooted` and
    /// connection-equation emission both follow it.
    pub(crate) spanning_forest: vcg::SelectedSpanningForest,
}

pub(crate) struct OverlayScopeIndex<'a> {
    overlay: &'a ast::InstanceOverlay,
    classes: rustc_hash::FxHashMap<PathKey<'a>, &'a ast::ClassInstanceData>,
    components: rustc_hash::FxHashMap<PathKey<'a>, &'a ast::InstanceData>,
    /// The path of each class body, by its id.
    bodies: rustc_hash::FxHashMap<ast::BodyId, &'a ast::QualifiedName>,
    /// The path of each lexical class.
    class_paths: ast::ClassPaths,
    root: ast::QualifiedName,
}

/// A path as a key of a map over a whole overlay. `QualifiedName` hashes only
/// its shape, so there every path of one shape would share a bucket; this key
/// hashes the identifiers too. Equality is the path's own.
#[derive(PartialEq, Eq)]
struct PathKey<'a>(&'a ast::QualifiedName);

impl std::hash::Hash for PathKey<'_> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.parts.hash(state);
    }
}

/// A written scope and its path: the scope keys the import caches, and
/// names are built under the path.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Scope<'s> {
    pub(crate) id: ast::SourceScope,
    path: &'s ast::QualifiedName,
}

impl<'s> Scope<'s> {
    pub(crate) fn path(self) -> &'s ast::QualifiedName {
        self.path
    }
}

#[derive(Default)]
pub(crate) struct ImportCaches {
    instance: rustc_hash::FxHashMap<ast::SourceScope, Arc<qualify::ImportMap>>,
    source: rustc_hash::FxHashMap<ast::QualifiedName, Arc<qualify::ImportMap>>,
    lexical_constants:
        rustc_hash::FxHashMap<(ast::SourceScope, Vec<String>), Arc<qualify::ImportMap>>,
}

impl<'a> OverlayScopeIndex<'a> {
    pub(crate) fn new(tree: &ast::ClassTree, overlay: &'a ast::InstanceOverlay) -> Self {
        let bodies = overlay
            .classes
            .iter()
            .map(|(id, class_data)| (ast::BodyId(*id), &class_data.qualified_name))
            .collect();
        let classes = overlay
            .classes
            .values()
            .map(|class_data| (PathKey(&class_data.qualified_name), class_data))
            .collect();
        let components = overlay
            .components
            .values()
            .map(|component| (PathKey(&component.qualified_name), component))
            .collect();
        Self {
            overlay,
            classes,
            components,
            bodies,
            class_paths: ast::ClassPaths::from_tree(tree),
            root: ast::QualifiedName::new(),
        }
    }

    /// The instance tree this index was built from.
    pub(crate) fn overlay(&self) -> &'a ast::InstanceOverlay {
        self.overlay
    }

    /// `scope` with its path. A scope the instance tree does not hold is a
    /// fault in Instantiate: it is refused, never read as another scope.
    /// This is `ast::scope_path` with borrowed paths: Flatten asks for every
    /// component, so it does not clone a path per lookup.
    pub(crate) fn scope(&self, id: ast::SourceScope) -> Result<Scope<'_>, FlattenError> {
        let path = match id {
            ast::SourceScope::Root => Some(&self.root),
            ast::SourceScope::Occurrence(body) => self.bodies.get(&body).copied(),
            ast::SourceScope::Lexical(class) => self.class_paths.get(class),
        };
        path.map(|path| Scope { id, path }).ok_or_else(|| {
            FlattenError::missing_source_context(format!(
                "{} names a scope the instance tree does not hold",
                ast::UnknownScope(id)
            ))
        })
    }

    /// The scope of a declaration written in `class`.
    pub(crate) fn declaration(&self, class: rumoca_core::DefId) -> Result<Scope<'_>, FlattenError> {
        self.scope(ast::SourceScope::Lexical(class))
    }

    /// Class-body occurrence that instantiation created for the instance path
    /// `scope`, if that path names one.
    ///
    /// The root model's body answers the empty path. A path that names no
    /// class body — a lexical class name, or a component with no instantiated
    /// body — answers `None`, because no occurrence identity exists for it.
    pub(crate) fn class_occurrence(&self, scope: Scope<'_>) -> Option<rumoca_core::InstanceId> {
        self.body(scope).map(|class| class.instance_id)
    }

    /// The class body Instantiate built at the scope's path. A lexical scope
    /// is looked up by its class name the same way.
    fn body(&self, scope: Scope<'_>) -> Option<&'a ast::ClassInstanceData> {
        self.classes.get(&PathKey(scope.path())).copied()
    }

    /// The name of the class whose scope `scope` is: the class its path names
    /// if there is one, otherwise the lexical class of the body at the path.
    fn class_name(&self, scope: Scope<'_>, class_index: &ast::ClassDefIndex<'_>) -> Option<String> {
        if class_index
            .get_by_qualified_name(&scope.path().to_flat_string())
            .is_some()
        {
            return Some(scope.path().to_flat_string());
        }
        self.body(scope)
            .and_then(|class_data| class_data.source_scope.as_ref())
            .map(ast::QualifiedName::to_flat_string)
    }
}

pub(crate) fn initialize_flat_metadata(
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    closure: &TargetClosure,
) {
    // MLS §4.7: Propagate partial status and class type from overlay
    flat.effective_types = overlay.effective_types.clone();
    flat.enumeration_types = overlay.enumeration_types.clone();
    flat.type_ids_by_def_id = overlay.type_ids_by_def_id.clone();
    flat.enumeration_type_roots = overlay.enumeration_type_roots.clone();
    restrict_type_identities_to_closure(flat, overlay, closure);
    flat.is_partial = overlay.is_partial;
    flat.root_class_span = overlay.root_class_span;
    flat.class_type = overlay.class_type.clone();
    flat.model_description = overlay.root_description.clone();
}

/// Drop the nominal type identities of classes outside the target closure, and
/// the enumeration roots only those classes own.
fn restrict_type_identities_to_closure(
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    closure: &TargetClosure,
) {
    if closure.is_whole_tree() {
        return;
    }
    let root_of = |type_id: &rumoca_core::TypeId| {
        overlay.type_roots.get(type_id).copied().unwrap_or(*type_id)
    };
    let mut retained_roots = rustc_hash::FxHashSet::default();
    let mut outside_roots = rustc_hash::FxHashSet::default();
    flat.type_ids_by_def_id.retain(|def_id, type_id| {
        let inside = closure.contains(*def_id);
        let roots = if inside {
            &mut retained_roots
        } else {
            &mut outside_roots
        };
        roots.insert(root_of(type_id));
        inside
    });
    flat.enumeration_type_roots
        .retain(|root| retained_roots.contains(root) || !outside_roots.contains(root));
}

/// The scopes an instance's declaration, modifier binding and attribute
/// modifiers were written in, each with its path.
struct WrittenScopes<'s, 'i> {
    declaration: Scope<'s>,
    binding: Option<Scope<'s>>,
    attributes: Vec<(&'i String, Scope<'s>)>,
}

fn written_scopes<'s, 'i>(
    instance: &'i ast::InstanceData,
    tree: &ast::ClassTree,
    scope_index: &'s OverlayScopeIndex<'_>,
) -> Result<WrittenScopes<'s, 'i>, FlattenError> {
    let declaration = instance
        .declaration_scope()
        .ok_or_else(|| missing_source_scope_error(instance, tree, "declaration"))?;
    Ok(WrittenScopes {
        declaration: scope_index.declaration(declaration)?,
        binding: instance
            .binding_scope()
            .map(|scope| scope_index.scope(scope))
            .transpose()?,
        attributes: instance
            .attribute_scopes()
            .map(|(attr_name, scope)| Ok((attr_name, scope_index.scope(scope)?)))
            .collect::<Result<_, FlattenError>>()?,
    })
}

pub(crate) fn variable_import_context_for_instance<'tree>(
    instance: &ast::InstanceData,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    import_cache: &mut ImportCaches,
    scope_index: &OverlayScopeIndex<'_>,
    component_override_map: &ComponentOverrideMap,
) -> Result<variables::VariableImportContext, FlattenError> {
    let instance_scope = instance.qualified_name.to_component_path();
    let declaration_override_imports = override_import_data_for_instance(
        instance,
        scope_index,
        &instance_scope,
        component_override_map,
    );
    let WrittenScopes {
        declaration: declaration_scope,
        binding: binding_scope,
        attributes: attribute_scopes,
    } = written_scopes(instance, tree, scope_index)?;
    let mut declaration = cached_import_map_for_instance_scope(
        declaration_scope,
        tree,
        class_index,
        import_cache,
        scope_index,
    );
    // A replaceable package alias is an instance occurrence, not an import.
    // Keep the alias spelling so the already-resolved declaration target and
    // the owning InstanceId remain paired through Flat construction.
    extend_cached_lexical_constant_aliases(
        tree,
        class_index,
        declaration_scope,
        &declaration_override_imports.package_names,
        &mut declaration,
        &mut import_cache.lexical_constants,
    );
    augment_imports_for_instance_exprs(
        declaration_scope,
        tree,
        class_index,
        instance,
        &mut declaration,
        scope_index,
    );
    let binding_expr = instance
        .binding_source
        .as_ref()
        .or(instance.binding.as_ref());
    let mut binding = binding_import_context_for_instance(ImportContextBuild {
        instance,
        tree,
        class_index,
        import_cache,
        scope_index,
        component_override_map,
        declaration: &declaration,
        binding_expr,
    })?;
    if let Some(binding_scope) = binding_scope
        && let Some(binding_expr) = binding_expr
    {
        augment_imports_for_expr(
            binding_scope,
            tree,
            class_index,
            binding_expr,
            Arc::make_mut(&mut binding),
            scope_index,
        );
    }
    let attributes = attribute_import_contexts_for_instance(
        &attribute_scopes,
        ImportContextBuild {
            instance,
            tree,
            class_index,
            import_cache,
            scope_index,
            component_override_map,
            declaration: &declaration,
            binding_expr,
        },
    );
    let attribute_function_scopes = attribute_scopes
        .iter()
        .filter_map(|&(attr_name, scope)| {
            scope_index
                .class_name(scope, class_index)
                .map(|function_scope| (attr_name.clone(), function_scope))
        })
        .collect();

    Ok(variables::VariableImportContext {
        declaration,
        binding,
        attributes,
        declaration_function_scope: scope_index.class_name(declaration_scope, class_index),
        binding_function_scope: binding_scope
            .and_then(|scope| scope_index.class_name(scope, class_index)),
        attribute_function_scopes,
        declaration_scope: declaration_scope.path().clone(),
        binding_scope: binding_scope.map(|scope| scope.path().clone()),
        attribute_scopes: attribute_scopes
            .iter()
            .map(|&(attr_name, scope)| (attr_name.clone(), scope.path().clone()))
            .collect(),
    })
}

struct ImportContextBuild<'a, 'tree> {
    instance: &'a ast::InstanceData,
    tree: &'a ast::ClassTree,
    class_index: &'a ast::ClassDefIndex<'tree>,
    import_cache: &'a mut ImportCaches,
    scope_index: &'a OverlayScopeIndex<'a>,
    component_override_map: &'a ComponentOverrideMap,
    declaration: &'a Arc<qualify::ImportMap>,
    binding_expr: Option<&'a ast::Expression>,
}

fn binding_import_context_for_instance(
    request: ImportContextBuild<'_, '_>,
) -> Result<Arc<qualify::ImportMap>, FlattenError> {
    if request.binding_expr.is_none()
        || (!request.instance.binding_from_modification
            && request.instance.binding_scope().is_none())
    {
        return Ok(Arc::clone(request.declaration));
    }
    let binding_scope = request.instance.binding_scope().ok_or_else(|| {
        missing_source_scope_error(request.instance, request.tree, "modifier binding")
    })?;
    let binding_scope = request.scope_index.scope(binding_scope)?;
    let mut imports = cached_import_map_for_instance_scope(
        binding_scope,
        request.tree,
        request.class_index,
        request.import_cache,
        request.scope_index,
    );
    let binding_override_imports =
        override_import_data_for_qualified_scope(binding_scope, request.component_override_map);
    extend_cached_lexical_constant_aliases(
        request.tree,
        request.class_index,
        binding_scope,
        &binding_override_imports.package_names,
        &mut imports,
        &mut request.import_cache.lexical_constants,
    );
    Ok(imports)
}

fn attribute_import_contexts_for_instance(
    attribute_scopes: &[(&String, Scope<'_>)],
    request: ImportContextBuild<'_, '_>,
) -> rustc_hash::FxHashMap<String, Arc<qualify::ImportMap>> {
    attribute_scopes
        .iter()
        .map(|&(attr_name, scope)| {
            let mut imports = cached_import_map_for_instance_scope(
                scope,
                request.tree,
                request.class_index,
                request.import_cache,
                request.scope_index,
            );
            let override_imports =
                override_import_data_for_qualified_scope(scope, request.component_override_map);
            extend_cached_lexical_constant_aliases(
                request.tree,
                request.class_index,
                scope,
                &override_imports.package_names,
                &mut imports,
                &mut request.import_cache.lexical_constants,
            );
            if let Some(expr) = instance_attribute_expr(request.instance, attr_name) {
                augment_imports_for_expr(
                    scope,
                    request.tree,
                    request.class_index,
                    expr,
                    Arc::make_mut(&mut imports),
                    request.scope_index,
                );
            }
            (attr_name.clone(), imports)
        })
        .collect()
}

struct OverrideImportData {
    package_names: Vec<String>,
}

fn override_import_data_for_instance(
    instance: &ast::InstanceData,
    scope_index: &OverlayScopeIndex<'_>,
    scope: &rumoca_core::ComponentPath,
    component_override_map: &ComponentOverrideMap,
) -> OverrideImportData {
    let preferred_aliases = preferred_package_aliases_for_instance(instance, scope_index);
    override_import_data_for_component_path_with_preferred_aliases(
        scope,
        component_override_map,
        &preferred_aliases,
    )
}

fn override_import_data_for_qualified_scope(
    scope: Scope<'_>,
    component_override_map: &ComponentOverrideMap,
) -> OverrideImportData {
    override_import_data_for_component_path(
        &scope.path().to_component_path(),
        component_override_map,
    )
}

fn override_import_data_for_component_path(
    scope: &rumoca_core::ComponentPath,
    component_override_map: &ComponentOverrideMap,
) -> OverrideImportData {
    override_import_data_for_component_path_with_preferred_aliases(
        scope,
        component_override_map,
        &[],
    )
}

fn override_import_data_for_component_path_with_preferred_aliases(
    scope: &rumoca_core::ComponentPath,
    component_override_map: &ComponentOverrideMap,
    preferred_aliases: &[String],
) -> OverrideImportData {
    let (packages, _) = override_context_for_component_path(scope, component_override_map);
    OverrideImportData {
        package_names: override_package_names_with_preferred_aliases(packages, preferred_aliases),
    }
}

fn preferred_package_aliases_for_instance(
    instance: &ast::InstanceData,
    scope_index: &OverlayScopeIndex<'_>,
) -> Vec<String> {
    let mut aliases = Vec::new();
    push_type_root_alias(&mut aliases, &instance.type_name);

    let mut path = instance.qualified_name.to_component_path();
    while let Some(parent) = path.parent() {
        let parent_qn = qualified_name_from_component_path(&parent);
        if let Some(component) = scope_index.components.get(&PathKey(&parent_qn)) {
            for class_override in component.class_overrides.values() {
                push_unique_alias(&mut aliases, &class_override.alias);
            }
            push_type_root_alias(&mut aliases, &component.type_name);
        }
        path = parent;
    }
    aliases
}

fn qualified_name_from_component_path(path: &rumoca_core::ComponentPath) -> ast::QualifiedName {
    ast::QualifiedName {
        parts: path
            .parts()
            .iter()
            .map(|part| (part.clone(), Vec::new()))
            .collect(),
    }
}

fn push_type_root_alias(aliases: &mut Vec<String>, type_name: &str) {
    push_unique_alias(aliases, first_flat_type_segment(type_name));
}

fn first_flat_type_segment(type_name: &str) -> &str {
    let mut bracket_depth = 0_u32;
    for (idx, byte) in type_name.bytes().enumerate() {
        match byte {
            b'[' => bracket_depth += 1,
            b']' => bracket_depth = bracket_depth.saturating_sub(1),
            b'.' if bracket_depth == 0 => return &type_name[..idx],
            _ => {}
        }
    }
    type_name
}

fn push_unique_alias(aliases: &mut Vec<String>, alias: &str) {
    if !alias.is_empty() && !aliases.iter().any(|existing| existing == alias) {
        aliases.push(alias.to_string());
    }
}

pub(crate) fn add_package_override_aliases(
    class_index: &ast::ClassDefIndex<'_>,
    override_aliases: &[(String, String)],
    imports: &mut qualify::ImportMap,
) {
    for (alias, target_name) in override_aliases {
        let Some(target_class) = class_index.get_by_qualified_name(target_name) else {
            continue;
        };
        if target_class.class_type == rumoca_core::ClassType::Package {
            imports.insert(alias.clone(), target_name.clone());
        }
    }
}

fn missing_source_scope_error(
    instance: &ast::InstanceData,
    tree: &ast::ClassTree,
    context: &str,
) -> FlattenError {
    match required_location_span(&tree.source_map, &instance.source_location, context) {
        Ok(span) => FlattenError::missing_source_scope(
            instance.qualified_name.to_flat_string(),
            context,
            span,
        ),
        Err(error) => error,
    }
}

fn augment_imports_for_instance_exprs(
    scope: Scope<'_>,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    instance: &ast::InstanceData,
    imports: &mut Arc<qualify::ImportMap>,
    scope_index: &OverlayScopeIndex<'_>,
) {
    let expressions = [
        instance.binding_source.as_ref(),
        instance.binding.as_ref(),
        instance.start.as_ref(),
        instance.min.as_ref(),
        instance.max.as_ref(),
        instance.nominal.as_ref(),
    ];
    if !expressions.iter().any(|expr| expr.is_some()) {
        return;
    }
    let imports = Arc::make_mut(imports);
    for expr in expressions.into_iter().flatten() {
        augment_imports_for_expr(scope, tree, class_index, expr, imports, scope_index);
    }
}

fn instance_attribute_expr<'a>(
    instance: &'a ast::InstanceData,
    attr_name: &str,
) -> Option<&'a ast::Expression> {
    match attr_name {
        "start" => instance.start.as_ref(),
        "min" => instance.min.as_ref(),
        "max" => instance.max.as_ref(),
        "nominal" => instance.nominal.as_ref(),
        _ => None,
    }
}

fn augment_imports_for_expr(
    scope: Scope<'_>,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    expr: &ast::Expression,
    imports: &mut qualify::ImportMap,
    scope_index: &OverlayScopeIndex<'_>,
) {
    let Some(class_name) = scope_index.class_name(scope, class_index) else {
        return;
    };
    let Some(class_def) = class_index.get_by_qualified_name(&class_name) else {
        return;
    };
    let Some(scope_id) = class_def.scope_id else {
        return;
    };
    collect_expr_first_segment_aliases(tree, class_index, scope_id, &class_name, expr, imports);
}

fn collect_expr_first_segment_aliases(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    scope_id: rumoca_core::ScopeId,
    class_name: &str,
    expr: &ast::Expression,
    imports: &mut qualify::ImportMap,
) {
    let mut collector = FirstSegmentAliasCollector {
        tree,
        class_index,
        scope_id,
        class_name,
        imports,
    };
    let _ = rumoca_ir_ast::Visitor::visit_expression(&mut collector, expr);
}

struct FirstSegmentAliasCollector<'a, 'tree> {
    tree: &'tree ast::ClassTree,
    class_index: &'a ast::ClassDefIndex<'tree>,
    scope_id: rumoca_core::ScopeId,
    class_name: &'a str,
    imports: &'a mut qualify::ImportMap,
}

impl rumoca_ir_ast::Visitor for FirstSegmentAliasCollector<'_, '_> {
    fn visit_component_reference_ctx(
        &mut self,
        cr: &ast::ComponentReference,
        _ctx: rumoca_ir_ast::ComponentReferenceContext,
    ) -> std::ops::ControlFlow<()> {
        collect_component_ref_first_segment_alias(
            self.tree,
            self.class_index,
            self.scope_id,
            self.class_name,
            cr,
            self.imports,
        );
        self.visit_component_reference(cr)
    }
}

fn collect_component_ref_first_segment_alias(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    scope_id: rumoca_core::ScopeId,
    class_name: &str,
    cr: &ast::ComponentReference,
    imports: &mut qualify::ImportMap,
) {
    let Some(first_part) = cr.parts.first() else {
        return;
    };
    let alias = first_part.ident.text.as_ref();
    if imports.contains_key(alias) {
        return;
    }
    if class_declares_member(tree, class_index, class_name, alias) {
        return;
    }
    let alias_path = rumoca_core::ComponentPath::from_flat_path(alias);
    let Some(def_id) = tree.scope_tree.lookup(scope_id, &alias_path) else {
        return;
    };
    let Some(class_def) = class_index.get(def_id) else {
        return;
    };
    if !matches!(class_def.class_type, rumoca_core::ClassType::Package) {
        return;
    }
    let Some(path) = tree.def_map.get(&def_id) else {
        return;
    };
    if let Some(next_part) = cr.parts.get(1)
        && !class_has_referenced_member(tree, class_index, path, next_part.ident.text.as_ref())
    {
        return;
    }
    imports.insert(alias.to_string(), path.clone());
}

fn class_declares_member(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    class_name: &str,
    alias: &str,
) -> bool {
    collect_ancestor_classes_with_index(tree, class_index, class_name)
        .into_iter()
        .any(|class_def| {
            class_def.components.contains_key(alias) || class_def.classes.contains_key(alias)
        })
}

fn class_has_referenced_member(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    class_name: &str,
    member: &str,
) -> bool {
    collect_ancestor_classes_with_index(tree, class_index, class_name)
        .into_iter()
        .any(|class_def| {
            class_def.components.contains_key(member) || class_def.classes.contains_key(member)
        })
}

fn cached_import_map_for_instance_scope<'tree>(
    scope: Scope<'_>,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    cache: &mut ImportCaches,
    scope_index: &OverlayScopeIndex<'_>,
) -> Arc<qualify::ImportMap> {
    if let Some(imports) = cache.instance.get(&scope.id) {
        return Arc::clone(imports);
    }
    let imports = import_map_for_instance_scope(scope, tree, class_index, cache, scope_index);
    let imports = Arc::new(imports);
    cache.instance.insert(scope.id, Arc::clone(&imports));
    imports
}

fn import_map_for_instance_scope<'tree>(
    scope: Scope<'_>,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    cache: &mut ImportCaches,
    scope_index: &OverlayScopeIndex<'_>,
) -> qualify::ImportMap {
    let scope_name = scope.path().to_flat_string();
    let mut imports = scope_index
        .body(scope)
        .map(|class_data| {
            let mut imports: qualify::ImportMap =
                class_data.resolved_imports.iter().cloned().collect();
            if let Some(source_scope) = class_data.source_scope.as_ref() {
                let source_imports =
                    cached_source_import_map(source_scope, tree, class_index, &mut cache.source);
                imports.extend(
                    source_imports
                        .iter()
                        .map(|(name, target)| (name.clone(), target.clone())),
                );
            }
            imports
        })
        .unwrap_or_default();
    if class_index.get_by_qualified_name(&scope_name).is_some() {
        qualify::collect_imports_for_source_scope(class_index, scope.path(), &mut imports);
        collect_lexical_constant_aliases_for_scope(
            tree,
            class_index,
            scope.path(),
            &[],
            &mut imports,
        );
    }
    qualify::collect_lexical_package_aliases(class_index, &scope_name, &mut imports);
    imports
}

fn cached_source_import_map<'tree>(
    source_scope: &ast::QualifiedName,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    cache: &mut rustc_hash::FxHashMap<ast::QualifiedName, Arc<qualify::ImportMap>>,
) -> Arc<qualify::ImportMap> {
    if let Some(imports) = cache.get(source_scope) {
        return Arc::clone(imports);
    }
    let mut imports = qualify::ImportMap::default();
    qualify::collect_imports_for_source_scope(class_index, source_scope, &mut imports);
    collect_lexical_constant_aliases_for_scope(tree, class_index, source_scope, &[], &mut imports);
    if let Some(source_def_id) = source_scope_def_id(class_index, source_scope) {
        qualify::extend_imports_if_absent(
            &mut imports,
            &class_index.lexical_package_aliases(source_def_id),
        );
    }
    let imports = Arc::new(imports);
    cache.insert(source_scope.clone(), Arc::clone(&imports));
    imports
}

fn extend_cached_lexical_constant_aliases<'tree>(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    source_scope: Scope<'_>,
    active_packages: &[String],
    imports: &mut Arc<qualify::ImportMap>,
    cache: &mut rustc_hash::FxHashMap<(ast::SourceScope, Vec<String>), Arc<qualify::ImportMap>>,
) {
    // The base instance/source maps already contain the empty-package result.
    if active_packages.is_empty() {
        return;
    }
    let key = (source_scope.id, active_packages.to_vec());
    let aliases = if let Some(aliases) = cache.get(&key) {
        Arc::clone(aliases)
    } else {
        let mut aliases = qualify::ImportMap::default();
        collect_lexical_constant_aliases_for_scope(
            tree,
            class_index,
            source_scope.path(),
            active_packages,
            &mut aliases,
        );
        let aliases = Arc::new(aliases);
        cache.insert(key, Arc::clone(&aliases));
        aliases
    };
    qualify::extend_imports_if_absent(Arc::make_mut(imports), aliases.as_ref());
}

fn collect_lexical_constant_aliases_for_scope<'tree>(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'tree>,
    source_scope: &ast::QualifiedName,
    active_packages: &[String],
    imports: &mut qualify::ImportMap,
) {
    if let Some(source_def_id) = source_scope_def_id(class_index, source_scope) {
        qualify::collect_lexical_constant_aliases_for_def_id_with_packages(
            tree,
            class_index,
            source_def_id,
            active_packages,
            imports,
        );
    }
}

fn source_scope_def_id(
    class_index: &ast::ClassDefIndex<'_>,
    source_scope: &ast::QualifiedName,
) -> Option<rumoca_core::DefId> {
    class_index.def_id_by_qualified_name(&source_scope.to_flat_string())
}

pub(crate) fn process_component_instances_for_flatten(
    flat: &mut flat::Model,
    scope_index: &OverlayScopeIndex<'_>,
    component_override_map: &ComponentOverrideMap,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    component_members: &component_member_scope::ComponentMemberScopes,
) -> Result<(), FlattenError> {
    let mut import_cache = ImportCaches::default();
    let overlay = scope_index.overlay();
    let mut shared_calls = crate::shared_calls::SharedCalls::default();
    transfer_instance_relations(flat, overlay)?;
    for instance_data in overlay.components.values() {
        if is_in_disabled_component(&instance_data.qualified_name, &overlay.disabled_components) {
            continue;
        }
        process_component_instance(ComponentInstanceProcess {
            flat,
            instance_data,
            effective_type_id: instance_data.type_id,
            canonical_type_id: overlay
                .type_roots
                .get(&instance_data.type_id)
                .copied()
                .unwrap_or(instance_data.type_id),
            component_override_map,
            tree,
            class_index,
            import_cache: &mut import_cache,
            scope_index,
            component_members,
            function_types: functions::FunctionTypeCatalog::new(overlay),
            shared_calls: &mut shared_calls,
        })?;
        track_top_level_component_markers(flat, instance_data);
    }
    Ok(())
}

fn track_top_level_component_markers(flat: &mut flat::Model, instance_data: &ast::InstanceData) {
    if instance_data.qualified_name.parts.len() != 1 || instance_data.is_protected {
        return;
    }
    let name = &instance_data.qualified_name.parts[0].0;
    if instance_data.is_connector_type {
        flat.top_level_connectors.insert(name.clone());
    }
    match &instance_data.causality {
        rumoca_core::Causality::Input(_) => {
            flat.top_level_input_components.insert(name.clone());
        }
        rumoca_core::Causality::Output(_) => {
            flat.top_level_output_components.insert(name.clone());
        }
        rumoca_core::Causality::Empty => {}
    }
}

pub(crate) fn prepare_context_for_equation_flattening(
    ctx: &mut Context,
    flat: &mut flat::Model,
    scope_index: &OverlayScopeIndex<'_>,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    model_name: &str,
    component_override_map: &ComponentOverrideMap,
) -> Result<FlattenGraphData, FlattenError> {
    let overlay = scope_index.overlay();
    pre_collect_functions(ctx, overlay, tree, class_index)?;
    extract_record_aliases(ctx, scope_index, tree)?;
    for (outer, inner) in &overlay.outer_prefix_to_inner {
        ctx.record_aliases.insert(outer.clone(), inner.clone());
    }
    outer_refs::redirect_outer_variable_refs(flat, &overlay.outer_prefix_to_inner);
    compute_transitive_alias_closure(&mut ctx.record_aliases);
    array_comprehension::extract_component_array_dimensions(ctx, overlay);
    if class_modifiers::needs_written_bindings(overlay, ctx) {
        ctx.build_parameter_lookup(flat, tree);
    } else {
        ctx.seed_flat_parameter_constant_keys(flat);
    }
    inject_model_nested_class_constants(tree, class_index, model_name, ctx);
    inject_model_extends_redeclare_constants(tree, class_index, model_name, ctx);
    inject_enclosing_class_constants(tree, class_index, model_name, ctx)?;
    inject_component_instance_nested_class_constants(tree, class_index, overlay, ctx)?;
    // Re-apply parameter lookup from materialized flat variables after
    // class/package constant injection so record rebindings override injected
    // declaration defaults (MLS §7.2.3/§7.2.4, §8.3.3 structural ranges).
    ctx.build_parameter_lookup(flat, tree);
    inject_referenced_qualified_class_constants(tree, class_index, model_name, flat, overlay, ctx)?;
    // MLS 3.7 §5.3: a binding names a package constant through any enclosing
    // scope, up to the unnamed top level. A package outside the model's own
    // enclosing classes is injected only by the referenced-scope pass above,
    // so the parameters reading it are evaluated again before a dimension
    // reads them.
    ctx.build_parameter_lookup(flat, tree);
    // Comprehension ranges can depend on the same qualified constants as
    // dimensions. Reconcile both from the fully populated parameter context.
    if array_comprehension::has_expandable_array_comprehension_bindings(overlay)
        && array_comprehension::expand_array_comprehension_bindings(
            ctx,
            flat,
            scope_index,
            tree,
            class_index,
            component_override_map,
        )?
    {
        ctx.build_parameter_lookup(flat, tree);
    }
    if ctx.recompute_symbolic_component_dimensions(flat, overlay, tree)? {
        ctx.build_parameter_lookup(flat, tree);
    }
    ctx.refresh_enum_parameter_lookup(flat);
    pre_evaluate_structural_equations(ctx, flat, overlay, tree)?;

    ctx.family_proofs = crate::family_proofs::FamilyProofs::collect(overlay, &tree.type_table);

    let vcg_data = vcg::pre_collect_vcg_data(overlay, ctx)?;
    let optional_edges = vcg::derive_optional_edges(overlay, &vcg_data)?;
    vcg::validate_component_roots(&vcg_data, &optional_edges)?;
    flat.optional_edges = optional_edges.clone();
    let required_forest = vcg::RequiredEdgeForest::construct(&vcg_data, &optional_edges)?;
    let vcg_result = vcg::build_vcg(&vcg_data, &optional_edges, &required_forest);
    ctx.vcg_is_root = vcg_result.is_root;
    ctx.vcg_rooted = vcg_result.rooted;
    compute_cardinality_counts(ctx, overlay)?;

    Ok(FlattenGraphData {
        vcg_data,
        optional_edges,
        spanning_forest: vcg_result.spanning_forest,
    })
}

pub(crate) fn process_class_instances_for_flatten(
    ctx: &mut Context,
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    component_override_map: &ComponentOverrideMap,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    for class_data in overlay.classes.values() {
        if is_in_disabled_component(&class_data.qualified_name, &overlay.disabled_components) {
            continue;
        }
        process_class_instance(
            ctx,
            flat,
            class_data,
            class_data.class_def_id,
            component_override_map,
            tree,
            class_index,
        )?;
    }
    Ok(())
}

/// The connector quantity policy and the warnings it collects for one flatten.
pub(crate) struct ConnectorQuantityCheck<'a> {
    pub(crate) policy: crate::ConnectorQuantityPolicy,
    pub(crate) warnings: &'a mut Vec<crate::ConnectorQuantityWarning>,
}

pub(crate) struct FinalizeFlatModelInput<'a, 'tree> {
    pub(crate) ctx: &'a mut Context,
    pub(crate) flat: &'a mut flat::Model,
    pub(crate) overlay: &'a ast::InstanceOverlay,
    pub(crate) tree: &'a ast::ClassTree,
    pub(crate) class_index: &'a ast::ClassDefIndex<'tree>,
    pub(crate) model_name: &'a str,
    pub(crate) closure: &'a TargetClosure,
    pub(crate) options: FlattenOptions,
    pub(crate) connector_quantity: ConnectorQuantityCheck<'a>,
    pub(crate) flatten_graph: &'a FlattenGraphData,
    pub(crate) component_override_map: &'a ComponentOverrideMap,
}

fn prune_unused_specializations_before_substitution(flat: &mut flat::Model, ctx: &Context) {
    // Specialization can leave the original slot body beside its selected
    // instances. A read in that unused body has no receiver and can falsely
    // report EF034. Where a declaration has differing package values, follow
    // the canonical call graph before substitution diagnoses any such read.
    // Later rewriting can change reachability again, so keep the final prune.
    if !flat.functions.is_empty()
        && ctx
            .constant_values_by_declaration
            .values()
            .any(Option::is_none)
    {
        functions::prune_unreachable_functions(flat);
    }
}

pub(crate) fn finalize_flat_model(
    input: FinalizeFlatModelInput<'_, '_>,
) -> Result<(), FlattenError> {
    let FinalizeFlatModelInput {
        ctx,
        flat,
        overlay,
        tree,
        class_index,
        model_name,
        closure,
        options,
        connector_quantity,
        flatten_graph,
        component_override_map,
    } = input;
    finalize_flat_connections(flat, overlay, options, connector_quantity, flatten_graph)?;

    collect_flat_functions(ctx, flat, overlay, tree, class_index, model_name)?;
    index_modified_constants(ctx);
    functions::specialize_package_constants(flat, ctx, overlay, tree, class_index)?;
    // Function-call equations now carry their function's identity; give each
    // its generated evaluating function before any later pass reads them.
    functions::lower_evaluated_calls(flat)?;
    mark_record_constructor_calls(flat, tree)?;
    canonicalize_varrefs_via_record_aliases(flat, ctx);
    normalize_record_array_field_access_bindings(flat);
    drop_invalid_field_access_bindings(flat);
    propagate_unexpanded_record_array_dims(flat, overlay);
    parameter_limits::check_at_initialization(flat);
    let assertion_levels = constant_injection::predefined_assertion_levels(tree);
    constant_injection::settle_assertion_levels(flat, assertion_levels);
    constant_injection::fold_structural_initial_asserts(flat, ctx, assertion_levels.error)?;
    flat.oc_break_edge_scalar_count = vcg::compute_break_edge_scalar_count(
        &flatten_graph.vcg_data.branches,
        &flatten_graph.optional_edges,
        &flatten_graph.vcg_data.definite_roots,
        &flatten_graph.vcg_data.potential_roots,
        flat,
    );

    collapse_index_refs_to_known_varrefs(flat)?;
    inject_referenced_qualified_class_constants(tree, class_index, model_name, flat, overlay, ctx)?;
    ctx.seed_expanded_component_keys(flat);
    prune_unused_specializations_before_substitution(flat, ctx);
    substitute_known_constants_in_flat(flat, ctx)?;
    ctx.build_parameter_lookup(flat, tree);
    if ctx.recompute_symbolic_component_dimensions(flat, overlay, tree)? {
        ctx.build_parameter_lookup(flat, tree);
    }
    recover_indexed_lhs_dimensions(flat);
    mark_record_constructor_calls(flat, tree)?;
    let collected_new_functions = collect_rewritten_functions_to_fixed_point(
        flat,
        overlay,
        tree,
        class_index,
        model_name,
        component_override_map,
        &ctx.component_members,
    )?;
    if collected_new_functions {
        mark_record_constructor_calls(flat, tree)?;
        inject_referenced_qualified_class_constants(
            tree,
            class_index,
            model_name,
            flat,
            overlay,
            ctx,
        )?;
        substitute_known_constants_in_flat(flat, ctx)?;
        mark_record_constructor_calls(flat, tree)?;
        collapse_index_refs_to_known_varrefs(flat)?;
    }
    lower_collected_functions(flat, overlay, tree, class_index, model_name)?;
    // Record argument decomposition introduces field projections over arrays
    // and cat operands. Resolve their exact occurrences before shape analysis.
    collapse_index_refs_to_known_varrefs(flat)?;
    functions::split_branch_assigned_records(flat)?;
    expand_record_array_field_projections_in_equations(flat);
    // Recheck the decomposed ABI and materialize defaults of any scalar calls
    // introduced by record projection.
    functions::materialize_flat_function_call_args(flat)?;
    // Late collection and default-argument materialization can each make a
    // qualified constant newly reachable.
    // Inject and substitute only after both producers have run so final
    // executable call slots cannot reintroduce an unresolved constant.
    inject_referenced_qualified_class_constants(tree, class_index, model_name, flat, overlay, ctx)?;
    ctx.raise_constant_refusal()?;
    substitute_known_constants_in_flat(flat, ctx)?;
    resolve_nested_constructor_field_access_bindings(flat);
    crate::postprocess::freeze_current_discrete_selections(flat);
    crate::postprocess::fold_invariant_bindings(flat, ctx)?;
    functions::prune_unreachable_functions(flat);
    functions::validate_flat_function_bindings(flat)?;
    ctx.refresh_enum_parameter_lookup(flat);
    enum_literals::canonicalize_flat_enum_literals(flat, tree, ctx.values.enumerations());
    flat.enum_literal_ordinals = collect_enum_literal_ordinals(tree, closure);
    flat.enumeration_declarations =
        enum_literals::collect_enumeration_declarations(&ctx.translation, flat);
    check_exposed_constant_agreement(ctx)?;
    crate::postprocess::split_partly_differentiated_arrays(flat)?;
    flat.ignored_call_equations = ctx.ignored_call_equations.take().into_values().collect();
    if options.simplify_variable_names {
        name_simplify::simplify_flat_names(flat)?;
    }
    flat.finalize_effective_type_shapes().map_err(|error| {
        FlattenError::internal(format!(
            "finalized Flat effective type construction failed: {error:?}"
        ))
    })?;
    crate::algorithms::discrete_loops::outline(flat);

    Ok(())
}

fn check_exposed_constant_agreement(ctx: &mut Context) -> Result<(), FlattenError> {
    if let Some(ambiguity) = ctx.take_package_constant_ambiguities().into_iter().next() {
        let span = ambiguity.span.ok_or_else(|| {
            FlattenError::missing_source_context(format!(
                "ambiguous constant read `{}`",
                ambiguity.constant
            ))
        })?;
        return Err(FlattenError::conflicting_exposed_constant(
            ambiguity.constant,
            ambiguity.packages.join(", "),
            span,
        ));
    }
    Ok(())
}

fn lower_collected_functions(
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    model_name: &str,
) -> Result<(), FlattenError> {
    functions::canonicalize_collected_function_calls(flat, class_index)?;
    if crate::external_modelica::bind_initialization_inputs(flat, tree, class_index)? {
        functions::collect_functions(flat, overlay, tree, class_index, Some(model_name))?;
        functions::canonicalize_collected_function_calls(flat, class_index)?;
    }
    // Materialize source-level defaults while record inputs still have their
    // source signatures. Record-field bindings belong to the constructor and
    // must not be copied onto the scalar ABI parameters created below.
    functions::materialize_flat_function_call_args(flat)?;
    functions::specialize_function_arguments(flat)?;
    functions::thread_foreign_state(flat)?;
    // Record parameter signatures and every call site must change together.
    // Run this only after the rewrite fixed point: earlier lowering allowed a
    // later rewrite to reintroduce source-shaped record arguments against an
    // already decomposed signature.
    functions::lower_record_function_params(flat)
}

/// Collect the functions the model calls, resolving MLS §14 operator-record
/// operators first. Operator functions called from collected bodies may
/// themselves apply overloaded operators, so resolution and collection
/// alternate until collection adds no function.
fn collect_flat_functions(
    ctx: &Context,
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    model_name: &str,
) -> Result<(), FlattenError> {
    crate::operator_records::resolve_operator_overloads(flat, class_index)?;
    seed_flat_functions_from_context(ctx, flat);
    functions::collect_functions(flat, overlay, tree, class_index, Some(model_name))?;
    rewrite_function_extends_aliases_in_flat_functions(flat, tree, class_index)?;
    // Collection only adds functions declared in the class tree, so the
    // alternation reaches a fixed point.
    loop {
        let collected = flat.functions.len();
        crate::operator_records::resolve_operator_overloads(flat, class_index)?;
        functions::collect_functions(flat, overlay, tree, class_index, Some(model_name))?;
        if flat.functions.len() == collected {
            return Ok(());
        }
    }
}

fn finalize_flat_connections(
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    options: FlattenOptions,
    connector_quantity: ConnectorQuantityCheck<'_>,
    flatten_graph: &FlattenGraphData,
) -> Result<(), FlattenError> {
    outer_refs::redirect_outer_refs(flat, &overlay.outer_prefix_to_inner);
    let connections_start = maybe_start_timer();
    let mut oc_forest =
        vcg::OverconstrainedEquationForest::new(flatten_graph.spanning_forest.clone());
    let result = connections::process_connections_with_connector_quantity_policy(
        flat,
        overlay,
        options.strict_connection_validation,
        connector_quantity.policy,
        connector_quantity.warnings,
        &mut oc_forest,
    );
    maybe_record_connections_timing(connections_start);
    result
}

fn collect_rewritten_functions_to_fixed_point(
    flat: &mut flat::Model,
    overlay: &ast::InstanceOverlay,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    model_name: &str,
    component_override_map: &ComponentOverrideMap,
    component_members: &component_member_scope::ComponentMemberScopes,
) -> Result<bool, FlattenError> {
    const FUNCTION_REWRITE_FIXED_POINT_LIMIT: usize = 8;

    let initial_function_count = flat.functions.len();
    for _ in 0..FUNCTION_REWRITE_FIXED_POINT_LIMIT {
        let function_count_before = flat.functions.len();
        rewrite_function_overrides_in_flat_model(
            flat,
            tree,
            class_index,
            component_override_map,
            component_members,
        )?;
        functions::collect_functions(flat, overlay, tree, class_index, Some(model_name))?;
        if flat.functions.len() == function_count_before {
            return Ok(flat.functions.len() != initial_function_count);
        }
    }

    Err(FlattenError::function_rewrite_no_converge(
        FUNCTION_REWRITE_FIXED_POINT_LIMIT,
        flat.functions.len(),
    ))
}
