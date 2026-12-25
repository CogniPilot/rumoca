use super::*;

mod record_calls;
use rumoca_core::DefId;
use std::collections::HashMap;
use std::sync::Arc;

/// Cache of record-projection bases, keyed by the address of the AST node they
/// were built from.
///
/// Every field of a record binding projects off the *same* base expression (for
/// example `f(...).out_c` for all fields of `r` in `Bjt3 r = f(...)`). Building
/// that base once and sharing the `Arc` keeps the AST a DAG instead of cloning
/// the whole record-returning call once per field, which for the Spice3 device
/// records means one 80-argument call instead of 67 copies of it.
///
/// The keys are addresses of AST nodes reachable from `binding_expr`, which is
/// borrowed for the whole projection and never mutated while the cache lives,
/// so an address uniquely identifies a node for the cache's lifetime.
type ProjectionBaseCache = HashMap<usize, Arc<ast::Expression>>;

/// The resolved value and written source of a record modifier.
///
/// These expressions can differ when one record parameter forwards another:
/// the value is resolved for instantiation, while the source remains relative
/// to `source_scope` for exact occurrence resolution in Flat.
pub(crate) struct RecordBindingProjection<'a> {
    pub(crate) value: &'a ast::Expression,
    pub(crate) source: Option<&'a ast::Expression>,
    pub(crate) source_scope: Option<ast::SourceScope>,
    /// The hierarchy level the record binding was set on (MLS §8.6.2); each
    /// field binding projected from it was set on the same level.
    pub(crate) level: u32,
    pub(crate) each: bool,
}

/// Whether `class` is a record, or a connector that only specializes a record
/// (a short class such as `connector ComplexOutput = output Complex`): it
/// declares no components or equations of its own, and every base is itself
/// record-typed.
pub(super) fn is_record_typed(tree: &ast::ClassTree, class: &ast::ClassDef, depth: usize) -> bool {
    match class.class_type {
        rumoca_core::ClassType::Record => true,
        rumoca_core::ClassType::Connector if depth < 16 => {
            !class.extends.is_empty()
                && class.components.is_empty()
                && class.equations.is_empty()
                && class.extends.iter().all(|base| {
                    base.base_def_id
                        .and_then(|id| tree.get_class_by_def_id(id))
                        .is_some_and(|base| is_record_typed(tree, base, depth + 1))
                })
        }
        _ => false,
    }
}

/// The record binding with its record constructor calls each in their one
/// bound form (MLS 3.7 §12.6: named arguments in input order) before any
/// field is taken, and the path of the scope it was written in, where its
/// names are read.
fn normalized_binding(
    tree: &ast::ClassTree,
    ctx: &InstantiateContext,
    binding: &RecordBindingProjection<'_>,
) -> InstantiateResult<(
    ast::Expression,
    Option<ast::Expression>,
    Option<ast::QualifiedName>,
)> {
    let scope_path = crate::scope_paths::written_path(&ctx.scope_paths(), binding.source_scope)?;
    let (value, source) = record_calls::normalize_binding(
        tree,
        &ctx.record_constructors,
        binding,
        scope_path.as_ref(),
    )?;
    Ok((value, source, scope_path))
}

/// Propagate a record binding to scalar field bindings.
///
/// MLS §7.2: a record binding like `Complex u = expr` projects bindings for fields
/// (for example `re = expr.re`, `im = expr.im`).
pub(crate) fn propagate_record_binding_to_fields(
    tree: &ast::ClassTree,
    ctx: &mut InstantiateContext,
    binding: RecordBindingProjection<'_>,
    nested_class: &ast::ClassDef,
    targeted_keys: &IndexMap<ast::QualifiedName, ()>,
) -> InstantiateResult<IndexMap<ast::QualifiedName, ()>> {
    // MLS §7.2 record binding projection applies only to record components,
    // including a connector that is a short class of a record (MLS §9.1:
    // `connector ComplexOutput = output Complex`). For other classes
    // (model/block/connector), class modifications must remain component
    // modifiers and must not synthesize per-field bindings.
    if !is_record_typed(tree, nested_class, 0) {
        return Ok(IndexMap::default());
    }

    // Get effective components including inherited ones (MLS §7.2).
    // For type aliases like `ComplexVoltage = Complex(...)`, direct components may
    // be empty while fields come from a base class.
    let effective = get_effective_components(tree, nested_class)?;
    let components: &IndexMap<String, ast::Component> = if effective.is_empty() {
        &nested_class.components
    } else {
        &effective
    };
    let (value, source, scope_path) = normalized_binding(tree, ctx, &binding)?;
    let binding = RecordBindingProjection {
        value: &value,
        source: source.as_ref(),
        source_scope: binding.source_scope,
        level: binding.level,
        each: binding.each,
    };
    let preserve_declared_defaults =
        is_default_record_constructor_call(binding.value, nested_class)
            && ast::declared_record_constructors(nested_class, |id| tree.get_class_by_def_id(id))
                .is_none();
    let mut projected_keys = IndexMap::default();
    let mut base_cache = ProjectionBaseCache::new();

    for (field_name, field_comp) in components {
        let field_def_id = field_comp.def_id.ok_or_else(|| {
            Box::new(InstantiateError::missing_resolved_identity(
                field_name,
                field_comp.location.span(),
            ))
        })?;
        let field_qn = ast::QualifiedName::from_ident(field_name);
        // Preserve explicit field modifiers targeting this record component
        // (either local `state(T=...)` or shifted parent `comp.state.T=...`).
        if targeted_keys.contains_key(&field_qn) {
            continue;
        }
        // MLS §12.6 (record constructors): `R()` without arguments uses the
        // record's declared field defaults. Keep existing field defaults instead
        // of replacing them with synthetic `R().field` bindings.
        if preserve_declared_defaults && has_declared_field_default(field_comp) {
            continue;
        }
        let field_binding = same_type_alias_explicit_field_binding(
            binding.value,
            nested_class,
            components,
            ctx.mod_env(),
            field_name,
        );
        if field_binding.is_none()
            && should_preserve_same_type_alias_field_default(
                binding.value,
                nested_class,
                components,
                ctx.mod_env(),
                field_name,
                field_comp,
            )
        {
            continue;
        }

        let field_access = if let Some(field_binding) = field_binding {
            field_binding
        } else {
            project_record_field_binding(
                tree,
                binding.value,
                scope_path.as_ref(),
                nested_class,
                field_name,
                field_def_id,
                &mut base_cache,
            )?
        };
        let field_source = match binding.source {
            Some(source_expr) if source_expr != binding.value => project_record_field_binding(
                tree,
                source_expr,
                scope_path.as_ref(),
                nested_class,
                field_name,
                field_def_id,
                &mut base_cache,
            )?,
            _ => field_access.clone(),
        };

        ctx.mod_env_mut().active.insert(
            field_qn.clone(),
            ast::ModificationValue::with_source_scope_and_prefixes(
                field_access,
                Some(field_source),
                binding.source_scope,
                binding.each,
                false,
                binding.level,
            ),
        );
        projected_keys.insert(field_qn, ());
    }
    Ok(projected_keys)
}

fn should_preserve_same_type_alias_field_default(
    binding_expr: &ast::Expression,
    target_record: &ast::ClassDef,
    effective_components: &IndexMap<String, ast::Component>,
    mod_env: &ast::ModificationEnvironment,
    field_name: &str,
    field_comp: &ast::Component,
) -> bool {
    if !has_declared_field_default(field_comp) {
        return false;
    }

    let Some(source_name) = simple_record_alias_source_name(binding_expr) else {
        return false;
    };

    let Some(source_component) =
        same_type_record_alias_source(binding_expr, target_record, effective_components)
    else {
        // A reference from an outer scope, or one whose effective record type
        // differs from the declared target, can carry different inherited
        // defaults. Project the field instead of freezing the target record's
        // default (for example a transient CellData subtype with nRC = 2).
        return false;
    };
    !record_alias_source_explicitly_binds_field(
        source_name,
        Some(source_component),
        mod_env,
        field_name,
    )
}

fn same_type_record_alias_source<'a>(
    binding_expr: &ast::Expression,
    target_record: &ast::ClassDef,
    effective_components: &'a IndexMap<String, ast::Component>,
) -> Option<&'a ast::Component> {
    let ast::Expression::ComponentReference(comp_ref) = binding_expr else {
        return None;
    };
    if comp_ref.parts.len() != 1 || comp_ref.parts[0].subs.is_some() {
        return None;
    }

    let source_name = comp_ref.parts[0].ident.text.as_ref();
    let source_component = effective_components.get(source_name)?;
    if comp_ref.root_def_id().is_some() && source_component.def_id != comp_ref.root_def_id() {
        return None;
    }
    if source_component.type_def_id != target_record.def_id {
        return None;
    }
    Some(source_component)
}

fn simple_record_alias_source_name(binding_expr: &ast::Expression) -> Option<&str> {
    let ast::Expression::ComponentReference(comp_ref) = binding_expr else {
        return None;
    };
    if comp_ref.parts.len() != 1 || comp_ref.parts[0].subs.is_some() {
        return None;
    }
    Some(comp_ref.parts[0].ident.text.as_ref())
}

fn same_type_alias_explicit_field_binding(
    binding_expr: &ast::Expression,
    target_record: &ast::ClassDef,
    effective_components: &IndexMap<String, ast::Component>,
    mod_env: &ast::ModificationEnvironment,
    field_name: &str,
) -> Option<ast::Expression> {
    let source_name = simple_record_alias_source_name(binding_expr)?;
    if let Some(field_binding) =
        same_type_record_alias_source(binding_expr, target_record, effective_components).and_then(
            |source_component| {
                source_component
                    .modifications
                    .iter()
                    .find(|(name, _)| name.as_str() == field_name)
                    .and_then(|(_, value)| value.component_modifier_binding_value())
            },
        )
    {
        return Some(field_binding.clone());
    }

    let source_field = ast::QualifiedName::from_ident(source_name).child(field_name);
    mod_env
        .active
        .iter()
        .find(|(key, _)| **key == source_field)
        .map(|(_, value)| value.source.clone().unwrap_or_else(|| value.value.clone()))
}

fn record_alias_source_explicitly_binds_field(
    source_name: &str,
    source_component: Option<&ast::Component>,
    mod_env: &ast::ModificationEnvironment,
    field_name: &str,
) -> bool {
    if source_component.is_some_and(|source_component| {
        source_component
            .modifications
            .iter()
            .any(|(name, modifier)| {
                name.as_str() == field_name && modifier.component_modifier_binding_value().is_some()
            })
    }) {
        return true;
    }

    let source_field = ast::QualifiedName::from_ident(source_name).child(field_name);
    mod_env.active.keys().any(|key| *key == source_field)
}

fn project_record_field_binding(
    tree: &ast::ClassTree,
    binding_expr: &ast::Expression,
    binding_source_scope: Option<&ast::QualifiedName>,
    target_record: &ast::ClassDef,
    field_name: &str,
    field_def_id: DefId,
    base_cache: &mut ProjectionBaseCache,
) -> InstantiateResult<ast::Expression> {
    Ok(match binding_expr {
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => ast::Expression::If {
            branches: branches
                .iter()
                .map(|(cond, branch_expr)| {
                    Ok((
                        cond.clone(),
                        project_record_field_binding(
                            tree,
                            branch_expr,
                            binding_source_scope,
                            target_record,
                            field_name,
                            field_def_id,
                            base_cache,
                        )?,
                    ))
                })
                .collect::<InstantiateResult<Vec<_>>>()?,
            else_branch: Arc::new(project_record_field_binding(
                tree,
                else_branch,
                binding_source_scope,
                target_record,
                field_name,
                field_def_id,
                base_cache,
            )?),
            span: binding_expr.span(),
        },
        ast::Expression::Parenthesized { inner, span } => ast::Expression::Parenthesized {
            inner: Arc::new(project_record_field_binding(
                tree,
                inner,
                binding_source_scope,
                target_record,
                field_name,
                field_def_id,
                base_cache,
            )?),
            span: *span,
        },
        _ => {
            if let Some(field_binding) = constructor_projected_field_binding(
                tree,
                binding_expr,
                binding_source_scope,
                field_name,
            )? {
                return Ok(field_binding);
            }
            ast::Expression::FieldAccess {
                base: shared_projection_base(
                    tree,
                    binding_expr,
                    binding_source_scope,
                    target_record,
                    base_cache,
                )?,
                field: field_name.to_string(),
                field_def_id: Some(field_def_id),
                span: binding_expr.span(),
            }
        }
    })
}

/// Return the shared `Arc` for the base every field of `binding_expr` projects
/// off, building it on first use.
///
/// The base does not depend on the field name, so all fields of the record can
/// point at one `Arc` instead of each owning a deep copy of the (possibly very
/// large) record-returning expression.
fn shared_projection_base(
    tree: &ast::ClassTree,
    binding_expr: &ast::Expression,
    binding_source_scope: Option<&ast::QualifiedName>,
    target_record: &ast::ClassDef,
    base_cache: &mut ProjectionBaseCache,
) -> InstantiateResult<Arc<ast::Expression>> {
    let key = std::ptr::from_ref(binding_expr) as usize;
    if let Some(cached) = base_cache.get(&key) {
        return Ok(Arc::clone(cached));
    }
    let base = constructor_record_projection_base(
        tree,
        binding_expr,
        binding_source_scope,
        target_record,
    )?
    .map_or_else(|| Arc::new(binding_expr.clone()), Arc::new);
    base_cache.insert(key, Arc::clone(&base));
    Ok(base)
}

fn constructor_record_projection_base(
    tree: &ast::ClassTree,
    binding_expr: &ast::Expression,
    binding_source_scope: Option<&ast::QualifiedName>,
    target_record: &ast::ClassDef,
) -> InstantiateResult<Option<ast::Expression>> {
    let ast::Expression::FunctionCall { comp, .. } = binding_expr else {
        return Ok(None);
    };
    let Some(source_record) = constructor_class_for_call(tree, comp, binding_source_scope) else {
        return Ok(None);
    };
    if source_record.def_id == target_record.def_id {
        return Ok(None);
    }
    let Some((source_field, source_field_def_id)) =
        unique_constructor_record_field(tree, source_record, target_record)?
    else {
        return Ok(None);
    };
    Ok(Some(ast::Expression::FieldAccess {
        base: Arc::new(binding_expr.clone()),
        field: source_field,
        field_def_id: Some(source_field_def_id),
        span: binding_expr.span(),
    }))
}

fn constructor_projected_field_binding(
    tree: &ast::ClassTree,
    binding_expr: &ast::Expression,
    binding_source_scope: Option<&ast::QualifiedName>,
    field_name: &str,
) -> InstantiateResult<Option<ast::Expression>> {
    let ast::Expression::FunctionCall { comp, args, .. } = binding_expr else {
        return Ok(None);
    };
    let Some(source_record) = constructor_class_for_call(tree, comp, binding_source_scope) else {
        return Ok(None);
    };

    let effective = get_effective_components(tree, source_record)?;
    let components = if effective.is_empty() {
        &source_record.components
    } else {
        &effective
    };

    if let Some(arg_binding) = constructor_argument_field_binding(args, field_name) {
        return Ok(Some(arg_binding));
    }

    Ok(components
        .get(field_name)
        .and_then(|component| component.binding.clone()))
}

/// The argument a constructor call gives the field `field_name`. Every record
/// constructor call is in its bound form (`record_calls`): its arguments are
/// named, so none is taken by its position.
fn constructor_argument_field_binding(
    args: &[ast::Expression],
    field_name: &str,
) -> Option<ast::Expression> {
    args.iter().find_map(|arg| match arg {
        ast::Expression::NamedArgument { name, value, .. } if name.text.as_ref() == field_name => {
            Some(value.as_ref().clone())
        }
        _ => None,
    })
}

fn constructor_class_for_call<'a>(
    tree: &'a ast::ClassTree,
    comp: &ast::ComponentReference,
    binding_source_scope: Option<&ast::QualifiedName>,
) -> Option<&'a ast::ClassDef> {
    // A record constructor call names a class, so the class is the reference's
    // exact *target* segment. `root_def_id` is the first segment, which for a
    // dotted constructor such as `P.Concrete.Element(...)` identifies the
    // enclosing package rather than the record (MLS §5.3, §12.6).
    //
    // Only a record class has a constructor (MLS §12.6). A call of a function
    // that returns a record is not one: its inputs are not record fields, and
    // projecting its arguments by field name or position would replace the
    // function's result by its inputs.
    comp.target_def_id()
        .and_then(|def_id| tree.get_class_by_def_id(def_id))
        .or_else(|| find_class_in_tree(tree, &comp.to_string()))
        .or_else(|| resolve_scoped_constructor_class(tree, comp, binding_source_scope))
        .filter(|class| class.class_type == rumoca_core::ClassType::Record)
        // A call of a record that declares its own constructors calls one of
        // them (MLS 3.7 §14.3), so it is a function call like any other.
        .filter(|class| {
            ast::declared_record_constructors(class, |id| tree.get_class_by_def_id(id)).is_none()
        })
}

fn resolve_scoped_constructor_class<'a>(
    tree: &'a ast::ClassTree,
    comp: &ast::ComponentReference,
    binding_source_scope: Option<&ast::QualifiedName>,
) -> Option<&'a ast::ClassDef> {
    let scope = binding_source_scope?;
    let name = comp.to_string();
    for prefix_len in (0..=scope.parts.len()).rev() {
        let prefix = scope.parts[..prefix_len]
            .iter()
            .map(|part| part.0.as_str())
            .collect::<Vec<_>>()
            .join(".");
        let candidate = if prefix.is_empty() {
            name.clone()
        } else {
            format!("{prefix}.{name}")
        };
        if let Some(class_def) = find_class_in_tree(tree, &candidate) {
            return Some(class_def);
        }
    }
    None
}

fn unique_constructor_record_field(
    tree: &ast::ClassTree,
    source_record: &ast::ClassDef,
    target_record: &ast::ClassDef,
) -> InstantiateResult<Option<(String, DefId)>> {
    let components = get_effective_components(tree, source_record)?;
    let components = if components.is_empty() {
        &source_record.components
    } else {
        &components
    };
    let mut matches = components
        .iter()
        .filter(|(_name, component)| component_record_type_matches(tree, component, target_record))
        .map(|(name, component)| {
            component
                .def_id
                .map(|def_id| (name.clone(), def_id))
                .ok_or_else(|| {
                    Box::new(InstantiateError::missing_resolved_identity(
                        name,
                        component.location.span(),
                    ))
                })
        });
    let Some(first) = matches.next() else {
        return Ok(None);
    };
    let first = first?;
    match matches.next() {
        Some(next) => {
            next?;
            Ok(None)
        }
        None => Ok(Some(first)),
    }
}

fn component_record_type_matches(
    tree: &ast::ClassTree,
    component: &ast::Component,
    target_record: &ast::ClassDef,
) -> bool {
    if component.type_def_id.is_some() && component.type_def_id == target_record.def_id {
        return true;
    }
    let component_type = component.type_name.to_string();
    let target_name = target_record
        .def_id
        .and_then(|def_id| tree.def_map.get(&def_id))
        .cloned()
        .unwrap_or_else(|| target_record.name.text.to_string());
    component_type == target_name || is_type_subtype(tree, &component_type, &target_name)
}

fn is_default_record_constructor_call(
    expr: &ast::Expression,
    nested_class: &ast::ClassDef,
) -> bool {
    match expr {
        // MLS §12.6: only `R()` for the declared record `R` preserves the
        // record's own field defaults. A different zero-argument record
        // constructor (e.g. `BaseData x = Derived()`) must still project the
        // bound record fields rather than freezing the declared base defaults.
        ast::Expression::FunctionCall { comp, args, .. } => {
            args.is_empty() && record_constructor_matches_class(comp, nested_class)
        }
        ast::Expression::Parenthesized { inner, .. } => {
            is_default_record_constructor_call(inner, nested_class)
        }
        _ => false,
    }
}

fn record_constructor_matches_class(
    comp: &ast::ComponentReference,
    nested_class: &ast::ClassDef,
) -> bool {
    if let (Some(comp_def_id), Some(class_def_id)) = (comp.root_def_id(), nested_class.def_id) {
        return comp_def_id == class_def_id;
    }

    comp.parts
        .last()
        .is_some_and(|part| part.ident.text.as_ref() == nested_class.name.text.as_ref())
}

fn has_declared_field_default(comp: &ast::Component) -> bool {
    comp.binding.is_some()
}
