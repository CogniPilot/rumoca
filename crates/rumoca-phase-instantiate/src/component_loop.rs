//! The per-class component instantiation loop and its alias-set plumbing.

use super::*;

/// Alias sets used while instantiating a class's components.
#[derive(Clone, Copy)]
pub(crate) struct ComponentImports<'a> {
    /// Aliases applied when qualifying component shape/binding expressions.
    pub(crate) qualification: &'a [(String, String)],
    /// Superset of `qualification` that also aliases enclosing-package
    /// constants (MLS §5.3.2); used only as an attribute-evaluation fallback
    /// so it cannot perturb regular component qualification.
    pub(crate) attributes: &'a [(String, String)],
}

impl ComponentImports<'_> {
    pub(super) const EMPTY: ComponentImports<'static> = ComponentImports {
        qualification: &[],
        attributes: &[],
    };
}

pub(super) fn instantiate_effective_components(
    tree: &ast::ClassTree,
    effective_components: &IndexMap<String, ast::Component>,
    type_overrides: &TypeOverrideMap,
    owner_class_id: rumoca_core::InstanceId,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    imports: ComponentImports<'_>,
) -> InstantiateResult<()> {
    // MLS §5.4: an attribute such as fixed and a component condition
    // must read the same inner instance, regardless of declaration order.
    let outer_bools = ctx.outer_reference_bool_values(effective_components);
    let outer_reals = ctx.outer_reference_real_values(effective_components);
    let outer_values = OuterValues::new(&outer_bools, &outer_reals);
    let array_expansion_scope = ArrayExpansionScope {
        tree,
        effective_components,
        type_overrides,
        owner_class_id,
        imports,
        outer_values,
    };
    let condition_scope = ConditionScope {
        tree,
        effective_components,
        outer_values,
        imports: imports.attributes,
    };

    let instance_scope = ctx.current_path();
    for (name, comp) in component_order(tree, effective_components) {
        if mark_disabled_component_if_needed(comp, name, ctx, condition_scope, overlay)? {
            continue;
        }

        // MLS §7.3: Apply type override for replaceable type redeclarations.
        let comp_ref = apply_type_override(tree, comp, type_overrides)?;
        let comp = comp_ref.as_ref();
        let type_name = comp.type_name.to_string();

        let qualified_shape_expr =
            qualify_shape_subscripts_imports(tree, &comp.shape_expr, imports.qualification);
        let dims = evaluate_array_dimensions(
            &comp.shape,
            &qualified_shape_expr,
            ctx.mod_env(),
            effective_components,
            tree,
            Resolvers::new(resolve_effective_components_for_eval, &ctx.scope_paths())
                .with_instance_integers(&instance_scope, &ctx.known_int_params),
        );
        let type_info = lookup_type_info(tree, comp, &type_name)?;
        if dims.as_ref().is_some_and(|dims| !dims.is_empty())
            && let Some(def_id) = comp.def_id
        {
            overlay.array_component_declarations.insert(def_id);
        }
        if let Some(dims) = dims.as_ref()
            && dims.contains(&0)
        {
            register_zero_sized_array_component(ctx, overlay, name, dims);
            // MLS §10.7: retain a record array's declaration even when its
            // domain is empty, so typecheck can establish its effective type.
            if !type_info.is_primitive
                && !type_info
                    .class_def
                    .is_some_and(|class| class.class_type == rumoca_core::ClassType::Record)
            {
                continue;
            }
        }
        let should_expand = !type_info.is_primitive
            && dims
                .as_ref()
                .is_some_and(|d| !d.is_empty() && !d.contains(&0));

        if should_expand {
            expand_array_component(
                &array_expansion_scope,
                name,
                comp,
                dims.as_ref().unwrap(),
                ctx,
                overlay,
            )?;
            continue;
        }

        ctx.push_path(name);
        instantiate_component(
            tree,
            comp,
            ctx,
            overlay,
            ComponentInstantiationScope {
                owner_class_id: Some(owner_class_id),
                effective_components,
                type_overrides,
                imports,
                outer_values,
            },
        )?;
        ctx.pop_path();
    }
    Ok(())
}

/// MLS §§5.3, 7.2. A modifier can select a field of a record declared later
/// in the same class. Instantiate its source before the consumer so the
/// selected occurrence has its effective parameter values. Leave the class
/// declaration map (in particular record constructor order) unchanged.
fn component_order<'a>(
    tree: &ast::ClassTree,
    components: &'a IndexMap<String, ast::Component>,
) -> Vec<(&'a String, &'a ast::Component)> {
    use rumoca_core::{ClassType, Variability};

    let records = components
        .values()
        .enumerate()
        .filter(|(_, component)| {
            matches!(
                component.variability,
                Variability::Constant(_) | Variability::Parameter(_)
            ) && component
                .type_def_id
                .and_then(|id| tree.get_class_by_def_id(id))
                .is_some_and(|class| class.class_type == ClassType::Record)
        })
        .filter_map(|(index, component)| Some((component.def_id?, index)))
        .collect::<rustc_hash::FxHashMap<_, _>>();
    if records.is_empty() {
        return components.iter().collect();
    }
    let mut order = Vec::with_capacity(components.len());
    let mut seen = vec![false; components.len()];
    let mut stack = Vec::new();
    for index in 0..components.len() {
        stack.push((index, false));
        while let Some((index, visited)) = stack.pop() {
            let entry = components
                .get_index(index)
                .expect("index in the same component map");
            if visited {
                order.push(entry);
            } else if !seen[index] {
                // A cycle supplies no extra fact: only an already evaluated
                // parameter can answer a structural query.
                seen[index] = true;
                stack.push((index, true));
                let sources = record_dependencies(entry.1).filter_map(|id| records.get(&id));
                stack.extend(sources.filter(|&&i| !seen[i]).map(|&i| (i, false)));
            }
        }
    }
    order
}

/// Follow the same direct selection as a whole-record modifier. Looking
/// through arbitrary arithmetic would also pull forward records whose
/// components are merely read by an ordinary value binding.
fn record_dependencies(component: &ast::Component) -> impl Iterator<Item = DefId> + '_ {
    component
        .modifications
        .values()
        .chain(&component.binding)
        .filter_map(|expression| {
            let ast::Expression::ComponentReference(reference) = expression else {
                return None;
            };
            reference.parts.first()?.def_id
        })
}

///
/// Note (MLS §4.8): Conditional components are handled in `instantiate_class`.
/// Components whose condition evaluates to false are skipped and recorded
/// in `overlay.disabled_components`. The flatten phase filters out connections
/// and equations involving disabled components.
///
/// MLS §10.1: Array components of structured types (connectors, models) are expanded
/// to indexed instances. For example, `Resistor r[3]` becomes `r[1]`, `r[2]`, `r[3]`.
pub(super) fn component_type_id(
    tree: &ast::ClassTree,
    type_name: &str,
    class_def: Option<&ast::ClassDef>,
    is_primitive: bool,
) -> TypeId {
    if is_primitive {
        resolve_primitive_type_id(tree, type_name, class_def)
    } else {
        TypeId::UNKNOWN
    }
}

/// Flow/stream from the connection prefix (MLS §9.3), inheriting from the
/// parent for record fields (e.g. `flow Complex i` makes i.re/i.im flow).
pub(super) fn component_flow_stream(
    comp: &ast::Component,
    ctx: &InstantiateContext,
) -> (bool, bool) {
    match &comp.connection {
        rumoca_ir_ast::Connection::Flow(_) => (true, false),
        rumoca_ir_ast::Connection::Stream(_) => (false, true),
        rumoca_ir_ast::Connection::Empty => (ctx.inherited_flow(), ctx.inherited_stream()),
    }
}
