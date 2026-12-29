//! Nested extends arguments retained at their inherited component boundary.
use super::*;

/// Merge nested class modifications from extends clause into inherited components.
///
/// MLS §7.2: When an extends clause has modifications like
/// `extends Foo(friction(useHeatPort=true))`, the nested modifications should be
/// merged into the inherited `friction` component's `modifications` map. This ensures
/// that when `friction` is later instantiated, the modification `useHeatPort=true`
/// is visible via `shift_modifications_down` and `populate_modification_environment`.
pub(super) fn merge_nested_extends_modifications(
    tree: &ast::ClassTree,
    target: &mut InheritedContent,
    extend: &ast::Extend,
) -> InstantiateResult<()> {
    for modification in &extend.modifications {
        // Extract target name and nested modifications from the expression.
        // Three formats exist:
        //   1. ClassModification { target: comp_name, modifications: [...] }
        //      For: extends Foo(friction(useHeatPort=true))
        //   2. Modification { target: comp_name, value: ClassModification { target: TypeName, modifications: [...] } }
        //      For: extends Foo(redeclare final NewType comp(nested=val))
        //      Type changes are handled by collect_redeclarations(); here we merge nested mods.
        //   3. Binary { Assign, lhs: ClassModification { target: comp_name, .. }, rhs: binding }
        //      For: extends Foo(k(min=0) = 5); the binding is a value modification.
        let Some((target_name, nested)) = extend_nested_target_modifications(extend, modification)
        else {
            continue;
        };
        // `a.b(c = 1)` modifies `b` of the inherited `a`, also in `extends P.a(a.b(c = 1))`.
        let Some(reference) = modification.expr.modification_target() else {
            continue;
        };
        let path = reference.parts.iter().map(|part| part.ident.text.as_ref());
        let target_name = match path.clone().next() {
            Some(first) if target.components.contains_key(first) => first.to_string(),
            _ => target_name,
        };
        let expanded = if modification.redeclare {
            None
        } else {
            path.clone()
                .position(|part| part == target_name)
                .and_then(|start| {
                    crate::component_redeclarations::nested_redeclaration_path(nested, start)
                })
        };
        let nested = expanded.as_ref().unwrap_or(nested);
        let nested_prefix = if expanded.is_some() {
            String::new()
        } else {
            path.skip_while(|part| *part != target_name)
                .skip(1)
                .map(|part| format!("{part}."))
                .collect()
        };
        let Some(comp) = target.components.get_mut(&target_name) else {
            continue;
        };
        let ast::Expression::ClassModification {
            modifications,
            each_flags,
            final_flags,
            redeclare_flags,
            ..
        } = nested
        else {
            continue;
        };
        if modifications.iter().any(expression_contains_redeclare)
            || enclosing_component_of_nested_redeclare(modification).is_some()
        {
            comp.has_unapplied_redeclare = true;
        }
        for (index, nested_mod) in modifications.iter().enumerate() {
            let each = modification.each || each_flags.get(index).copied().unwrap_or(false);
            let final_ = modification.final_ || final_flags.get(index).copied().unwrap_or(false);
            insert_nested_modification(tree, comp, &nested_prefix, nested_mod, each, final_)?;
            let redeclare = redeclare_flags.get(index).copied().unwrap_or(false);
            if nested_prefix.is_empty() && (redeclare || expression_contains_redeclare(nested_mod))
            {
                preserve_nested_source_argument(comp, nested_mod, each, final_, redeclare);
            }
        }
    }
    Ok(())
}

fn extend_nested_target_modifications<'a>(
    extend: &ast::Extend,
    modification: &'a ast::ExtendModification,
) -> Option<(String, &'a ast::Expression)> {
    match &modification.expr {
        ast::Expression::ClassModification { target, .. } => Some((
            extend_relative_component_target(extend, target)?,
            &modification.expr,
        )),
        ast::Expression::Modification { target, value, .. }
            if matches!(value.as_ref(), ast::Expression::ClassModification { .. }) =>
        {
            Some((extend_relative_component_target(extend, target)?, value))
        }
        // `x(...) = e`: the nested part; the binding is a value modification.
        ast::Expression::Binary {
            op: rumoca_core::OpBinary::Assign,
            lhs,
            ..
        } if matches!(lhs.as_ref(), ast::Expression::ClassModification { .. }) => Some((
            extend_relative_component_target(extend, modification.expr.modification_target()?)?,
            lhs,
        )),
        _ => None,
    }
}

pub(crate) fn source_index(component: &ast::Component, target: &str) -> Option<usize> {
    component.source_modifications.iter().position(|argument| {
        argument
            .modification_target()
            .is_some_and(|name| name.to_string() == target)
    })
}

fn redeclared(component: &ast::Component, index: usize) -> bool {
    component
        .source_modification_redeclare_flags
        .get(index)
        .copied()
        .unwrap_or(false)
}

/// Preserve nested modifier values and their MLS §7.2.5/7.2.6 prefixes together.
pub(crate) fn insert_nested_modification(
    tree: &ast::ClassTree,
    comp: &mut ast::Component,
    nested_prefix: &str,
    nested_mod: &ast::Expression,
    each: bool,
    final_: bool,
) -> InstantiateResult<()> {
    let (name, value) = match nested_mod {
        ast::Expression::Modification { target, value, .. } => {
            let Some(part) = target.parts.first() else {
                return Ok(());
            };
            (part.ident.text.to_string(), value.as_ref())
        }
        ast::Expression::NamedArgument { name, value, .. } => {
            (name.text.to_string(), value.as_ref())
        }
        ast::Expression::ClassModification { .. } => {
            let Some(name) = extract_modification_target(nested_mod) else {
                return Ok(());
            };
            (name, nested_mod)
        }
        _ => return Ok(()),
    };
    let name = format!("{nested_prefix}{name}");
    let mut stated = value.clone();
    if let Some(lower) = comp.modifications.get(&name) {
        let class = comp.type_def_id.and_then(|id| tree.get_class_by_def_id(id));
        let refused = if comp.final_attributes.contains(&name) {
            Some(ast::MergeRefusal::Final(name.clone()))
        } else if matches!(lower, ast::Expression::ComponentReference(_))
            && source_index(comp, &name).is_some_and(|index| redeclared(comp, index))
        {
            // A bare replacement states the type alone, with no value to merge.
            None
        } else {
            merge_element_modifier(tree, class, &name, &mut stated, lower)
        };
        check_modifier_merge(&comp.name.to_string(), refused, nested_mod)?;
    }
    if each {
        comp.each_modifications.insert(name.clone());
    } else {
        comp.each_modifications.shift_remove(&name);
    }
    if final_ {
        comp.final_attributes.insert(name.clone());
    }
    comp.modifications.insert(name, stated);
    Ok(())
}

/// Keep the source argument and its prefixes at the same component boundary
/// as the normalized value. Replacement selection consumes the resolved source
/// reference, not the flattened value alone (MLS §7.2/§7.3).
pub(crate) fn preserve_nested_source_argument(
    comp: &mut ast::Component,
    argument: &ast::Expression,
    each: bool,
    final_: bool,
    redeclare: bool,
) {
    let target = argument.modification_target().map(ToString::to_string);
    let existing = target.as_ref().and_then(|name| source_index(comp, name));
    let mut redeclare = redeclare;
    let count = comp.source_modifications.len();
    let index = existing.unwrap_or(count);
    if index == count {
        comp.source_modifications.push(argument.clone());
    } else {
        // A nested modifier can add a selection to one sibling while
        // retaining a different sibling's selection from the lower layer.
        let merged = target
            .as_ref()
            .filter(|_| !redeclare)
            .and_then(|target| comp.modifications.get(target))
            .filter(|merged| expression_contains_redeclare(merged));
        let mut stated = merged.unwrap_or(argument).clone();
        if !redeclare && redeclared(comp, index) {
            redeclare = stated.retain_redeclared_type(&comp.source_modifications[index]);
        }
        comp.source_modifications[index] = stated;
    }
    for (flags, value) in [
        (&mut comp.source_modification_each_flags, each),
        (&mut comp.source_modification_final_flags, final_),
        (&mut comp.source_modification_redeclare_flags, redeclare),
    ] {
        flags.resize(comp.source_modifications.len(), false);
        flags[index] = value;
    }
}
