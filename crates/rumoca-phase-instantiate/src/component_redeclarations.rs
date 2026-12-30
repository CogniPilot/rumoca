//! Instance-local component replacements, applied before component expansion.

use crate::inheritance::{
    activate_constrainedby_defaults, apply_redeclared_dimensions, validate_redeclaration,
};
use crate::traversal_adapter::expression_contains_redeclare;
use crate::{InstantiateContext, InstantiateError, InstantiateResult};
use rumoca_core::DefId;
use rumoca_ir_ast::{self as ast, AstIndexMap as IndexMap};
use std::borrow::Cow;

#[derive(Default)]
pub(crate) struct ComponentRedeclarations {
    by_def_id: IndexMap<DefId, ast::Component>,
}

impl ComponentRedeclarations {
    /// Source modifier targets are instance-owned (MLS §7.2); bind them to the
    /// modified class's effective declarations before making a semantic map.
    pub(crate) fn from_component(
        tree: &ast::ClassTree,
        component: &ast::Component,
        target_class: &ast::ClassDef,
        parents: &IndexMap<String, ast::Component>,
        ctx: &mut InstantiateContext,
        imports: &[(String, String)],
    ) -> InstantiateResult<Self> {
        let mut result = Self::default();
        // A redeclaration of a child, or a modifier of a child (`c(...)`) that may
        // select one of its classes, needs the target class's declarations.
        if !component
            .source_modification_redeclare_flags
            .contains(&true)
            && !component
                .source_modifications
                .iter()
                .any(|modifier| matches!(modifier, ast::Expression::ClassModification { .. }))
        {
            return Ok(result);
        }
        let template =
            crate::templates::get_or_compute_template(tree, target_class, &mut ctx.template_cache)?;
        let targets = &template.effective_components;
        for (modifier, redeclare) in component
            .source_modifications
            .iter()
            .zip(&component.source_modification_redeclare_flags)
        {
            let Some(target) = modifier.modification_target() else {
                continue;
            };
            let Some(first) = target.parts.first() else {
                continue;
            };
            let name = first.ident.text.as_ref();
            let Some(original) = targets.get(name) else {
                check_class_target(tree, target_class, name, target.span, modifier, *redeclare)?;
                continue;
            };
            let resolved = component.modifications.get(name);
            let replacement = match (*redeclare, modifier) {
                (true, ast::Expression::Modification { value, span, .. }) => {
                    let replacement = replace_component_type(tree, original, value, *span)?;
                    let replacement =
                        replace_dimensions(replacement, first, tree, parents, ctx, imports)?;
                    // The replacement's own arguments may redeclare its children.
                    merge_nested_redeclarations(tree, &replacement, value, resolved)?
                        .or(Some(replacement))
                }
                (false, ast::Expression::ClassModification { .. }) => {
                    result.modified_child(tree, original, modifier, resolved)?
                }
                _ => continue,
            };
            let Some(replacement) = replacement else {
                continue;
            };
            let Some(id) = original.def_id else {
                return Err(Box::new(InstantiateError::missing_resolved_identity(
                    original.name.clone(),
                    target.span,
                )));
            };
            result.by_def_id.insert(id, replacement);
        }
        Ok(result)
    }

    fn modified_child(
        &self,
        tree: &ast::ClassTree,
        original: &ast::Component,
        modifier: &ast::Expression,
        resolved: Option<&ast::Expression>,
    ) -> InstantiateResult<Option<ast::Component>> {
        let path = nested_redeclaration_path(modifier, 0);
        if path.is_none()
            && modifier
                .modification_target()
                .is_some_and(|t| t.parts.len() != 1)
        {
            return Ok(None);
        }
        let child = original
            .def_id
            .and_then(|id| self.by_def_id.get(&id))
            .unwrap_or(original);
        merge_nested_redeclarations(tree, child, path.as_ref().unwrap_or(modifier), resolved)
    }

    pub(crate) fn apply<'a>(
        &self,
        components: &'a IndexMap<String, ast::Component>,
    ) -> Cow<'a, IndexMap<String, ast::Component>> {
        if self.by_def_id.is_empty() {
            return Cow::Borrowed(components);
        }
        let mut result = components.clone();
        for component in result.values_mut() {
            if let Some(replacement) = component.def_id.and_then(|id| self.by_def_id.get(&id)) {
                *component = replacement.clone();
            }
        }
        Cow::Owned(result)
    }
}

/// Class and package redeclarations use the class override map. A path
/// reaching neither a component nor a class has no receiver (MLS §7.2).
fn check_class_target(
    tree: &ast::ClassTree,
    target_class: &ast::ClassDef,
    name: &str,
    span: rumoca_core::Span,
    modifier: &ast::Expression,
    redeclare: bool,
) -> InstantiateResult<()> {
    if (redeclare || expression_contains_redeclare(modifier))
        && crate::type_overrides::find_nested_class_in_hierarchy(tree, target_class, name).is_none()
    {
        return Err(Box::new(InstantiateError::invalid_mod_path(
            name.to_owned(),
            span,
        )));
    }
    Ok(())
}

/// A dotted modifier `a.b(...)` names the same occurrences as
/// `a(b(...))` (MLS §7.2). Present a nested redeclaration one component
/// at a time, retaining the source parts and the resolved replacement.
pub(crate) fn nested_redeclaration_path(
    modifier: &ast::Expression,
    start: usize,
) -> Option<ast::Expression> {
    let ast::Expression::ClassModification { target, span, .. } = modifier else {
        return None;
    };
    let (last, path) = target.parts.get(start..)?.split_last()?;
    if path.is_empty() || !expression_contains_redeclare(modifier) {
        return None;
    }
    let segment = |part: &ast::ComponentRefPart| ast::ComponentReference {
        local: false,
        parts: vec![part.clone()],
        span: target.span,
        qualified_display_name: None,
    };
    let mut nested = modifier.clone();
    if let ast::Expression::ClassModification { target, .. } = &mut nested {
        *target = segment(last);
    }
    for part in path.iter().rev() {
        nested = ast::Expression::ClassModification {
            target: segment(part),
            modifications: vec![nested],
            each_flags: vec![false],
            final_flags: vec![false],
            redeclare_flags: vec![false],
            binding: None,
            span: *span,
        };
    }
    Some(nested)
}

pub(crate) fn has_unapplied_redeclare(component: &ast::Component) -> bool {
    component.has_unapplied_redeclare
        || component
            .source_modifications
            .iter()
            .any(expression_contains_redeclare)
}

fn replace_component_type(
    tree: &ast::ClassTree,
    original: &ast::Component,
    value: &ast::Expression,
    span: rumoca_core::Span,
) -> InstantiateResult<ast::Component> {
    let reference = match value {
        ast::Expression::ClassModification { target, .. } => target,
        ast::Expression::ComponentReference(reference) => reference,
        _ => {
            return Err(Box::new(InstantiateError::redeclare_error(
                &original.name,
                "component redeclaration has no resolved replacement type",
                span,
            )));
        }
    };
    let type_id = reference.target_def_id().ok_or_else(|| {
        Box::new(InstantiateError::missing_resolved_identity(
            reference.to_string(),
            span,
        ))
    })?;
    let type_name = tree.def_map.get(&type_id).ok_or_else(|| {
        Box::new(InstantiateError::missing_resolved_identity(
            reference.to_string(),
            span,
        ))
    })?;
    validate_redeclaration(tree, original, &original.name, Some(type_name), span)?;
    let mut replacement = original.clone();
    crate::inheritance::drop_replaced_short_class_modifiers(
        tree,
        original.type_def_id,
        &mut replacement,
    );
    replacement.type_def_id = Some(type_id);
    replacement.type_name = ast::Name::from_string(type_name);
    replacement.type_name.def_id = Some(type_id);
    replacement.type_package_def_id = crate::nested_scope::written_type_package(reference)
        .or_else(|| crate::nested_scope::declaring_class_def_id(tree, type_id));
    replacement.redeclared_by_modification = true;
    drop_replaced_declaration_modifiers(&mut replacement);
    activate_constrainedby_defaults(tree, &mut replacement)?;
    Ok(replacement)
}

fn replace_dimensions(
    mut component: ast::Component,
    target: &ast::ComponentRefPart,
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    ctx: &InstantiateContext,
    imports: &[(String, String)],
) -> InstantiateResult<ast::Component> {
    let Some(subscripts) = target.subs.as_ref().filter(|subs| !subs.is_empty()) else {
        return Ok(component);
    };
    let qualified = crate::dims::qualify_shape_subscripts_imports(tree, subscripts, imports);
    let mut dimensions = Vec::with_capacity(qualified.len());
    for subscript in qualified {
        let resolved = match subscript {
            ast::Subscript::Expression(expression) => {
                let value = rumoca_eval_ast::eval_instantiate::try_eval_integer_shape_expr(
                    &expression,
                    ctx.mod_env(),
                    parents,
                    tree,
                    rumoca_eval_ast::eval_instantiate::Resolvers::new(
                        crate::inheritance::resolve_effective_components_for_eval,
                        &ctx.scope_paths(),
                    ),
                )
                .ok_or_else(|| {
                    Box::new(InstantiateError::structural_param_error(
                        &component.name,
                        "cannot prove redeclared dimensions in the enclosing scope",
                        expression.span(),
                    ))
                })?;
                let dimension_type = matches!(&expression,
                    ast::Expression::ComponentReference(reference)
                    if reference.target_def_id().and_then(|id| tree.get_class_by_def_id(id)).is_some()
                        || ast::Subscript::Expression(expression.clone()).literal_dimension().is_some());
                if dimension_type {
                    ast::Subscript::Expression(expression)
                } else {
                    ast::Subscript::Expression(ast::Expression::Terminal {
                        terminal_type: ast::TerminalType::UnsignedInteger,
                        token: rumoca_core::Token {
                            text: value.to_string().into(),
                            ..Default::default()
                        },
                        span: expression.span(),
                    })
                }
            }
            other => other,
        };
        dimensions.push(resolved);
    }
    apply_redeclared_dimensions(&mut component, &dimensions);
    Ok(component)
}

/// The child component as modified one level up: the arguments of its modifier
/// (`c(redeclare model Load = A, k = 2)`) join its own source modifiers, so
/// `c`'s class and component selections see the redeclarations written for it
/// (MLS §7.2, §7.3). Redeclarations, replacements of a nested class and
/// modifiers of deeper components join; plain value modifiers keep reaching it
/// through the modification environment. The outer argument replaces an inner one with the
/// same target (MLS §7.2.4); an inner `final` one refuses the outer redeclare.
fn merge_nested_redeclarations(
    tree: &ast::ClassTree,
    child: &ast::Component,
    modifier: &ast::Expression,
    resolved: Option<&ast::Expression>,
) -> InstantiateResult<Option<ast::Component>> {
    let ast::Expression::ClassModification {
        modifications,
        each_flags,
        final_flags,
        redeclare_flags,
        ..
    } = modifier
    else {
        return Ok(None);
    };
    let child_class = child
        .type_def_id
        .and_then(|id| tree.get_class_by_def_id(id));
    let mut merged = child.clone();
    let mut changed = false;
    for (index, argument) in modifications.iter().enumerate() {
        let flag = |flags: &[bool]| flags.get(index).copied().unwrap_or(false);
        let redeclare = flag(redeclare_flags);
        let Some(target) = argument.modification_target().map(ToString::to_string) else {
            continue;
        };
        // A redeclaration, an unmarked replacement of a nested class (refused
        // by the class selection that reads it) or a modifier of a deeper
        // component (which may select one) belongs to the child's selections.
        let replaces_class = child_class.is_some_and(|class| {
            crate::type_overrides::find_nested_class_in_hierarchy(tree, class, &target).is_some()
        });
        if !redeclare
            && !replaces_class
            && !matches!(argument, ast::Expression::ClassModification { .. })
        {
            continue;
        }
        let inner = crate::inheritance::source_index(&merged, &target);
        if let Some(inner) = inner
            && merged
                .source_modification_final_flags
                .get(inner)
                .copied()
                .unwrap_or(false)
        {
            return Err(Box::new(InstantiateError::redeclare_final(
                &target,
                argument.span(),
            )));
        }
        changed = true;
        // The normalized argument, with resolved identities when the parent has
        // them, carries the values the selection evaluates.
        let normalized = resolved_argument(resolved, &target).unwrap_or(argument);
        crate::inheritance::insert_nested_modification(
            tree,
            &mut merged,
            "",
            normalized,
            flag(each_flags),
            flag(final_flags),
        )?;
        crate::inheritance::preserve_nested_source_argument(
            &mut merged,
            argument,
            flag(each_flags),
            flag(final_flags),
            redeclare,
        );
    }
    Ok(changed.then_some(merged))
}

/// The argument for `target` in the parent's normalized modifier of the child.
fn resolved_argument<'a>(
    resolved: Option<&'a ast::Expression>,
    target: &str,
) -> Option<&'a ast::Expression> {
    let ast::Expression::ClassModification { modifications, .. } = resolved? else {
        return None;
    };
    modifications.iter().find(|argument| {
        argument
            .modification_target()
            .map(ToString::to_string)
            .as_deref()
            == Some(target)
    })
}

/// MLS §7.3.2: a redeclaration replaces the whole declaration, so the
/// modifiers the replaced declaration wrote itself do not carry over to the
/// replacement; only its constraining clause's modifiers and the
/// redeclaration's own do. `replaceable Leaf a(p = 2) constrainedby
/// Leaf(p = 4)` redeclared to a subtype with no modifier binds `p = 4`, as
/// OpenModelica does (#1001), and with a bare `constrainedby Leaf` it binds
/// the class default. Without a constraining clause the declaration is its
/// own constraint, so its modifiers stay (`p = 2`, as OpenModelica). A
/// modifier from an enclosing level is not written in the declaration's own
/// text, so it stays too.
///
/// Everything the declaration and an already applied constraining clause
/// wrote is dropped, and the clause's inputs are put back whole
/// ([`ast::AppliedConstraint`]), so `activate_constrainedby_defaults`, which
/// every caller runs next, applies the clause again exactly as the first
/// time: each argument with its value, `each`, `final` and source entry.
pub(crate) fn drop_replaced_declaration_modifiers(comp: &mut ast::Component) {
    if comp.constrainedby.is_none() {
        return;
    }
    let written = std::mem::take(&mut comp.source_modifications)
        .into_iter()
        .filter_map(|modification| {
            let target = modification.modification_target()?.to_string();
            Some((target, modification.span()))
        })
        .collect::<Vec<_>>();
    comp.source_modification_each_flags.clear();
    comp.source_modification_final_flags.clear();
    comp.source_modification_redeclare_flags.clear();
    let within = |outer: &rumoca_core::Span, inner: rumoca_core::Span| {
        !outer.is_dummy()
            && !inner.is_dummy()
            && inner.source == outer.source
            && inner.start.0 >= outer.start.0
            && inner.end.0 <= outer.end.0
    };
    let mut dropped = Vec::new();
    comp.modifications.retain(|target, value| {
        let written_here = written
            .iter()
            .any(|(written_target, span)| written_target == target && within(span, value.span()));
        if written_here {
            dropped.push(target.clone());
        }
        !written_here
    });
    for target in &dropped {
        comp.each_modifications.shift_remove(target);
        comp.final_attributes.shift_remove(target);
    }
    let Some(applied) = comp.applied_constraint.take() else {
        return;
    };
    for argument in applied.arguments {
        let key = format!(
            "{}{}",
            rumoca_core::CONSTRAINEDBY_MOD_PREFIX,
            argument.target
        );
        if argument.each {
            comp.each_modifications.insert(key.clone());
        }
        if argument.final_ {
            comp.final_attributes.insert(key.clone());
        }
        comp.modifications.insert(key, argument.value);
    }
    comp.constraining_modifications = applied.sources;
}
