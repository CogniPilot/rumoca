//! Instance-local component replacements, applied before component expansion.

use crate::inheritance::{
    activate_constrainedby_defaults, apply_redeclared_dimensions, validate_redeclaration,
};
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
            // A child component's own modifier (`c(redeclare model Load = A)`) carries
            // the redeclarations written for it one level up (MLS §7.2, §7.3).
            if !redeclare && result.merge_child_modifier(tree, component, targets, modifier)? {
                continue;
            }
            let ast::Expression::Modification {
                target,
                value,
                span,
            } = modifier
            else {
                continue;
            };
            if !redeclare || target.parts.len() != 1 {
                continue;
            }
            let part = &target.parts[0];
            let Some(original) = targets.get(part.ident.text.as_ref()) else {
                // Class/package replacements have their own owner.
                continue;
            };
            let Some(id) = original.def_id else {
                return Err(Box::new(InstantiateError::missing_resolved_identity(
                    original.name.clone(),
                    *span,
                )));
            };
            let replacement = replace_component_type(tree, original, value, *span)?;
            let replacement = replace_dimensions(replacement, part, tree, parents, ctx, imports)?;
            result.by_def_id.insert(id, replacement);
        }
        Ok(result)
    }

    /// Merge a modifier of one of this component's children (`c(...)`) into
    /// that child; false when `modifier` modifies no child component.
    fn merge_child_modifier(
        &mut self,
        tree: &ast::ClassTree,
        component: &ast::Component,
        targets: &IndexMap<String, ast::Component>,
        modifier: &ast::Expression,
    ) -> InstantiateResult<bool> {
        let ast::Expression::ClassModification { target, .. } = modifier else {
            return Ok(false);
        };
        let [part] = target.parts.as_slice() else {
            return Ok(false);
        };
        let name = part.ident.text.as_ref();
        let Some(original) = targets.get(name) else {
            return Ok(false);
        };
        let Some(id) = original.def_id else {
            return Err(Box::new(InstantiateError::missing_resolved_identity(
                original.name.clone(),
                modifier.span(),
            )));
        };
        let child = self.by_def_id.get(&id).unwrap_or(original);
        let resolved = component.modifications.get(name);
        if let Some(child) = merge_nested_redeclarations(tree, child, modifier, resolved)? {
            self.by_def_id.insert(id, child);
        }
        Ok(true)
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

pub(crate) fn has_unapplied_redeclare(component: &ast::Component) -> bool {
    component.has_unapplied_redeclare
        || component
            .source_modifications
            .iter()
            .any(crate::traversal_adapter::expression_contains_redeclare)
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
    replacement.redeclared_by_modification = true;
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
                    crate::inheritance::resolve_effective_components_for_eval,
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
        changed = true;
        let inner = merged.source_modifications.iter().position(|previous| {
            previous
                .modification_target()
                .map(ToString::to_string)
                .as_deref()
                == Some(target.as_str())
        });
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
        // The normalized argument, with resolved identities when the parent has
        // them, carries the values the selection evaluates.
        let normalized = resolved_argument(resolved, &target).unwrap_or(argument);
        crate::inheritance::insert_nested_modification(
            &mut merged,
            "",
            normalized,
            flag(each_flags),
            flag(final_flags),
        );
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
