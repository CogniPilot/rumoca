//! MLS §7.2.5: without `each`, a modifier on a component array gives one value
//! per element, so its value must be an array with the component's dimensions.
//!
//! One decision classifies every non-`each` modifier value of a component
//! array (#1005):
//!
//! - [`ModifierShape::Array`]: a per-element rewrite indexes it (the existing
//!   distribution: a value pre-resolved to an array, or one a rewrite changes
//!   at a probe point);
//! - [`ModifierShape::Scalar`]: it is proven scalar (a literal, a reference to
//!   a scalar declaration, a call of a scalar-result function with proven
//!   scalar arguments, or an operator over proven scalars). It is refused
//!   (EI038): broadcasting it would act as if `each` had been written;
//! - [`ModifierShape::Unproven`]: neither is proven; it keeps today's path.
//!
//! The materialized expansion and the compact homogeneity probe both read
//! this one result.

use rumoca_core::{OpUnary, Span};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;

use super::{index_nested_modification_for_element, indexed_modifier_for_element};
use crate::errors::{InstantiateError, InstantiateResult};

/// The shape class of one non-`each` modifier value (see the module docs).
#[derive(Debug, Clone, PartialEq)]
pub(super) enum ModifierShape {
    Array,
    /// The value, and the modifier target it was found under (a nested
    /// class modification extends the target, `r.x`).
    Scalar {
        target: String,
        value: String,
        span: Span,
    },
    Unproven,
}

/// The shape class of every non-`each` modifier of `comp`, in declaration
/// order, probed at the first domain point.
pub(super) fn modifier_shapes(
    tree: &ast::ClassTree,
    parent_components: &IndexMap<String, ast::Component>,
    comp: &ast::Component,
    resolved: &std::collections::HashSet<String>,
    probe: &[i64],
) -> InstantiateResult<Vec<(String, ModifierShape)>> {
    let mut shapes = Vec::new();
    for (target, value) in &comp.modifications {
        if comp.each_modifications.contains(target) {
            continue;
        }
        let shape = if resolved.contains(target) {
            ModifierShape::Array
        } else {
            modifier_shape(tree, parent_components, target, value, probe)?
        };
        shapes.push((target.clone(), shape));
    }
    Ok(shapes)
}

/// Refuse the first proven scalar modifier of the component array `name`.
pub(super) fn refuse_scalar_modifiers(
    name: &str,
    shapes: &[(String, ModifierShape)],
) -> InstantiateResult<()> {
    for (_, shape) in shapes {
        if let ModifierShape::Scalar {
            target,
            value,
            span,
        } = shape
        {
            return Err(Box::new(InstantiateError::NonArrayModifierOnArray {
                component: name.to_string(),
                target: target.clone(),
                value: value.clone(),
                span: *span,
            }));
        }
    }
    Ok(())
}

fn modifier_shape(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    target: &str,
    value: &ast::Expression,
    probe: &[i64],
) -> InstantiateResult<ModifierShape> {
    // A rewrite that leaves the value unchanged gives every element the same
    // value: it is not a per-element distribution.
    let rewritten =
        |indexed: Option<ast::Expression>| indexed.is_some_and(|indexed| indexed != *value);
    if rewritten(index_nested_modification_for_element(
        tree, parents, value, probe,
    )?) || rewritten(indexed_modifier_for_element(tree, parents, value, probe)?)
    {
        return Ok(ModifierShape::Array);
    }
    Ok(match scalar_value(tree, parents, target, value) {
        Some((target, value)) => ModifierShape::Scalar {
            target,
            span: value.span(),
            value: value.to_string(),
        },
        None => ModifierShape::Unproven,
    })
}

/// The first proven scalar `value` gives `target`, looking into a nested class
/// modification's arguments that are not marked `each`.
fn scalar_value<'a>(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    target: &str,
    value: &'a ast::Expression,
) -> Option<(String, &'a ast::Expression)> {
    match value {
        ast::Expression::ClassModification {
            modifications,
            each_flags,
            ..
        } => modifications
            .iter()
            .enumerate()
            .filter(|(index, _)| !each_flags.get(*index).copied().unwrap_or(false))
            .find_map(|(_, argument)| match argument {
                ast::Expression::Modification {
                    target: inner,
                    value,
                    ..
                } => scalar_value(tree, parents, &format!("{target}.{inner}"), value),
                nested @ ast::Expression::ClassModification { target: inner, .. } => {
                    scalar_value(tree, parents, &format!("{target}.{inner}"), nested)
                }
                _ => None,
            }),
        _ if is_proven_scalar(tree, parents, value, 0) => Some((target.to_string(), value)),
        _ => None,
    }
}

/// Recursion bound for nested type aliases and expressions; past it the value
/// is unproven, never guessed.
const MAX_DEPTH: usize = 16;

fn is_proven_scalar(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    value: &ast::Expression,
    depth: usize,
) -> bool {
    if depth > MAX_DEPTH {
        return false;
    }
    let scalar = |operand: &ast::Expression| is_proven_scalar(tree, parents, operand, depth + 1);
    match value {
        ast::Expression::Terminal { terminal_type, .. } => matches!(
            terminal_type,
            ast::TerminalType::UnsignedReal
                | ast::TerminalType::UnsignedInteger
                | ast::TerminalType::String
                | ast::TerminalType::Bool
        ),
        ast::Expression::Unary {
            op: OpUnary::Minus | OpUnary::Plus | OpUnary::Not,
            rhs,
            ..
        } => scalar(rhs),
        ast::Expression::Binary { lhs, rhs, .. } => scalar(lhs) && scalar(rhs),
        ast::Expression::Parenthesized { inner, .. } => scalar(inner),
        ast::Expression::ComponentReference(cref) => scalar_reference(tree, parents, cref),
        ast::Expression::FunctionCall {
            comp,
            args,
            is_partial_application: false,
            ..
        } => {
            // A scalar-result function returns a scalar unless an argument is
            // vectorized (MLS §12.4.6): every argument must have its formal's
            // rank.
            scalar_result_function(tree, comp)
                && arguments_match_formal_ranks(tree, parents, comp, args, depth + 1)
        }
        _ => false,
    }
}

/// A reference whose every part resolves to an unsubscripted, dimensionless
/// declaration of a dimensionless type.
fn scalar_reference(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    cref: &ast::ComponentReference,
) -> bool {
    let mut owned: IndexMap<String, ast::Component>;
    let mut current = parents;
    for (position, part) in cref.parts.iter().enumerate() {
        if part.subs.as_ref().is_some_and(|subs| !subs.is_empty()) {
            return false;
        }
        let last = position + 1 == cref.parts.len();
        let class = match current.get(part.ident.text.as_ref()) {
            Some(comp) => {
                if !comp.shape.is_empty() || !comp.shape_expr.is_empty() {
                    return false;
                }
                let class = super::lookup_class_def(tree, comp);
                if last {
                    return match class {
                        Some(class) => !class_has_type_dims(tree, class, 0),
                        None => is_builtin_scalar_type(&comp.type_name.to_string()),
                    };
                }
                class
            }
            // A package namespace contributes no instance coordinate.
            None if !last => part.def_id.and_then(|id| tree.get_class_by_def_id(id)),
            None => return false,
        };
        let Some(class) = class else {
            return false;
        };
        let Ok(effective) = super::get_effective_components(tree, class) else {
            return false;
        };
        owned = if effective.is_empty() {
            class.components.clone()
        } else {
            effective
        };
        current = &owned;
    }
    false
}

/// A function whose single output is a dimensionless declaration of a
/// dimensionless type.
pub(super) fn scalar_result_function(
    tree: &ast::ClassTree,
    comp: &ast::ComponentReference,
) -> bool {
    let Some(function) = comp
        .parts
        .last()
        .and_then(|part| part.def_id)
        .and_then(|id| tree.get_class_by_def_id(id))
    else {
        return false;
    };
    if function.class_type != rumoca_core::ClassType::Function {
        return false;
    }
    let Some(components) = function_components(tree, function) else {
        return false;
    };
    let mut outputs = components
        .values()
        .filter(|component| matches!(component.causality, rumoca_core::Causality::Output(_)));
    let (Some(output), None) = (outputs.next(), outputs.next()) else {
        return false;
    };
    if !output.shape.is_empty() || !output.shape_expr.is_empty() {
        return false;
    }
    match super::lookup_class_def(tree, output) {
        Some(class) => !class_has_type_dims(tree, class, 0),
        None => is_builtin_scalar_type(&output.type_name.to_string()),
    }
}

/// Whether a type carries dimensions of its own (`type V = Real[3]`), directly
/// or through the short classes it extends. An unresolved base counts as
/// dimensioned, so nothing is proven scalar by a lookup failure.
fn class_has_type_dims(tree: &ast::ClassTree, class: &ast::ClassDef, depth: usize) -> bool {
    if depth > MAX_DEPTH || !class.array_subscripts.is_empty() {
        return true;
    }
    class.extends.iter().any(|extend| {
        match extend
            .base_def_id
            .and_then(|id| tree.get_class_by_def_id(id))
        {
            Some(base) => class_has_type_dims(tree, base, depth + 1),
            None => !is_builtin_scalar_type(&extend.base_name.to_string()),
        }
    })
}

fn is_builtin_scalar_type(name: &str) -> bool {
    matches!(name, "Real" | "Integer" | "Boolean" | "String")
}

/// How one argument of a scalar-result call called over a component array
/// distributes to element `k` (MLS §12.4.6: an argument whose rank exceeds its
/// formal's is vectorized, any other is passed whole).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ArgumentDistribution {
    /// The argument is given to every element's call unchanged.
    Whole,
    /// Element `k` of the argument is given to element `k`'s call.
    Indexed,
}

/// The distribution of every argument of `comp(args)` over a component array
/// of `array_rank` dimensions, decided from the formal and actual ranks;
/// `None` when any argument's ranks are not proven (or an argument is named),
/// so the call is left unrewritten: an array of unproven rank may have more
/// axes than its formal plus the component's. `indexable[i]` says whether argument `i`
/// is a proven array a per-element rewrite can index.
pub(super) fn call_argument_distribution(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    indexable: &[bool],
    array_rank: usize,
) -> Option<Vec<ArgumentDistribution>> {
    let formals = formal_ranks(tree, comp)?;
    if args.len() > formals.len()
        || args
            .iter()
            .any(|arg| matches!(arg, ast::Expression::NamedArgument { .. }))
    {
        return None;
    }
    args.iter()
        .zip(&formals)
        .zip(indexable)
        .map(
            |((arg, &formal), &indexable)| match (indexable, actual_rank(tree, parents, arg, 0)) {
                (_, Some(actual)) if actual == formal => Some(ArgumentDistribution::Whole),
                (true, Some(actual)) if actual == formal + array_rank => {
                    Some(ArgumentDistribution::Indexed)
                }
                _ => None,
            },
        )
        .collect()
}

/// The rank of each positional input of the called function: declared
/// dimensions, with any type-level dimensions making it unproven.
fn formal_ranks(tree: &ast::ClassTree, comp: &ast::ComponentReference) -> Option<Vec<usize>> {
    let function = comp
        .parts
        .last()
        .and_then(|part| part.def_id)
        .and_then(|id| tree.get_class_by_def_id(id))?;
    function_components(tree, function)?
        .values()
        .filter(|component| matches!(component.causality, rumoca_core::Causality::Input(_)))
        .map(|input| declaration_rank(tree, input))
        .collect()
}

/// A declaration's rank, when its type carries no dimensions of its own.
fn declaration_rank(tree: &ast::ClassTree, component: &ast::Component) -> Option<usize> {
    let dimensionless_type = match super::lookup_class_def(tree, component) {
        Some(class) => !class_has_type_dims(tree, class, 0),
        None => is_builtin_scalar_type(&component.type_name.to_string()),
    };
    dimensionless_type.then(|| component.shape_expr.len().max(component.shape.len()))
}

/// An argument's rank where it is proven: 0 for a proven scalar, one more than
/// its elements' common rank for an array literal, the declared rank of an
/// unsubscripted reference to a declaration of this scope.
fn actual_rank(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    arg: &ast::Expression,
    depth: usize,
) -> Option<usize> {
    if is_proven_scalar(tree, parents, arg, depth) {
        return Some(0);
    }
    // `{a, b, ...}` adds one outer dimension to elements of one proven rank.
    if let ast::Expression::Array {
        elements,
        kind: rumoca_core::ArrayConstructor::Array,
        ..
    } = arg
    {
        if depth > MAX_DEPTH {
            return None;
        }
        let mut ranks = elements
            .iter()
            .map(|element| actual_rank(tree, parents, element, depth + 1));
        let first = ranks.next()??;
        return ranks.all(|rank| rank == Some(first)).then_some(first + 1);
    }
    let ast::Expression::ComponentReference(cref) = arg else {
        return None;
    };
    let [part] = cref.parts.as_slice() else {
        return None;
    };
    if part.subs.as_ref().is_some_and(|subs| !subs.is_empty()) {
        return None;
    }
    declaration_rank(tree, parents.get(part.ident.text.as_ref())?)
}

/// Whether every argument of `comp(args)` is positional and has its formal's
/// rank, so no argument is vectorized and a scalar-result call is scalar.
fn arguments_match_formal_ranks(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    depth: usize,
) -> bool {
    let Some(formals) = formal_ranks(tree, comp) else {
        return false;
    };
    args.len() <= formals.len()
        && args.iter().zip(&formals).all(|(arg, &formal)| {
            !matches!(arg, ast::Expression::NamedArgument { .. })
                && actual_rank(tree, parents, arg, depth) == Some(formal)
        })
}

/// A function's components in declaration order, inherited ones included
/// (MLS 3.7 §7.1, §12.4.1: positional arguments bind to the inputs in that
/// order); `None` when its inheritance cannot be resolved.
fn function_components(
    tree: &ast::ClassTree,
    function: &ast::ClassDef,
) -> Option<IndexMap<String, ast::Component>> {
    let effective = super::get_effective_components(tree, function).ok()?;
    Some(if effective.is_empty() {
        function.components.clone()
    } else {
        effective
    })
}
