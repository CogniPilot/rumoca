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
        _ if actual_rank(tree, parents, value, 0) == Some(0) => Some((target.to_string(), value)),
        _ => None,
    }
}

/// Recursion bound for nested type aliases and expressions; past it the value
/// is unproven, never guessed.
const MAX_DEPTH: usize = 16;

/// An array rank alone cannot distinguish a built-in product from an
/// overloaded operator whose result is selected later, during flattening.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) struct ValueShape {
    pub(super) rank: usize,
    numeric: bool,
    operator_record: Option<rumoca_core::DefId>,
}

/// A scalar index consumes one declared axis. A colon, range or index
/// vector preserves it. Unmentioned trailing axes are unchanged (MLS §10.5).
fn selected_shape(
    mut value: ValueShape,
    subs: &[ast::Subscript],
    rank: impl Fn(&ast::Expression) -> Option<usize>,
) -> Option<ValueShape> {
    if subs.len() > value.rank {
        return None;
    }
    for sub in subs {
        match sub {
            ast::Subscript::Empty
            | ast::Subscript::Range { .. }
            | ast::Subscript::Expression(ast::Expression::Range { .. }) => {}
            ast::Subscript::Expression(index) => match rank(index)? {
                0 => value.rank -= 1,
                1 => {}
                _ => return None,
            },
        }
    }
    Some(value)
}

/// Each selected owner contributes its remaining axes to the member slice.
fn reference_shape(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    cref: &ast::ComponentReference,
    depth: usize,
) -> Option<ValueShape> {
    let mut owned: IndexMap<String, ast::Component>;
    let mut current = parents;
    let mut rank = 0usize;
    for (position, part) in cref.parts.iter().enumerate() {
        let last = position + 1 == cref.parts.len();
        let class = match current.get(part.ident.text.as_ref()) {
            Some(comp) => {
                let shape = selected_shape(
                    declaration_shape(tree, comp)?,
                    part.subs.as_deref().unwrap_or(&[]),
                    |index| actual_rank(tree, parents, index, depth),
                )?;
                rank = rank.checked_add(shape.rank)?;
                if last {
                    return Some(ValueShape { rank, ..shape });
                }
                super::lookup_class_def(tree, comp)
            }
            None if position == 0 && last && part.ident.text.as_ref() == "time" => {
                return Some(ValueShape {
                    rank: 0,
                    numeric: true,
                    operator_record: None,
                });
            }
            // A package namespace contributes no instance coordinate.
            None if !last => part.def_id.and_then(|id| tree.get_class_by_def_id(id)),
            None => return None,
        };
        let class = class?;
        let effective = super::get_effective_components(tree, class).ok()?;
        owned = if effective.is_empty() {
            class.components.clone()
        } else {
            effective
        };
        current = &owned;
    }
    None
}

/// The rank of the sole result, before any argument vectorization.
pub(super) fn function_result_shape(
    tree: &ast::ClassTree,
    comp: &ast::ComponentReference,
) -> Option<ValueShape> {
    let function = tree.get_class_by_def_id(comp.parts.last()?.def_id?)?;
    if function.class_type != rumoca_core::ClassType::Function {
        return None;
    }
    let components = function_components(tree, function)?;
    sole_output_shape(tree, &components)
}

fn sole_output_shape(
    tree: &ast::ClassTree,
    components: &IndexMap<String, ast::Component>,
) -> Option<ValueShape> {
    let mut outputs = components
        .values()
        .filter(|component| matches!(component.causality, rumoca_core::Causality::Output(_)));
    let (Some(output), None) = (outputs.next(), outputs.next()) else {
        return None;
    };
    declaration_shape(tree, output)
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

/// Positional input ranks include inherited type dimensions.
fn formal_ranks(tree: &ast::ClassTree, comp: &ast::ComponentReference) -> Option<Vec<usize>> {
    let function = comp
        .parts
        .last()
        .and_then(|part| part.def_id)
        .and_then(|id| tree.get_class_by_def_id(id))?;
    function_components(tree, function)?
        .values()
        .filter(|component| matches!(component.causality, rumoca_core::Causality::Input(_)))
        .map(|input| declaration_shape(tree, input).map(|shape| shape.rank))
        .collect()
}

/// Component dimensions prepend those inherited from the type (MLS §10.1).
fn declaration_shape(tree: &ast::ClassTree, component: &ast::Component) -> Option<ValueShape> {
    let declared = component.shape_expr.len().max(component.shape.len());
    let class = super::lookup_class_def(tree, component);
    let name = component.type_name.to_string();
    let rank = if class.is_some() {
        let chain = crate::dims::type_alias_subscripts(tree, class);
        chain
            .resolved
            .then_some(declared + chain.subscripts.len())?
    } else {
        rumoca_core::is_builtin_type(&name).then_some(declared)?
    };
    let primitive = crate::resolve_primitive_type_id(tree, &name, class);
    let numeric = tree
        .type_table
        .get(primitive)
        .is_some_and(ast::Type::is_numeric);
    let operator_record = class
        .filter(|class| class.operator_record)
        .and_then(|class| class.def_id);
    Some(ValueShape {
        rank,
        numeric,
        operator_record,
    })
}

pub(super) fn actual_rank(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    arg: &ast::Expression,
    depth: usize,
) -> Option<usize> {
    actual_shape(tree, parents, arg, depth).map(|shape| shape.rank)
}

/// Proven shape before selection. The rank of a product is the rank of
/// its result after contraction, not the rank of either operand.
fn actual_shape(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    arg: &ast::Expression,
    depth: usize,
) -> Option<ValueShape> {
    if depth > MAX_DEPTH {
        return None;
    }
    let shape = |value: &ast::Expression| actual_shape(tree, parents, value, depth + 1);
    match arg {
        ast::Expression::Terminal { terminal_type, .. } => {
            let numeric = match terminal_type {
                ast::TerminalType::UnsignedReal | ast::TerminalType::UnsignedInteger => true,
                ast::TerminalType::String | ast::TerminalType::Bool => false,
                _ => return None,
            };
            Some(ValueShape {
                rank: 0,
                numeric,
                operator_record: None,
            })
        }
        ast::Expression::Unary {
            op: OpUnary::Minus | OpUnary::Plus | OpUnary::Not,
            rhs,
            ..
        } => shape(rhs),
        ast::Expression::Parenthesized { inner, .. } => shape(inner),
        ast::Expression::Binary { op, lhs, rhs, .. } => {
            binary_shape(tree, op, shape(lhs)?, shape(rhs)?)
        }
        ast::Expression::FunctionCall {
            comp,
            args,
            is_partial_application: false,
            ..
        } => {
            if let Some(constructor) = constructor_shape(tree, comp, args, shape) {
                return Some(constructor);
            }
            let mut result = function_result_shape(tree, comp)?;
            result.rank += vectorized_rank(tree, parents, comp, args, depth + 1)?;
            Some(result)
        }
        ast::Expression::ArrayComprehension {
            indices,
            filter: None,
            ..
        } => comprehension_shape(arg, indices, shape),
        ast::Expression::Array { elements, kind, .. } => array_shape(*kind, elements, shape),
        ast::Expression::ComponentReference(cref) => {
            reference_shape(tree, parents, cref, depth + 1)
        }
        ast::Expression::ArrayIndex {
            base, subscripts, ..
        } => selected_shape(shape(base)?, subscripts, |index| Some(shape(index)?.rank)),
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            let result = shape(else_branch)?;
            branches
                .iter()
                .all(|(_, branch)| shape(branch) == Some(result))
                .then_some(result)
        }
        ast::Expression::Range { start, end, .. } => {
            let first = shape(start)?;
            (first.numeric && first.rank == 0 && first == shape(end)?)
                .then_some(ValueShape { rank: 1, ..first })
        }
        _ => None,
    }
}

fn comprehension_shape(
    arg: &ast::Expression,
    indices: &[ast::ForIndex],
    shape: impl Fn(&ast::Expression) -> Option<ValueShape>,
) -> Option<ValueShape> {
    // Each numeric iterator contributes a scalar coordinate. Probe
    // only the body shape, without materializing the iteration space.
    for index in indices {
        let range = shape(&index.range)?;
        if !range.numeric || range.rank != 1 {
            return None;
        }
    }
    let body = super::index_array_comprehension_for_element(arg, &vec![1; indices.len()])?;
    let inner = shape(&body)?;
    Some(ValueShape {
        rank: indices.len() + inner.rank,
        ..inner
    })
}

fn array_shape(
    kind: rumoca_core::ArrayConstructor,
    elements: &[ast::Expression],
    shape: impl Fn(&ast::Expression) -> Option<ValueShape>,
) -> Option<ValueShape> {
    let shapes = elements.iter().map(shape).collect::<Option<Vec<_>>>()?;
    let first = *shapes.first()?;
    if shapes
        .iter()
        .any(|item| item.numeric != first.numeric || item.operator_record != first.operator_record)
    {
        return None;
    }
    let rank = kind.checked_rank(shapes.iter().map(|item| item.rank))?;
    Some(ValueShape { rank, ..first })
}

/// Only unqualified predefined calls use the builtin rank rules. A resolved
/// user declaration of the same name keeps its own signature.
pub(super) fn predefined_name<'a>(
    tree: &ast::ClassTree,
    comp: &'a ast::ComponentReference,
) -> Option<&'a str> {
    let [part] = comp.parts.as_slice() else {
        return None;
    };
    if part
        .def_id
        .and_then(|id| tree.get_class_by_def_id(id))
        .is_some()
    {
        return None;
    }
    Some(part.ident.text.as_ref())
}

fn constructor_shape(
    tree: &ast::ClassTree,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    shape: impl Fn(&ast::Expression) -> Option<ValueShape>,
) -> Option<ValueShape> {
    let name = predefined_name(tree, comp)?;
    let numeric_rank = |expr: &ast::Expression| {
        let value = shape(expr)?;
        value.numeric.then_some(value.rank)
    };
    let rank = match (name, args) {
        // As in Flatten, the iterator already constructs the array.
        ("array", [body @ ast::Expression::ArrayComprehension { .. }]) => return shape(body),
        ("array", _) => return array_shape(rumoca_core::ArrayConstructor::Array, args, shape),
        ("fill", [value, _, ..]) => {
            let inner = shape(value)?;
            let rank = rumoca_core::numeric_builtin_rank(name, args, &|_| Some(inner.rank))?;
            return Some(ValueShape { rank, ..inner });
        }
        ("vector", [_]) | ("linspace", [_, _, _]) | ("size", [_]) => 1,
        ("matrix", [_]) => 2,
        ("skew", [v]) if numeric_rank(v)? == 1 => 2,
        ("symmetric", [m]) if numeric_rank(m)? == 2 => 2,
        ("der" | "pre" | "noEvent" | "actualStream" | "inStream" | "previous", [arg])
        | ("smooth", [_, arg]) => return shape(arg),
        ("sign" | "ceil" | "floor" | "integer", [arg]) => numeric_rank(arg)?,
        ("min" | "max" | "mod" | "rem" | "div", [a, b]) => {
            rumoca_core::paired_rank(numeric_rank(a)?, numeric_rank(b)?)?
        }
        ("min" | "max" | "product", [arg]) if numeric_rank(arg)? > 0 => 0,
        ("size", [_, _]) | ("ndims" | "scalar", [_]) => 0,
        _ => rumoca_core::numeric_builtin_rank(name, args, &numeric_rank)?,
    };
    Some(ValueShape {
        rank,
        numeric: true,
        operator_record: None,
    })
}

fn binary_shape(
    tree: &ast::ClassTree,
    op: &rumoca_core::OpBinary,
    lhs: ValueShape,
    rhs: ValueShape,
) -> Option<ValueShape> {
    use rumoca_core::OpBinary as Op;
    if lhs.operator_record.is_some() || rhs.operator_record.is_some() {
        return match op {
            Op::Mul => declared_product_shape(tree, lhs, rhs),
            _ => None,
        };
    }
    let numeric =
        lhs.numeric && rhs.numeric && !op.is_relational() && !matches!(op, Op::And | Op::Or);
    let rank = match op {
        Op::ExpElem if numeric => rumoca_core::paired_rank(lhs.rank, rhs.rank)?,
        Op::Exp if numeric && rhs.rank == 0 && matches!(lhs.rank, 0 | 2) => lhs.rank,
        _ if numeric => rumoca_core::arithmetic_rank(op, lhs.rank, rhs.rank)?,
        Op::Mul => return None,
        _ if lhs.rank == 0 && rhs.rank == 0 => 0,
        _ => return None,
    };
    Some(ValueShape {
        rank,
        numeric,
        operator_record: None,
    })
}

/// Read only a direct, unique signature on one operator record. No choice
/// among candidates or conversions is made here. Flatten owns resolution.
fn declared_product_shape(
    tree: &ast::ClassTree,
    lhs: ValueShape,
    rhs: ValueShape,
) -> Option<ValueShape> {
    if lhs.operator_record != rhs.operator_record {
        return None;
    }
    let owner = tree.get_class_by_def_id(lhs.operator_record?)?;
    let product = owner.classes.get("'*'")?;
    if product.class_type != rumoca_core::ClassType::Function {
        return None;
    }
    let components = function_components(tree, product)?;
    let mut inputs = components
        .values()
        .filter(|component| matches!(component.causality, rumoca_core::Causality::Input(_)));
    if declaration_shape(tree, inputs.next()?)? != lhs
        || declaration_shape(tree, inputs.next()?)? != rhs
        || inputs.next().is_some()
    {
        return None;
    }
    sole_output_shape(tree, &components)
}

/// The common leading rank of vectorized positional arguments (MLS §12.4.6).
/// Arguments at their formal rank are passed whole and add no axes.
fn vectorized_rank(
    tree: &ast::ClassTree,
    parents: &IndexMap<String, ast::Component>,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
    depth: usize,
) -> Option<usize> {
    let formals = formal_ranks(tree, comp)?;
    let mut leading = 0;
    for (position, arg) in args.iter().enumerate() {
        let extra = actual_rank(tree, parents, arg, depth)?.checked_sub(*formals.get(position)?)?;
        if extra == 0 {
            continue;
        }
        if leading != 0 && leading != extra {
            return None;
        }
        leading = extra;
    }
    Some(leading)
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
