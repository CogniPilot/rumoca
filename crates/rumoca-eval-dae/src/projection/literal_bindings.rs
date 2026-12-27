//! Declarations their own continuous owner binds to a literal.
//!
//! A continuous residual owner, or a single-body row-major structured family,
//! whose residual is `v - L` or `L - v` (under unary signs) for a whole
//! continuous algebraic declaration `v` and a literal-structured `L` of the same
//! shape states `v = L` at every instant. Consumers read `v` as `L`; the owner
//! itself stays the definition of `v`.

use rumoca_ir_dae as dae;

/// One literal binding: the declaration read of the binding owner and the
/// literal it equals.
#[derive(Clone, Copy, Debug)]
pub struct LiteralBinding<'dae> {
    pub access: dae::ExprId<'dae>,
    pub value: dae::ExprId<'dae>,
}

/// The unique literal binding of each declaration, by declaration ordinal. A
/// declaration two owners bind is left unbound.
pub fn literal_bindings(view: dae::DaeView<'_>) -> Vec<Option<LiteralBinding<'_>>> {
    declaration_bindings(view, BindingKind::Literal)
}

/// The unique expression each declaration's own continuous owner equates it
/// to, by declaration ordinal: the owner states `v - e = 0` (or `e - v`) for
/// the whole declaration `v` and an expression `e` of its shape, so `v = e`
/// at every instant. A declaration two owners bind is left unbound.
pub fn owner_bindings(view: dae::DaeView<'_>) -> Vec<Option<LiteralBinding<'_>>> {
    declaration_bindings(view, BindingKind::Whole)
}

/// Each whole array assembled from array elements or concatenated parts.
/// The declaration can also be the source of copies elsewhere.
pub(super) fn array_bindings(view: dae::DaeView<'_>) -> Vec<Option<LiteralBinding<'_>>> {
    declaration_bindings(view, BindingKind::Array)
}

#[derive(Clone, Copy)]
enum BindingKind {
    Whole,
    Literal,
    Array,
}

fn declaration_bindings<'dae>(
    view: dae::DaeView<'dae>,
    kind: BindingKind,
) -> Vec<Option<LiteralBinding<'dae>>> {
    let mut bindings = vec![None; view.variable_count()];
    let mut repeated = vec![false; view.variable_count()];
    for owner in view.continuous_owners() {
        let root = match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => equation.residual(),
            dae::ContinuousOwnerView::Structured { family, .. } => {
                let mut bodies = family.bodies().iter();
                match (family.scalar_view(), bodies.next(), bodies.next()) {
                    (
                        rumoca_core::ComprehensionScalarView::RowMajorProjection,
                        Some(body),
                        None,
                    ) => body,
                    _ => continue,
                }
            }
        };
        let Some((variable, binding)) = binding_of(view, root, kind) else {
            continue;
        };
        if bindings[variable].is_some() {
            repeated[variable] = true;
        }
        bindings[variable] = Some(binding);
    }
    for (binding, repeated) in bindings.iter_mut().zip(repeated) {
        if repeated {
            *binding = None;
        }
    }
    bindings
}

fn binding_of<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    kind: BindingKind,
) -> Option<(usize, LiteralBinding<'dae>)> {
    let mut residual = root;
    while let dae::ExpressionOperation::Unary {
        operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
        operand,
    } = view.expression(residual)?.operation()
    {
        residual = operand;
    }
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Subtract,
        lhs,
        rhs,
    } = view.expression(residual)?.operation()
    else {
        return None;
    };
    whole_declaration(view, lhs, rhs, kind).or_else(|| whole_declaration(view, rhs, lhs, kind))
}

fn whole_declaration<'dae>(
    view: dae::DaeView<'dae>,
    access: dae::ExprId<'dae>,
    value: dae::ExprId<'dae>,
    kind: BindingKind,
) -> Option<(usize, LiteralBinding<'dae>)> {
    let node = view.expression(access)?;
    let source = view.expression(value)?;
    let coordinate = match kind {
        BindingKind::Whole | BindingKind::Literal => node,
        BindingKind::Array if source.binder_domain().is_none() && is_array_constructor(source) => {
            unpromoted(view, node)?
        }
        _ => return None,
    };
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) =
        coordinate.operation()
    else {
        return None;
    };
    (node.function_scope().is_none()
        && node.binder_domain().is_none()
        && node.value_type().scalar_type() == dae::ScalarType::Real
        && source.value_type().dimensions() == node.value_type().dimensions()
        && (!matches!(kind, BindingKind::Literal) || is_literal_structure(view, value)))
    .then(|| {
        (
            dae::VariableId::from(variable).index() as usize,
            LiteralBinding { access, value },
        )
    })
}

fn is_array_constructor(source: dae::ExpressionView<'_>) -> bool {
    matches!(
        source.operation(),
        dae::ExpressionOperation::Array(_)
            | dae::ExpressionOperation::Builtin {
                builtin: dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2,
                ..
            }
    )
}

/// A one-operand promotion can append singleton axes. It preserves every
/// row-major offset of the complete input.
fn unpromoted<'dae>(
    view: dae::DaeView<'dae>,
    node: dae::ExpressionView<'dae>,
) -> Option<dae::ExpressionView<'dae>> {
    let dae::ExpressionOperation::Builtin {
        builtin: dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2,
        arguments,
    } = node.operation()
    else {
        return Some(node);
    };
    if arguments.len() != 1 {
        return None;
    }
    let input = view.expression(arguments.get(0)?)?;
    let original = input.value_type().dimensions();
    let added = node.value_type().dimensions().strip_prefix(original)?;
    added.iter().all(|&extent| extent == 1).then_some(input)
}

/// A numeric literal, or arrays and unary signs of literal structure.
pub(crate) fn is_literal_structure<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    let Some(node) = view.expression(expression) else {
        return false;
    };
    match node.operation() {
        dae::ExpressionOperation::Literal(
            dae::DaeLiteral::Real(_) | dae::DaeLiteral::Integer(_),
        ) => true,
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
            operand,
        } => is_literal_structure(view, operand),
        dae::ExpressionOperation::Array(elements) => elements
            .iter()
            .all(|element| is_literal_structure(view, element)),
        _ => false,
    }
}
