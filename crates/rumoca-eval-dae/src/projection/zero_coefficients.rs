//! Invariant-zero incidence proofs over the unchanged tensor expression owner.

use super::*;

mod pattern;
pub use pattern::{ZeroCoefficientPattern, ZeroCoefficientPatternView};

/// A checked literal/whole tensor selection shared by incidence and typed lowering.
/// Dynamic, sliced, nonpositive and out-of-range subscripts retain the ordinary
/// index owner's validation path rather than licensing source-coordinate demand.
pub fn literal_tensor_selection<'dae>(
    view: dae::DaeView<'dae>,
    base: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
) -> Option<Vec<Option<i64>>> {
    pattern::literal_pattern_indices(view, base, subscripts)
}

/// Memoized proofs that one factor of a product is exactly zero.
///
/// Structural incidence omits a Real factor multiplied by such a factor, and
/// Solve lowering omits the same product term, so both derive the same
/// dependency structure from one proof.
#[derive(Default)]
pub struct ZeroCoefficients<'dae> {
    values: HashMap<(dae::ExprId<'dae>, usize, Reach), bool>,
    /// The literal each declaration's own continuous owner binds it to, by
    /// declaration ordinal, computed on first use.
    bindings: Option<Vec<Option<dae::ExprId<'dae>>>>,
    patterns: HashMap<(dae::ExprId<'dae>, Reach), ZeroCoefficientPattern>,
    removable: HashMap<dae::ExprId<'dae>, bool>,
    /// The expression each declaration's own continuous owner equates it to,
    /// by declaration ordinal, computed on first use.
    owners: Option<Vec<Option<dae::ExprId<'dae>>>>,
}

impl<'dae> ZeroCoefficients<'dae> {
    /// A scalar product for which incidence and lowering omit the only term.
    /// A dot product has a scalar result too, but a single omitted term does
    /// not prove its entire derivative zero.
    pub fn omits_scalar_product(
        &mut self,
        view: dae::DaeView<'dae>,
        node: dae::ExpressionView<'dae>,
    ) -> bool {
        scalar_product(view, node).is_some_and(|(lhs, rhs)| self.omits_term(view, lhs, rhs, 0, 0))
    }

    /// Nominate independent arguments of a retained parameter field for
    /// binding in a closed simulation. Only the rebuilt DAE's own ordinary
    /// proof may omit the product.
    pub fn instance_candidates(
        &mut self,
        view: dae::DaeView<'dae>,
        node: dae::ExpressionView<'dae>,
        value: impl FnMut(dae::VariableView<'dae>) -> Option<f64>,
    ) -> Vec<(dae::VariableId<'dae>, f64)> {
        let Some((lhs, rhs)) = scalar_product(view, node) else {
            return Vec::new();
        };
        let Some((field, factor)) =
            retained_coefficient(view, lhs, rhs).or_else(|| retained_coefficient(view, rhs, lhs))
        else {
            return Vec::new();
        };
        if !self.removable_factor(view, factor) || self.omits_term(view, lhs, rhs, 0, 0) {
            return Vec::new();
        }
        crate::FunctionCallContext::retained_zero_candidates(view, field, value)
    }

    /// Whether the term `(lhs_index, rhs_index)` of `lhs * rhs` is an exactly
    /// zero product of a removable Real factor, which incidence omits.
    pub fn omits_term(
        &mut self,
        view: dae::DaeView<'dae>,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        lhs_index: usize,
        rhs_index: usize,
    ) -> bool {
        self.omits_coordinate(view, rhs, lhs, lhs_index)
            || self.omits_coordinate(view, lhs, rhs, rhs_index)
    }

    /// Whether `factor` may be omitted from a product whose other factor,
    /// `coefficient`, is proven zero at `scalar`.
    pub fn omits_coordinate(
        &mut self,
        view: dae::DaeView<'dae>,
        factor: dae::ExprId<'dae>,
        coefficient: dae::ExprId<'dae>,
        scalar: usize,
    ) -> bool {
        let node = view.expression(factor).unwrap();
        node.value_type().scalar_type() == dae::ScalarType::Real
            && self.removable_factor(view, factor)
            && self.prove(
                view,
                coefficient,
                scalar,
                Reach::Coefficient,
                &mut Vec::new(),
            )
    }

    fn prove(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        scalar: usize,
        reach: Reach,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> bool {
        if let Some(&zero) = self.values.get(&(expression, scalar, reach)) {
            return zero;
        }
        if active.contains(&expression) {
            return false;
        }
        active.push(expression);
        let zero = self.prove_operation(view, expression, scalar, reach, active);
        active.pop();
        self.values.insert((expression, scalar, reach), zero);
        zero
    }

    fn prove_operation(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        scalar: usize,
        reach: Reach,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> bool {
        let node = view.expression(expression).unwrap();
        match node.operation() {
            dae::ExpressionOperation::Literal(
                dae::DaeLiteral::Integer(0) | dae::DaeLiteral::Real(0.0),
            ) => true,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                let variable = view.variable(parameter.into()).unwrap();
                crate::function_context::fixed_parameter_binding(variable).is_some_and(|binding| {
                    self.prove(view, binding, scalar, Reach::Coefficient, active)
                        || crate::FunctionCallContext::retained_field_is_zero(view, binding)
                })
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
                let variable = dae::VariableId::from(variable).index() as usize;
                self.literal_binding(view, variable)
                    .is_some_and(|value| self.prove(view, value, scalar, reach, active))
                    || self.owner_binding(view, variable).is_some_and(|value| {
                        self.prove(view, value, scalar, Reach::OwnerValue, active)
                    })
            }
            dae::ExpressionOperation::Field { .. } if reach == Reach::OwnerValue => {
                crate::FunctionCallContext::retained_field_is_zero(view, expression)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs }
                if reach == Reach::OwnerValue && scalar_operands(view, node, lhs, rhs) =>
            {
                match operator {
                    dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
                        self.prove(view, lhs, 0, reach, active)
                            || self.prove(view, rhs, 0, reach, active)
                    }
                    dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide => {
                        self.prove(view, lhs, 0, reach, active)
                    }
                    dae::BinaryOperator::Add
                    | dae::BinaryOperator::Subtract
                    | dae::BinaryOperator::ElementwiseAdd
                    | dae::BinaryOperator::ElementwiseSubtract => {
                        self.prove(view, lhs, 0, reach, active)
                            && self.prove(view, rhs, 0, reach, active)
                    }
                    _ => false,
                }
            }
            dae::ExpressionOperation::Builtin {
                builtin: builtin @ (dae::PureBuiltin::Smooth | dae::PureBuiltin::NoEvent),
                arguments,
            } => arguments
                .get(usize::from(builtin == dae::PureBuiltin::Smooth))
                .is_some_and(|value| self.prove(view, value, scalar, reach, active)),
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                operand,
            } => self.prove(view, operand, scalar, reach, active),
            dae::ExpressionOperation::Array(elements) => {
                let (element, scalar) = scalar_selection::array_scalar(view, elements, scalar);
                self.prove(view, element, scalar, reach, active)
            }
            dae::ExpressionOperation::Index { base, subscripts } => literal_index_scalar(
                view,
                base,
                subscripts,
                node.value_type().dimensions(),
                scalar,
            )
            .is_some_and(|scalar| self.prove(view, base, scalar, reach, active)),
            dae::ExpressionOperation::Builtin {
                builtin: dae::PureBuiltin::Transpose,
                arguments,
            } => {
                let Some(matrix) = arguments.get(0) else {
                    return false;
                };
                transposed_scalar(view, matrix, scalar)
                    .is_some_and(|scalar| self.prove(view, matrix, scalar, reach, active))
            }
            dae::ExpressionOperation::Builtin {
                builtin: builtin @ (dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2),
                arguments,
            } => {
                let (element, scalar) = scalar_selection::concatenation_scalar(
                    view,
                    arguments,
                    usize::from(builtin == dae::PureBuiltin::PromotedCat2),
                    node.value_type().dimensions(),
                    scalar,
                );
                self.prove(view, element, scalar, reach, active)
            }
            _ => false,
        }
    }

    /// The literal a declaration's own continuous owner binds it to.
    fn literal_binding(
        &mut self,
        view: dae::DaeView<'dae>,
        variable: usize,
    ) -> Option<dae::ExprId<'dae>> {
        let bindings = self.bindings.get_or_insert_with(|| {
            literal_bindings::literal_bindings(view)
                .into_iter()
                .map(|binding| binding.map(|binding| binding.value))
                .collect()
        });
        bindings.get(variable).copied().flatten()
    }

    /// The expression a declaration's own continuous owner equates it to.
    fn owner_binding(
        &mut self,
        view: dae::DaeView<'dae>,
        variable: usize,
    ) -> Option<dae::ExprId<'dae>> {
        let owners = self.owners.get_or_insert_with(|| {
            literal_bindings::owner_bindings(view)
                .into_iter()
                .map(|binding| binding.map(|binding| binding.value))
                .collect()
        });
        owners.get(variable).copied().flatten()
    }
}

/// Where a zero proof is used, which decides what it may look through.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Reach {
    /// The coefficient of a product term an executed row omits together with
    /// the coefficient itself: only structure whose omission removes no
    /// evaluation effect.
    Coefficient,
    /// The expression an algebraic declaration's own owner equates it to. The
    /// owner row still evaluates that expression in full, and a non-finite
    /// value fails there, so the declaration is zero wherever it has a value:
    /// a scalar product with a zero factor, a quotient with a zero numerator,
    /// and a sum or difference of zero terms (MLS 3.7 §3.3 leaves the other
    /// operand free to be skipped; here it is evaluated anyway).
    OwnerValue,
}

fn retained_coefficient<'dae>(
    view: dae::DaeView<'dae>,
    coefficient: dae::ExprId<'dae>,
    factor: dae::ExprId<'dae>,
) -> Option<(dae::ExprId<'dae>, dae::ExprId<'dae>)> {
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(id)) =
        view.expression(coefficient)?.operation()
    else {
        return None;
    };
    let other = view.expression(factor)?;
    if other.variability() != dae::ExpressionVariability::Continuous
        || other.value_type().scalar_type() != dae::ScalarType::Real
    {
        return None;
    }
    let binding = crate::function_context::fixed_parameter_binding(view.variable(id.into())?)?;
    matches!(
        view.expression(binding)?.operation(),
        dae::ExpressionOperation::Field { .. }
    )
    .then_some((binding, factor))
}

fn scalar_product<'dae>(
    view: dae::DaeView<'dae>,
    node: dae::ExpressionView<'dae>,
) -> Option<(dae::ExprId<'dae>, dae::ExprId<'dae>)> {
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Multiply,
        lhs,
        rhs,
    } = node.operation()
    else {
        return None;
    };
    scalar_operands(view, node, lhs, rhs).then_some((lhs, rhs))
}

/// Whether a binary node and both operands are scalars, so scalar zero of the
/// node reads scalar zero of each operand.
fn scalar_operands<'dae>(
    view: dae::DaeView<'dae>,
    node: dae::ExpressionView<'dae>,
    lhs: dae::ExprId<'dae>,
    rhs: dae::ExprId<'dae>,
) -> bool {
    let scalar = |expression: dae::ExprId<'dae>| {
        view.expression(expression)
            .is_some_and(|operand| operand.value_type().dimensions().is_empty())
    };
    node.value_type().dimensions().is_empty() && scalar(lhs) && scalar(rhs)
}

/// A factor whose omission removes no evaluation effect: literals, coordinate
/// reads, and their sums, differences, products, arrays, transposes, and
/// range-checked literal-subscript selections. Division, calls, and every other operation
/// may fail or depend on a domain, so such a factor is never omitted. Checked
/// Integer arithmetic is likewise retained even under an enclosing Real
/// conversion: totality is established at every source node, not by root type.
impl<'dae> ZeroCoefficients<'dae> {
    fn removable_factor(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> bool {
        if let Some(&value) = self.removable.get(&expression) {
            return value;
        }
        let Some(node) = view.expression(expression) else {
            return false;
        };
        let removable = match node.operation() {
            dae::ExpressionOperation::Literal(
                dae::DaeLiteral::Real(_) | dae::DaeLiteral::Integer(_),
            )
            | dae::ExpressionOperation::Coordinate(_) => true,
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus,
                operand,
            } => self.removable_factor(view, operand),
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Negate,
                operand,
            } => {
                node.value_type().scalar_type() == dae::ScalarType::Real
                    && self.removable_factor(view, operand)
            }
            dae::ExpressionOperation::Binary {
                operator:
                    dae::BinaryOperator::Add
                    | dae::BinaryOperator::Subtract
                    | dae::BinaryOperator::Multiply,
                lhs,
                rhs,
            } => {
                node.value_type().scalar_type() == dae::ScalarType::Real
                    && self.removable_factor(view, lhs)
                    && self.removable_factor(view, rhs)
            }
            dae::ExpressionOperation::Array(elements)
            | dae::ExpressionOperation::Builtin {
                builtin: dae::PureBuiltin::Transpose,
                arguments: elements,
            } => elements
                .iter()
                .all(|element| self.removable_factor(view, element)),
            dae::ExpressionOperation::Index { base, subscripts } => {
                pattern::literal_pattern_indices(view, base, subscripts).is_some()
                    && self.removable_factor(view, base)
            }
            _ => false,
        };
        self.removable.insert(expression, removable);
        removable
    }
}

fn literal_integer<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> Option<i64> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => Some(*value),
        _ => None,
    }
}

/// The base scalar a literal-subscript selection reads for result `scalar`.
fn literal_index_scalar<'dae>(
    view: dae::DaeView<'dae>,
    base: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
    result_dimensions: &[u32],
    scalar: usize,
) -> Option<usize> {
    let base_dimensions = view.expression(base)?.value_type().dimensions();
    let result = row_major_coordinates(result_dimensions, scalar)?;
    let mut result_axis = 0;
    let mut coordinates = Vec::with_capacity(base_dimensions.len());
    for (axis, &extent) in base_dimensions.iter().enumerate() {
        match subscripts.get(axis) {
            Some(dae::SubscriptView::Index { expression, .. }) => {
                let index = literal_integer(view, expression)?;
                let coordinate = u32::try_from(index.checked_sub(1)?).ok()?;
                (coordinate < extent).then_some(())?;
                coordinates.push(coordinate);
            }
            Some(dae::SubscriptView::Whole { .. }) | None => {
                coordinates.push(*result.get(result_axis)?);
                result_axis += 1;
            }
            Some(dae::SubscriptView::Slice { .. }) => return None,
        }
    }
    flatten_coordinates(base_dimensions, &coordinates)
}

/// The scalar of a matrix whose transpose is read at result `scalar`.
fn transposed_scalar<'dae>(
    view: dae::DaeView<'dae>,
    matrix: dae::ExprId<'dae>,
    scalar: usize,
) -> Option<usize> {
    let &[rows, columns] = view.expression(matrix)?.value_type().dimensions() else {
        return None;
    };
    let (rows, columns) = (rows as usize, columns as usize);
    // The result is `columns x rows`; its (i, j) entry is the matrix's (j, i).
    let (i, j) = (scalar / rows, scalar % rows);
    (i < columns).then_some(j * columns + i)
}
