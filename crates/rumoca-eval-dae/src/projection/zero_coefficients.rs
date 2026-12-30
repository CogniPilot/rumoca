//! Invariant-zero incidence proofs over the unchanged tensor expression owner.

use std::sync::OnceLock;

use super::*;

mod pattern;
#[cfg(test)]
mod tests;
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

/// The declaration indexes for one DAE. Each kind has its own eligibility
/// and duplicate-owner checks, independent of the program using the index.
#[derive(Default)]
pub struct ZeroCoefficientBindings<'dae> {
    literals: OnceLock<Vec<Option<LiteralBinding<'dae>>>>,
    owners: OnceLock<Vec<Option<LiteralBinding<'dae>>>>,
}

impl<'dae> ZeroCoefficientBindings<'dae> {
    /// Start independent proofs with the same immutable declaration indexes.
    pub fn proofs(self: &Arc<Self>) -> ZeroCoefficients<'dae> {
        ZeroCoefficients {
            bindings: Some(Arc::clone(self)),
            ..Default::default()
        }
    }
}

/// Memoized proofs that one factor of a product is exactly zero.
///
/// Structural incidence omits a Real factor multiplied by such a factor, and
/// Solve lowering omits the same product term, so both derive the same
/// dependency structure from one proof.
#[derive(Default)]
pub struct ZeroCoefficients<'dae> {
    values: HashMap<(dae::ExprId<'dae>, usize, Reach), bool>,
    bindings: Option<Arc<ZeroCoefficientBindings<'dae>>>,
    patterns: HashMap<(dae::ExprId<'dae>, Reach), ZeroCoefficientPattern>,
    removable: HashMap<dae::ExprId<'dae>, bool>,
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

    /// Nominate independent arguments of a retained result for
    /// binding in a closed simulation. Only the rebuilt DAE's own ordinary
    /// proof may omit the product.
    pub fn instance_candidates(
        &mut self,
        view: dae::DaeView<'dae>,
        node: dae::ExpressionView<'dae>,
        mut value: impl FnMut(dae::VariableView<'dae>) -> Option<f64>,
    ) -> Vec<(dae::VariableId<'dae>, f64)> {
        let Some((lhs, rhs)) = scalar_product(view, node) else {
            return Vec::new();
        };
        for (coefficient, factor) in [(lhs, rhs), (rhs, lhs)] {
            let Some(result) = self.retained_coefficient(view, coefficient, factor) else {
                continue;
            };
            if !self.removable_factor(view, factor) || self.omits_term(view, lhs, rhs, 0, 0) {
                return Vec::new();
            }
            let inputs =
                crate::FunctionCallContext::retained_zero_candidates(view, result, &mut value);
            if !inputs.is_empty() {
                return inputs;
            }
        }
        Vec::new()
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
                        || crate::FunctionCallContext::retained_result_is_zero(view, binding)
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
            dae::ExpressionOperation::Index { base, subscripts } => {
                scalar_selection::literal_index_scalar(
                    view,
                    base,
                    subscripts,
                    node.value_type().dimensions(),
                    scalar,
                )
                .is_some_and(|scalar| self.prove(view, base, scalar, reach, active))
            }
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
            _ if reach == Reach::OwnerValue => {
                crate::FunctionCallContext::retained_result_is_zero(view, expression)
            }
            _ => false,
        }
    }

    fn retained_coefficient(
        &mut self,
        view: dae::DaeView<'dae>,
        coefficient: dae::ExprId<'dae>,
        factor: dae::ExprId<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        let other = view.expression(factor)?;
        if other.variability() != dae::ExpressionVariability::Continuous
            || other.value_type().scalar_type() != dae::ScalarType::Real
        {
            return None;
        }
        let binding = match view.expression(coefficient)?.operation() {
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(id)) => {
                crate::function_context::fixed_parameter_binding(view.variable(id.into())?)?
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(id)) => {
                self.owner_binding(view, dae::VariableId::from(id).index() as usize)?
            }
            _ => return None,
        };
        crate::FunctionCallContext::is_retained_scalar_result(view.expression(binding)?)
            .then_some(binding)
    }

    /// The literal a declaration's own continuous owner binds it to.
    fn literal_binding(
        &mut self,
        view: dae::DaeView<'dae>,
        variable: usize,
    ) -> Option<dae::ExprId<'dae>> {
        self.bindings
            .get_or_insert_default()
            .literals
            .get_or_init(|| literal_bindings::literal_bindings(view))
            .get(variable)?
            .map(|binding| binding.value)
    }

    /// The expression a declaration's own continuous owner equates it to.
    fn owner_binding(
        &mut self,
        view: dae::DaeView<'dae>,
        variable: usize,
    ) -> Option<dae::ExprId<'dae>> {
        self.bindings
            .get_or_insert_default()
            .owners
            .get_or_init(|| literal_bindings::owner_bindings(view))
            .get(variable)?
            .map(|binding| binding.value)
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
