//! Put derivatives on the resolved coordinates that DAE can own (MLS §3.7.4).

use super::KnownFlatVars;
use rumoca_core::{BuiltinFunction, Expression, Literal, OpBinary, Reference, Span, Variability};
use rumoca_ir_flat as flat;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Scalar {
    Invariant,
    Continuous,
}

/// Keep the scalar's variability alongside its exact occurrence. A parameter
/// and a time-varying variable can have the same name in different scopes.
pub(super) struct Variable {
    pub(super) reference: Reference,
    scalar: Option<Scalar>,
}

impl Variable {
    pub(super) fn new(model: &flat::Model, var: &flat::Variable, reference: Reference) -> Self {
        let ty = model
            .effective_types
            .get(&var.type_id)
            .map_or(var.type_id, rumoca_core::EffectiveType::canonical_type);
        let types = &model.predefined_types;
        let scalar = match var.variability {
            _ if !var.dims.is_empty() => None,
            Variability::Parameter(_) | Variability::Constant(_) => {
                (ty == types.real || ty == types.integer).then_some(Scalar::Invariant)
            }
            Variability::Empty | Variability::Continuous(_) if ty == types.real => {
                Some(Scalar::Continuous)
            }
            _ => None,
        };
        Self { reference, scalar }
    }
}

impl KnownFlatVars {
    fn scalar(&self, expr: &Expression) -> Option<Scalar> {
        match expr {
            Expression::Literal {
                value: Literal::Integer(_) | Literal::Real(_),
                ..
            } => Some(Scalar::Invariant),
            Expression::VarRef {
                name, subscripts, ..
            } if subscripts.is_empty() => self.by_occurrence.get(&name.instance_id()?)?.scalar,
            _ => None,
        }
    }

    /// The time derivative commutes with sums and constant scaling. Require
    /// the entire expression to be linear before replacing any of its parts.
    fn linear_derivative(&self, operand: &Expression, span: Span) -> Option<Expression> {
        let Expression::Binary {
            op,
            lhs,
            rhs,
            span: operation,
        } = operand
        else {
            return (self.scalar(operand) == Some(Scalar::Continuous))
                .then(|| derivative(operand.clone(), span));
        };
        let (lhs, rhs) = match op {
            OpBinary::Add | OpBinary::Sub => (
                Box::new(self.linear_derivative(lhs, span)?),
                Box::new(self.linear_derivative(rhs, span)?),
            ),
            OpBinary::Mul if self.scalar(lhs) == Some(Scalar::Invariant) => {
                (lhs.clone(), Box::new(self.linear_derivative(rhs, span)?))
            }
            OpBinary::Mul if self.scalar(rhs) == Some(Scalar::Invariant) => {
                (Box::new(self.linear_derivative(lhs, span)?), rhs.clone())
            }
            _ => return None,
        };
        Some(Expression::Binary {
            op: op.clone(),
            lhs,
            rhs,
            span: *operation,
        })
    }
}

/// An array constructor, including a collapsed component-array projection
/// such as `mediums.h`, differentiates element by element.
pub(super) fn derivative_of_collapsed(
    operand: Expression,
    span: Span,
    variables: &KnownFlatVars,
) -> Expression {
    match operand {
        Expression::Array {
            elements,
            kind,
            span: array_span,
        } => Expression::Array {
            elements: elements
                .into_iter()
                .map(|element| derivative_of_collapsed(element, span, variables))
                .collect(),
            kind,
            span: array_span,
        },
        Expression::Binary { .. } => variables
            .linear_derivative(&operand, span)
            .unwrap_or_else(|| derivative(operand, span)),
        operand => derivative(operand, span),
    }
}

fn derivative(operand: Expression, span: Span) -> Expression {
    Expression::BuiltinCall {
        function: BuiltinFunction::Der,
        args: vec![operand],
        span,
    }
}
