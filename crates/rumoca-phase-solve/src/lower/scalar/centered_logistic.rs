//! Recognize a bounded scalar function before AD sees the unbounded
//! exponential in its quotient. No register or value is inspected at run time.

use super::*;
use dae::{BinaryOperator, ExpressionOperation};

impl<'dae> ScalarCompiler<'_, 'dae> {
    /// The argument of `2/(1+exp(x)) - 1 = tanh(-x/2)`. Only the complete
    /// expression admits this identity. In particular an exponential used
    /// elsewhere must keep its own value and derivative.
    pub(super) fn centered_logistic_argument(
        &self,
        quotient: dae::ExprId<'dae>,
        offset: dae::ExprId<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        let ExpressionOperation::Binary {
            operator: BinaryOperator::Divide,
            lhs: numerator,
            rhs: denominator,
        } = self.node(quotient).operation()
        else {
            return None;
        };
        if !self.is_literal(offset, 1) || !self.is_literal(numerator, 2) {
            return None;
        }
        let ExpressionOperation::Binary {
            operator: BinaryOperator::Add,
            lhs,
            rhs,
        } = self.node(denominator).operation()
        else {
            return None;
        };
        let exponential = if self.is_literal(lhs, 1) {
            rhs
        } else if self.is_literal(rhs, 1) {
            lhs
        } else {
            return None;
        };
        let ExpressionOperation::Builtin {
            builtin: dae::PureBuiltin::Exp,
            arguments,
        } = self.node(exponential).operation()
        else {
            return None;
        };
        let argument = arguments.get(0)?;
        let ty = self.node(argument).value_type();
        (ty.is_scalar() && ty.scalar_type() == dae::ScalarType::Real).then_some(argument)
    }

    fn is_literal(&self, id: dae::ExprId<'dae>, value: i32) -> bool {
        match self.node(id).operation() {
            ExpressionOperation::Literal(dae::DaeLiteral::Integer(n)) => *n == i64::from(value),
            ExpressionOperation::Literal(dae::DaeLiteral::Real(n)) => *n == f64::from(value),
            _ => false,
        }
    }
}
