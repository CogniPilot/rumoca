//! Exact scalar affine decomposition over a closed arithmetic profile.

use std::collections::{BTreeMap, BTreeSet};
use std::rc::Rc;
use std::sync::Arc;

use rumoca_ir_dae as dae;

use super::super::linear_map::MaterializedSources;
use super::super::tensor_expression::{Product, SourceValue, TensorExpression};

#[derive(Clone)]
pub(super) struct AffineExpression {
    pub(super) terms: BTreeMap<u32, TensorExpression>,
    pub(super) offset: TensorExpression,
}

pub(super) struct AffineProof<'dae, 'facts, 'sources> {
    view: dae::DaeView<'dae>,
    sources: &'sources mut MaterializedSources<'dae, 'facts>,
    /// Per expression ordinal: not yet proved (`None`), not affine
    /// (`Some(None)`), or its shared decomposition.
    cache: Vec<Option<Option<Rc<AffineExpression>>>>,
}

impl<'dae, 'facts, 'sources> AffineProof<'dae, 'facts, 'sources> {
    pub(super) fn new(sources: &'sources mut MaterializedSources<'dae, 'facts>) -> Self {
        Self {
            view: sources.view,
            cache: vec![None; sources.view.expression_count()],
            sources,
        }
    }

    pub(super) fn expression(&mut self, root: dae::ExprId<'dae>) -> Option<AffineExpression> {
        let mut pending = vec![(root, false)];
        while let Some((expression, operands_ready)) = pending.pop() {
            if self.cache[expression.index() as usize].is_some() {
                continue;
            }
            let node = self.view.expression(expression).unwrap();
            if !node.value_type().is_scalar() || node.binder_domain().is_some() {
                self.cache[expression.index() as usize] = Some(None);
                continue;
            }
            if !operands_ready {
                pending.push((expression, true));
                match node.operation() {
                    dae::ExpressionOperation::Unary {
                        operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                        operand,
                    } => pending.push((operand, false)),
                    dae::ExpressionOperation::Binary {
                        operator:
                            dae::BinaryOperator::Add
                            | dae::BinaryOperator::Subtract
                            | dae::BinaryOperator::Multiply,
                        lhs,
                        rhs,
                    } => pending.extend([(rhs, false), (lhs, false)]),
                    _ => (),
                }
                continue;
            }
            let value = self
                .operation(expression, node.operation())
                .map(|value| Rc::new(value.shared(expression.index())));
            self.cache[expression.index() as usize] = Some(value);
        }
        self.proved(root)
            .map(|value| AffineExpression::clone(&value))
    }

    /// The decomposition already proved for `expression`, if it is affine.
    /// The walk proves every operand before the expression that reads it, so
    /// a slot read here has always been proved.
    fn proved(&self, expression: dae::ExprId<'dae>) -> Option<Rc<AffineExpression>> {
        let slot = &self.cache[expression.index() as usize];
        debug_assert!(slot.is_some(), "an operand is proved before its reader");
        slot.clone().flatten()
    }

    fn operation(
        &mut self,
        expression: dae::ExprId<'dae>,
        operation: dae::ExpressionOperation<'dae>,
    ) -> Option<AffineExpression> {
        match operation {
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                operand,
            } => {
                let value = self.proved(operand)?;
                if matches!(
                    operation,
                    dae::ExpressionOperation::Unary {
                        operator: dae::UnaryOperator::Negate,
                        ..
                    }
                ) {
                    Some(value.scale(&TensorExpression::Negate(Box::new(TensorExpression::One))))
                } else {
                    Some(AffineExpression::clone(&value))
                }
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs }
                if matches!(
                    operator,
                    dae::BinaryOperator::Add
                        | dae::BinaryOperator::Subtract
                        | dae::BinaryOperator::Multiply
                ) =>
            {
                let lhs = self.proved(lhs)?;
                let rhs = self.proved(rhs)?;
                if lhs.terms.is_empty() && rhs.terms.is_empty() {
                    return Some(constant(expression));
                }
                match operator {
                    dae::BinaryOperator::Multiply if lhs.terms.is_empty() => {
                        Some(rhs.scale(&lhs.offset))
                    }
                    dae::BinaryOperator::Multiply if rhs.terms.is_empty() => {
                        Some(lhs.scale(&rhs.offset))
                    }
                    dae::BinaryOperator::Multiply => None,
                    _ => Some(lhs.sum(operator, &rhs)),
                }
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable))
                if !self.sources.can_materialize(expression.index()) =>
            {
                let declaration = self.view.variable(variable.into())?;
                (declaration.value_type().scalar_type() == dae::ScalarType::Real
                    && declaration.variability() == dae::ExpressionVariability::Continuous)
                    .then(|| AffineExpression {
                        terms: BTreeMap::from([(variable.index(), TensorExpression::One)]),
                        offset: zero(),
                    })
            }
            _ => self
                .sources
                .can_materialize(expression.index())
                .then(|| constant(expression)),
        }
    }
}

/// The variables an [`AffineProof`] decomposition would carry terms for,
/// proved without building their coefficients: `None` where the proof finds
/// the expression not affine, otherwise exactly the keys of its `terms`.
///
/// It walks and consults the sources in the proof's own order, so a proof run
/// after it over the same rows meets only settled materialization answers.
pub(super) struct AffineSupport<'dae, 'facts, 'sources> {
    view: dae::DaeView<'dae>,
    sources: &'sources mut MaterializedSources<'dae, 'facts>,
    cache: Vec<Option<Option<Rc<BTreeSet<u32>>>>>,
}

impl<'dae, 'facts, 'sources> AffineSupport<'dae, 'facts, 'sources> {
    pub(super) fn new(sources: &'sources mut MaterializedSources<'dae, 'facts>) -> Self {
        Self {
            view: sources.view,
            cache: vec![None; sources.view.expression_count()],
            sources,
        }
    }

    /// The affine support of `root`, by the walk [`AffineProof::expression`]
    /// takes.
    pub(super) fn expression(&mut self, root: dae::ExprId<'dae>) -> Option<Rc<BTreeSet<u32>>> {
        let mut pending = vec![(root, false)];
        while let Some((expression, operands_ready)) = pending.pop() {
            if self.cache[expression.index() as usize].is_some() {
                continue;
            }
            let node = self.view.expression(expression).unwrap();
            if !node.value_type().is_scalar() || node.binder_domain().is_some() {
                self.cache[expression.index() as usize] = Some(None);
                continue;
            }
            if !operands_ready {
                pending.push((expression, true));
                match node.operation() {
                    dae::ExpressionOperation::Unary {
                        operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                        operand,
                    } => pending.push((operand, false)),
                    dae::ExpressionOperation::Binary {
                        operator:
                            dae::BinaryOperator::Add
                            | dae::BinaryOperator::Subtract
                            | dae::BinaryOperator::Multiply,
                        lhs,
                        rhs,
                    } => pending.extend([(rhs, false), (lhs, false)]),
                    _ => (),
                }
                continue;
            }
            let value = self.operation(expression, node.operation());
            self.cache[expression.index() as usize] = Some(value);
        }
        self.proved(root)
    }

    fn proved(&self, expression: dae::ExprId<'dae>) -> Option<Rc<BTreeSet<u32>>> {
        let slot = &self.cache[expression.index() as usize];
        debug_assert!(slot.is_some(), "an operand is proved before its reader");
        slot.clone().flatten()
    }

    /// [`AffineProof::operation`]'s cases, keeping only which variables carry
    /// a term: a sum carries both sides' terms, and a product is affine only
    /// when one side has none.
    fn operation(
        &mut self,
        expression: dae::ExprId<'dae>,
        operation: dae::ExpressionOperation<'dae>,
    ) -> Option<Rc<BTreeSet<u32>>> {
        match operation {
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                operand,
            } => self.proved(operand),
            dae::ExpressionOperation::Binary { operator, lhs, rhs }
                if matches!(
                    operator,
                    dae::BinaryOperator::Add
                        | dae::BinaryOperator::Subtract
                        | dae::BinaryOperator::Multiply
                ) =>
            {
                let lhs = self.proved(lhs)?;
                let rhs = self.proved(rhs)?;
                match operator {
                    _ if rhs.is_empty() => Some(lhs),
                    _ if lhs.is_empty() => Some(rhs),
                    dae::BinaryOperator::Multiply => None,
                    _ => Some(Rc::new(lhs.union(&rhs).copied().collect())),
                }
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable))
                if !self.sources.can_materialize(expression.index()) =>
            {
                let declaration = self.view.variable(variable.into())?;
                (declaration.value_type().scalar_type() == dae::ScalarType::Real
                    && declaration.variability() == dae::ExpressionVariability::Continuous)
                    .then(|| Rc::new(BTreeSet::from([variable.index()])))
            }
            _ => self
                .sources
                .can_materialize(expression.index())
                .then(|| Rc::new(BTreeSet::new())),
        }
    }
}

fn constant(expression: dae::ExprId<'_>) -> AffineExpression {
    AffineExpression {
        terms: BTreeMap::new(),
        offset: TensorExpression::Source(SourceValue::model(expression.index())),
    }
}

pub(super) fn zero() -> TensorExpression {
    TensorExpression::Zero(Box::new([]))
}

impl AffineExpression {
    fn shared(self, source: u32) -> Self {
        let share = |variable, value| TensorExpression::Shared {
            source: SourceValue::model(source),
            variable,
            offset: variable.is_none(),
            value: Arc::new(value),
        };
        Self {
            terms: self
                .terms
                .into_iter()
                .map(|(variable, value)| (variable, share(Some(variable), value)))
                .collect(),
            offset: share(None, self.offset),
        }
    }

    fn scale(&self, factor: &TensorExpression) -> Self {
        let product = |value: &TensorExpression| {
            TensorExpression::product(Product::Multiply, factor.clone(), value.clone())
        };
        Self {
            terms: self.terms.iter().map(|(&v, c)| (v, product(c))).collect(),
            offset: product(&self.offset),
        }
    }

    fn sum(&self, operator: dae::BinaryOperator, rhs: &Self) -> Self {
        let mut terms = self.terms.clone();
        for (&variable, coefficient) in &rhs.terms {
            let lhs = terms.remove(&variable).unwrap_or_else(zero);
            terms.insert(
                variable,
                TensorExpression::Sum(operator, Box::new(lhs), Box::new(coefficient.clone())),
            );
        }
        Self {
            terms,
            offset: TensorExpression::Sum(
                operator,
                Box::new(self.offset.clone()),
                Box::new(rhs.offset.clone()),
            ),
        }
    }
}
