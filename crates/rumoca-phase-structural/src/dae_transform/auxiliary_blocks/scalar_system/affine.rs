//! Postorder proof of the scalar affine residuals admitted by one source.

use std::collections::BTreeMap;
use std::rc::Rc;
use std::sync::Arc;

use rumoca_ir_dae as dae;

use super::super::super::constraints::MaterializedAnchors;
use super::super::linear_map::MaterializedSources;
use super::super::tensor_expression::{Product, SourceValue, TensorExpression};

#[derive(Clone)]
pub(super) struct AffineExpression {
    pub(super) terms: BTreeMap<u32, TensorExpression>,
    pub(super) offset: TensorExpression,
}

/// The keys of the coefficient map, even for terms whose coefficients cancel.
/// Constants and single-coordinate reads need no allocation.
#[derive(Clone)]
enum Terms {
    Empty,
    One(u32),
    Many(Rc<[u32]>),
}

impl Terms {
    fn keys(&self) -> &[u32] {
        match self {
            Self::Empty => &[],
            Self::One(key) => std::slice::from_ref(key),
            Self::Many(keys) => keys,
        }
    }

    fn combine(&self, operator: dae::BinaryOperator, rhs: &Self) -> Option<Self> {
        match (self, rhs) {
            (Self::Empty, _) => Some(rhs.clone()),
            (_, Self::Empty) => Some(self.clone()),
            _ if operator == dae::BinaryOperator::Multiply => None,
            _ if self.keys() == rhs.keys() => Some(self.clone()),
            _ => {
                let mut keys = Vec::with_capacity(self.keys().len() + rhs.keys().len());
                keys.extend_from_slice(self.keys());
                keys.extend_from_slice(rhs.keys());
                keys.sort_unstable();
                keys.dedup();
                Some(Self::Many(keys.into()))
            }
        }
    }
}

#[derive(Clone, Copy)]
enum Operation<'dae> {
    Direct,
    Terminal(Option<u32>),
    Sign(dae::UnaryOperator, dae::ExprId<'dae>),
    Binary(dae::BinaryOperator, dae::ExprId<'dae>, dae::ExprId<'dae>),
}

impl<'dae> Operation<'dae> {
    fn read(view: dae::DaeView<'dae>, id: dae::ExprId<'dae>) -> Option<Self> {
        let node = view.expression(id)?;
        if !node.value_type().is_scalar() || node.binder_domain().is_some() {
            return None;
        }
        Some(match node.operation() {
            dae::ExpressionOperation::Unary {
                operator: operator @ (dae::UnaryOperator::Plus | dae::UnaryOperator::Negate),
                operand,
            } => Self::Sign(operator, operand),
            dae::ExpressionOperation::Binary {
                operator:
                    operator @ (dae::BinaryOperator::Add
                    | dae::BinaryOperator::Subtract
                    | dae::BinaryOperator::Multiply),
                lhs,
                rhs,
            } => Self::Binary(operator, lhs, rhs),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
                let declaration = view.variable(variable.into())?;
                Self::Terminal(
                    (declaration.value_type().scalar_type() == dae::ScalarType::Real
                        && declaration.variability() == dae::ExpressionVariability::Continuous)
                        .then_some(variable.index()),
                )
            }
            operation if MaterializedAnchors::direct_value(&operation, |_| {}) => Self::Direct,
            _ => Self::Terminal(None),
        })
    }

    fn operands(self, mut mark: impl FnMut(dae::ExprId<'dae>)) {
        match self {
            Self::Direct | Self::Terminal(_) => (),
            Self::Sign(_, value) => mark(value),
            Self::Binary(_, lhs, rhs) => {
                mark(rhs);
                mark(lhs);
            }
        }
    }

    fn support(self, earlier: &[Option<Terms>], materialized: bool) -> Option<Terms> {
        let read = |id: dae::ExprId<'_>| earlier[id.index() as usize].as_ref();
        match self {
            Self::Direct => Some(Terms::Empty),
            Self::Terminal(_) if materialized => Some(Terms::Empty),
            Self::Terminal(variable) => variable.map(Terms::One),
            Self::Sign(_, operand) => read(operand).cloned(),
            Self::Binary(operator, lhs, rhs) => read(lhs)?.combine(operator, read(rhs)?),
        }
    }
}

struct Step<'dae> {
    id: dae::ExprId<'dae>,
    operation: Operation<'dae>,
}

/// One dependency order for all residuals in the immutable source. A repeated
/// pass can change the materialization of a terminal, never the order, shapes,
/// or operation of any node.
pub(super) struct AffinePlan<'dae> {
    steps: Vec<Step<'dae>>,
    supports: Vec<Option<Terms>>,
}

impl<'dae> AffinePlan<'dae> {
    pub(super) fn new(view: dae::DaeView<'dae>, roots: &[dae::ExprId<'dae>]) -> Self {
        let mut steps = Vec::new();
        let mut done = vec![false; view.expression_count()];
        let mut pending: Vec<_> = roots.iter().rev().map(|&root| (root, None)).collect();
        while let Some((id, ready)) = pending.pop() {
            let slot = &mut done[id.index() as usize];
            if *slot {
                continue;
            }
            if let Some(operation) = ready {
                steps.push(Step { id, operation });
                *slot = true;
            } else if let Some(operation) = Operation::read(view, id) {
                pending.push((id, Some(operation)));
                operation.operands(|operand| pending.push((operand, None)));
            } else {
                *slot = true;
            }
        }
        Self {
            steps,
            supports: vec![None; view.expression_count()],
        }
    }

    pub(super) fn refresh(&mut self, sources: &mut MaterializedSources<'dae, '_>) {
        let mut changed = vec![false; self.supports.len()];
        for &Step { id, operation } in &self.steps {
            let index = id.index() as usize;
            let terminal = matches!(operation, Operation::Terminal(_));
            let mut affected = terminal || matches!(operation, Operation::Direct);
            operation.operands(|operand| affected |= changed[operand.index() as usize]);
            if !affected {
                continue;
            }
            let materialized = terminal && sources.value_anchors(id.index()).is_some();
            let value = operation.support(&self.supports, materialized);
            changed[index] =
                value.as_ref().map(Terms::keys) != self.supports[index].as_ref().map(Terms::keys);
            self.supports[index] = value;
        }
    }

    pub(super) fn support(&self, id: dae::ExprId<'dae>) -> Option<&[u32]> {
        self.supports[id.index() as usize].as_ref().map(Terms::keys)
    }

    /// Only the dependencies of the selected square blocks need coefficients.
    pub(super) fn coefficients(
        &self,
        roots: impl Iterator<Item = dae::ExprId<'dae>>,
    ) -> Vec<Option<Box<AffineExpression>>> {
        let mut needed = vec![false; self.supports.len()];
        for root in roots {
            needed[root.index() as usize] = true;
        }
        for step in self.steps.iter().rev() {
            if needed[step.id.index() as usize] {
                step.operation
                    .operands(|operand| needed[operand.index() as usize] = true);
            }
        }
        let mut values = vec![None; self.supports.len()];
        for step in &self.steps {
            let index = step.id.index() as usize;
            if !needed[index] {
                continue;
            }
            if let Some(value) = step.decompose(&values, self.support(step.id)) {
                debug_assert!(
                    self.support(step.id)
                        .is_some_and(|terms| terms.iter().eq(value.terms.keys()))
                );
                values[index] = Some(Box::new(value.shared(step.id.index())));
            }
        }
        values
    }
}

impl Step<'_> {
    fn decompose(
        &self,
        earlier: &[Option<Box<AffineExpression>>],
        support: Option<&[u32]>,
    ) -> Option<AffineExpression> {
        let read = |id: dae::ExprId<'_>| earlier[id.index() as usize].as_deref();
        let support = support?;
        match self.operation {
            Operation::Direct | Operation::Terminal(_) => match support {
                [] => Some(constant(self.id)),
                &[variable] => Some(AffineExpression {
                    terms: BTreeMap::from([(variable, TensorExpression::One)]),
                    offset: zero(),
                }),
                _ => None,
            },
            Operation::Sign(dae::UnaryOperator::Negate, operand) => Some(
                read(operand)?.scale(&TensorExpression::Negate(Box::new(TensorExpression::One))),
            ),
            Operation::Sign(_, operand) => read(operand).cloned(),
            Operation::Binary(operator, lhs, rhs) => {
                let lhs = read(lhs)?;
                let rhs = read(rhs)?;
                if lhs.terms.is_empty() && rhs.terms.is_empty() {
                    return Some(constant(self.id));
                }
                match operator {
                    dae::BinaryOperator::Multiply if lhs.terms.is_empty() => {
                        Some(rhs.scale(&lhs.offset))
                    }
                    dae::BinaryOperator::Multiply => Some(lhs.scale(&rhs.offset)),
                    _ => Some(lhs.sum(operator, rhs)),
                }
            }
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

#[cfg(test)]
mod tests;
