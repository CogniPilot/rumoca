//! Start guesses on exact signed coordinate equalities (MLS §8.6.2).
//! The same source scalars can be formal coordinates during state selection
//! and Y slots during initialization. Neither layout defines the equality.

use super::{HashMap, dae, single_index_scalar};
use rumoca_phase_structural::equation_sides;

type Member<'dae> = (dae::VariableId<'dae>, usize);

/// A conflicting class has no common guess. A start remains only a guess
/// and cannot remove or add an initialization equation.
pub(crate) fn guesses<'dae>(
    view: dae::DaeView<'dae>,
    overrides: &HashMap<String, f64>,
    initial: impl Fn(dae::VariableView<'dae>, usize) -> Option<f64>,
) -> Vec<(dae::VariableView<'dae>, usize, f64)> {
    let classes = SignedUnionFind::collect(view);
    let mut anchors = vec![None; classes.members.len()];
    for (index, &(id, scalar)) in classes.members.iter().enumerate() {
        let (root, sign) = classes.find(index);
        if classes.size[root] == 1 {
            continue;
        }
        if let Some(variable) = view.variable(id)
            && let Some(priority) = priority(variable, scalar, overrides)
            && let Some(value) = initial(variable, scalar).filter(|value| value.is_finite())
        {
            merge_alias_anchor(&mut anchors[root], value * sign, priority);
        }
    }
    classes
        .members
        .iter()
        .enumerate()
        .filter_map(|(index, &(id, scalar))| {
            let (root, sign) = classes.find(index);
            let anchor = anchors[root].filter(|anchor| !anchor.conflicting)?;
            Some((view.variable(id)?, scalar, sign * anchor.value))
        })
        .collect()
}

fn priority(
    variable: dae::VariableView<'_>,
    scalar: usize,
    overrides: &HashMap<String, f64>,
) -> Option<AliasStartPriority> {
    if variable.fixed_scalar(scalar) == Some(true) {
        return Some(AliasStartPriority::Fixed);
    }
    if !overrides.is_empty()
        && variable
            .scalar_name(scalar)
            .is_some_and(|name| overrides.contains_key(&name))
    {
        return Some(AliasStartPriority::Override);
    }
    variable
        .start_confidence(scalar)
        .map(AliasStartPriority::Guess)
}

/// Agreement tolerance for starts at the same priority.
const ALIAS_START_EPS: f64 = 1.0e-9;

/// Strongest first, as for `StartConfidence` itself.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum AliasStartPriority {
    Fixed,
    Override,
    Guess(rumoca_core::StartConfidence),
}

#[derive(Clone, Copy)]
struct AliasAnchor {
    priority: AliasStartPriority,
    value: f64,
    conflicting: bool,
}

/// Disjoint-set forest over source scalars that records the sign relating each
/// member to its root: `y[i] = sign(i) * y[root(i)]`.
///
/// Union by size bounds tree height to `log2(n)`, so `find` stays cheap without
/// path compression and needs no interior mutability.
#[derive(Default)]
struct SignedUnionFind<'dae> {
    members: indexmap::IndexSet<Member<'dae>>,
    parent: Vec<usize>,
    sign: Vec<f64>,
    size: Vec<usize>,
}

impl<'dae> SignedUnionFind<'dae> {
    fn collect(view: dae::DaeView<'dae>) -> Self {
        let mut classes = Self::default();
        for owner in view.continuous_owners() {
            classes.collect_owner(view, owner);
        }
        classes
    }

    fn collect_owner(&mut self, view: dae::DaeView<'dae>, owner: dae::ContinuousOwnerView<'dae>) {
        match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                union_alias_equation(view, equation.residual(), self);
            }
            dae::ContinuousOwnerView::Structured { family, .. } => {
                for body in family.bodies().iter() {
                    union_alias_equation(view, body, self);
                }
            }
        }
    }

    fn intern(&mut self, member: Member<'dae>) -> usize {
        let (index, inserted) = self.members.insert_full(member);
        if inserted {
            self.parent.push(index);
            self.sign.push(1.);
            self.size.push(1);
        }
        index
    }

    fn find(&self, mut node: usize) -> (usize, f64) {
        let mut sign = 1.0;
        while self.parent[node] != node {
            sign *= self.sign[node];
            node = self.parent[node];
        }
        (node, sign)
    }

    /// Record `y[a] = relation * y[b]` with `relation` either `+1` or `-1`.
    fn union(&mut self, a: Member<'dae>, b: Member<'dae>, relation: f64) {
        let a = self.intern(a);
        let b = self.intern(b);
        let (root_a, sign_a) = self.find(a);
        let (root_b, sign_b) = self.find(b);
        if root_a == root_b {
            return;
        }
        // y[a] = relation * y[b], y[a] = sign_a * y[root_a], y[b] = sign_b * y[root_b]
        // give y[root_a] = relation * sign_a * sign_b * y[root_b] (signs are +-1).
        let root_relation = relation * sign_a * sign_b;
        if self.size[root_a] < self.size[root_b] {
            self.parent[root_a] = root_b;
            self.sign[root_a] = root_relation;
            self.size[root_b] += self.size[root_a];
        } else {
            self.parent[root_b] = root_a;
            self.sign[root_b] = root_relation;
            self.size[root_a] += self.size[root_b];
        }
    }
}

fn merge_alias_anchor(anchor: &mut Option<AliasAnchor>, value: f64, priority: AliasStartPriority) {
    if let Some(existing) = anchor
        && existing.priority <= priority
    {
        if existing.priority == priority && (existing.value - value).abs() > ALIAS_START_EPS {
            existing.conflicting = true;
        }
        return;
    }
    *anchor = Some(AliasAnchor {
        priority,
        value,
        conflicting: false,
    });
}

/// Union the aligned scalar members of an exact equality residual `a - b = 0`.
///
/// Only exact `+-` coordinate equalities count: both sides must expand to the
/// same number of scalar coordinate reads. A residual that reads a coordinate
/// through arithmetic, a displacement, or a call is not a plain alias and joins
/// no class here.
fn union_alias_equation<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    classes: &mut SignedUnionFind<'dae>,
) {
    let Some((lhs, rhs)) = equation_sides(view, residual) else {
        return;
    };
    let (Some(lhs_terms), Some(rhs_terms)) = (
        alias_scalar_terms(view, lhs, 1.0),
        alias_scalar_terms(view, rhs, 1.0),
    ) else {
        return;
    };
    if lhs_terms.len() != rhs_terms.len() {
        return;
    }
    for ((lhs_sign, lhs_index), (rhs_sign, rhs_index)) in lhs_terms.into_iter().zip(rhs_terms) {
        classes.union(lhs_index, rhs_index, lhs_sign * rhs_sign);
    }
}

/// Expand one side of an alias equality into its aligned scalar coordinate
/// reads, each as a sign and a source member. Any operand that is not
/// a signed coordinate, a single constant-index element, or an array of those
/// disqualifies the whole side.
fn alias_scalar_terms<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    sign: f64,
) -> Option<Vec<(f64, Member<'dae>)>> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Plus,
            operand,
        } => alias_scalar_terms(view, operand, sign),
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Negate,
            operand,
        } => alias_scalar_terms(view, operand, -sign),
        dae::ExpressionOperation::Coordinate(coordinate) => {
            let variable_id = value_coordinate_variable(view, expression, coordinate)?;
            let variable = view
                .variable(variable_id)
                .filter(|v| !v.value_type().is_record())?;
            Some(
                (0..variable.scalar_count())
                    .map(|scalar| (sign, (variable_id, scalar)))
                    .collect(),
            )
        }
        dae::ExpressionOperation::Index { base, subscripts } => {
            let dae::ExpressionOperation::Coordinate(coordinate) =
                view.expression(base)?.operation()
            else {
                return None;
            };
            let variable_id = value_coordinate_variable(view, base, coordinate)?;
            let variable = view
                .variable(variable_id)
                .filter(|v| !v.value_type().is_record())?;
            let scalar = single_index_scalar(view, subscripts, variable.scalar_count())?;
            Some(vec![(sign, (variable_id, scalar))])
        }
        dae::ExpressionOperation::Array(operands) => {
            let mut terms = Vec::new();
            for operand in operands.iter() {
                terms.extend(alias_scalar_terms(view, operand, sign)?);
            }
            Some(terms)
        }
        _ => None,
    }
}

/// The variable behind a coordinate read that stores its own value, or `None`
/// for reads that do not: a `der(x)` coordinate shares the raw index of `x` yet
/// holds the derivative, not the value, so treating it as an alias of `x` would
/// merge a coordinate with its own rate. Only state and algebraic value reads
/// name the slot that carries the value an alias equality equates.
fn value_coordinate_variable<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    coordinate: dae::CoordinateView<'dae>,
) -> Option<dae::VariableId<'dae>> {
    match coordinate {
        dae::CoordinateView::State(_) | dae::CoordinateView::Algebraic(_) => {
            view.expression(expression)?.variable_coordinate()
        }
        _ => None,
    }
}
