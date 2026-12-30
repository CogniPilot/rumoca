//! A structural lower bound on the residue a direct-state demotion leaves.
//!
//! Demoting state `x` with exact definition `x = rhs` (no retained manifold)
//! rewrites only the continuous owners that reference `x`: each `der(x)`
//! becomes the derivative of `rhs`, and each value of `x` stays, now as an
//! algebraic unknown. The unknown catalog is the dense variable order, so
//! `x`'s columns keep their positions (its derivative scalars before, its
//! value scalars after) and the column count is unchanged; the equation rows
//! are unchanged too. Every other owner keeps its exact rows, which the
//! incremental incidence already relies on.
//!
//! A definition that holds only up to a constant, `x = rhs + c`, is rebuilt
//! in the same way. With no retained manifold the rebuild reads a definition
//! only to differentiate it, in one arm for both kinds, and never substitutes
//! the value of `x`; the constant has no derivative. The rebuilt system is
//! therefore the one an exact `x = rhs` gives, and everything below, which
//! is about the rows of that system, holds for both.
//!
//! The derivative of `rhs` reads a closure of columns that `DerivativeClosure`
//! collects by following the path the differentiator takes: the values of the
//! non-state coordinates read outside a linear position (a sum, a sign, an
//! array element, or a product or quotient with a parameter-only factor); a
//! state's derivative, or the coordinates its explicit derivative definition
//! reads, which a first derivative rebuilds as written; and for an algebraic
//! the leaves of its component definition, else the state anchor the demotion
//! selects for its equality class, else the closure of its causal definition.
//! A component definition is an array defined element by element, or a scalar
//! isolated from one component of an array equation: the differentiator
//! builds its derivative from the derivatives of the definition's leaves and
//! from literals, so no leaf's value is a coefficient and nothing else of
//! the model is read. A call with a supplied derivative reads
//! its arguments' values and the derivatives of its tangent inputs only; an
//! index the differentiator projects onto an element also follows that
//! element. A function body reads no model coordinate, so a record field
//! projected from a call reads the model only through the call's arguments.
//! Paths the closure does not follow (a
//! derivative read, a field projected from a coordinate, or an auxiliary
//! block) leave the candidate unbounded. So a
//! touched row after the demotion is contained in its prior row without `x`'s
//! columns, plus `x`'s columns, plus, when it read `der(x)`, the closure. A
//! maximum matching on these superset rows is at least the true one, so its
//! residue `E + U - 2M` is a lower bound on the rebuilt system's residue: when
//! the bound is not below the current residue, the demotion cannot reduce it.
//!
//! A first-order holonomic replacement is bounded the same way: it rewrites
//! only its owner's rows, which read the derivative of the residual (or of a
//! lifted algebraic's value) through the proof's own equality anchors, so the
//! closure is collected with those anchors and added to the replaced rows.
//!
//! A holonomic replacement of any order is also bounded without following a
//! derivative at all, when its owner's rows lie outside the over-determined
//! part: the rows reachable by alternating paths from the rows a maximum
//! matching leaves unmatched (the same set for every maximum matching). That
//! part's rows outnumber the columns they read by exactly the unmatched row
//! count. None of its rows is replaced, and every other kept row is a subset
//! of its base row, so its rows read no new column and that deficiency cannot
//! shrink. With the row and column counts fixed, a maximum matching of the
//! replaced system is then no larger than the base one, whatever the replaced
//! rows read, and the residue cannot fall.

mod sortability;
#[cfg(test)]
mod tests;

use rumoca_ir_dae as dae;

use super::demotion_bounds::DemotionRowBounds;
use super::source::ReductionSource;
use super::{
    AttemptOutcome, DirectIdentity, DirectStateConstraint, Identity, Lane, ManifoldConstraint,
    ReductionEvent, ReductionObserver, StateDefinition,
};
use crate::incidence::ReusableIncidence;
use crate::incidence::rows::{IncidenceRows, IncidenceRowsBuilder};
use crate::matching::{MaximumMatching, grow_maximum_matching};

/// The residue bound of one round's demotion candidates.
pub(super) struct DemotionScreen<'a> {
    base: &'a ReusableIncidence,
    bounds: &'a DemotionRowBounds,
    /// A maximum matching of the base rows, built on the first bound.
    base_matching: std::cell::OnceCell<MaximumMatching>,
    /// The base rows and columns of the over-determined part; `None` if the
    /// matching it was searched from proved not maximum.
    overdetermined: std::cell::OnceCell<Option<OverdeterminedPart>>,
    /// Columns from which an alternating path reaches an unmatched column.
    underdetermined: std::cell::OnceCell<Option<Vec<bool>>>,
}

impl<'a> DemotionScreen<'a> {
    pub(super) const fn new(base: &'a ReusableIncidence, bounds: &'a DemotionRowBounds) -> Self {
        Self {
            base,
            bounds,
            base_matching: std::cell::OnceCell::new(),
            overdetermined: std::cell::OnceCell::new(),
            underdetermined: std::cell::OnceCell::new(),
        }
    }

    /// The residue lower bound of demoting `candidate`, when the bound
    /// applies: an expression definition, exact or up to a constant, whose
    /// derivative closure is followed completely, and a state with unknown
    /// columns.
    pub(super) fn residue_bound(
        &self,
        view: dae::DaeView<'_>,
        facts: &super::constraints::DifferentiationFacts,
        candidate: &DirectStateConstraint,
    ) -> Option<usize> {
        let (StateDefinition::Expression(rhs) | StateDefinition::DerivativeExpression(rhs)) =
            candidate.rhs
        else {
            return None;
        };
        let state_columns = self.bounds.columns(candidate.state)?;
        let rhs = view.expression_id(rhs as usize)?;
        let mut derivative_columns = DerivativeClosure {
            view,
            facts,
            bounds: self.bounds,
            // A demotion rebuild keeps the rebuilder's default layer.
            anchors: (Default::default(), Some(candidate.state)),
            columns: Vec::new(),
            algebraics: std::collections::BTreeSet::new(),
            pending: vec![rhs],
            rates: Vec::new(),
        }
        .collect()?;
        derivative_columns.sort_unstable();
        derivative_columns.dedup();
        let touched = self.bounds.owners(candidate.state);
        let n_eq = self.base.rows().len();
        // An array coordinate adds its whole column range to every
        // derivative row, so a wide closure over a wide state could make the
        // superset quadratic in the array extent. The bound is then skipped
        // (the candidate is simply rebuilt), keeping it linear in the base
        // incidence.
        let derivative_rows = touched
            .iter()
            .filter_map(|&owner| self.base.owner_rows(owner))
            .flatten()
            .filter(|&row| {
                self.base
                    .rows()
                    .row(row)
                    .iter()
                    .any(|column| state_columns.contains(column))
            })
            .count();
        if derivative_rows.saturating_mul(derivative_columns.len())
            > self.base.rows().entry_count().max(n_eq)
        {
            return None;
        }
        if state_columns.len() == 1
            && let Some(bound) = self.scalar_demotion_residue(
                touched,
                state_columns.start,
                derivative_rows,
                &derivative_columns,
            )
        {
            return Some(bound);
        }
        let mut rows = IncidenceRowsBuilder::with_row_capacity(n_eq);
        let mut owner = 0;
        let mut owner_end = self.base.owner_rows(0).map_or(n_eq, |range| range.end);
        for row in 0..n_eq {
            while row >= owner_end {
                owner += 1;
                owner_end = self.base.owner_rows(owner).map_or(n_eq, |range| range.end);
            }
            let columns = self.base.rows().row(row);
            if touched.binary_search(&owner).is_err() {
                rows.push_canonical_row(columns);
                continue;
            }
            let read_derivative = columns.iter().any(|column| state_columns.contains(column));
            rows.push_unsorted(
                columns
                    .iter()
                    .copied()
                    .filter(|column| !state_columns.contains(column))
                    .chain(state_columns.clone())
                    .chain(
                        read_derivative
                            .then(|| derivative_columns.iter().copied())
                            .into_iter()
                            .flatten(),
                    ),
            );
        }
        Some(self.superset_residue(&rows.finish()))
    }

    /// In the scalar superset every touched row gains column x and every
    /// original reader of x gains the closure. An augmenting path must first
    /// reach a touched row, then leave the new edges through x or a closure
    /// column that can reach a free column. This also suffices. If x is
    /// matched, its partner is a reader and can go to any closure column.
    ///
    /// Unless x was already reachable, the first new edge must enter x.
    /// Otherwise x cannot reach a free column in the base, so the last new
    /// edge must go from a reader to a viable closure column. One reader or
    /// one viable exit then limits the gain to one disjoint augmenting path.
    /// Leave larger possible gains to the full matching.
    fn scalar_demotion_residue(
        &self,
        touched: &[usize],
        state: usize,
        derivative_rows: usize,
        closure: &[usize],
    ) -> Option<usize> {
        let reached = self.overdetermined_part()?;
        let residue = self.base_residue();
        let mut touched_rows = touched
            .iter()
            .flat_map(|&owner| self.base.owner_rows(owner))
            .flatten();
        if !touched_rows.any(|row| reached.rows[row]) {
            return Some(residue);
        }
        let exits = self.underdetermined_columns()?;
        if exits[state] {
            return residue.checked_sub(2);
        }
        let mut viable = closure.iter().filter(|&&column| exits[column]);
        if viable.next().is_none() {
            return Some(residue);
        }
        if reached.columns[state] && derivative_rows > 1 && viable.next().is_some() {
            return None;
        }
        residue.checked_sub(2)
    }

    /// The residue lower bound of replacing holonomic `constraint` by its first
    /// derivative, when the bound applies: a first-order proof that is not a
    /// component constraint, whose derivative closure is followed completely.
    ///
    /// The replacement keeps its owner's shape and the promotion of a lifted
    /// algebraic keeps its columns (see `holonomic_cannot_sort`), so the rows
    /// and columns are unchanged and only the replaced owner's rows differ:
    /// they read the derivative the rebuild forms, which the closure contains,
    /// and for a lifted algebraic its own derivative, which is its column. A
    /// reader of the promoted algebraic loses that column, so its prior row is
    /// a superset. A second-order proof differentiates once more, past what
    /// the closure follows, so it is left unbounded.
    pub(super) fn holonomic_residue_bound(
        &self,
        view: dae::DaeView<'_>,
        facts: &super::constraints::DifferentiationFacts,
        constraint: &super::HolonomicConstraint,
    ) -> Option<usize> {
        if let Some(bound) = self.outside_overdetermined_bound(constraint.owner_ordinal) {
            return Some(bound);
        }
        let proof = &constraint.proof;
        if proof.maximum_order != 1 || proof.component.is_some() {
            return None;
        }
        if let Some(lifted) = constraint.lifted_algebraic
            && self.owner_matches_lift(constraint.owner_ordinal, lifted)
        {
            return Some(self.base_residue());
        }
        // The expressions the rebuild differentiates: the residual, or for a
        // lifted value its source nodes (its sums only combine them). Both
        // are followed, so the closure contains whichever the rebuild reads.
        let lifted_sources = proof
            .lifted_value
            .as_deref()
            .map_or(&[][..], |value| value.nodes());
        let pending = std::iter::once(proof.residual)
            .chain(lifted_sources.iter().filter_map(|node| match node {
                super::constraints::lifted_values::ValueNode::Source(source) => Some(*source),
                super::constraints::lifted_values::ValueNode::Sum { .. } => None,
            }))
            .map(|expression| view.expression_id(expression as usize))
            .collect::<Option<Vec<_>>>()?;
        let mut derivative_columns = DerivativeClosure {
            view,
            facts,
            bounds: self.bounds,
            anchors: (proof.derivative_anchors, None),
            columns: Vec::new(),
            algebraics: std::collections::BTreeSet::new(),
            pending,
            rates: Vec::new(),
        }
        .collect()?;
        if let Some(lifted) = constraint.lifted_algebraic {
            derivative_columns.extend(self.bounds.columns(lifted)?);
        }
        derivative_columns.sort_unstable();
        derivative_columns.dedup();
        let replaced = self.base.owner_rows(constraint.owner_ordinal)?;
        let n_eq = self.base.rows().len();
        // As for a demotion, a wide closure over a wide owner is left
        // unbounded, keeping the superset linear in the base incidence.
        if replaced.len().saturating_mul(derivative_columns.len())
            > self.base.rows().entry_count().max(n_eq)
        {
            return None;
        }
        if replaced.len() == 1 {
            return self.single_row_residue(replaced.start, &derivative_columns);
        }
        let mut rows = IncidenceRowsBuilder::with_row_capacity(n_eq);
        for row in 0..n_eq {
            let columns = self.base.rows().row(row);
            if replaced.contains(&row) {
                rows.push_unsorted(columns.iter().chain(&derivative_columns).copied());
            } else {
                rows.push_canonical_row(columns);
            }
        }
        Some(self.superset_residue(&rows.finish()))
    }

    /// Every new edge leaves the same row, so at most one augmenting
    /// path can use one. Its prefix and suffix are paths in the base.
    fn single_row_residue(&self, row: usize, additions: &[usize]) -> Option<usize> {
        let residue = self.base_residue();
        if self.overdetermined_part()?.rows[row] {
            let exits = self.underdetermined_columns()?;
            if additions.iter().any(|&column| exits[column]) {
                return residue.checked_sub(2);
            }
        }
        Some(residue)
    }

    /// A sufficient matching for the original owner, in scalar order.
    /// Promotion turns every other read of the algebraic into a known state
    /// value. Only the replacement can read its new derivative. Thus any
    /// rebuilt matching restricted to the other rows uses none of these
    /// columns and remains valid in the source. Add the pairs below to match
    /// every original owner row, proving that the rebuild cannot gain a pair.
    fn owner_matches_lift(&self, owner: usize, lifted: u32) -> bool {
        let (Some(rows), Some(columns)) =
            (self.base.owner_rows(owner), self.bounds.columns(lifted))
        else {
            return false;
        };
        rows.len() == columns.len()
            && rows
                .zip(columns)
                .all(|(row, column)| self.base.rows().row(row).binary_search(&column).is_ok())
    }

    /// The base residue, when every row of `owner` lies outside the
    /// over-determined part: no replacement of those rows can lower it (see
    /// the module documentation).
    pub(super) fn outside_overdetermined_bound(&self, owner: usize) -> Option<usize> {
        let overdetermined = &self.overdetermined_part()?.rows;
        if !self.base.owner_rows(owner)?.all(|row| !overdetermined[row]) {
            return None;
        }
        Some(self.base_residue())
    }

    fn base_residue(&self) -> usize {
        self.base_matching().residue()
    }

    /// The variables with an unknown column in the over-determined part.
    pub(super) fn overdetermined_variables(&self) -> Option<std::collections::HashSet<u32>> {
        let columns = &self.overdetermined_part()?.columns;
        Some(self.bounds.variables_with_columns(columns))
    }

    /// The over-determined part of the base rows, searched once.
    fn overdetermined_part(&self) -> Option<&OverdeterminedPart> {
        self.overdetermined
            .get_or_init(|| {
                let matching = self.base_matching();
                let part =
                    overdetermined_part(self.base.rows(), matching.by_row(), matching.by_column());
                debug_assert!(part.is_some(), "the base matching is maximum");
                part
            })
            .as_ref()
    }

    /// Run the same search from unmatched columns in the transposed
    /// graph. Only the terminal flags live past this first query.
    fn underdetermined_columns(&self) -> Option<&[bool]> {
        self.underdetermined
            .get_or_init(|| {
                let matching = self.base_matching();
                let rows = self.base.rows().transpose(matching.by_column().len());
                let part = overdetermined_part(&rows, matching.by_column(), matching.by_row());
                debug_assert!(part.is_some(), "the transposed matching is maximum");
                part.map(|part| part.rows)
            })
            .as_deref()
    }

    /// A maximum matching of the base rows, built once.
    fn base_matching(&self) -> &MaximumMatching {
        self.base_matching.get_or_init(|| {
            let rows = self.base.rows();
            grow_maximum_matching(self.bounds.unknown_count(), rows, vec![None; rows.len()])
        })
    }

    /// Every superset row contains its base row, so the base system's
    /// maximum matching stays valid and only grows by augmentation.
    fn superset_residue(&self, rows: &IncidenceRows) -> usize {
        let seed = self.base_matching().by_row().to_vec();
        grow_maximum_matching(self.bounds.unknown_count(), rows, seed).residue()
    }
}

/// The unknown columns reading `node` as a value shows: none for a state,
/// whose value is known, and its own columns for any other coordinate. The
/// demoted state's value becomes unknown, but every row the closure reaches
/// already carries the demoted state's columns.
fn value_columns(
    bounds: &DemotionRowBounds,
    node: dae::ExpressionView<'_>,
) -> Option<std::ops::Range<usize>> {
    if matches!(
        node.operation(),
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(_))
    ) {
        return None;
    }
    bounds.columns(node.variable_coordinate()?.index())
}

/// Whether differentiating `node` can read columns outside its subexpression:
/// a derivative (whose definition is followed), or a record field projected
/// from a coordinate (whose component definitions are followed).
fn reads_unprojected_columns<'dae>(
    view: dae::DaeView<'dae>,
    node: dae::ExpressionView<'dae>,
) -> bool {
    match node.operation() {
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Derivative(_)) => true,
        dae::ExpressionOperation::Field { mut base, .. } => loop {
            match view.expression(base).map(|base| base.operation()) {
                Some(dae::ExpressionOperation::Field { base: inner, .. }) => base = inner,
                Some(dae::ExpressionOperation::Coordinate(_)) | None => break true,
                Some(_) => break false,
            }
        },
        _ => false,
    }
}

/// The unknown columns the derivative of a demotion's definition can read,
/// following every path the differentiator can take, or `None` when a path
/// reads columns this closure does not follow.
///
/// Per coordinate, differentiating reads nothing for a parameter or time; for
/// a state, its derivative, or the coordinates its explicit derivative
/// definition reads; for an algebraic, its auxiliary block (not followed),
/// else the derivatives of its component definition's leaves, else the state
/// anchor the rebuild selects for its equality class (a demotion's, or a
/// holonomic proof's), else the derivative of its causal definition. A value
/// appears only where the chain
/// rule keeps it as a coefficient. A derivative read or a record field
/// projected from a coordinate is not followed.
struct DerivativeClosure<'a, 'dae> {
    view: dae::DaeView<'dae>,
    facts: &'a super::constraints::DifferentiationFacts,
    bounds: &'a DemotionRowBounds,
    /// The layer and demoted state the rebuild differentiates with, which
    /// select each algebraic's anchor as `reconstruction_anchor` does.
    anchors: (super::equalities::DerivativeAnchors, Option<u32>),
    columns: Vec<usize>,
    /// Algebraics already followed.
    algebraics: std::collections::BTreeSet<u32>,
    /// Expressions whose derivative is still to be followed.
    pending: Vec<dae::ExprId<'dae>>,
    /// Explicit derivative definitions, read as values.
    rates: Vec<dae::ExprId<'dae>>,
}

impl<'dae> DerivativeClosure<'_, 'dae> {
    fn collect(mut self) -> Option<Vec<usize>> {
        while let Some(expression) = self.pending.pop() {
            self.differentiate(expression)?;
        }
        // A first derivative rebuilds an explicit derivative definition as
        // written, so it reads exactly its own coordinates' columns.
        let (bounds, columns) = (self.bounds, &mut self.columns);
        dae::ExpressionTraversal::new().visit_pruned(self.view, self.rates, |_, node| {
            columns.extend(value_columns(bounds, node).into_iter().flatten());
            true
        });
        Some(self.columns)
    }

    /// Follow the derivative of `expression`. A subexpression in a linear
    /// position (a sum, a difference, a sign, an array element, or a product
    /// or quotient with a parameter-only factor or divisor) contributes only
    /// its derivative; at any other operation the subexpression's values
    /// appear as the chain rule's coefficients and the operands the
    /// differentiator reaches are followed.
    fn differentiate(&mut self, expression: dae::ExprId<'dae>) -> Option<()> {
        let mut stack = vec![expression];
        while let Some(expression) = stack.pop() {
            let node = self.view.expression(expression)?;
            match node.operation() {
                dae::ExpressionOperation::Literal(_) => {}
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Derivative(_)) => {
                    return None;
                }
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(state)) => {
                    self.state(state.index());
                }
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(algebraic)) => {
                    self.algebraic(algebraic)?;
                }
                dae::ExpressionOperation::Coordinate(_) => {}
                dae::ExpressionOperation::Unary {
                    operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                    operand,
                } => stack.push(operand),
                dae::ExpressionOperation::Binary {
                    operator:
                        dae::BinaryOperator::Add
                        | dae::BinaryOperator::Subtract
                        | dae::BinaryOperator::ElementwiseAdd
                        | dae::BinaryOperator::ElementwiseSubtract,
                    lhs,
                    rhs,
                } => stack.extend([lhs, rhs]),
                dae::ExpressionOperation::Binary {
                    operator:
                        dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply,
                    lhs,
                    rhs,
                } if self.reads_parameters_only(lhs) => stack.push(rhs),
                dae::ExpressionOperation::Binary {
                    operator:
                        dae::BinaryOperator::Multiply
                        | dae::BinaryOperator::ElementwiseMultiply
                        | dae::BinaryOperator::Divide
                        | dae::BinaryOperator::ElementwiseDivide,
                    lhs,
                    rhs,
                } if self.reads_parameters_only(rhs) => stack.push(lhs),
                dae::ExpressionOperation::Array(elements) => stack.extend(elements.iter()),
                dae::ExpressionOperation::Field { .. } => {
                    self.differentiate_coefficients(expression)?;
                }
                operation => {
                    self.read_values(expression);
                    stack.extend(self.derivative_operands(expression, &operation));
                }
            }
        }
        Some(())
    }

    /// The operands whose derivatives the chain rule reads at a nonlinear
    /// `expression`. A call with a supplied derivative reads the derivatives
    /// of its tangent inputs only. An index the differentiator projects onto
    /// an element of an array or causal definition reads that element's
    /// derivative, taken here beside the operands'.
    fn derivative_operands(
        &self,
        expression: dae::ExprId<'dae>,
        operation: &dae::ExpressionOperation<'dae>,
    ) -> Vec<dae::ExprId<'dae>> {
        if matches!(operation, dae::ExpressionOperation::Call { .. })
            && let Some(selected) = super::function_derivatives::select_derivative(
                self.view,
                &rumoca_eval_dae::FunctionCallContext::default(),
                expression,
                1,
            )
        {
            return selected
                .arguments
                .iter()
                .filter(|argument| argument.order > 0)
                .map(|argument| argument.source)
                .collect();
        }
        let mut operands: Vec<_> =
            super::component_projection::projected_element(self.view, self.facts, expression)
                .into_iter()
                .collect();
        dae::ExpressionTraversal::new().visit_pruned(self.view, [expression], |id, _| {
            if id == expression {
                return true;
            }
            operands.push(id);
            false
        });
        operands
    }

    /// Read the value of every coordinate in `expression`.
    fn read_values(&mut self, expression: dae::ExprId<'dae>) {
        let (bounds, columns) = (self.bounds, &mut self.columns);
        dae::ExpressionTraversal::new().visit_pruned(self.view, [expression], |_, node| {
            columns.extend(value_columns(bounds, node).into_iter().flatten());
            true
        });
    }

    /// Whether `expression` reads no coordinate but parameters, so its
    /// derivative is zero and its value reads no unknown column.
    fn reads_parameters_only(&self, expression: dae::ExprId<'dae>) -> bool {
        let mut invariant = true;
        dae::ExpressionTraversal::new().visit_pruned(self.view, [expression], |_, node| {
            invariant &= match node.operation() {
                dae::ExpressionOperation::Coordinate(coordinate) => {
                    matches!(coordinate, dae::CoordinateView::Parameter(_))
                }
                dae::ExpressionOperation::Field { .. } | dae::ExpressionOperation::Record(_) => {
                    false
                }
                _ => true,
            };
            invariant
        });
        invariant
    }

    /// Follow the derivative of a subexpression whose coordinates' values may
    /// all appear in its derivative. A record field projected from a call or
    /// constructor differentiates the projected function output, which reads
    /// the model only through the call's arguments, all in this subexpression.
    fn differentiate_coefficients(&mut self, expression: dae::ExprId<'dae>) -> Option<()> {
        let mut nodes = Vec::new();
        dae::ExpressionTraversal::new().visit_pruned(self.view, [expression], |id, node| {
            nodes.push((id, node));
            true
        });
        for (id, node) in nodes {
            if reads_unprojected_columns(self.view, node) {
                return None;
            }
            self.columns
                .extend(value_columns(self.bounds, node).into_iter().flatten());
            match node.operation() {
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(state)) => {
                    self.state(state.index());
                }
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(algebraic)) => {
                    self.algebraic(algebraic)?;
                }
                dae::ExpressionOperation::Index { .. } => {
                    // A projected element's derivative is followed as well.
                    self.pending
                        .extend(super::component_projection::projected_element(
                            self.view, self.facts, id,
                        ));
                }
                _ => {}
            }
        }
        Some(())
    }

    /// A state's derivative: its column, or the values its definition reads.
    fn state(&mut self, state: u32) {
        match self.facts.derivative_definitions[state as usize] {
            Some(definition) => self
                .rates
                .extend(self.view.expression_id(definition.expression as usize)),
            None => self
                .columns
                .extend(self.bounds.columns(state).into_iter().flatten()),
        }
    }

    fn algebraic(&mut self, algebraic: dae::AlgebraicId<'dae>) -> Option<()> {
        let index = algebraic.index();
        if !self.algebraics.insert(index) {
            return Some(());
        }
        if self.facts.auxiliary_blocks[index as usize].is_some() {
            return None;
        }
        // The rebuild tests a component definition next
        // (`differentiate_algebraic`) and differentiates it leaf by leaf
        // (`differentiate_definition`), so the leaves are followed here.
        if let Some(definition) = &self.facts.component_definitions[index as usize] {
            for leaf in definition.leaves() {
                self.pending.push(self.view.expression_id(leaf as usize)?);
            }
            return Some(());
        }
        // Otherwise it differentiates the algebraic through the anchor it
        // selects: a state's derivative, zero for a time-invariant class, or
        // with no anchor the derivative of its causal definition.
        let (anchors, demotes) = self.anchors;
        match self
            .facts
            .equalities
            .reconstruction_anchor(index, anchors, demotes)
        {
            Some((super::equalities::EqualityAnchor::State(state), _)) => self.state(state),
            Some((super::equalities::EqualityAnchor::Invariant { .. }, _)) => {}
            None => {
                let definition = self.facts.algebraic_definition(self.view, algebraic)?;
                self.pending.push(definition);
            }
        }
        Some(())
    }
}

/// What the residue screens decide for one direct candidate before it is
/// reconstructed.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum Screening {
    Attempt,
    /// After a reduction, the row count proves it cannot sort.
    RowsCannotSort,
    /// After a reduction, a positive residue bound proves it cannot sort.
    BoundCannotSort,
    /// Its residue bound proves it cannot reduce (an observed attempt).
    CannotReduce,
}

pub(super) fn screen_direct_candidate(
    source: &ReductionSource<'_>,
    screen: Option<&DemotionScreen<'_>>,
    candidate: &DirectStateConstraint,
    (residue, prior_manifold, reduced): (usize, &[ManifoldConstraint], bool),
    observer: &mut impl ReductionObserver,
) -> Screening {
    if reduced
        && source
            .demotion_rows
            .cannot_sort(candidate.state, residue, prior_manifold)
    {
        return Screening::RowsCannotSort;
    }
    let bound = screen.and_then(|screen| {
        source.inspect(|view, facts| screen.residue_bound(view, facts, candidate))
    });
    match bound {
        Some(bound) if reduced && bound > 0 => Screening::BoundCannotSort,
        Some(bound) if bound >= residue => {
            observer.observe(ReductionEvent::Attempt {
                lane: Lane::Direct,
                identity: Identity::Direct(DirectIdentity::from(candidate)),
                outcome: AttemptOutcome::CannotReduce { bound },
            });
            Screening::CannotReduce
        }
        _ => Screening::Attempt,
    }
}

/// The rows and columns reachable by alternating paths from the rows a
/// matching leaves unmatched, each as a per-index flag.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct OverdeterminedPart {
    pub(super) rows: Vec<bool>,
    pub(super) columns: Vec<bool>,
}

/// The rows and columns reachable by alternating paths from the rows
/// `matching` leaves unmatched: the over-determined part when `matching` is
/// maximum. `None` when the search reaches a column `matching` leaves
/// unmatched, an augmenting path, which proves `matching` is not maximum
/// (Berge) and the part would be too small.
pub(super) fn overdetermined_part(
    rows: &IncidenceRows,
    matching: &[Option<usize>],
    row_of: &[Option<usize>],
) -> Option<OverdeterminedPart> {
    let mut reached = vec![false; matching.len()];
    let mut seen = vec![false; row_of.len()];
    let mut pending: Vec<usize> = (0..matching.len())
        .filter(|row| matching[*row].is_none())
        .collect();
    for row in &pending {
        reached[*row] = true;
    }
    while let Some(row) = pending.pop() {
        for &column in rows.row(row) {
            if std::mem::replace(&mut seen[column], true) {
                continue;
            }
            let next = row_of[column]?;
            if !std::mem::replace(&mut reached[next], true) {
                pending.push(next);
            }
        }
    }
    Some(OverdeterminedPart {
        rows: reached,
        columns: seen,
    })
}
