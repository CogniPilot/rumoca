//! Run-time contiguous slices as checked tensor windows.
//!
//! DAE construction writes a slice whose bounds move at run time but differ by
//! a proved constant, such as `A[b + 1:b + nb]`, as the index vector
//! `{start + (k - 1) * 1 for k in 1:extent}` (MLS §10.4.1 sizes it from the
//! bound distance alone). That vector is exactly `start, start + 1, ...,
//! start + extent - 1` whenever `start` does not read `k`, so the slice is the
//! window of `extent` elements at the run-time start. The window is a view:
//! no index vector, gather or scatter, and a start outside the axis faults
//! like the subscript it replaces. Any other comprehension stays a selection.

use super::*;

/// A slice subscript as Solve lowers it.
pub(super) enum SliceSubscript<'dae> {
    /// A unit-step ascending range with literal bounds: a static span from
    /// its one-based `start`.
    Span { start: i64 },
    /// A run-time start with a proved static extent.
    Window {
        start: dae::ExprId<'dae>,
        extent: u32,
    },
    /// Any other index vector: an element-wise selection.
    Selection,
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn slice_subscript(&self, expression: dae::ExprId<'dae>) -> SliceSubscript<'dae> {
        let Some(node) = self.view.expression(expression) else {
            return SliceSubscript::Selection;
        };
        match node.operation() {
            dae::ExpressionOperation::Range(range) => range
                .unit_interval()
                .filter(|interval| !interval.reversed)
                .map_or(SliceSubscript::Selection, |interval| SliceSubscript::Span {
                    start: interval.start(),
                }),
            dae::ExpressionOperation::Comprehension { domain, body } => self
                .unit_window(domain, body)
                .map_or(SliceSubscript::Selection, |(start, extent)| {
                    SliceSubscript::Window { start, extent }
                }),
            _ => SliceSubscript::Selection,
        }
    }

    /// Whether every subscript is whole or a static span.
    pub(super) fn static_slices(&self, subscripts: dae::SubscriptsView<'dae>) -> bool {
        subscripts.iter().all(|subscript| match subscript {
            dae::SubscriptView::Whole { .. } => true,
            dae::SubscriptView::Slice { expression, .. } => {
                matches!(
                    self.slice_subscript(expression),
                    SliceSubscript::Span { .. }
                )
            }
            dae::SubscriptView::Index { .. } => false,
        })
    }

    /// `{start + (k - 1) * 1 for k in 1:extent}` with `start` free of `k`.
    fn unit_window(
        &self,
        domain: dae::DomainId<'dae>,
        body: dae::ExprId<'dae>,
    ) -> Option<(dae::ExprId<'dae>, u32)> {
        let domain_view = self.view.domain(domain)?;
        let [binder] = domain_view.structured().binders.as_slice() else {
            return None;
        };
        let [extent] = domain_view.extents() else {
            return None;
        };
        if binder.lower != 1 || binder.step != 1 || *extent == 0 {
            return None;
        }
        let (start, offset) = binary_operands(self.view, body, dae::BinaryOperator::Add)?;
        let (shifted, scale) = binary_operands(self.view, offset, dae::BinaryOperator::Multiply)?;
        let (index, one) = binary_operands(self.view, shifted, dae::BinaryOperator::Subtract)?;
        let reads_binder = matches!(
            self.view.expression(index)?.operation(),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(read))
                if read.domain() == domain && read.ordinal() == 0
        );
        if !reads_binder
            || integer_literal(self.view, one)? != 1
            || integer_literal(self.view, scale)? != 1
        {
            return None;
        }
        let start_view = self.view.expression(start)?;
        if start_view.value_type().scalar_type() != dae::ScalarType::Integer
            || !start_view.value_type().dimensions().is_empty()
        {
            return None;
        }
        // A start that reads `k` is bound to this domain (or, through a nested
        // comprehension, closes back onto it); an outer or absent binder
        // domain proves it constant across the window.
        let outer = start_view.binder_domain();
        let mut ancestor = domain_view.parent();
        while outer.is_some() && ancestor != outer {
            ancestor = self.view.domain(ancestor?)?.parent();
        }
        Some((start, *extent))
    }
}

fn binary_operands<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    operator: dae::BinaryOperator,
) -> Option<(dae::ExprId<'dae>, dae::ExprId<'dae>)> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Binary {
            operator: found,
            lhs,
            rhs,
        } if found == operator => Some((lhs, rhs)),
        _ => None,
    }
}

fn integer_literal<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> Option<i64> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => Some(*value),
        _ => None,
    }
}

/// The zero-based origin of a static span starting at one-based `start`.
pub(super) fn span_origin(
    start: i64,
    at: rumoca_core::Span,
) -> Result<u32, solve::SolveProgramConstructionError> {
    start
        .checked_sub(1)
        .and_then(|origin| u32::try_from(origin).ok())
        .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance: at })
}
