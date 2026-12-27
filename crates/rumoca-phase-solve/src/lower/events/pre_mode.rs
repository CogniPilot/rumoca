//! Which `pre` snapshot an event-time discrete row reads (MLS §3.7.5).

use std::collections::BTreeSet;

use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

pub(super) fn expression_pre_mode<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    sampled: bool,
) -> solve::DiscreteEventPreMode {
    if sampled {
        return solve::DiscreteEventPreMode::EventEntry;
    }
    let mut mode = solve::DiscreteEventPreMode::FollowCurrent;
    dae::for_each_expression(view, expression, |_, expression| {
        let found = match expression.operation() {
            dae::ExpressionOperation::Coordinate(
                dae::CoordinateView::PreDiscreteReal(_) | dae::CoordinateView::PreDiscreteValue(_),
            ) => solve::DiscreteEventPreMode::Fixed,
            dae::ExpressionOperation::Coordinate(
                dae::CoordinateView::PreState(_)
                | dae::CoordinateView::PreAlgebraic(_)
                | dae::CoordinateView::Previous(_),
            ) => solve::DiscreteEventPreMode::EventEntry,
            _ => solve::DiscreteEventPreMode::FollowCurrent,
        };
        mode = merge_pre_mode(mode, found);
    });
    mode
}

pub(super) fn condition_pre_mode<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ConditionId<'dae>,
) -> solve::DiscreteEventPreMode {
    view.condition_expressions(root, &mut BTreeSet::new()).fold(
        solve::DiscreteEventPreMode::FollowCurrent,
        |mode, expression| merge_pre_mode(mode, expression_pre_mode(view, expression, false)),
    )
}

pub(super) fn merge_pre_mode(
    lhs: solve::DiscreteEventPreMode,
    rhs: solve::DiscreteEventPreMode,
) -> solve::DiscreteEventPreMode {
    match (lhs, rhs) {
        (solve::DiscreteEventPreMode::EventEntry, _)
        | (_, solve::DiscreteEventPreMode::EventEntry) => solve::DiscreteEventPreMode::EventEntry,
        (solve::DiscreteEventPreMode::Fixed, _) | (_, solve::DiscreteEventPreMode::Fixed) => {
            solve::DiscreteEventPreMode::Fixed
        }
        (
            solve::DiscreteEventPreMode::FollowCurrent,
            solve::DiscreteEventPreMode::FollowCurrent,
        ) => solve::DiscreteEventPreMode::FollowCurrent,
    }
}
