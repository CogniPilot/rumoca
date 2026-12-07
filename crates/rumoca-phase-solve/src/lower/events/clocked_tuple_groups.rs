use std::collections::BTreeSet;

use rumoca_ir_dae as dae;

use super::{DiscreteRows, GuardedTarget, LoweredClocks, SameTickExchange, same_guarded_group};

/// A periodic when equation may assign several projections of one pure call
/// (MLS §8.5, SOLVE-C51). Scalar types arrive in separate DAE equation families,
/// so a harmless Boolean assignment can sit between projections of that call.
/// Join the projections before program construction, where the exact call
/// owner can be issued once. The first invocation stays in its original place.
pub(super) fn group_pure_call_projections<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &DiscreteRows<'dae>,
    targets: &[GuardedTarget<'dae>],
    exchange: &SameTickExchange<'dae>,
    order: &mut [usize],
) {
    for position in 0..order.len() {
        let first = &targets[order[position]];
        let Some((clock, _)) = first.clock else {
            continue;
        };
        let Some(owner) = pure_call_owner(view, first) else {
            continue;
        };
        if !independent_owner(rows, first) {
            continue;
        }
        let (trigger, guard, _, _) = first.branches[0];
        let start = position + 1;
        let next = order[start..]
            .iter()
            .position(|&index| !is_literal_bridge(view, rows, first, &targets[index]));
        let Some(distance) = next.filter(|&distance| distance > 0) else {
            continue;
        };
        let last = start + distance;
        let candidate = &targets[order[last]];
        if pure_call_owner(view, candidate) == Some(owner)
            && same_guarded_group(clocks, rows, first, candidate)
            && independent_owner(rows, candidate)
            && clock_only_condition(view, clock, trigger)
            && clock_only_condition(view, clock, guard)
            && order[position..last].iter().all(|&crossed| {
                targets[crossed].variable != candidate.variable
                    && exchange.can_exchange_order(crossed, order[last])
            })
        {
            order[start..=last].rotate_right(1);
        }
    }
}

fn independent_owner(rows: &DiscreteRows<'_>, target: &GuardedTarget<'_>) -> bool {
    target.event_clock.is_none()
        && !target.sampled
        && rows.transaction_owners[target.variable.index() as usize].is_none()
}

fn pure_call_owner<'dae>(
    view: dae::DaeView<'dae>,
    target: &GuardedTarget<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let [(_, _, value, _)] = target.branches.as_slice() else {
        return None;
    };
    // The checked equation context excludes impure Modelica calls.
    // Foreign bodies can impose additional execution contracts.
    match view.expression(*value)?.operation() {
        dae::ExpressionOperation::Call {
            owner, function, ..
        } if !view.function(function)?.is_external() => Some(owner),
        _ => None,
    }
}

fn is_literal_bridge<'dae>(
    view: dae::DaeView<'dae>,
    rows: &DiscreteRows<'dae>,
    first: &GuardedTarget<'dae>,
    bridge: &GuardedTarget<'dae>,
) -> bool {
    let [(trigger, guard, value, memory)] = bridge.branches.as_slice() else {
        return false;
    };
    let (first_trigger, first_guard, _, first_memory) = first.branches[0];
    bridge.clock == first.clock
        && (*trigger, *guard, *memory) == (first_trigger, first_guard, first_memory)
        && independent_owner(rows, bridge)
        && view.expression(*value).is_some_and(|expression| {
            matches!(
                expression.operation(),
                dae::ExpressionOperation::Literal(dae::DaeLiteral::Boolean(_))
            )
        })
}

/// Permute the storage updates only across total, observation-free guards.
fn clock_only_condition<'dae>(
    view: dae::DaeView<'dae>,
    clock: dae::ClockId<'dae>,
    condition: dae::ConditionId<'dae>,
) -> bool {
    let mut visited = BTreeSet::new();
    let mut pending = vec![condition];
    while let Some(condition) = pending.pop() {
        if !visited.insert(condition) {
            continue;
        }
        match view
            .condition(condition)
            .map(|condition| condition.operation())
        {
            Some(dae::ConditionOperation::Always) => {}
            Some(dae::ConditionOperation::Clock(owner)) if owner == clock => {}
            Some(dae::ConditionOperation::Not(child)) => pending.push(child),
            Some(
                dae::ConditionOperation::And(lhs, rhs) | dae::ConditionOperation::Or(lhs, rhs),
            ) => {
                pending.extend([lhs, rhs]);
            }
            _ => return false,
        }
    }
    true
}
