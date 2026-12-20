use std::collections::BTreeSet;

use rumoca_ir_dae as dae;

use super::{DiscreteRows, GuardedTarget, LoweredClocks, SameTickExchange, same_guarded_group};

/// A periodic when equation may assign several projections of one pure call
/// (MLS §8.5, SOLVE-C51), also inside an `if` of the when body. Scalar types
/// arrive in separate DAE equation families, so other updates of the same
/// tick can sit between projections of that call. Join the projections before
/// program construction, where the exact call owner can be issued once: the
/// nearest later projection moves up beside the first when every update it
/// crosses is an independent owner that neither observes it nor is observed
/// by it (SOLVE-C57), so no value read on the tick changes. The first
/// invocation stays in its original place.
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
        let owners = pure_call_owners(view, first);
        if owners.is_empty()
            || !independent_owner(rows, first)
            || !first
                .branches
                .iter()
                .all(|&(trigger, ..)| clock_only_condition(view, clock, trigger))
        {
            continue;
        }
        let start = position + 1;
        let Some(last) = (start..order.len()).find(|&slot| {
            let candidate = &targets[order[slot]];
            !owners.is_disjoint(&pure_call_owners(view, candidate))
                && same_guarded_group(clocks, rows, first, candidate)
                && independent_owner(rows, candidate)
        }) else {
            continue;
        };
        if last == start {
            continue;
        }
        let candidate = order[last];
        if order[position..last].iter().all(|&crossed| {
            targets[crossed].variable != targets[candidate].variable
                && independent_owner(rows, &targets[crossed])
                && exchange.can_exchange_order(crossed, candidate)
        }) {
            order[start..=last].rotate_right(1);
        }
    }
}

fn independent_owner(rows: &DiscreteRows<'_>, target: &GuardedTarget<'_>) -> bool {
    target.event_clock.is_none()
        && !target.sampled
        && rows.transaction_owners[target.variable.index() as usize].is_none()
}

/// The pure calls whose projections `target` assigns, one per branch at most.
fn pure_call_owners<'dae>(
    view: dae::DaeView<'dae>,
    target: &GuardedTarget<'dae>,
) -> BTreeSet<dae::ExprId<'dae>> {
    target
        .branches
        .iter()
        .filter_map(|&(_, _, value, _)| {
            // The checked equation context excludes impure Modelica calls.
            // Foreign bodies can impose additional execution contracts.
            match view.expression(value)?.operation() {
                dae::ExpressionOperation::Call {
                    owner, function, ..
                } if !view.function(function)?.is_external() => Some(owner),
                _ => None,
            }
        })
        .collect()
}

/// A condition built only from `Always` and the owning clock: it reads no value
/// another update of the tick writes, and it cannot fail.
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
