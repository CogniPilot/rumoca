//! A Boolean sample schedule belongs to a whole ordinary event target.

use super::*;

pub(super) fn is_ordinary_target<'dae>(
    clocks: &LoweredClocks<'dae>,
    variable: dae::VariableId<'dae>,
) -> bool {
    clocks.variable_owner(variable).is_none() && clocks.variable_trigger(variable).is_none()
}

pub(super) fn common_periodic_clock<'dae>(
    view: dae::DaeView<'dae>,
    candidates: impl IntoIterator<Item = Option<dae::ClockId<'dae>>>,
) -> Option<dae::ClockId<'dae>> {
    let mut candidates = candidates.into_iter();
    let clock = candidates.next().flatten()?;
    if !matches!(
        view.clock(clock)?.operation(),
        dae::ClockOperation::Periodic(_)
    ) {
        return None;
    }
    candidates
        .all(|candidate| candidate == Some(clock))
        .then_some(clock)
}

pub(super) fn ordinary_update_clocks<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    updates: &[EventUpdate<'dae>],
) -> BTreeMap<u32, Option<dae::ClockId<'dae>>> {
    let mut schedules = BTreeMap::new();
    for update in updates {
        if !is_ordinary_target(clocks, update.variable) {
            continue;
        }
        schedules
            .entry(update.variable.index())
            .and_modify(|prior| *prior = common_periodic_clock(view, [*prior, update.clock]))
            .or_insert_with(|| common_periodic_clock(view, [update.clock]));
    }
    schedules
}

/// The periodic Solve clock that activates one update, if a periodic clock
/// does.
fn periodic_update_clock<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    update: &EventUpdate<'dae>,
) -> Option<solve::PeriodicClockId> {
    update
        .clock
        .filter(|&clock| {
            view.clock(clock)
                .is_some_and(|clock| matches!(clock.operation(), dae::ClockOperation::Periodic(_)))
        })
        .and_then(|clock| clocks.clock(clock).ok())
}

/// The periodic clocks of each ordinary target's branches, per target: every
/// branch's clock, `None` for a branch no periodic clock activates.
fn ordinary_branch_clocks<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    updates: &[EventUpdate<'dae>],
) -> BTreeMap<u32, Vec<Option<solve::PeriodicClockId>>> {
    let mut branches = BTreeMap::<u32, Vec<Option<solve::PeriodicClockId>>>::new();
    for update in updates {
        if is_ordinary_target(clocks, update.variable) {
            branches
                .entry(update.variable.index())
                .or_default()
                .push(periodic_update_clock(view, clocks, update));
        }
    }
    branches
}

/// The owning clocks of each ordinary target whose branches are each activated
/// by a periodic clock, though not all by the same one: a `when`/`elsewhen`
/// over different sample schedules. MLS §8.6 makes the branch's equation hold
/// with every equation of the instant, so the target is owned by each clock
/// and issued in the clock-partition schedule after the same-tick producers
/// it reads, instead of settling with the unclocked rows before the tick. A
/// target with any branch not activated by a periodic clock is absent.
pub(super) fn ordinary_update_clock_sets<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    updates: &[EventUpdate<'dae>],
) -> BTreeMap<u32, Vec<solve::PeriodicClockId>> {
    ordinary_branch_clocks(view, clocks, updates)
        .into_iter()
        .filter_map(|(variable, branches)| {
            let set = branches.into_iter().collect::<Option<BTreeSet<_>>>()?;
            (set.len() > 1).then(|| (variable, set.into_iter().collect()))
        })
        .collect()
}

/// The ordinary targets with a branch a periodic clock activates and a branch
/// none does (`when sample(..) then .. elsewhen x > 1 then ..`). Such a target
/// settles with the unclocked rows before a tick, so its periodic branch reads
/// a same-tick producer's value of before the instant. It is accepted as on
/// main and reported as a warning until it is issued correctly.
pub(super) fn ordinary_mixed_clock_targets<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    updates: &[EventUpdate<'dae>],
) -> BTreeSet<u32> {
    ordinary_branch_clocks(view, clocks, updates)
        .into_iter()
        .filter(|(_, branches)| {
            branches.iter().any(Option::is_some) && branches.iter().any(Option::is_none)
        })
        .map(|(variable, _)| variable)
        .collect()
}

pub(super) fn checked_discrete_real_activation_clock<'dae>(
    view: dae::DaeView<'dae>,
    clocks: &LoweredClocks<'dae>,
    variable: dae::VariableId<'dae>,
    guard: dae::ConditionId<'dae>,
    span: Span,
) -> Result<Option<dae::ClockId<'dae>>, LowerError> {
    let guard_view = view.condition(guard).ok_or_else(|| {
        LowerError::contract("discrete Real activation has no checked condition", span)
    })?;
    let activation = condition_memory::checked_condition_clock_owner(view, guard_view);
    let owner = clocks.variable_owner(variable).map(|(clock, _)| clock);
    match (activation, owner) {
        (None, None) => Ok(None),
        (Some(activation), Some(owner)) if activation == owner => Ok(Some(owner)),
        (Some(activation), None) if guard_view.synchronous_clock_owner().is_none() => {
            // A checked Boolean periodic task is an MLS §8.5 schedule;
            // it does not mint MLS §16 synchronous variable ownership.
            Ok(Some(activation))
        }
        (Some(_), None) => Err(LowerError::non_computable(
            "clock-activated discrete Real definition has no matching target clock owner",
            span,
        )),
        (None, Some(_)) => Err(LowerError::non_computable(
            "clock-owned discrete Real target has a non-clock event activation",
            span,
        )),
        (Some(_), Some(_)) => Err(LowerError::non_computable(
            "discrete Real definition activation does not match its target clock owner",
            span,
        )),
    }
}
