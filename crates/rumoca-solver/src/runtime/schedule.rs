use rumoca_ir_solve as solve;

use super::solve_ops::EventPreMode;

/// The Solve IR states how each scheduled event kind reads `pre`; the runtime
/// and the generated components read the same two facts.
const CLOCK_TICK_PRE_MODE: EventPreMode =
    EventPreMode::from_solve(solve::PeriodicEventSchedule::ENTRY_PRE_MODE);
const SCHEDULED_INSTANT_PRE_MODE: EventPreMode =
    EventPreMode::from_solve(solve::SCHEDULED_INSTANT_PRE_MODE);
use crate::timeline::{
    ScheduledTimeEvents, next_periodic_event_time, periodic_schedule_matches_time,
    periodic_tick_time_at, sample_time_match_with_tol, scheduled_time_in_horizon,
};

#[derive(Debug, Clone)]
pub struct RuntimeStopSchedule {
    active_stop: f64,
}

#[derive(Debug, Clone)]
pub struct SolveStopSchedule {
    events: Vec<StopEvent>,
    periodic_schedules: Vec<solve::PeriodicEventSchedule>,
    next_idx: usize,
    last_consumed_scheduled_time: Option<f64>,
    /// The scheduled instant whose time relation was last read past it (the
    /// relation right-limit pass ran there). A root found again at that instant
    /// owes no second pass: the coincident event it is handed says so.
    relation_read_at: Option<f64>,
}

#[derive(Debug, Clone, Copy)]
struct StopEvent {
    time: f64,
    pre_mode: EventPreMode,
    /// A scheduled time event is among the events of this instant.
    time_relation: bool,
    phases: StopPhases,
}

/// A final event starts from the committed values of any event at the same
/// simulation time. A terminal-only stop has no ordinary event to execute.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StopPhases {
    Ordinary,
    Terminal,
    OrdinaryThenTerminal,
}

impl StopPhases {
    // A terminal-only stop imposes no pre policy on the ordinary phase.
    fn merge(
        self,
        mode: EventPreMode,
        other: Self,
        other_mode: EventPreMode,
    ) -> (Self, EventPreMode) {
        let phases = if self == other {
            self
        } else {
            Self::OrdinaryThenTerminal
        };
        let pre_mode = match (self, other) {
            (Self::Terminal, _) => other_mode,
            (_, Self::Terminal) => mode,
            _ => mode.merge(other_mode),
        };
        (phases, pre_mode)
    }

    pub fn has_terminal(self) -> bool {
        self != Self::Ordinary
    }
}

impl StopEvent {
    fn merge_coincident(&mut self, other: Self) {
        (self.phases, self.pre_mode) =
            self.phases
                .merge(self.pre_mode, other.phases, other.pre_mode);
        self.time_relation |= other.time_relation;
    }

    fn runtime_stop(self) -> RuntimeEventStop {
        RuntimeEventStop {
            pre_mode: self.pre_mode,
            observe_right_limit: self.pre_mode == EventPreMode::FollowCurrent,
            relation_right_limit: self.time_relation
                && self.pre_mode != EventPreMode::FollowCurrent,
            phases: self.phases,
        }
    }
}

impl SolveStopSchedule {
    pub fn new(problem: &solve::SolveProblem, t_start: f64, t_end: f64) -> Self {
        let mut schedule = Self {
            events: collect_static_ode_events(problem, t_start, t_end),
            periodic_schedules: problem.clocks.periodic_event_schedules.clone(),
            next_idx: 0,
            last_consumed_scheduled_time: None,
            relation_read_at: None,
        };
        schedule.advance_past(t_start);
        schedule
    }

    /// Inspect the next stop without consuming it.
    ///
    /// A time comparison cannot prove that an event iteration occurred.  The
    /// owner of a completed event boundary must call [`Self::advance_past`]
    /// explicitly; keeping this query read-only prevents output-grid points
    /// near a future stop from silently consuming that stop.
    pub fn next_stop(&self, t_current: f64, t_target: f64) -> (f64, Option<RuntimeEventStop>) {
        let mut next = None;
        if let Some(event) = self.events.get(self.next_idx)
            && !sample_time_match_with_tol(event.time, t_current)
            && (event.time < t_target || sample_time_match_with_tol(event.time, t_target))
        {
            merge_next_stop(&mut next, *event);
        }
        if let Some(time) = next_periodic_event_time(&self.periodic_schedules, t_current, t_target)
        {
            merge_next_stop(
                &mut next,
                StopEvent {
                    time,
                    pre_mode: CLOCK_TICK_PRE_MODE,
                    time_relation: false,
                    phases: StopPhases::Ordinary,
                },
            );
        }
        if let Some(event) = next {
            return (event.time, Some(event.runtime_stop()));
        }
        (t_target, None)
    }

    pub fn advance_past(&mut self, t_current: f64) {
        if let Some(event) = self.coincident_event_at(t_current) {
            let advances_frontier = self.last_consumed_scheduled_time.is_none_or(|consumed| {
                event.time > consumed && !sample_time_match_with_tol(event.time, consumed)
            });
            if advances_frontier {
                self.last_consumed_scheduled_time = Some(event.time);
            }
        }
        while let Some(event) = self.events.get(self.next_idx) {
            if event.time < t_current || sample_time_match_with_tol(event.time, t_current) {
                self.next_idx += 1;
            } else {
                break;
            }
        }
    }

    /// Return the scheduled owner at `time` only when that superdense instant
    /// has not already completed.
    ///
    /// A numerical root can be rediscovered at the same real time after a time
    /// event reset. The schedule, rather than a global clock lookup, owns the
    /// one-shot evidence that distinguishes a genuine coincident event from a
    /// replay of the consumed instant.
    pub fn unconsumed_coincident_event_at(&self, time: f64) -> Option<CoincidentScheduledEvent> {
        let coincidence = self.scheduled_event_coincidence_at(time)?;
        match coincidence.consumption {
            ScheduledEventConsumption::Unconsumed => Some(coincidence.event),
            ScheduledEventConsumption::Consumed => None,
        }
    }

    pub fn scheduled_event_coincidence_at(&self, time: f64) -> Option<ScheduledEventCoincidence> {
        let mut event = self.coincident_event_at(time)?;
        if self
            .relation_read_at
            .is_some_and(|read| sample_time_match_with_tol(event.time, read))
        {
            event.event.relation_right_limit = false;
        }
        let consumption = if self.last_consumed_scheduled_time.is_some_and(|consumed| {
            event.time < consumed || sample_time_match_with_tol(event.time, consumed)
        }) {
            ScheduledEventConsumption::Consumed
        } else {
            ScheduledEventConsumption::Unconsumed
        };
        Some(ScheduledEventCoincidence { event, consumption })
    }

    /// Record that the relation right-limit pass ran at the scheduled
    /// `instant`, so a root found again there is not handed it again.
    pub fn record_relation_read(&mut self, instant: f64) {
        self.relation_read_at = Some(instant);
    }

    fn coincident_event_at(&self, time: f64) -> Option<CoincidentScheduledEvent> {
        let mut found = None;
        for event in &self.events {
            if sample_time_match_with_tol(event.time, time) {
                merge_coincident_stop(&mut found, *event);
            }
        }
        for schedule in &self.periodic_schedules {
            if let Some(tick_time) = periodic_tick_time_at(schedule, time) {
                merge_coincident_stop(
                    &mut found,
                    StopEvent {
                        time: tick_time,
                        pre_mode: CLOCK_TICK_PRE_MODE,
                        time_relation: false,
                        phases: StopPhases::Ordinary,
                    },
                );
            }
        }
        found.map(|event| CoincidentScheduledEvent {
            time: event.time,
            event: event.runtime_stop(),
        })
    }

    #[cfg(test)]
    pub(crate) fn bit_eq(&self, other: &Self) -> bool {
        self.next_idx == other.next_idx
            && option_float_bit_eq(
                self.last_consumed_scheduled_time,
                other.last_consumed_scheduled_time,
            )
            && option_float_bit_eq(self.relation_read_at, other.relation_read_at)
            && self.events.len() == other.events.len()
            && self
                .events
                .iter()
                .zip(&other.events)
                .all(|(left, right)| left.bit_eq(right))
            && self.periodic_schedules.len() == other.periodic_schedules.len()
            && self
                .periodic_schedules
                .iter()
                .zip(&other.periodic_schedules)
                .all(|(left, right)| {
                    left.period_seconds().to_bits() == right.period_seconds().to_bits()
                        && left.phase_seconds().to_bits() == right.phase_seconds().to_bits()
                        && left.anchor() == right.anchor()
                })
    }
}

#[cfg(test)]
fn option_float_bit_eq(left: Option<f64>, right: Option<f64>) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => left.to_bits() == right.to_bits(),
        (None, None) => true,
        _ => false,
    }
}

impl StopEvent {
    #[cfg(test)]
    fn bit_eq(&self, other: &Self) -> bool {
        self.time.to_bits() == other.time.to_bits()
            && self.pre_mode == other.pre_mode
            && self.time_relation == other.time_relation
            && self.phases == other.phases
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RuntimeEventStop {
    pub pre_mode: EventPreMode,
    pub observe_right_limit: bool,
    /// A scheduled time event shares the instant with an event that is
    /// entered at the instant itself (a clock's tick). The tick's event runs
    /// at the instant; the time relation that crosses there (`time > c`) is
    /// false at the instant and is read past it afterwards, an event of its
    /// own at the same instant (MLS 3.7 §8.5). Without this the relation
    /// keeps the instant's value until the next event of any kind.
    pub relation_right_limit: bool,
    pub phases: StopPhases,
}

impl RuntimeEventStop {
    pub fn static_event(pre_mode: EventPreMode) -> Self {
        Self {
            pre_mode,
            observe_right_limit: pre_mode == EventPreMode::FollowCurrent,
            relation_right_limit: false,
            phases: StopPhases::Ordinary,
        }
    }

    pub fn dynamic_time_event() -> Self {
        Self::static_event(EventPreMode::FollowCurrent)
    }

    pub fn merge_dynamic_time_event(self) -> Self {
        self.merge(Self::dynamic_time_event())
    }

    pub fn merge(self, other: Self) -> Self {
        let (phases, pre_mode) = self
            .phases
            .merge(self.pre_mode, other.phases, other.pre_mode);
        Self {
            pre_mode,
            observe_right_limit: self.observe_right_limit || other.observe_right_limit,
            relation_right_limit: self.relation_right_limit || other.relation_right_limit,
            phases,
        }
    }
}

pub fn merge_runtime_event_stops(
    static_event: Option<RuntimeEventStop>,
    dynamic_event: Option<RuntimeEventStop>,
) -> Option<RuntimeEventStop> {
    match (static_event, dynamic_event) {
        (Some(event), Some(_)) => Some(event.merge_dynamic_time_event()),
        (Some(event), None) | (None, Some(event)) => Some(event),
        (None, None) => None,
    }
}

pub fn initial_runtime_event_stop(
    problem: &solve::SolveProblem,
    t_start: f64,
    dynamic_event: Option<RuntimeEventStop>,
) -> Option<RuntimeEventStop> {
    let static_event =
        initial_static_event_pre_mode(problem, t_start).map(RuntimeEventStop::static_event);
    merge_runtime_event_stops(static_event, dynamic_event)
}

pub fn initial_static_event_pre_mode(
    problem: &solve::SolveProblem,
    t_start: f64,
) -> Option<EventPreMode> {
    let mut mode = None;
    for event_t in &problem.events.scheduled_time_events {
        if sample_time_match_with_tol(*event_t, t_start) {
            merge_initial_event_mode(&mut mode, SCHEDULED_INSTANT_PRE_MODE);
        }
    }
    for schedule in &problem.clocks.periodic_event_schedules {
        if periodic_schedule_matches_time(schedule, t_start) {
            merge_initial_event_mode(&mut mode, CLOCK_TICK_PRE_MODE);
        }
    }
    mode
}

/// The scheduled time event, if any, whose instant is `t`.
///
/// MLS 3.7 §8.5 requires every event that occurs at the same time instant to be
/// handled in a single event iteration at that instant. The driver uses this to
/// recognise a zero-crossing that lands on a scheduled instant: without it the
/// root would be applied only at its right limit, moving the simulation clock
/// past the scheduled instant so the `when sample(...)` bodies belonging to it
/// never activate.
///
/// The comparison is in *time* units. A located root is only as accurate as the
/// root solve, so it reaches the scheduled instant to within a time tolerance,
/// not to within an exact tick index.
pub fn coincident_scheduled_event(
    problem: &solve::SolveProblem,
    t: f64,
) -> Option<CoincidentScheduledEvent> {
    let mut found: Option<CoincidentScheduledEvent> = None;
    for event_t in &problem.events.scheduled_time_events {
        if sample_time_match_with_tol(*event_t, t) {
            merge_coincident_event(&mut found, *event_t, SCHEDULED_INSTANT_PRE_MODE);
        }
    }
    for schedule in &problem.clocks.periodic_event_schedules {
        if let Some(tick_time) = periodic_tick_time_at(schedule, t) {
            merge_coincident_event(&mut found, tick_time, CLOCK_TICK_PRE_MODE);
        }
    }
    found
}

/// A scheduled time event that shares its instant with a located zero-crossing.
#[derive(Debug, Clone, Copy)]
pub struct CoincidentScheduledEvent {
    /// The scheduled instant itself. The root solve only reaches it to within a
    /// time tolerance, and the `when` bodies belonging to the instant test the
    /// schedule exactly, so the event must be applied at this time, not at the
    /// located root time.
    pub time: f64,
    pub event: RuntimeEventStop,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScheduledEventConsumption {
    Unconsumed,
    Consumed,
}

#[derive(Debug, Clone, Copy)]
pub struct ScheduledEventCoincidence {
    pub event: CoincidentScheduledEvent,
    pub consumption: ScheduledEventConsumption,
}

fn merge_coincident_event(
    found: &mut Option<CoincidentScheduledEvent>,
    time: f64,
    pre_mode: EventPreMode,
) {
    match found {
        Some(existing) => {
            let time_relation = existing.event.relation_right_limit
                || existing.event.pre_mode == EventPreMode::FollowCurrent
                || pre_mode == EventPreMode::FollowCurrent;
            existing.event.pre_mode = existing.event.pre_mode.merge(pre_mode);
            existing.event.observe_right_limit =
                existing.event.pre_mode == EventPreMode::FollowCurrent;
            existing.event.relation_right_limit =
                time_relation && existing.event.pre_mode != EventPreMode::FollowCurrent;
        }
        None => {
            *found = Some(CoincidentScheduledEvent {
                time,
                event: RuntimeEventStop::static_event(pre_mode),
            });
        }
    }
}

fn collect_static_ode_events(
    problem: &solve::SolveProblem,
    t_start: f64,
    t_end: f64,
) -> Vec<StopEvent> {
    let mut events: Vec<StopEvent> = problem
        .events
        .scheduled_time_events
        .iter()
        .copied()
        .filter(|event_t| scheduled_time_in_horizon(*event_t, t_start, t_end))
        .map(|time| StopEvent {
            time,
            pre_mode: SCHEDULED_INSTANT_PRE_MODE,
            time_relation: true,
            phases: StopPhases::Ordinary,
        })
        .collect();
    if problem.events.has_terminal_event && scheduled_time_in_horizon(t_end, t_start, t_end) {
        events.push(StopEvent {
            time: t_end,
            pre_mode: EventPreMode::EventEntry,
            time_relation: false,
            phases: StopPhases::Terminal,
        });
    }
    merge_stop_events(events)
}

fn merge_initial_event_mode(mode: &mut Option<EventPreMode>, event_mode: EventPreMode) {
    *mode = Some(mode.map_or(event_mode, |existing| existing.merge(event_mode)));
}

fn merge_next_stop(next: &mut Option<StopEvent>, candidate: StopEvent) {
    match next {
        Some(event) if sample_time_match_with_tol(event.time, candidate.time) => {
            event.merge_coincident(candidate);
        }
        Some(event) if event.time < candidate.time => {}
        _ => *next = Some(candidate),
    }
}

fn merge_coincident_stop(found: &mut Option<StopEvent>, candidate: StopEvent) {
    match found {
        Some(event) => event.merge_coincident(candidate),
        None => *found = Some(candidate),
    }
}

fn merge_stop_events(mut events: Vec<StopEvent>) -> Vec<StopEvent> {
    events.sort_by(|a, b| a.time.total_cmp(&b.time));
    let mut merged: Vec<StopEvent> = Vec::with_capacity(events.len());
    for event in events {
        if let Some(last) = merged.last_mut()
            && sample_time_match_with_tol(last.time, event.time)
        {
            last.merge_coincident(event);
            continue;
        }
        merged.push(event);
    }
    merged
}

impl RuntimeStopSchedule {
    pub fn new(events: Vec<f64>, t_start: f64, t_current: f64, t_end: f64) -> Self {
        let mut scheduled_time_events = ScheduledTimeEvents::new(events, t_start);
        let active_stop = scheduled_time_events.next_stop_time(t_current, t_end);
        Self { active_stop }
    }

    pub fn active_stop(&self) -> f64 {
        self.active_stop
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn periodic(period: f64, phase: f64) -> solve::PeriodicEventSchedule {
        solve::PeriodicEventSchedule::new(
            rumoca_core::ClockLattice::from_seconds(period, phase).unwrap(),
        )
        .unwrap()
    }

    #[test]
    fn initialization_mode_does_not_issue_a_time_event() {
        let mut problem = solve::SolveProblem::default();
        problem.solve_layout.initial_event_parameter_index = Some(0);

        assert_eq!(initial_static_event_pre_mode(&problem, 0.0), None);
    }

    #[test]
    fn a_root_at_an_instant_whose_relation_was_read_is_not_handed_the_pass_again() {
        // A clock tick and a scheduled time event share t = 0.5 and t = 1: each
        // tick is entered at its instant and the relation is read past it.
        let mut problem = solve::SolveProblem::default();
        problem.events.scheduled_time_events.extend([0.5, 1.0]);
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.5, 0.0));
        let mut schedule = SolveStopSchedule::new(&problem, 0.0, 2.0);
        let owes = |schedule: &SolveStopSchedule, time: f64| {
            schedule
                .scheduled_event_coincidence_at(time)
                .map(|coincidence| coincidence.event.event.relation_right_limit)
        };

        assert_eq!(owes(&schedule, 0.5), Some(true));
        schedule.advance_past(0.5);
        assert_eq!(owes(&schedule, 0.5), Some(true), "consumed is not read");

        schedule.record_relation_read(0.5);
        assert_eq!(owes(&schedule, 0.5), Some(false));
        assert_eq!(
            owes(&schedule, 0.5 + 1.0e-15),
            Some(false),
            "within tolerance"
        );
        assert_eq!(
            owes(&schedule, 1.0),
            Some(true),
            "another instant still owes it"
        );
        let restored = schedule.clone();
        assert!(restored.bit_eq(&schedule));
        let mut unread = SolveStopSchedule::new(&problem, 0.0, 2.0);
        unread.advance_past(0.5);
        assert!(!unread.bit_eq(&schedule), "the record is part of the state");
    }

    #[test]
    fn runtime_stop_schedule_defaults_to_horizon_without_events() {
        let schedule = RuntimeStopSchedule::new(Vec::new(), 0.0, 0.0, 1.0);
        assert!((schedule.active_stop() - 1.0).abs() <= 1.0e-15);
    }

    #[test]
    fn periodic_clock_stops_use_event_entry_pre_mode() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.1, 0.0));
        let schedule = SolveStopSchedule::new(&problem, 0.0, 0.3);

        let (stop, mode) = schedule.next_stop(0.0, 0.2);

        assert!((stop - 0.1).abs() <= 1.0e-15);
        assert_eq!(
            mode,
            Some(RuntimeEventStop::static_event(EventPreMode::EventEntry))
        );
    }

    #[test]
    fn solve_stop_schedule_includes_clock_event_at_horizon() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.05, 0.0));
        let schedule = SolveStopSchedule::new(&problem, 0.0, 0.1);

        let (first_stop, first_mode) = schedule.next_stop(0.0, 0.05);
        let (horizon_stop, horizon_mode) = schedule.next_stop(0.05, 0.1);

        assert!((first_stop - 0.05).abs() <= 1.0e-15);
        assert_eq!(
            first_mode,
            Some(RuntimeEventStop::static_event(EventPreMode::EventEntry))
        );
        assert!((horizon_stop - 0.1).abs() <= 1.0e-15);
        assert_eq!(
            horizon_mode,
            Some(RuntimeEventStop::static_event(EventPreMode::EventEntry))
        );
    }

    #[test]
    fn inspecting_near_future_static_stop_does_not_consume_it() {
        let mut problem = solve::SolveProblem::default();
        problem.events.scheduled_time_events.push(2.5e-9);
        let schedule = SolveStopSchedule::new(&problem, 0.0, 2.0e-8);

        let (preview_stop, preview_event) = schedule.next_stop(1.6e-9, 1.7e-9);
        assert_eq!(preview_stop.to_bits(), 1.7e-9_f64.to_bits());
        assert!(preview_event.is_none());

        let (event_stop, event) = schedule.next_stop(1.7e-9, 2.5e-9);
        assert_eq!(event_stop.to_bits(), 2.5e-9_f64.to_bits());
        assert_eq!(
            event,
            Some(RuntimeEventStop::static_event(EventPreMode::FollowCurrent))
        );
    }

    #[test]
    fn solve_stop_schedule_keeps_ticks_after_former_materialization_cap() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(1.0e-4, 0.0));
        let schedule = SolveStopSchedule::new(&problem, 0.0, 100.0);

        let (stop, mode) = schedule.next_stop(20.000_05, 100.0);

        assert!(sample_time_match_with_tol(stop, 20.000_1));
        assert_eq!(
            mode,
            Some(RuntimeEventStop::static_event(EventPreMode::EventEntry))
        );
    }

    #[test]
    fn coincident_static_and_periodic_stops_merge_pre_modes() {
        let mut problem = solve::SolveProblem::default();
        problem.events.scheduled_time_events.push(0.1);
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.1, 0.0));
        let schedule = SolveStopSchedule::new(&problem, 0.0, 1.0);

        let (stop, mode) = schedule.next_stop(0.0, 1.0);

        assert!(sample_time_match_with_tol(stop, 0.1));
        // The tick's pre mode, and the scheduled time event's relation still
        // to be read past the instant.
        assert_eq!(
            mode,
            Some(RuntimeEventStop {
                relation_right_limit: true,
                ..RuntimeEventStop::static_event(EventPreMode::EventEntry)
            })
        );
    }

    /// A located root only reaches the scheduled instant to within a time
    /// tolerance. `Modelica.Blocks.Math.Mean` inside a 50 Hz rectifier samples
    /// at exactly the diode commutation instants, and the root solve lands a
    /// fraction of a picosecond short of the tick; the instant must still be
    /// recognised as the scheduled one (MLS 3.7 §8.5).
    #[test]
    fn root_just_short_of_a_periodic_tick_is_the_scheduled_instant() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.01, 0.01));

        let found = coincident_scheduled_event(&problem, 0.009_999_999_999_642_817)
            .expect("root at the sample instant is a scheduled event");

        assert!(sample_time_match_with_tol(found.time, 0.01));
        assert_eq!(found.event.pre_mode, EventPreMode::EventEntry);
    }

    #[test]
    fn unconsumed_coincident_tick_is_available_exactly_once() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.01, 0.01));
        let mut schedule = SolveStopSchedule::new(&problem, 0.0, 0.1);
        let located_root = 0.009_999_999_999_642_817;

        let found = schedule
            .unconsumed_coincident_event_at(located_root)
            .expect("an unconsumed tick remains available to the root event");
        assert!(sample_time_match_with_tol(found.time, 0.01));

        schedule.advance_past(found.time);
        assert!(
            schedule
                .unconsumed_coincident_event_at(located_root)
                .is_none(),
            "a completed superdense tick must not be replayed by a later root"
        );
        assert!(
            schedule.unconsumed_coincident_event_at(0.02).is_some(),
            "consuming one tick must not suppress a genuinely future tick"
        );

        schedule.advance_past(0.02);
        assert!(
            schedule.unconsumed_coincident_event_at(0.01).is_none(),
            "the consumed-through frontier must reject a backtracked older tick"
        );
        assert!(
            schedule.unconsumed_coincident_event_at(0.03).is_some(),
            "the consumed-through frontier must preserve a later tick"
        );
    }

    #[test]
    fn time_between_periodic_ticks_is_not_a_scheduled_instant() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.01, 0.01));

        assert!(coincident_scheduled_event(&problem, 0.010_002).is_none());
        assert!(coincident_scheduled_event(&problem, 0.015).is_none());
    }

    /// Ticks before the schedule's phase are not events, so a root there must
    /// not be mistaken for one.
    #[test]
    fn root_before_the_first_periodic_tick_is_not_a_scheduled_instant() {
        let mut problem = solve::SolveProblem::default();
        problem
            .clocks
            .periodic_event_schedules
            .push(periodic(0.01, 0.01));

        assert!(coincident_scheduled_event(&problem, 0.0).is_none());
    }

    #[test]
    fn root_at_a_static_scheduled_time_event_is_the_scheduled_instant() {
        let mut problem = solve::SolveProblem::default();
        problem.events.scheduled_time_events.push(0.17);

        let found = coincident_scheduled_event(&problem, 0.17)
            .expect("root at a static time event is a scheduled event");

        assert!(sample_time_match_with_tol(found.time, 0.17));
        assert_eq!(found.event.pre_mode, EventPreMode::FollowCurrent);
    }

    #[test]
    fn terminal_keeps_the_coincident_events_entry_policy_in_either_order() {
        let mut problem = solve::SolveProblem::default();
        problem.events.has_terminal_event = true;
        let schedule = SolveStopSchedule::new(&problem, 0.0, 1.0);
        let terminal = schedule.next_stop(0.0, 1.0).1.unwrap();
        assert_eq!(terminal.merge(terminal), terminal);
        for ordinary in [
            RuntimeEventStop::static_event(EventPreMode::EventEntry),
            RuntimeEventStop::dynamic_time_event(),
        ] {
            let both = RuntimeEventStop {
                phases: StopPhases::OrdinaryThenTerminal,
                ..ordinary
            };
            assert_eq!(terminal.merge(ordinary), both);
            assert_eq!(ordinary.merge(terminal), both);
            assert_eq!(both.merge(terminal), both);
        }
    }

    #[test]
    fn terminal_operator_schedules_terminal_event_at_horizon() {
        let mut problem = solve::SolveProblem::default();
        problem.events.has_terminal_event = true;
        let schedule = SolveStopSchedule::new(&problem, 0.0, 1.0);

        let (stop, event) = schedule.next_stop(0.0, 1.0);

        assert!(sample_time_match_with_tol(stop, 1.0));
        assert_eq!(
            event,
            Some(RuntimeEventStop {
                pre_mode: EventPreMode::EventEntry,
                observe_right_limit: false,
                relation_right_limit: false,
                phases: StopPhases::Terminal,
            })
        );
    }
}
