//! Zero-order-hold input schedules for batch runs.
//!
//! A schedule is a separate argument of the batch entry that takes one, not a
//! field of [`crate::SimOptions`]: a run without scheduled inputs carries no
//! schedule state and takes the unscheduled path unchanged.

/// One instant of an [`InputSchedule`]: the scalar inputs that take a new value
/// at `time` and hold it until a later breakpoint changes them.
#[derive(Debug, Clone, PartialEq)]
pub struct InputBreakpoint {
    pub time: f64,
    pub values: Vec<(String, f64)>,
}

/// A zero-order-hold input schedule: breakpoints in strictly increasing time,
/// each setting some scalar inputs. Constructed through [`InputSchedule::new`],
/// which rejects unordered times and non-finite times or values.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct InputSchedule {
    breakpoints: Vec<InputBreakpoint>,
}

impl InputSchedule {
    /// Build a schedule from breakpoints, merging none: two breakpoints at the
    /// same time are rejected rather than silently ordered.
    pub fn new(breakpoints: Vec<InputBreakpoint>) -> Result<Self, String> {
        for point in &breakpoints {
            if !point.time.is_finite() {
                return Err(format!("input schedule time {} must be finite", point.time));
            }
            if let Some((name, value)) = point.values.iter().find(|(_, v)| !v.is_finite()) {
                return Err(format!(
                    "input `{name}` at t={} must be finite, got {value}",
                    point.time
                ));
            }
        }
        if let Some(pair) = breakpoints.windows(2).find(|w| w[1].time <= w[0].time) {
            return Err(format!(
                "input schedule times must strictly increase ({} then {})",
                pair[0].time, pair[1].time
            ));
        }
        Ok(Self { breakpoints })
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.breakpoints.is_empty()
    }

    /// The held value of every scheduled input at `t_start`: what the
    /// breakpoints at or before it leave in place, last write winning.
    #[must_use]
    pub fn values_at_start(&self, t_start: f64) -> Vec<(String, f64)> {
        let mut held: Vec<(String, f64)> = Vec::new();
        for point in self.breakpoints.iter().take_while(|p| p.time <= t_start) {
            for (name, value) in &point.values {
                match held.iter_mut().find(|(held_name, _)| held_name == name) {
                    Some(slot) => slot.1 = *value,
                    None => held.push((name.clone(), *value)),
                }
            }
        }
        held
    }

    /// The breakpoints strictly inside `(t_start, t_end)`, applied as input
    /// events during the run. One at `t_end` would change nothing observable.
    #[must_use]
    pub fn events_within(&self, t_start: f64, t_end: f64) -> &[InputBreakpoint] {
        let first = self.breakpoints.partition_point(|p| p.time <= t_start);
        let last = self.breakpoints.partition_point(|p| p.time < t_end);
        &self.breakpoints[first..last.max(first)]
    }

    /// Every scalar input name the schedule writes.
    pub fn input_names(&self) -> impl Iterator<Item = &str> {
        self.breakpoints
            .iter()
            .flat_map(|p| p.values.iter().map(|(name, _)| name.as_str()))
    }
}

#[cfg(test)]
mod tests {
    use super::{InputBreakpoint, InputSchedule};

    fn at(time: f64, values: &[(&str, f64)]) -> InputBreakpoint {
        InputBreakpoint {
            time,
            values: values.iter().map(|(n, v)| ((*n).to_owned(), *v)).collect(),
        }
    }

    #[test]
    fn input_schedule_splits_start_values_from_run_events() {
        let schedule = InputSchedule::new(vec![
            at(-1.0, &[("u", 1.0), ("v", 5.0)]),
            at(0.0, &[("u", 2.0)]),
            at(0.5, &[("u", 3.0)]),
            at(1.0, &[("v", 6.0)]),
        ])
        .unwrap();
        assert_eq!(
            schedule.values_at_start(0.0),
            vec![("u".to_owned(), 2.0), ("v".to_owned(), 5.0)]
        );
        let events: Vec<f64> = schedule
            .events_within(0.0, 1.0)
            .iter()
            .map(|p| p.time)
            .collect();
        assert_eq!(
            events,
            [0.5],
            "the start and end instants are not run events"
        );
        assert!(schedule.events_within(2.0, 3.0).is_empty());
    }

    #[test]
    fn input_schedule_rejects_unordered_and_non_finite_breakpoints() {
        assert!(InputSchedule::new(vec![at(1.0, &[]), at(1.0, &[])]).is_err());
        assert!(InputSchedule::new(vec![at(1.0, &[]), at(0.5, &[])]).is_err());
        assert!(InputSchedule::new(vec![at(f64::NAN, &[])]).is_err());
        assert!(InputSchedule::new(vec![at(0.0, &[("u", f64::INFINITY)])]).is_err());
        assert!(InputSchedule::default().is_empty());
    }
}
