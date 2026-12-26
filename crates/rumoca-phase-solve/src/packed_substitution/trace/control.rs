//! Follow the original region and fault order while constructing the trace.

use rumoca_core::StructuredIndexDomain;
use rumoca_ir_solve::{SolveConditionalArm, SolveOperation, SolveProgramRegion};

use super::{Cell, Completed, Frame, State, Trace, Value};

impl<'source> Trace<'source> {
    pub(super) fn control(
        &mut self,
        frame: &mut Frame<'source>,
        operation: &'source SolveOperation,
    ) -> Option<()> {
        use SolveOperation as O;
        let (destinations, completed): (&[rumoca_ir_solve::SolveRegisterId], _) = match operation {
            O::Call {
                assertion_forwarding,
                owner,
                arguments,
                destinations,
                state_arguments,
                state_destinations,
                runtime_arguments,
                runtime_destinations,
                ..
            } if runtime_arguments.is_empty() && runtime_destinations.is_empty() => {
                let values = frame.values(arguments)?;
                let states = state_arguments
                    .iter()
                    .map(|state| frame.states[state.index()].clone())
                    .collect::<Option<Vec<_>>>()?;
                self.enter_forwarding(assertion_forwarding);
                let completed = self.owner(*owner, values, states);
                self.leave_forwarding();
                let completed = completed?;
                Self::publish_states(frame, state_destinations, &completed.states)?;
                (destinations, completed)
            }
            O::Fold {
                domain,
                initial,
                captures,
                state_captures,
                destinations,
                transition,
                continuation,
            } => {
                let count = domain.scalar_count().ok()?;
                // An expression trace follows the checked tuple iterator and
                // tests the continuation before taking each pass, including
                // the first. A scheduled fold still requires one binder.
                let tuples = self.defers_assertions() && !self.probes(operation);
                if (domain.binders.len() != 1 && !tuples)
                    || continuation.is_none() && count > self.max_passes
                {
                    return None;
                }
                let carried = frame.values(initial)?;
                let captures = frame.values(captures)?;
                if self.probes(operation) {
                    // The schedule trace stops at its fold.
                    let points: Vec<Vec<i64>> = domain.index_tuple_iter().ok()?.collect();
                    let passes = self.probe_fold(points, carried, &captures, transition);
                    self.probe.as_mut()?.passes = passes;
                    return None;
                }
                let states = state_captures
                    .iter()
                    .map(|source| frame.states[source.index()].clone())
                    .collect::<Option<Vec<_>>>()?;
                let points = domain.index_tuple_iter().ok()?;
                let values = self.fold(
                    points,
                    carried,
                    &captures,
                    &states,
                    transition,
                    continuation.as_deref(),
                )?;
                (destinations, Completed::stateless(values))
            }
            O::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => {
                let test = frame.cell(*condition)?;
                let tuple = frame.values(captures)?;
                let values = self.conditional(test, tuple, if_true, else_ifs, otherwise)?;
                (destinations, Completed::stateless(values))
            }
            O::AssignedConditional { program } => {
                let test = frame.cell(program.condition())?;
                let states = program
                    .state_captures()
                    .iter()
                    .map(|state| frame.states[state.index()].clone())
                    .collect::<Option<Vec<_>>>()?;
                let values = frame.values(program.captures())?;
                let completed = self.assigned_conditional(
                    test,
                    values,
                    states,
                    (program.if_true(), program.if_false()),
                )?;
                Self::publish_states(frame, program.state_destinations(), &completed.states)?;
                (program.destinations(), completed)
            }
            _ => return None,
        };
        self.publish(frame, destinations, completed.values)
    }

    pub(super) fn map_values(
        &mut self,
        domain: &StructuredIndexDomain,
        captures: Vec<Value>,
        body: &'source SolveProgramRegion,
    ) -> Option<Value> {
        if domain.scalar_count().ok()? > self.max_passes {
            return None;
        }
        let mut result = Vec::new();
        let integer = body.body().arithmetic().integer_domain();
        for point in domain.index_tuple_iter().ok()? {
            let mut values = captures.clone();
            for coordinate in point {
                integer.contains(coordinate).then_some(())?;
                values.push(vec![self.expressions.integer(coordinate)]);
            }
            let [mapped]: [Value; 1] = self.normal(body, values, Vec::new())?.try_into().ok()?;
            result.extend(mapped);
        }
        Some(result)
    }

    fn fold(
        &mut self,
        points: impl Iterator<Item = Vec<i64>>,
        mut carried: Vec<Value>,
        captures: &[Value],
        states: &[State],
        transition: &'source SolveProgramRegion,
        continuation: Option<&'source SolveProgramRegion>,
    ) -> Option<Vec<Value>> {
        // Data-dependent stops in pass order, each with the tuple it keeps.
        // Other proofs admit one; an expression trace chains them.
        let mut stops: Vec<(Cell, Vec<Value>)> = Vec::new();
        let chained = self.defers_assertions();
        for (pass, point) in points.enumerate() {
            let domain = transition.body().arithmetic().integer_domain();
            if point.iter().any(|&coordinate| !domain.contains(coordinate)) {
                return None;
            }
            let mut values = carried.clone();
            values.extend_from_slice(captures);
            values.extend(
                point
                    .into_iter()
                    .map(|value| vec![self.expressions.integer(value)]),
            );
            let pending: Vec<(Cell, bool)> = stops.iter().map(|(test, _)| (*test, true)).collect();
            let test = self.under_all(&pending, |trace| {
                trace.fold_test(continuation, &values, states, None)
            })?;
            match self.expressions.known_bool(test) {
                Some(false) => break,
                Some(true) if pass < self.max_passes => {}
                None if pass < self.max_passes && (chained || stops.is_empty()) => {
                    stops.push((test, carried.clone()));
                }
                _ => return None,
            }
            let pending: Vec<(Cell, bool)> = stops.iter().map(|(test, _)| (*test, true)).collect();
            let next = self.under_all(&pending, |trace| {
                trace.normal(transition, values, states.to_vec())
            })?;
            carried = next;
        }
        // `t1 ? (t2 ? ... : c1) : c0`, built from the last stop outward.
        stops
            .into_iter()
            .rev()
            .try_fold(carried, |kept, (test, skipped)| {
                self.merge(test, kept, skipped)
            })
    }

    /// Whether `operation` is the fold a pass-schedule probe targets.
    fn probes(&self, operation: &SolveOperation) -> bool {
        self.probe
            .as_ref()
            .is_some_and(|probe| probe.matches(self.active.last().copied(), operation))
    }

    fn under_all<T>(
        &mut self,
        facts: &[(Cell, bool)],
        body: impl FnOnce(&mut Self) -> Option<T>,
    ) -> Option<T> {
        let previous = self.assumptions.len();
        self.assumptions.extend_from_slice(facts);
        let result = body(self);
        self.assumptions.truncate(previous);
        result
    }

    fn fold_test(
        &mut self,
        continuation: Option<&'source SolveProgramRegion>,
        values: &[Value],
        states: &[State],
        pending: Option<(Cell, bool)>,
    ) -> Option<Cell> {
        let Some(continuation) = continuation else {
            return Some(self.expressions.boolean(true));
        };
        let results = self.under(pending, |trace| {
            trace.normal(continuation, values.to_vec(), states.to_vec())
        })?;
        let [value] = results.as_slice() else {
            return None;
        };
        let [test] = value.as_slice() else {
            return None;
        };
        Some(*test)
    }

    fn conditional(
        &mut self,
        test: Cell,
        tuple: Vec<Value>,
        yes: &'source SolveProgramRegion,
        arms: &'source [SolveConditionalArm],
        no: &'source SolveProgramRegion,
    ) -> Option<Vec<Value>> {
        match self.expressions.known_bool(test) {
            Some(true) => self.normal(yes, tuple, Vec::new()),
            Some(false) => self.later_arms(tuple, arms, no),
            None => {
                let yes = self.under(Some((test, true)), |trace| {
                    trace.normal(yes, tuple.clone(), Vec::new())
                })?;
                let no = self.under(Some((test, false)), |trace| {
                    trace.later_arms(tuple, arms, no)
                })?;
                self.merge(test, yes, no)
            }
        }
    }

    fn assigned_conditional(
        &mut self,
        test: Cell,
        values: Vec<Value>,
        states: Vec<State>,
        (yes, no): (&'source SolveProgramRegion, &'source SolveProgramRegion),
    ) -> Option<Completed> {
        match self.expressions.known_bool(test) {
            Some(true) => self.run(yes.body(), values, states),
            Some(false) => self.run(no.body(), values, states),
            None => {
                let yes = self.under(Some((test, true)), |trace| {
                    trace.run(yes.body(), values.clone(), states.clone())
                })?;
                let no = self.under(Some((test, false)), |trace| {
                    trace.run(no.body(), values, states)
                })?;
                if yes.states.len() != no.states.len() {
                    return None;
                }
                let states = yes
                    .states
                    .into_iter()
                    .zip(no.states)
                    .map(|(yes, no)| State::join(test, yes, no))
                    .collect::<Option<_>>()?;
                Some(Completed {
                    values: self.merge(test, yes.values, no.values)?,
                    states,
                })
            }
        }
    }

    fn later_arms(
        &mut self,
        mut tuple: Vec<Value>,
        arms: &'source [SolveConditionalArm],
        no: &'source SolveProgramRegion,
    ) -> Option<Vec<Value>> {
        for (index, arm) in arms.iter().enumerate() {
            let returned = self.normal(arm.guard(), tuple.clone(), Vec::new())?;
            let mut outputs = returned.into_iter();
            let [test] = outputs.next()?.try_into().ok()?;
            if arm.rebinds().len() != outputs.len() {
                return None;
            }
            for (&position, value) in arm.rebinds().iter().zip(outputs) {
                *tuple.get_mut(position)? = value;
            }
            match self.expressions.known_bool(test) {
                Some(true) => return self.normal(arm.body(), tuple, Vec::new()),
                Some(false) => {}
                None if arms.len() - index <= 65 => {
                    return self.conditional(test, tuple, arm.body(), &arms[index + 1..], no);
                }
                None => return None,
            }
        }
        self.normal(no, tuple, Vec::new())
    }

    pub(in crate::packed_substitution) fn normal(
        &mut self,
        region: &'source SolveProgramRegion,
        values: Vec<Value>,
        states: Vec<State>,
    ) -> Option<Vec<Value>> {
        let completed = self.run(region.body(), values, states)?;
        completed.states.is_empty().then_some(completed.values)
    }

    fn under<T>(
        &mut self,
        fact: Option<(Cell, bool)>,
        body: impl FnOnce(&mut Self) -> Option<T>,
    ) -> Option<T> {
        let Some(fact) = fact else { return body(self) };
        self.assumptions.push(fact);
        let result = body(self);
        self.assumptions.pop();
        result
    }

    fn merge(&mut self, test: Cell, yes: Vec<Value>, no: Vec<Value>) -> Option<Vec<Value>> {
        if yes.len() != no.len() {
            return None;
        }
        yes.into_iter()
            .zip(no)
            .map(|(a, b)| self.expressions.select_value(test, a, b))
            .collect()
    }

    fn publish_states(
        frame: &mut Frame<'_>,
        destinations: &[rumoca_ir_solve::SolveAssignedStateId],
        values: &[State],
    ) -> Option<()> {
        if destinations.len() != values.len() {
            return None;
        }
        for (destination, value) in destinations.iter().zip(values) {
            frame.states[destination.index()] = Some(value.clone());
        }
        Some(())
    }
}
