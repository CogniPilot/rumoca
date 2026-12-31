//! The public observation coordinate and its accepted-step assertion scope.

use super::*;

/// Which algebraic slots an observation coordinate settles. Everything else
/// a public observation refreshes (delay values, clock activation lanes and
/// the observation-time discrete rows) is refreshed in both.
#[derive(Clone, Copy)]
enum ObservationScope {
    /// Every algebraic and output slot: the public observation.
    Public,
    /// The closure the unclocked error assertions read at an accepted step,
    /// as Solve IR issues it in the accepted-step assertion refresh plan.
    AcceptedStepAssertions,
}

impl SolveMeKernel {
    /// Build one atomic public observation outside Event Mode.
    ///
    /// Periodic activation lanes are true only while Event Mode consumes a
    /// tick; MLS event indicators are false on either public side. Rewriting
    /// those hidden lanes and the construction-issued dependent discrete rows
    /// in cloned storage prevents an event-internal pulse from leaking into
    /// public output without mutating the component's canonical event state.
    pub(in crate::fmi_me::kernel) fn observation_coordinate(
        &self,
        buffers: ObservationBuffers,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        self.scoped_observation_coordinate(ObservationScope::Public, buffers)
    }

    /// The observation coordinate with only the algebraic closure the
    /// unclocked error assertions read settled: every slot such a condition,
    /// or an observation-refreshed owner it may read through, reads holds its
    /// public value; other algebraic and output slots keep their last values.
    pub(in crate::fmi_me::kernel) fn accepted_step_assertion_coordinate(
        &self,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        self.scoped_observation_coordinate(
            ObservationScope::AcceptedStepAssertions,
            ObservationBuffers::default(),
        )
    }

    fn scoped_observation_coordinate(
        &self,
        scope: ObservationScope,
        buffers: ObservationBuffers,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        let time = self.public_time_eval_time(self.time);
        let mut parameters = observation_storage(buffers.parameters, self.params.len())?;
        parameters.extend_from_slice(&self.params);
        let guess = self.solver_y_guess.borrow();
        let Some(algebraics) = guess.get(self.states.len()..) else {
            return Err(contract(format!(
                "observation solver vector has {} entries for {} state values",
                guess.len(),
                self.states.len()
            )));
        };
        let mut solver_y = observation_storage(buffers.solver_y, guess.len())?;
        solver_y.extend_from_slice(&self.states);
        solver_y.extend_from_slice(algebraics);
        drop(guess);
        self.refresh_public_observation_coordinate(solver_y, parameters, time, scope)
    }

    /// Settle the algebraic slots `scope` names: the full algebraic and
    /// output plan, or the accepted-step assertion plan Solve IR issues.
    fn refresh_scoped_algebraics(
        &self,
        scope: ObservationScope,
        time: f64,
        solver_y: &mut [f64],
        parameters: &[f64],
        settle: AlgebraicSettle,
    ) -> Result<(), MeError> {
        match scope {
            ObservationScope::Public => self.runtime.refresh_algebraic_and_output_slots_certified(
                time,
                solver_y,
                parameters,
                settle.tol,
                settle.max_iters,
            ),
            ObservationScope::AcceptedStepAssertions => self
                .runtime
                .refresh_accepted_step_assertion_slots_certified(
                    time,
                    solver_y,
                    parameters,
                    settle.tol,
                    settle.max_iters,
                ),
        }
        .map_err(MeError::from)
    }

    fn refresh_public_observation_coordinate(
        &self,
        mut solver_y: Vec<f64>,
        mut parameters: Vec<f64>,
        time: f64,
        scope: ObservationScope,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            let y = self.native_coordinate(time, &solver_y, &parameters)?;
            return Ok((y, parameters));
        }
        let settle = self.numerics_settle();
        if solver_y.len() != self.runtime.solver_count() {
            return Err(contract(format!(
                "observation solver vector has {} entries for {} solver values",
                solver_y.len(),
                self.runtime.solver_count()
            )));
        }
        if self.runtime.has_delay_channels() {
            self.runtime
                .refresh_delay_values(time, &solver_y, &mut parameters)
                .map_err(MeError::from)?;
        }
        write_observation_clock_activation_params(self.runtime.model(), &mut parameters);
        // Seed the coupled public fixed point from the already settled
        // component coordinate. Direct activation aliases therefore update
        // before the first algebraic projection, while a row that depends on
        // an activation-sensitive algebraic is corrected by the checked loop
        // below after that projection.
        self.runtime
            .refresh_observation_discrete_rows(
                &mut solver_y,
                &mut parameters,
                time,
                settle.tol,
                settle.max_iters,
            )
            .map_err(MeError::from)?;
        // Public values need coordinate convergence: a small residual can hide
        // a large variable error in a nearly singular algebraic block. Both
        // refreshes retain the frozen continuous-state prefix of this snapshot.
        self.refresh_scoped_algebraics(scope, time, &mut solver_y, &parameters, settle)?;
        if !self
            .runtime
            .model()
            .problem
            .discrete
            .observation_refresh_reads_y
        {
            return Ok((solver_y, parameters));
        }
        for _ in 0..settle.max_iters {
            let changed = self
                .runtime
                .refresh_observation_discrete_rows(
                    &mut solver_y,
                    &mut parameters,
                    time,
                    settle.tol,
                    settle.max_iters,
                )
                .map_err(MeError::from)?;
            if !changed {
                return Ok((solver_y, parameters));
            }
            self.refresh_scoped_algebraics(scope, time, &mut solver_y, &parameters, settle)?;
        }
        Err(MeError::from(
            crate::runtime::solve_ops::RuntimeSolveError::solve_ir(
                "public observation refresh did not converge",
            ),
        ))
    }

    pub(in crate::fmi_me::kernel) fn refresh_initial_observation(
        &self,
        observation: &InitialEventObservation,
    ) -> Result<MeObservation, MeError> {
        let (solver_y, parameters) = self.refresh_public_observation_coordinate(
            observation.y.clone(),
            observation.p.clone(),
            observation.t,
            ObservationScope::Public,
        )?;
        Ok(MeObservation {
            time: observation.t,
            solver_y,
            parameters,
            instance_brand: Rc::clone(&self.instance_brand),
            parameter_stamp: None,
        })
    }
}

fn observation_storage(mut values: Vec<f64>, entries: usize) -> Result<Vec<f64>, MeError> {
    values.clear();
    values
        .try_reserve_exact(entries)
        .map_err(|_| MeError::Allocation {
            context: "observation coordinate",
            entries,
        })?;
    Ok(values)
}
