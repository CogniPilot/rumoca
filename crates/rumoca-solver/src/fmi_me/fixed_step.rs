//! A fixed-step classical RK4 drive of one component through the Model
//! Exchange calls a fixed-step importer makes: the four stage derivatives,
//! then the accepted point, the completed integrator step, and event
//! iteration at scheduled boundaries and requested chart switches. A
//! generated component driven by the same calls is compared with it step
//! for step, including chart switches (SPEC_0040 STRUCT-T07).

use crate::SimTermination;
use crate::fixed_step::{ExplicitStages, duration as remaining, endpoint, grid_count, grid_time};

use super::integrator::reached_event_time;
use super::session::{MeSessionError, update_discrete_states_to_completion};
use super::{
    MeCompletedIntegratorStep, MeError, MeEventCause, MeEventEntry, MeInstanceConfig,
    MeModelArtifact, MeTime, SolveMeKernel,
};

/// One reduced-chart switch the drive requested at an accepted step.
#[derive(Clone, Debug, PartialEq)]
pub struct FixedStepChartSwitch {
    /// The accepted step, counted from one.
    pub step: usize,
    pub time: f64,
    pub from: usize,
    pub to: usize,
    /// The active chart's and the target's conditioning at the request.
    pub sigma_active: f64,
    pub sigma_target: f64,
}

/// The states after every accepted step (and any event at it) and the chart
/// switches requested along the way.
#[derive(Clone, Debug, Default)]
pub struct FixedStepRun {
    pub times: Vec<f64>,
    pub states: Vec<Vec<f64>>,
    pub switches: Vec<FixedStepChartSwitch>,
    /// The model's termination request, when the final row is an event stop.
    pub termination: Option<SimTermination>,
}

struct FixedStepImporter {
    kernel: SolveMeKernel,
    stages: ExplicitStages,
    states: Vec<f64>,
    time: f64,
    stop: f64,
    next_event_time: Option<f64>,
    run: FixedStepRun,
}

/// Drive `artifact` from time zero to `stop` in steps of `step`, with the
/// component's default refresh tolerance as the FMI tolerance. The drive is an
/// importer, so the component refreshes from its committed seed
/// (`RefreshExecutor::ImporterDriven`, SPEC_0044 ME-PROJ-005), as the
/// generated component it is compared with does.
pub fn fixed_step_rk4(
    artifact: &MeModelArtifact,
    step: f64,
    stop: f64,
) -> Result<FixedStepRun, MeError> {
    if !(step.is_finite() && step > 0.0) {
        return Err(MeError::Contract {
            reason: "fixed step must be finite and positive".into(),
        });
    }
    let tolerance = rumoca_eval_solve::projection_policy::ALGEBRAIC_REFRESH_TOLERANCE;
    let config = MeInstanceConfig::new("fixed-step", tolerance, 0.0, stop)?.importer_driven();
    let mut kernel = SolveMeKernel::instantiate(artifact.source(), &config)?;
    kernel.enter_initialization_mode()?;
    kernel.exit_initialization_mode()?;
    let mut importer = FixedStepImporter {
        kernel,
        stages: ExplicitStages::named("Classical", artifact.continuous_state_count()).map_err(
            |error| MeError::Contract {
                reason: error.to_string(),
            },
        )?,
        states: vec![0.0; artifact.continuous_state_count()],
        time: 0.0,
        stop,
        next_event_time: None,
        run: FixedStepRun::default(),
    };
    importer.settle_events()?;
    let steps = grid_count(stop, step);
    for index in 1..=steps {
        if importer.run.termination.is_some() {
            break;
        }
        let time = if index == steps {
            stop
        } else {
            grid_time(index, step)
        };
        importer.advance_to_output(index, time, step)?;
    }
    Ok(importer.run)
}

impl FixedStepImporter {
    fn advance_to_output(&mut self, index: usize, time: f64, step: f64) -> Result<(), MeError> {
        let nominal_start = grid_time(index - 1, step);
        let mut duration = if self.time.to_bits() == nominal_start.to_bits() {
            step
        } else {
            remaining(self.time, time)
        };
        while let Some(event_time) = self
            .next_event_time
            .filter(|event| *event < time || reached_event_time(Some(*event), time).is_some())
        {
            self.advance_to_scheduled_boundary(event_time)?;
            self.settle_boundary(MeEventCause::TimeEvent)?;
            if self.run.termination.is_some() {
                return Ok(());
            }
            if self.next_event_time.is_some_and(|next| next <= event_time) {
                return Err(MeError::Contract {
                    reason: format!("scheduled event did not advance beyond {event_time}"),
                });
            }
            duration = if reached_event_time(Some(event_time), time).is_some() {
                0.0
            } else {
                remaining(self.time, time)
            };
        }
        if duration > 0.0
            && self
                .complete_step(duration, MeTime::at(time))?
                .enter_event_mode
        {
            self.settle_step_event(index)?;
        }
        if self.run.termination.is_none() {
            self.record(time);
        }
        Ok(())
    }

    fn advance_to_scheduled_boundary(&mut self, event_time: f64) -> Result<(), MeError> {
        if event_time > self.time {
            self.complete_step(
                remaining(self.time, event_time),
                MeTime::new(event_time, Some(event_time)),
            )?;
            return Ok(());
        }
        if reached_event_time(Some(event_time), self.time).is_some() {
            self.kernel.set_time(MeTime::at(event_time))?;
            self.time = event_time;
            return Ok(());
        }
        Err(MeError::Contract {
            reason: format!(
                "scheduled event at {event_time} precedes accepted time {}",
                self.time
            ),
        })
    }

    fn complete_step(
        &mut self,
        duration: f64,
        end: MeTime,
    ) -> Result<MeCompletedIntegratorStep, MeError> {
        let boundary = end.event_boundary;
        let last = boundary.unwrap_or_else(|| endpoint(self.time, duration));
        let candidate = self.stages.evaluate(
            self.time,
            &self.states,
            duration,
            last,
            |at, point, slope| {
                self.kernel.set_time(MeTime::new(at, boundary))?;
                self.kernel.set_continuous_states(point)?;
                self.kernel.continuous_state_derivatives_into(slope)
            },
        )?;
        self.states.copy_from_slice(candidate);
        self.kernel.set_time(MeTime::at(end.time))?;
        self.kernel.set_continuous_states(&self.states)?;
        let completed = self.kernel.completed_integrator_step(true)?;
        self.time = end.time;
        Ok(completed)
    }

    fn settle_step_event(&mut self, index: usize) -> Result<(), MeError> {
        if let Some((from, to, sigma_active, sigma_target)) = self.kernel.requested_chart_switch() {
            self.run.switches.push(FixedStepChartSwitch {
                step: index,
                time: self.time,
                from,
                to,
                sigma_active,
                sigma_target,
            });
        }
        self.settle_boundary(MeEventCause::BasisChange)
    }

    fn settle_boundary(&mut self, cause: MeEventCause) -> Result<(), MeError> {
        self.kernel.enter_event_mode(MeEventEntry {
            cause,
            event_time: self.time,
            horizon: self.stop,
        })?;
        self.settle_events()
    }

    fn settle_events(&mut self) -> Result<(), MeError> {
        let discrete =
            update_discrete_states_to_completion(&mut self.kernel, self.time).map_err(|error| {
                match error {
                    MeSessionError::Component(cause) => cause,
                    other => MeError::Contract {
                        reason: other.to_string(),
                    },
                }
            })?;
        if let Some(termination) = discrete.terminate_simulation {
            self.kernel.get_continuous_states(&mut self.states)?;
            self.kernel.terminate()?;
            self.record(self.time);
            self.run.termination = Some(termination);
            return Ok(());
        }
        self.next_event_time = discrete.next_event_time;
        self.kernel.enter_continuous_time_mode()?;
        self.kernel.get_continuous_states(&mut self.states)
    }

    fn record(&mut self, time: f64) {
        self.run.times.push(time);
        self.run.states.push(self.states.clone());
    }
}
