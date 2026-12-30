//! The retained opaque derivative handle and its host-private activation
//! controller (SPEC_0044 §6, ME-INT-001/002).
//!
//! A persistent implicit method cannot store a capability lent for the duration
//! of one call, and rebuilding its problem on every accepted step would discard
//! exactly the order and difference history SPEC_0044 §7 requires evidence
//! against. The contract is therefore one *retained* handle whose reachability
//! is governed by a host-owned activation state rather than by a Rust lifetime.
//!
//! [`MeDerivativeHandle`] is the whole plugin-visible surface: one opaque,
//! non-`Clone` value naming no kernel, no Solve root, no FMI lifecycle
//! transition, no event/root/trace policy, and no concrete solver. A plugin may
//! store it inside a persistent numerical problem. It may evaluate through it
//! only while the host is executing `initialize`, exactly one `advance`, or
//! `truncate_reset`; during `sample` and outside every host call the capability
//! is inactive and every request is a typed contract failure.
//!
//! [`MeDerivativeController`] is the other half and never leaves the common
//! host. It owns activation, issues one handle per `initialize`, and reads the
//! latched failure. The shared cell behind both is an implementation detail: no
//! public API names it, and no public API hands out an `Rc`.

use std::{
    cell::{Cell, RefCell},
    rc::Rc,
};

use super::{MeCartesianPartition, MeIntegrationError, MeNumericalFailure};
use crate::fmi_me::finite::FiniteValues;
use crate::fmi_me::{MeError, MeTime, instance::MeKernelCell};

thread_local! {
    static TRIAL_DISCARDS: Cell<u64> = const { Cell::new(0) };
}

/// Recoverable trial discards recorded on this thread since the last
/// [`reset_trial_discard_count`]: failed evaluations the handle offered the
/// integrator to reject and retry instead of latching them.
#[must_use]
pub fn trial_discard_count() -> u64 {
    TRIAL_DISCARDS.with(Cell::get)
}

pub fn reset_trial_discard_count() {
    TRIAL_DISCARDS.with(|count| count.set(0));
}

/// What a handle actually evaluates.
///
/// Host-private, so the concrete component source and its constructor are not
/// nameable from a plugin and no plugin-visible type mentions the FMI kernel.
pub(in crate::fmi_me) trait MeDerivativeComponent {
    fn state_count(&self) -> usize;

    fn cartesian_partition(&self) -> Option<MeCartesianPartition> {
        None
    }

    /// Standard typed getter composition; unsupported components refuse.
    fn float64_values_into(
        &self,
        _time: f64,
        _states: &[f64],
        _event_boundary: Option<f64>,
        _references: &[u32],
        _values: &mut [f64],
    ) -> Result<(), MeError> {
        Err(MeError::Contract {
            reason: "the component has no ordinary Float64 getter capability".into(),
        })
    }

    /// `fmi3SetTime` + `fmi3SetContinuousStates` +
    /// `fmi3GetContinuousStateDerivatives`.
    fn derivatives_into(
        &self,
        time: f64,
        states: FiniteValues<'_>,
        event_boundary: Option<f64>,
        out: &mut [f64],
    ) -> Result<(), MeError>;

    /// `fmi3SetTime` + `fmi3SetContinuousStates` +
    /// `fmi3GetDirectionalDerivative`.
    fn directional_derivative_into(
        &self,
        time: f64,
        states: &[f64],
        event_boundary: Option<f64>,
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeError>;

    /// Request an action of a finite full Jacobian for matrix assembly.
    /// Components without that optional product keep their directional base.
    fn solver_jacobian_action_into(
        &self,
        time: f64,
        states: &[f64],
        event_boundary: Option<f64>,
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeError> {
        self.directional_derivative_into(time, states, event_boundary, seed, out)
    }

    /// Whether every failed evaluation is a recoverable trial discard rather
    /// than a failure, not only one that found a value that is not finite: a
    /// component that switches reduced charts refuses a trial point
    /// its active chart cannot certify, and the plugin retries a smaller step
    /// (SPEC_0040 STRUCT-T07 constraint-fold chart rows).
    fn discards_failed_trials(&self) -> bool;

    /// Append ascending identifiers of root domains changed at the last evaluation.
    fn departed_domains(&self, _out: &mut Vec<usize>) -> Result<(), MeError> {
        Ok(())
    }

    /// Rows per state column of the state Jacobian's structural pattern: a
    /// superset of the nonzeros of every directional derivative, or `None`
    /// when the component proves none.
    fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]>;

    /// The Solve IR kinematic states, ascending: the states whose derivatives
    /// stay exact at a point that differs from the last full evaluation only in
    /// the other states. Empty when the component issues none.
    fn kinematic_states(&self) -> &[usize] {
        &[]
    }

    /// `fmi3SetTime` + `fmi3SetContinuousStates` + the kinematic entries of
    /// the state derivatives, without a new algebraic refresh. Only the
    /// entries of [`Self::kinematic_states`] are written.
    fn kinematic_derivatives_into(
        &self,
        _time: f64,
        _states: FiniteValues<'_>,
        _event_boundary: Option<f64>,
        _out: &mut [f64],
    ) -> Result<(), MeError> {
        Err(MeError::Contract {
            reason: "the component issues no kinematic states".to_owned(),
        })
    }
}

/// The sole production derivative source: the one leased FMI component.
struct KernelDerivatives {
    kernel: Rc<MeKernelCell>,
    state_count: usize,
    state_jacobian_columns: Option<Rc<[Vec<usize>]>>,
    kinematic_states: Rc<[usize]>,
    discards_failed_trials: bool,
    cartesian_partition: Option<MeCartesianPartition>,
}

impl MeDerivativeComponent for KernelDerivatives {
    fn state_count(&self) -> usize {
        self.state_count
    }

    fn cartesian_partition(&self) -> Option<MeCartesianPartition> {
        self.cartesian_partition.clone()
    }

    #[cfg(feature = "native-wasm")]
    fn float64_values_into(
        &self,
        time: f64,
        states: &[f64],
        event_boundary: Option<f64>,
        references: &[u32],
        values: &mut [f64],
    ) -> Result<(), MeError> {
        self.kernel.borrow_mut()?.float64_values_at(
            time,
            states,
            event_boundary,
            references,
            values,
        )
    }

    fn derivatives_into(
        &self,
        time: f64,
        states: FiniteValues<'_>,
        event_boundary: Option<f64>,
        out: &mut [f64],
    ) -> Result<(), MeError> {
        let mut kernel = self.kernel.borrow_mut()?;
        kernel.set_time(MeTime::new(time, event_boundary))?;
        kernel.set_finite_continuous_states(states)?;
        kernel.continuous_state_derivatives_into(out)
    }

    fn departed_domains(&self, out: &mut Vec<usize>) -> Result<(), MeError> {
        self.kernel.borrow_mut()?.departed_frozen_domains(out)
    }

    fn directional_derivative_into(
        &self,
        time: f64,
        states: &[f64],
        event_boundary: Option<f64>,
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeError> {
        let mut kernel = self.kernel.borrow_mut()?;
        kernel.set_time(MeTime::new(time, event_boundary))?;
        kernel.set_continuous_states(states)?;
        kernel.get_directional_derivative(seed, out)
    }

    fn discards_failed_trials(&self) -> bool {
        self.discards_failed_trials
    }

    fn solver_jacobian_action_into(
        &self,
        time: f64,
        states: &[f64],
        event_boundary: Option<f64>,
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeError> {
        let mut kernel = self.kernel.borrow_mut()?;
        kernel.set_time(MeTime::new(time, event_boundary))?;
        kernel.set_continuous_states(states)?;
        kernel.get_solver_jacobian_action(seed, out)
    }

    fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]> {
        self.state_jacobian_columns.as_deref()
    }

    fn kinematic_states(&self) -> &[usize] {
        &self.kinematic_states
    }

    fn kinematic_derivatives_into(
        &self,
        time: f64,
        states: FiniteValues<'_>,
        event_boundary: Option<f64>,
        out: &mut [f64],
    ) -> Result<(), MeError> {
        let mut kernel = self.kernel.borrow_mut()?;
        kernel.set_time(MeTime::new(time, event_boundary))?;
        kernel.set_finite_continuous_states(states)?;
        kernel.kinematic_state_derivatives_into(out)
    }
}

fn trial_states(time: f64, states: &[f64]) -> Result<FiniteValues<'_>, MeIntegrationError> {
    FiniteValues::new(states).map_err(|_| {
        MeIntegrationError::from(MeError::NonFiniteValue {
            message: format!("trial state at t={time} is not finite"),
        })
    })
}

/// The authored message for a recorded trial fault's code, or `None` when its
/// author has none for that code.
pub(in crate::fmi_me) type TrialFaultMessages =
    Box<dyn Fn(rumoca_ir_solve::SolveTrialFaultCode) -> Option<String>>;

/// The activation state and the latched failure the handle and the controller
/// share.
///
/// Private, unnameable, and never handed out: "the backend retains a handle"
/// and "the host retains the controller" are the only two facts either side of
/// the boundary can observe.
struct DerivativeCell {
    component: Box<dyn MeDerivativeComponent>,
    /// The authored messages a recorded trial fault reports, from a component
    /// that has them; `None` leaves the solver's own error standing.
    trial_fault_messages: Option<TrialFaultMessages>,
    active: Cell<bool>,
    event_boundary: Cell<Option<f64>>,
    pending: RefCell<Option<MeIntegrationError>>,
    /// The first trial discard of the current host call, and whether the
    /// plugin acknowledged it by rejecting its trial.
    discard: RefCell<Option<MeIntegrationError>>,
    discard_taken: Cell<bool>,
    /// The time bits and states of the last full evaluation that succeeded in
    /// the current host call; the time is `None` when there is none.
    evaluated: RefCell<(Option<u64>, Vec<f64>)>,
    root_probe_current: Cell<bool>,
    /// The first trial fault a trial-point evaluation recorded since the last
    /// accepted step or event, with its trial time (SolveTrialFaultClear).
    trial_fault: Cell<Option<(rumoca_ir_solve::SolveTrialFaultCode, f64)>>,
    /// The times of trial points at which the component found a value that is
    /// not finite, since the last event or input change. A later step may
    /// cover such a time without a stage there, so the host evaluates the
    /// accepted trajectory at each one it covers.
    refused_times: RefCell<Vec<f64>>,
}

impl DerivativeCell {
    /// The activation gate SPEC_0044 §6's ruling puts in front of every
    /// derivative request.
    fn require_active(&self, operation: &'static str) -> Result<(), MeIntegrationError> {
        if self.active.get() {
            return Ok(());
        }
        Err(MeIntegrationError::DerivativeCapabilityInactive { operation })
    }

    /// Latch the typed cause and hand the backend only the opaque refusal.
    ///
    /// Every public handle entry funnels through here, so no failure reaches a
    /// backend un-latched and none reaches it with its identity attached
    /// The first failure wins: a later one is a
    /// consequence of it.
    fn refuse(&self, error: MeIntegrationError) -> MeDerivativeRefused {
        let mut pending = self.pending.borrow_mut();
        if pending.is_none() {
            *pending = Some(error);
        }
        MeDerivativeRefused
    }

    /// Route one failed evaluation. A value that is not finite, and any
    /// evaluation failure of a discarding component, is recorded as a
    /// recoverable trial discard for the plugin to reject; every other failure
    /// is latched.
    fn fail(&self, error: MeIntegrationError) -> MeDerivativeRefused {
        let recoverable = match &error {
            MeIntegrationError::Component(failure) => match failure.kind() {
                MeError::NonFiniteDerivative { .. } | MeError::NonFiniteValue { .. } => true,
                MeError::Evaluation { .. } => self.component.discards_failed_trials(),
                _ => false,
            },
            _ => false,
        };
        if !recoverable {
            return self.refuse(error);
        }
        let mut discard = self.discard.borrow_mut();
        if discard.is_none() {
            *discard = Some(error);
        }
        self.discard_taken.set(false);
        TRIAL_DISCARDS.with(|count| count.set(count.get() + 1));
        MeDerivativeRefused
    }

    fn evaluate(
        &self,
        time: f64,
        states: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeIntegrationError> {
        self.require_active("a state-derivative evaluation")?;
        self.forget_evaluated_point();
        // A method that retries after a discard can form its next trial from
        // the discarded NaN values. That trial is one more point the component
        // cannot evaluate, not a contract failure.
        let checked = trial_states(time, states)?;
        // A trial point's evaluation runs in its own trial-fault scope, so a
        // failed presence check inside it is this instance's, at this time.
        let (evaluated, fault) = rumoca_eval_solve::with_trial_fault_scope(|| {
            self.component
                .derivatives_into(time, checked, self.event_boundary.get(), out)
        });
        if let Some(code) = fault
            && self.trial_fault.get().is_none()
        {
            self.trial_fault.set(Some((code, time)));
        }
        if let Err(failure) = &evaluated
            && matches!(
                failure.kind(),
                MeError::NonFiniteDerivative { .. } | MeError::NonFiniteValue { .. }
            )
        {
            self.refused_times.borrow_mut().push(time);
        }
        evaluated.map_err(MeIntegrationError::from)?;
        // A point that cannot be retained is simply not current: a later
        // kinematic request is then the typed refusal, never an abort.
        let mut evaluated = self.evaluated.borrow_mut();
        evaluated.1.clear();
        if evaluated.1.try_reserve_exact(states.len()).is_ok() {
            evaluated.1.extend_from_slice(states);
            evaluated.0 = Some(time.to_bits());
            self.root_probe_current.set(true);
        }
        Ok(())
    }

    fn forget_evaluated_point(&self) {
        self.evaluated.borrow_mut().0 = None;
        self.root_probe_current.set(false);
    }

    /// The kinematic derivatives at a point that differs from the last full
    /// evaluation of this host call only outside the kinematic states.
    fn evaluate_kinematic(
        &self,
        time: f64,
        states: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeIntegrationError> {
        self.require_active("a kinematic state-derivative evaluation")?;
        let current = {
            let (evaluated_time, evaluated_states) = &*self.evaluated.borrow();
            *evaluated_time == Some(time.to_bits())
                && evaluated_states.len() == states.len()
                && self.component.kinematic_states().iter().all(|&state| {
                    evaluated_states
                        .get(state)
                        .zip(states.get(state))
                        .is_some_and(|(before, now)| before.to_bits() == now.to_bits())
                })
        };
        if !current {
            return Err(MeIntegrationError::NoEvaluatedPoint { time });
        }
        let states = trial_states(time, states)?;
        self.root_probe_current.set(false);
        self.component
            .kinematic_derivatives_into(time, states, self.event_boundary.get(), out)
            .map_err(MeIntegrationError::from)
    }

    fn evaluate_directional(
        &self,
        time: f64,
        states: &[f64],
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeIntegrationError> {
        self.require_active("a directional-derivative evaluation")?;
        self.forget_evaluated_point();
        self.component
            .directional_derivative_into(time, states, self.event_boundary.get(), seed, out)
            .map_err(MeIntegrationError::from)
    }

    fn evaluate_solver_jacobian(
        &self,
        time: f64,
        states: &[f64],
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), MeIntegrationError> {
        self.require_active("a finite Jacobian assembly action")?;
        self.forget_evaluated_point();
        self.component
            .solver_jacobian_action_into(time, states, self.event_boundary.get(), seed, out)
            .map_err(MeIntegrationError::from)
    }
}

/// The retained opaque derivative handle a numerical plugin may store.
///
/// It is deliberately **not** `Clone`: a plugin can neither duplicate nor mint
/// one, and the host issues exactly one per [`MeIntegratorBackend::initialize`]
/// through its private controller. Nothing on this type names a kernel, a Solve
/// object, an FMI lifecycle transition, an event/root/trace policy, or a
/// concrete solver, so ME-INT-002's public-API scan has nothing to find.
///
/// [`MeIntegratorBackend::initialize`]: super::MeIntegratorBackend::initialize
pub struct MeDerivativeHandle {
    shared: Rc<DerivativeCell>,
}

impl std::fmt::Debug for MeDerivativeHandle {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("MeDerivativeHandle")
            .field("state_count", &self.state_count())
            .field("active", &self.shared.active.get())
            .finish()
    }
}

/// What a refused retained-handle evaluation tells the backend.
///
/// Deliberately identity-free. The typed cause — component failure, discard,
/// inactive-capability misuse, allocation — is latched inside the host-private
/// cell, and only the common host may read or consume it. A backend therefore
/// cannot erase the host's failure, cannot substitute its own for it, and
/// cannot reconstruct it from this marker.
#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[error("a retained derivative evaluation was refused; the host owns the typed cause")]
pub struct MeDerivativeRefused;

impl From<MeDerivativeRefused> for MeIntegrationError {
    fn from(_: MeDerivativeRefused) -> Self {
        Self::DerivativeRefused
    }
}

impl MeDerivativeHandle {
    /// Compose standard time/state setters and an ordinary typed FMI getter.
    /// Value references come from the same checked modelDescription. This
    /// grants no mechanical, topology or state-role admission.
    pub fn float64_values_into(
        &self,
        time: f64,
        states: &[f64],
        references: &[u32],
        values: &mut [f64],
    ) -> Result<(), MeDerivativeRefused> {
        self.shared
            .require_active("ordinary Float64 evaluation")
            .map_err(|error| self.shared.fail(error))?;
        self.shared.root_probe_current.set(false);
        self.shared
            .component
            .float64_values_into(
                time,
                states,
                self.shared.event_boundary.get(),
                references,
                values,
            )
            .map_err(|error| self.shared.fail(error.into()))
    }

    /// Obtain the same component's numerical partition during an active host
    /// call. Refusals latch just like derivative evaluation failures.
    pub fn cartesian_partition(&self) -> Result<MeCartesianPartition, MeDerivativeRefused> {
        self.shared
            .require_active("Cartesian partition")
            .map_err(|error| self.shared.fail(error))?;
        self.shared.component.cartesian_partition().ok_or_else(|| {
            self.shared.fail(MeIntegrationError::numerical(
                "semi-implicit Euler",
                MeNumericalFailure::Construction,
                "the component has no checked complete Cartesian position/velocity partition",
            ))
        })
    }
    /// Action used to assemble an implicit solver's finite Jacobian matrix.
    /// A source-qualified prepared model product is reused across colors;
    /// unsupported sources retain the existing directional base with a receipt.
    /// An admitted product's failure is latched and never interpreted instead.
    pub fn solver_jacobian_action_into(
        &self,
        time: f64,
        states: &[f64],
        seed: &[f64],
        out: &mut [f64],
    ) {
        if let Err(error) = self
            .shared
            .evaluate_solver_jacobian(time, states, seed, out)
        {
            out.fill(f64::NAN);
            self.shared.fail(error);
        }
    }

    /// The component's continuous-state width.
    #[must_use]
    pub fn state_count(&self) -> usize {
        self.shared.component.state_count()
    }

    /// The state derivatives at `(time, states)`.
    ///
    /// A failure is **latched, not returned**: every public entry on this type
    /// records the typed cause in the host-private cell before control returns
    /// to the backend, so catching or ignoring the refusal cannot bypass the
    /// host's precedence.
    pub fn derivatives(&self, time: f64, states: &[f64]) -> Result<Vec<f64>, MeDerivativeRefused> {
        let width = self.state_count();
        let mut values = Vec::new();
        if values.try_reserve_exact(width).is_err() {
            return Err(self.shared.refuse(MeIntegrationError::Allocation {
                context: "derivative evaluation",
                entries: width,
            }));
        }
        values.resize(width, 0.0);
        match self.shared.evaluate(time, states, &mut values) {
            Ok(()) => Ok(values),
            Err(error) => Err(self.shared.fail(error)),
        }
    }

    /// Return the changed root identifiers at the last full derivative point.
    /// Read that point in place, without changing the kernel coordinate.
    pub fn departed_start_domains(
        &self,
        time: f64,
        out: &mut Vec<usize>,
    ) -> Result<(), MeDerivativeRefused> {
        out.clear();
        self.shared
            .require_active("a trial root-domain evaluation")
            .map_err(|error| self.shared.refuse(error))?;
        if !self.shared.root_probe_current.get()
            || self.shared.evaluated.borrow().0 != Some(time.to_bits())
        {
            return Err(self
                .shared
                .refuse(MeIntegrationError::NoEvaluatedPoint { time }));
        }
        self.shared
            .component
            .departed_domains(out)
            .map_err(|error| self.shared.refuse(error.into()))
    }

    /// The infallible-signature form a numerical library's callback needs.
    ///
    /// A failure fills `out` with NaN and latches the typed cause.
    pub fn derivatives_into(&self, time: f64, states: &[f64], out: &mut [f64]) {
        if let Err(error) = self.shared.evaluate(time, states, out) {
            out.fill(f64::NAN);
            self.shared.fail(error);
        }
    }

    /// The Solve IR kinematic states, ascending (see
    /// [`Self::kinematic_derivatives_into`]); empty when the component
    /// issues none.
    #[must_use]
    pub fn kinematic_states(&self) -> &[usize] {
        self.shared.component.kinematic_states()
    }

    /// The derivatives of the [`Self::kinematic_states`] at `(time, states)`,
    /// written into their entries of `out`; the other entries are not
    /// written.
    ///
    /// Legal only when the last full evaluation of this host call
    /// ([`Self::derivatives`] or [`Self::derivatives_into`]) succeeded at the
    /// same `time` and the same kinematic entries, so `states` may differ
    /// from it only in the other states: the component then reuses that
    /// evaluation's algebraic refresh. Otherwise the request is the typed
    /// [`MeIntegrationError::NoEvaluatedPoint`]. Failures are latched and
    /// fill the kinematic entries with NaN, as for [`Self::derivatives_into`].
    pub fn kinematic_derivatives_into(&self, time: f64, states: &[f64], out: &mut [f64]) {
        let Err(error) = self.shared.evaluate_kinematic(time, states, out) else {
            return;
        };
        for &state in self.kinematic_states() {
            if let Some(value) = out.get_mut(state) {
                *value = f64::NAN;
            }
        }
        self.shared.fail(error);
    }

    /// The directional derivative an implicit plugin's Newton direction needs.
    pub fn directional_derivative_into(
        &self,
        time: f64,
        states: &[f64],
        seed: &[f64],
        out: &mut [f64],
    ) {
        if let Err(error) = self.shared.evaluate_directional(time, states, seed, out) {
            out.fill(f64::NAN);
            self.shared.fail(error);
        }
    }

    /// Rows per state column of the state Jacobian's structural pattern, a
    /// superset of the nonzeros of every directional derivative this handle
    /// evaluates, when the component proves one (SPEC_0039). A plugin that
    /// colors a sparse Jacobian reads it instead of probing the derivative.
    #[must_use]
    pub fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]> {
        self.shared.component.state_jacobian_columns()
    }

    /// Acknowledge a recoverable trial discard: whether a callback since the
    /// last acknowledgement refused its trial point (its output is NaN) without
    /// latching a failure. A plugin that reads `true` must reject the trial and
    /// retry a smaller step; a discard it never acknowledges, or one whose
    /// host call still fails, surfaces as the component's typed cause.
    pub fn take_discard(&self) -> bool {
        let pending = self.shared.discard.borrow().is_some();
        let fresh = pending && !self.shared.discard_taken.get();
        if fresh {
            self.shared.discard_taken.set(true);
        }
        fresh
    }

    /// Whether a callback of this handle has already been refused.
    ///
    /// A numerical library that must unwind on the first bad callback reads
    /// this. It is **non-consuming and identity-free**: consumption authority
    /// is host-private, so a backend cannot take, clear, or replace the typed
    /// failure the host is about to join with the backend's own result
    #[must_use]
    pub fn has_failed(&self) -> bool {
        self.shared.pending.borrow().is_some()
    }
}

/// The host-private half of the retained capability.
///
/// It never crosses the plugin boundary. Activation, handle issuance, and the
/// latched failure are all host authority, which is what makes "the plugin may
/// retain the handle" strictly weaker than "the plugin may reach the component".
pub(in crate::fmi_me) struct MeDerivativeController {
    shared: Rc<DerivativeCell>,
}

impl MeDerivativeController {
    /// The production controller over the one leased FMI component.
    pub(in crate::fmi_me) fn over_kernel(kernel: Rc<MeKernelCell>) -> Result<Self, MeError> {
        let state_count = kernel.borrow()?.continuous_state_count();
        let state_jacobian_columns = kernel.borrow()?.state_jacobian_columns();
        let discards_failed_trials = kernel.borrow()?.switches_reduced_charts();
        let kinematic_states = Rc::from(kernel.borrow()?.kinematic_state_indices());
        let cartesian_partition = MeCartesianPartition::from_kernel(&*(kernel.borrow()?));
        let messages = Rc::clone(&kernel);
        Ok(Self::with_trial_fault_messages(
            Box::new(KernelDerivatives {
                kernel,
                state_count,
                state_jacobian_columns,
                kinematic_states,
                discards_failed_trials,
                cartesian_partition,
            }),
            Some(Box::new(move |code| {
                messages.borrow().ok()?.trial_fault_message(code)
            })),
        ))
    }

    /// A controller over a component that authors no trial-fault messages.
    pub(in crate::fmi_me) fn over_component(component: Box<dyn MeDerivativeComponent>) -> Self {
        Self::with_trial_fault_messages(component, None)
    }

    /// A controller over `component`, reporting a recorded trial fault with
    /// the message `messages` authors for its code.
    pub(in crate::fmi_me) fn with_trial_fault_messages(
        component: Box<dyn MeDerivativeComponent>,
        trial_fault_messages: Option<TrialFaultMessages>,
    ) -> Self {
        Self {
            shared: Rc::new(DerivativeCell {
                component,
                trial_fault_messages,
                active: Cell::new(false),
                event_boundary: Cell::new(None),
                pending: RefCell::new(None),
                discard: RefCell::new(None),
                discard_taken: Cell::new(false),
                trial_fault: Cell::new(None),
                refused_times: RefCell::new(Vec::new()),
                evaluated: RefCell::new((None, Vec::new())),
                root_probe_current: Cell::new(false),
            }),
        }
    }

    /// Issue the one handle a plugin retains for this `initialize`.
    pub(in crate::fmi_me) fn issue_handle(&self) -> MeDerivativeHandle {
        MeDerivativeHandle {
            shared: Rc::clone(&self.shared),
        }
    }

    /// Open the activation window for exactly one host call.
    ///
    /// The returned guard deactivates on drop, so "the host deactivates on
    /// every exit" is structural rather than a discipline every call site has
    /// to remember.
    #[cfg(test)]
    pub(in crate::fmi_me) fn activate(&self) -> MeDerivativeActivation<'_> {
        self.activate_until(None)
    }

    /// Open one activation window while preserving a scheduled event's left
    /// limit through every derivative callback made by the numerical plugin.
    pub(in crate::fmi_me) fn activate_until(
        &self,
        event_boundary: Option<f64>,
    ) -> MeDerivativeActivation<'_> {
        self.shared.event_boundary.set(event_boundary);
        self.shared.forget_evaluated_point();
        self.shared.active.set(true);
        MeDerivativeActivation {
            shared: &self.shared,
        }
    }

    #[must_use]
    pub(in crate::fmi_me) fn is_active(&self) -> bool {
        self.shared.active.get()
    }

    /// The first typed failure a callback latched, if any.
    ///
    /// Consumption is host-only: this is the sole way the latch is ever
    /// emptied, and no plugin-visible method can reach it.
    /// Empty the held trial fault: an event supersedes it.
    pub(in crate::fmi_me) fn clear_trial_fault(&self) {
        self.shared.trial_fault.set(None);
    }

    /// An accepted step through `time` supersedes a fault at a trial point it
    /// passed; a fault beyond it stays held, since the solver has not reached
    /// that point and may still collapse short of it.
    pub(in crate::fmi_me) fn clear_trial_fault_through(&self, time: f64) {
        if self
            .shared
            .trial_fault
            .get()
            .is_some_and(|(_, fault)| fault <= time)
        {
            self.shared.trial_fault.set(None);
        }
    }

    /// Forget the refused trial times: an event or an input change starts a
    /// trajectory they say nothing about.
    pub(in crate::fmi_me) fn clear_refused_times(&self) {
        self.shared.refused_times.borrow_mut().clear();
    }

    /// The refused trial times an accepted interval from `start` through
    /// `end` covers, in ascending order. Every time up to `end` is forgotten;
    /// one beyond it stays, since the solver has not reached it yet.
    pub(in crate::fmi_me) fn take_refused_times_through(&self, start: f64, end: f64) -> Vec<f64> {
        let mut refused = self.shared.refused_times.borrow_mut();
        let mut covered: Vec<f64> = refused
            .iter()
            .copied()
            .filter(|time| *time > start && *time <= end)
            .collect();
        refused.retain(|time| *time > end);
        covered.sort_by(f64::total_cmp);
        covered.dedup();
        covered
    }

    /// The component's state derivatives at a point of an accepted trajectory.
    /// The host calls this outside any plugin call, inside an excursion that
    /// restores its accepted point, so it bypasses the plugin's handle.
    pub(in crate::fmi_me) fn evaluate_on_trajectory(
        &self,
        time: f64,
        states: &[f64],
        event_boundary: Option<f64>,
        out: &mut [f64],
    ) -> Result<(), MeError> {
        let states = FiniteValues::continuous_states(states)?;
        self.shared
            .component
            .derivatives_into(time, states, event_boundary, out)
    }

    /// The authored failure a held trial fault reports for a failed advance,
    /// with that failure kept as its cause: `(time, message)`. `None` when no
    /// trial fault is held or the component has no message for it.
    pub(in crate::fmi_me) fn trial_fault_report(&self, after: &str) -> Option<(f64, String)> {
        let (code, time) = self.shared.trial_fault.get()?;
        let authored = self.shared.trial_fault_messages.as_ref()?(code)?;
        Some((
            time,
            format!("{authored} (at rejected trial t={time}; after: {after})"),
        ))
    }

    #[must_use]
    pub(in crate::fmi_me) fn take_error(&self) -> Option<MeIntegrationError> {
        self.shared.pending.borrow_mut().take()
    }

    /// Close the trial discards of one host call. A discard the plugin
    /// acknowledged in a call that succeeded was a rejected trial and is
    /// dropped; otherwise its component cause is the call's typed failure.
    pub(in crate::fmi_me) fn settle_discard(
        &self,
        call_succeeded: bool,
    ) -> Option<MeIntegrationError> {
        let discard = self.shared.discard.borrow_mut().take();
        let taken = self.shared.discard_taken.replace(false);
        discard.filter(|_| !(call_succeeded && taken))
    }
}

/// The open activation window of one host call.
///
/// Deactivation is infallible and unconditional, so a backend error, an early
/// return, or a panic can never strand an active capability.
pub(in crate::fmi_me) struct MeDerivativeActivation<'host> {
    shared: &'host Rc<DerivativeCell>,
}

impl Drop for MeDerivativeActivation<'_> {
    fn drop(&mut self) {
        self.shared.active.set(false);
        self.shared.event_boundary.set(None);
        self.shared.forget_evaluated_point();
    }
}

/// A closure-backed derivative source.
///
/// The manufactured-solution convergence suite drives a plugin through exactly
/// the handle contract a real component is driven through, so one plugin
/// implementation cannot tell a manufactured solution from an FMI component.
#[cfg(test)]
pub(in crate::fmi_me) type DerivativeClosure = Rc<dyn Fn(f64, &[f64]) -> Vec<f64>>;

#[cfg(test)]
struct ClosureDerivatives {
    derivative: DerivativeClosure,
    state_count: usize,
}

#[cfg(test)]
impl MeDerivativeComponent for ClosureDerivatives {
    fn state_count(&self) -> usize {
        self.state_count
    }

    fn derivatives_into(
        &self,
        time: f64,
        states: FiniteValues<'_>,
        _event_boundary: Option<f64>,
        out: &mut [f64],
    ) -> Result<(), MeError> {
        let values = (self.derivative)(time, states.as_slice());
        if values.len() != out.len() {
            return Err(MeError::Contract {
                reason: format!(
                    "the manufactured solution returned {} values for a width of {}",
                    values.len(),
                    out.len()
                ),
            });
        }
        out.copy_from_slice(&values);
        Ok(())
    }

    fn directional_derivative_into(
        &self,
        _time: f64,
        _states: &[f64],
        _event_boundary: Option<f64>,
        _seed: &[f64],
        _out: &mut [f64],
    ) -> Result<(), MeError> {
        Err(MeError::DirectionalDerivativeUnavailable {
            reason: "a manufactured solution supplies no linearization".to_owned(),
        })
    }

    fn discards_failed_trials(&self) -> bool {
        false
    }

    fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]> {
        None
    }
}

#[cfg(test)]
impl MeDerivativeController {
    /// A controller over a manufactured solution.
    pub(in crate::fmi_me) fn over_closure(
        state_count: usize,
        derivative: DerivativeClosure,
    ) -> Self {
        Self::over_component(Box::new(ClosureDerivatives {
            derivative,
            state_count,
        }))
    }
}

/// A handle attached to no live host call at all.
///
/// The time-only plugin and the arity fixtures integrate nothing the component
/// supplies. Handing them this proves it: the controller is dropped as this
/// returns, so the window can never open and every evaluation is the typed
/// inactive-capability failure rather than a silent zero.
#[cfg(test)]
pub(in crate::fmi_me) fn detached_handle() -> MeDerivativeHandle {
    MeDerivativeController::over_closure(0, Rc::new(|_time, _states| Vec::new())).issue_handle()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn root_probe_preserves_typed_component_errors() {
        let controller = MeDerivativeController::over_component(Box::new(DistinctJacobianActions));
        let handle = controller.issue_handle();
        let _window = controller.activate();
        let mut departures = vec![3];
        assert!(handle.departed_start_domains(1.0, &mut departures).is_err());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::NoEvaluatedPoint { .. })
        ));
        assert!(departures.is_empty());
        handle.derivatives_into(1.0, &[2.0], &mut [0.0]);
        assert!(handle.departed_start_domains(1.0, &mut departures).is_err());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::Component(MeError::CompiledExecution {
                context: "test root probe",
                ..
            }))
        ));
        assert!(departures.is_empty());
    }

    struct DistinctJacobianActions;

    impl MeDerivativeComponent for DistinctJacobianActions {
        fn departed_domains(&self, _: &mut Vec<usize>) -> Result<(), MeError> {
            Err(MeError::CompiledExecution {
                context: "test root probe",
                message: "probe failed".into(),
                source_spans: Box::new([]),
            })
        }

        fn state_count(&self) -> usize {
            1
        }
        fn derivatives_into(
            &self,
            _: f64,
            _: FiniteValues<'_>,
            _: Option<f64>,
            out: &mut [f64],
        ) -> Result<(), MeError> {
            out[0] = 0.0;
            Ok(())
        }
        fn directional_derivative_into(
            &self,
            _: f64,
            _: &[f64],
            _: Option<f64>,
            seed: &[f64],
            out: &mut [f64],
        ) -> Result<(), MeError> {
            out[0] = 2.0 * seed[0];
            Ok(())
        }
        fn solver_jacobian_action_into(
            &self,
            time: f64,
            _: &[f64],
            _: Option<f64>,
            seed: &[f64],
            out: &mut [f64],
        ) -> Result<(), MeError> {
            if time < 0.0 {
                return Err(MeError::Evaluation {
                    message: "finite model guard".into(),
                });
            }
            out[0] = 3.0 * seed[0];
            Ok(())
        }
        fn discards_failed_trials(&self) -> bool {
            false
        }
        fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]> {
            None
        }
    }

    #[test]
    fn finite_solver_action_is_explicit_and_does_not_replace_directional_calls() {
        let controller = MeDerivativeController::over_component(Box::new(DistinctJacobianActions));
        let handle = controller.issue_handle();
        assert_eq!(handle.state_count(), 1);
        assert!(handle.state_jacobian_columns().is_none());
        let mut out = [42.0];
        handle.solver_jacobian_action_into(0.0, &[1.0], &[1.0], &mut out);
        assert!(out[0].is_nan());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive { .. })
        ));
        let _window = controller.activate();
        handle.derivatives_into(0.0, &[1.0], &mut out);
        assert_eq!(out, [0.0]);
        handle.directional_derivative_into(0.0, &[1.0], &[2.0], &mut out);
        assert_eq!(out, [4.0]);
        handle.solver_jacobian_action_into(0.0, &[1.0], &[2.0], &mut out);
        assert_eq!(out, [6.0]);
        assert!(!handle.has_failed());
    }

    #[test]
    fn cartesian_capability_is_active_only_and_missing_evidence_is_latched() {
        let controller = MeDerivativeController::over_component(Box::new(DistinctJacobianActions));
        let handle = controller.issue_handle();
        assert!(handle.cartesian_partition().is_err());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive { .. })
        ));
        let _window = controller.activate();
        assert!(handle.cartesian_partition().is_err());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::Numerical {
                category: MeNumericalFailure::Construction,
                ..
            })
        ));
    }

    #[test]
    fn finite_solver_action_fault_is_latched_without_a_directional_retry() {
        let controller = MeDerivativeController::over_component(Box::new(DistinctJacobianActions));
        let handle = controller.issue_handle();
        let _window = controller.activate();
        let mut out = [42.0];
        handle.solver_jacobian_action_into(-1.0, &[1.0], &[1.0], &mut out);
        assert!(out[0].is_nan());
        assert!(handle.has_failed());
        assert!(controller.take_error().is_some());
    }

    fn controller() -> MeDerivativeController {
        MeDerivativeController::over_closure(1, Rc::new(|time, states| vec![time + states[0]]))
    }

    #[test]
    fn a_handle_evaluates_only_inside_an_open_activation_window() {
        let controller = controller();
        let handle = controller.issue_handle();
        assert!(!controller.is_active());
        assert!(handle.derivatives(1.0, &[2.0]).is_err());
        assert!(handle.has_failed());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive { .. })
        ));

        {
            let _window = controller.activate();
            assert!(controller.is_active());
            assert_eq!(
                handle.derivatives(1.0, &[2.0]).expect("an open window"),
                vec![3.0]
            );
            assert!(!handle.has_failed());
        }

        assert!(!controller.is_active());
        assert!(handle.derivatives(1.0, &[2.0]).is_err());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive { .. })
        ));
    }

    /// The plugin-visible surface can observe that a refusal happened, but it
    /// cannot take, clear, or replace the typed cause. Only the host-private
    /// controller empties the latch.
    #[test]
    fn a_backend_can_observe_a_refusal_but_never_consume_it() {
        let controller = controller();
        let handle = controller.issue_handle();

        let refusal = handle
            .derivatives(1.0, &[2.0])
            .expect_err("the window is closed");
        assert_eq!(refusal, MeDerivativeRefused);
        assert!(
            !refusal.to_string().contains("inactive"),
            "the marker must carry no failure identity: {refusal}"
        );

        // Every plugin-visible read leaves the latch exactly where it was.
        for _ in 0..3 {
            assert!(handle.has_failed());
        }
        let mut out = [0.0];
        handle.derivatives_into(1.0, &[2.0], &mut out);
        handle.directional_derivative_into(1.0, &[2.0], &[1.0], &mut out);
        assert!(handle.has_failed());

        // And the host still gets the first typed cause, unreplaced.
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive {
                operation: "a state-derivative evaluation"
            })
        ));
        assert!(!handle.has_failed());
    }

    /// The infallible-signature forms cannot return the refusal, so they fill
    /// NaN and latch it as typed data for the host and the plugin to read.
    #[test]
    fn an_inactive_infallible_request_latches_a_typed_failure() {
        let controller = controller();
        let handle = controller.issue_handle();
        let mut out = [0.0];
        handle.derivatives_into(1.0, &[2.0], &mut out);
        assert!(out[0].is_nan());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive { .. })
        ));
        assert!(controller.take_error().is_none());

        let mut sensitivity = [0.0];
        handle.directional_derivative_into(1.0, &[2.0], &[1.0], &mut sensitivity);
        assert!(sensitivity[0].is_nan());
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::DerivativeCapabilityInactive { .. })
        ));
    }

    /// The window closes on every exit, including a panic unwinding out of the
    /// host call, because deactivation is the guard's `Drop`.
    #[test]
    fn the_window_closes_even_when_the_host_call_unwinds() {
        let controller = controller();
        let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _window = controller.activate();
            panic!("a backend panicked mid-advance");
        }));
        assert!(unwound.is_err());
        assert!(!controller.is_active());
    }

    /// A component that proves no state-Jacobian relation hands the plugin
    /// none, so the plugin colors from no claimed pattern.
    #[test]
    fn a_component_without_a_state_jacobian_relation_exposes_none() {
        let controller = controller();
        assert!(controller.issue_handle().state_jacobian_columns().is_none());
        assert!(
            folding(false)
                .issue_handle()
                .state_jacobian_columns()
                .is_none()
        );
    }

    /// A component that issues no kinematic partition hands the plugin an
    /// empty one. A kinematic request before the call's full evaluation has no
    /// evaluated point to reuse; after one at the same point it reaches the
    /// component, whose typed refusal is latched. Neither writes an entry.
    #[test]
    fn a_component_without_kinematic_states_refuses_a_kinematic_request() {
        let controller = controller();
        let handle = controller.issue_handle();
        assert!(handle.kinematic_states().is_empty());
        let _window = controller.activate();
        let mut out = [42.0];
        handle.kinematic_derivatives_into(1.0, &[2.0], &mut out);
        assert_eq!(out, [42.0]);
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::NoEvaluatedPoint { .. })
        ));
        handle.derivatives_into(1.0, &[2.0], &mut out);
        assert_eq!(out, [3.0]);
        handle.kinematic_derivatives_into(1.0, &[2.0], &mut out);
        assert_eq!(out, [3.0]);
        assert!(matches!(
            controller.take_error(),
            Some(MeIntegrationError::Component(MeError::Contract { reason }))
                if reason == "the component issues no kinematic states"
        ));
    }

    /// The first failure is the one that survives: a later consequence must not
    /// overwrite the cause.
    #[test]
    fn only_the_first_latched_failure_is_retained() {
        let controller = controller();
        let handle = controller.issue_handle();
        let mut out = [0.0];
        handle.derivatives_into(1.0, &[2.0], &mut out);
        handle.directional_derivative_into(1.0, &[2.0], &[1.0], &mut out);
        let first = controller.take_error().expect("one latched failure");
        assert!(
            first.to_string().contains("a state-derivative evaluation"),
            "{first}"
        );
        assert!(controller.take_error().is_none());
    }

    #[test]
    fn a_detached_handle_can_never_reach_a_component() {
        let handle = detached_handle();
        assert_eq!(handle.state_count(), 0);
        assert!(handle.derivatives(0.0, &[]).is_err());
        assert!(
            handle.has_failed(),
            "the refusal is latched even with no host controller left to read it"
        );
    }

    /// A component whose evaluation fails past `x = 1`, as a reduced chart
    /// that cannot certify a trial point beyond its fold does.
    struct FoldingComponent {
        discards: bool,
        failure: fn() -> MeError,
    }

    impl MeDerivativeComponent for FoldingComponent {
        fn state_count(&self) -> usize {
            1
        }

        fn derivatives_into(
            &self,
            _time: f64,
            states: FiniteValues<'_>,
            _event_boundary: Option<f64>,
            out: &mut [f64],
        ) -> Result<(), MeError> {
            if states.as_slice()[0] > 1.0 {
                return Err((self.failure)());
            }
            out[0] = 1.0;
            Ok(())
        }

        fn directional_derivative_into(
            &self,
            _time: f64,
            _states: &[f64],
            _event_boundary: Option<f64>,
            _seed: &[f64],
            _out: &mut [f64],
        ) -> Result<(), MeError> {
            Err(MeError::DirectionalDerivativeUnavailable {
                reason: "not needed".to_owned(),
            })
        }

        fn discards_failed_trials(&self) -> bool {
            self.discards
        }

        fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]> {
            None
        }
    }

    fn folding(discards: bool) -> MeDerivativeController {
        failing_past_one(discards, || MeError::Evaluation {
            message: "certified projection failed past the fold".to_owned(),
        })
    }

    fn failing_past_one(discards: bool, failure: fn() -> MeError) -> MeDerivativeController {
        MeDerivativeController::over_component(Box::new(FoldingComponent { discards, failure }))
    }

    /// A value that is not finite at a trial point is a discard for every
    /// component, whether a state derivative or an algebraic value.
    #[test]
    fn a_component_without_charts_discards_a_non_finite_trial() {
        let derivative: fn() -> MeError = || MeError::NonFiniteDerivative {
            state_name: "x".to_owned(),
        };
        let algebraic: fn() -> MeError = || {
            crate::RuntimeSolveError::NonFiniteValue {
                name: "a".to_owned(),
                kind: "NaN",
                span: None,
            }
            .into()
        };
        for (failure, name) in [(derivative, "'x'"), (algebraic, "`a`")] {
            let controller = failing_past_one(false, failure);
            let handle = controller.issue_handle();
            let _window = controller.activate();
            let mut out = [0.0];
            handle.derivatives_into(0.0, &[2.0], &mut out);
            assert!(out[0].is_nan() && !handle.has_failed(), "{name}");
            assert!(handle.take_discard(), "{name}");
            // The library may form its next iterate from the NaN it was handed.
            handle.derivatives_into(0.0, &[f64::NAN], &mut out);
            assert!(!handle.has_failed() && handle.take_discard(), "{name}");
            let cause = controller
                .settle_discard(false)
                .expect("the retries ran out")
                .to_string();
            assert!(
                cause.contains("non-finite") && cause.contains(name),
                "{cause}"
            );
        }
    }

    #[test]
    fn a_switching_component_discards_a_failed_trial_without_latching() {
        let controller = folding(true);
        let handle = controller.issue_handle();
        let _window = controller.activate();
        assert_eq!(handle.state_count(), 1);
        let mut out = [0.0];
        handle.derivatives_into(0.0, &[2.0], &mut out);
        assert!(out[0].is_nan(), "a discarded trial reports NaN");
        assert!(!handle.has_failed(), "a discard is not a latched failure");
        assert!(handle.take_discard());
        assert!(!handle.take_discard(), "one acknowledgement per discard");
        // A rejected trial followed by a successful step is no failure.
        handle.derivatives_into(0.0, &[0.5], &mut out);
        assert_eq!(out[0], 1.0);
        assert!(controller.settle_discard(true).is_none());
        assert!(controller.take_error().is_none());
    }

    #[test]
    fn an_unacknowledged_or_unrecovered_discard_is_the_typed_cause() {
        let controller = folding(true);
        let handle = controller.issue_handle();
        let _window = controller.activate();
        let mut out = [0.0];
        handle.derivatives_into(0.0, &[2.0], &mut out);
        let cause = controller
            .settle_discard(true)
            .expect("a discard the plugin never acknowledged");
        assert!(cause.to_string().contains("past the fold"), "{cause}");

        handle.derivatives_into(0.0, &[2.0], &mut out);
        assert!(handle.take_discard());
        assert!(
            controller.settle_discard(false).is_some(),
            "a call that still failed reports the discard's cause"
        );
    }

    #[test]
    fn a_component_without_charts_latches_the_same_failure() {
        let controller = folding(false);
        let handle = controller.issue_handle();
        let _window = controller.activate();
        let mut out = [0.0];
        handle.derivatives_into(0.0, &[2.0], &mut out);
        assert!(handle.has_failed());
        assert!(!handle.take_discard());
        assert!(controller.take_error().is_some());
    }

    /// Only a failed state-derivative evaluation is a trial discard: an
    /// unavailable directional derivative is latched even for a switching
    /// component.
    #[test]
    fn a_directional_derivative_refusal_is_never_a_discard() {
        let controller = folding(true);
        let handle = controller.issue_handle();
        let _window = controller.activate();
        let mut out = [0.0];
        handle.directional_derivative_into(0.0, &[0.5], &[1.0], &mut out);
        assert!(out[0].is_nan());
        assert!(handle.has_failed());
        assert!(!handle.take_discard());
    }
}

#[cfg(test)]
mod trial_fault_tests {
    use super::*;

    const CODE: u64 = (7 << 32) | 3;

    /// A component whose evaluations past `crossing` read an unwritten value,
    /// as a value form does: the failed check forwards its code to the open
    /// trial-fault scope. Its Jacobian action reads it too.
    struct CrossingRead {
        crossing: f64,
    }

    impl CrossingRead {
        fn read(&self, time: f64) {
            if time > self.crossing {
                rumoca_eval_solve::forward_trial_fault(CODE);
            }
        }
    }

    impl MeDerivativeComponent for CrossingRead {
        fn state_count(&self) -> usize {
            1
        }
        fn derivatives_into(
            &self,
            time: f64,
            _: FiniteValues<'_>,
            _: Option<f64>,
            out: &mut [f64],
        ) -> Result<(), MeError> {
            self.read(time);
            out[0] = 0.0;
            Ok(())
        }
        fn directional_derivative_into(
            &self,
            time: f64,
            _: &[f64],
            _: Option<f64>,
            _: &[f64],
            out: &mut [f64],
        ) -> Result<(), MeError> {
            self.read(time);
            out[0] = 0.0;
            Ok(())
        }
        fn solver_jacobian_action_into(
            &self,
            time: f64,
            _: &[f64],
            _: Option<f64>,
            _: &[f64],
            out: &mut [f64],
        ) -> Result<(), MeError> {
            self.read(time);
            out[0] = 0.0;
            Ok(())
        }
        fn discards_failed_trials(&self) -> bool {
            false
        }
        fn state_jacobian_columns(&self) -> Option<&[Vec<usize>]> {
            None
        }
    }

    /// A controller over [`CrossingRead`] whose author has a message for its
    /// code when `message` is set.
    fn controller(message: bool) -> MeDerivativeController {
        MeDerivativeController::with_trial_fault_messages(
            Box::new(CrossingRead { crossing: 0.44 }),
            Some(Box::new(
                move |code: rumoca_ir_solve::SolveTrialFaultCode| {
                    (message && code.bits() == CODE).then(|| "`r.b` is used without a value".into())
                },
            )),
        )
    }

    fn evaluate(controller: &MeDerivativeController, time: f64) {
        let handle = controller.issue_handle();
        let _window = controller.activate();
        let width = handle.state_count();
        handle.derivatives_into(time, &vec![1.0; width], &mut vec![0.0; width]);
    }

    #[test]
    fn a_failure_after_a_trial_past_the_crossing_reports_both_messages() {
        let controller = controller(true);
        evaluate(&controller, 0.4);
        assert_eq!(
            controller.trial_fault_report("unrelated"),
            None,
            "no read yet"
        );
        evaluate(&controller, 0.6);
        evaluate(&controller, 0.5);
        assert_eq!(
            controller.trial_fault_report("unrelated solver failure"),
            Some((
                0.6,
                "`r.b` is used without a value (at rejected trial t=0.6; after: unrelated solver failure)"
                    .into()
            )),
            "the first fault wins, and the failure stays as its cause"
        );
    }

    #[test]
    fn only_an_accepted_step_past_the_fault_or_an_event_clears_it() {
        let controller = controller(true);
        evaluate(&controller, 0.6);
        controller.clear_trial_fault_through(0.5);
        assert!(
            controller.trial_fault_report("x").is_some(),
            "short of the fault"
        );
        controller.clear_trial_fault_through(0.6);
        assert_eq!(controller.trial_fault_report("x"), None, "passed the fault");
        evaluate(&controller, 0.6);
        controller.clear_trial_fault();
        assert_eq!(
            controller.trial_fault_report("x"),
            None,
            "an event clears it"
        );
    }

    #[test]
    fn a_jacobian_evaluation_past_the_crossing_records_nothing() {
        let controller = controller(true);
        let handle = controller.issue_handle();
        let _window = controller.activate();
        assert!(
            handle.state_jacobian_columns().is_none(),
            "no pattern: the dense action is evaluated"
        );
        handle.solver_jacobian_action_into(0.6, &[1.0], &[1.0], &mut [0.0]);
        handle.directional_derivative_into(0.6, &[1.0], &[1.0], &mut [0.0]);
        assert_eq!(controller.trial_fault_report("x"), None);
    }

    #[test]
    fn two_instances_keep_their_own_trial_faults() {
        let faulting = controller(true);
        let clean = controller(true);
        evaluate(&clean, 0.4);
        evaluate(&faulting, 0.6);
        evaluate(&clean, 0.43);
        assert_eq!(clean.trial_fault_report("x"), None);
        assert_eq!(
            faulting.trial_fault_report("x").map(|(time, _)| time),
            Some(0.6)
        );
    }

    #[test]
    fn a_fault_without_an_authored_message_keeps_the_solver_error() {
        let controller = controller(false);
        evaluate(&controller, 0.6);
        assert_eq!(controller.trial_fault_report("x"), None);
    }
}
