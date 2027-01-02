//! Static independent coordinates for structurally constrained state manifolds.

mod evaluation;
mod exchange;
#[cfg(test)]
mod failure_branch_tests;
mod known_errors;
#[cfg(test)]
mod loop_closure_tests;
mod preferences;
mod solved_errors;
pub(crate) mod trace;
#[cfg(test)]
mod trace_tests;

use std::collections::HashMap;
use std::ops::ControlFlow;

use rumoca_core::StateSelect;
use rumoca_eval_solve::dense_basis::ColumnChoice;
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;
use rumoca_phase_structural::{
    AliasQuotientReport, FormalDerivativeSystem, FormalDerivativeView, FormalStageCoordinate,
    FormalStateCandidate, FormalStateCoordinate, PreparedDae, PreparedStateCoordinates,
    ReducedSelectionChart, SourceStructuralAnalysis, StateSelection, StructuralError,
    add_input_derivatives, construct_formal_derivatives, demote_inert_states, fold_constant_values,
    fold_evaluable_parameters, formal_alias_quotient_report, inline_annotated_calls,
    inline_formal_calls, prepare_for_solve_from_source, quotient_aliases, quotient_formal_aliases,
    unread_input_derivatives,
};
use rumoca_phase_structural::{ReductionTally, prepare_for_solve_from_source_tallied};
use trace::{SelectionCause, SelectionOutcome};

use crate::lower::typed_functions::formal_stages::lower_state_selection_stages;

use evaluation::TrialPoint;
use preferences::{executes_preferred_basis, integrates_preferred_value, prefer_or_retain};

/// The prepared reduced state selection: the primary basis every model executes,
/// plus one prepared alternate DAE per alternate reduced chart, either a mirror
/// of a folding definitional first-integral group or a single exchange of a
/// reduced constraint group.
///
/// The alternates are the same coordinate transformation as the primary run with
/// another Independent set, so each lowers through the ordinary Solve machinery
/// into its own executable reconstruction and derivative kernel. They are empty
/// for every model without such a group. The alternates align with the primary's
/// reduced chart set positionally: `alternates[k]` is the prepared DAE for
/// reduced chart `k + 1` (chart zero is the primary basis). An exchange whose
/// checked construction fails is `None`; lowering withholds its chart.
pub(crate) struct PreparedSelection<'source> {
    pub primary: PreparedDae<'source>,
    pub alternates: Vec<Option<PreparedDae<'static>>>,
    /// Coverage record of a reduced constraint group's exchanges; empty for a
    /// first-integral mirror set and for every model without such a group.
    pub exchanges: Vec<solve::ChartExchange>,
    /// The formal-derivative application of the STRUCT-T02 quotient on the
    /// primary candidate, with every class it left unchanged; empty when the
    /// source basis is retained.
    pub formal_aliases: AliasQuotientReport,
    /// The `StateSelect.prefer` requests (MLS 3.7 §4.9.7.1) this selection
    /// does not honor, each with its cause: a derivative its selection needs,
    /// the requested basis, or its checked selection was refused.
    pub withheld_preferences: Vec<rumoca_phase_structural::WithheldPreference>,
}

/// The alternate Independent sets of a primary selection, each described by
/// source variable ordinal, formal derivative order, and tensor scalar so it
/// survives the branded-coordinate lifetime, plus the exchange coverage of a
/// reduced constraint group (empty for a first-integral mirror).
#[derive(Default)]
struct AlternateSelections {
    selections: Vec<Vec<(u32, usize, u32)>>,
    exchanges: Vec<solve::ChartExchange>,
}

/// Prepare the executable selection of `model` after its STRUCT-T10(a)
/// evaluable-parameter folding, STRUCT-T10(b) annotated call inlining,
/// STRUCT-T02 alias quotient, and SPEC_0043 §4 constant-call folding and
/// literal propagation. A model no transform changes prepares unchanged; otherwise the owned reconstruction is
/// prepared, which keeps every source declaration, so later stages read the
/// same variables and names.
pub(crate) fn prepare<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
) -> Result<PreparedSelection<'source>, crate::LowerError> {
    prepare_with_input_policy(model, overrides, dae::InputInitializationPolicy::default())
}

/// The one admission of a DAE into Solve lowering (SPEC_0040 SOLVE-C114): every lowering entry
/// prepares its selection here. A partial root class is refused (`EL008`, MLS
/// §4.6: a partial class is not a simulation model), and a structural failure
/// is reported as a lowering error at its source span.
pub(crate) fn prepare_with_input_policy<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<PreparedSelection<'source>, crate::LowerError> {
    if let Some(root) = model.partial_root() {
        return Err(crate::LowerError::PartialRoot { span: root.span });
    }
    prepare_admitted(model, overrides, input_policy).map_err(crate::LowerError::structural)
}

fn prepare_admitted<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<PreparedSelection<'source>, StructuralError> {
    trace::begin_selection();
    let folded = fold_evaluable_parameters(model)?;
    let inlined = inline_annotated_calls(folded.as_ref().unwrap_or(model))?.or(folded);
    let quotient = quotient_aliases(inlined.as_ref().unwrap_or(model))?.or(inlined);
    let selection = match fold_constant_values(quotient.as_ref().unwrap_or(model))?.or(quotient) {
        None => prepare_source(model, overrides, input_policy)?,
        Some(transformed) => {
            prepare_quotient(transformed, overrides, input_policy, SelectionCause::Source)?
        }
    };
    require_state_constraints(model, &selection)?;
    own_selection_loop_guards(selection)
}

/// The primary and every executable alternate chart must honor mandatory
/// source state selections. Check the issued source coordinate names (not
/// generated storage names); derivative successors are distinct coordinates.
fn require_state_constraints(
    model: &dae::Dae,
    selection: &PreparedSelection<'_>,
) -> Result<(), StructuralError> {
    let (required, forbidden) = model.inspect(|source| {
        let mut required = std::collections::BTreeSet::new();
        let mut forbidden = std::collections::BTreeSet::new();
        for (_, variable) in source.variables() {
            if requests_forced_state(variable) {
                required.extend(variable.scalar_names());
            } else if variable.continuous_state_select() == Some(StateSelect::Never) {
                forbidden.extend(variable.scalar_names());
            }
        }
        (required, forbidden)
    });
    if required.is_empty() && forbidden.is_empty() {
        return Ok(());
    }
    let verify = |names: Vec<String>| -> Result<(), StructuralError> {
        let integrated = names.into_iter().collect::<std::collections::BTreeSet<_>>();
        let omitted = required
            .difference(&integrated)
            .cloned()
            .collect::<Vec<_>>();
        if !omitted.is_empty() {
            return Err(failure(format!(
                "the StateSelect.always values {} cannot be selected as states (MLS 3.7 §4.9.7.1, §3.7.3)",
                omitted.join(", ")
            )));
        }
        let kept = integrated
            .intersection(&forbidden)
            .cloned()
            .collect::<Vec<_>>();
        if !kept.is_empty() {
            return Err(failure(format!(
                "the StateSelect.never values {} remain integrated (MLS 3.7 §4.9.7.1, §3.7.3)",
                kept.join(", ")
            )));
        }
        Ok(())
    };
    verify(selection.integrated_names()?)?;
    for alternate in selection.alternates.iter().flatten() {
        verify(alternate.inspect(|system| source_names(system.view, system.state_coordinates))?)?;
    }
    Ok(())
}

fn integrates_never(view: dae::DaeView<'_>) -> bool {
    view.variables().any(|(_, variable)| {
        variable.role() == dae::VariableRole::State
            && variable.continuous_state_select() == Some(StateSelect::Never)
    })
}

/// SPEC_0044 ME-EVENT-008: after BLT, a relation inside `smooth` that reads
/// an unknown of its own algebraic loop owns an event, in the primary system
/// and in every alternate chart alike, so their layouts stay identical.
fn own_selection_loop_guards(
    selection: PreparedSelection<'_>,
) -> Result<PreparedSelection<'_>, StructuralError> {
    let PreparedSelection {
        primary,
        alternates,
        exchanges,
        formal_aliases,
        withheld_preferences,
    } = selection;
    let alternates = alternates
        .into_iter()
        .map(|alternate| {
            alternate
                .map(rumoca_phase_structural::own_loop_guarded_relations)
                .transpose()
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(PreparedSelection {
        primary: rumoca_phase_structural::own_loop_guarded_relations(primary)?,
        alternates,
        exchanges,
        formal_aliases,
        withheld_preferences,
    })
}

/// Prepare an owned alias quotient and detach the result from its borrow.
fn prepare_quotient(
    quotient: dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    cause: SelectionCause,
) -> Result<PreparedSelection<'static>, StructuralError> {
    let budget = rumoca_phase_structural::repairable_owner_count(&quotient);
    prepare_quotient_within(quotient, overrides, input_policy, budget, cause)
}

/// [`prepare_quotient`] with at most `budget` hidden-dependence repairs left.
fn prepare_quotient_within(
    quotient: dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    budget: usize,
    cause: SelectionCause,
) -> Result<PreparedSelection<'static>, StructuralError> {
    let PreparedSelection {
        primary,
        alternates,
        exchanges,
        formal_aliases,
        withheld_preferences,
    } = prepare_source_within(&quotient, overrides, input_policy, budget, cause)?;
    let primary = match primary {
        PreparedDae::Borrowed {
            pins, structural, ..
        } => Err((pins, structural)),
        PreparedDae::Transformed {
            dae,
            manifold,
            manifold_redundant,
            pins,
            structural,
            reduced,
        } => Ok(PreparedDae::Transformed {
            dae,
            manifold,
            manifold_redundant,
            pins,
            structural,
            reduced,
        }),
    };
    let primary = primary.unwrap_or_else(|(pins, structural)| PreparedDae::Transformed {
        dae: Box::new(quotient),
        manifold: Box::new([]),
        manifold_redundant: Box::new([]),
        pins,
        structural,
        reduced: Default::default(),
    });
    Ok(PreparedSelection {
        primary,
        alternates,
        exchanges,
        formal_aliases,
        withheld_preferences,
    })
}

fn prepare_source<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<PreparedSelection<'source>, StructuralError> {
    let budget = rumoca_phase_structural::repairable_owner_count(model);
    prepare_source_within(
        model,
        overrides,
        input_policy,
        budget,
        SelectionCause::Source,
    )
}

/// Select states for `model`, then repair the hidden constraints the selected
/// system shows, with at most `budget` repairs left.
///
/// Every selection path fixes states before the block structure is known, and
/// the loop-closure and reduced paths select from formal derivatives that the
/// reducer's own dependence repair never sees. A block of the selected system
/// that is singular in value states a hidden constraint the source proves;
/// selection is made again on the source with it placed. Each repair turns a
/// repairable row into a placed one, so the repairable rows, which bound the
/// budget, strictly decrease.
fn prepare_source_within<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    budget: usize,
    cause: SelectionCause,
) -> Result<PreparedSelection<'source>, StructuralError> {
    let selection = select_source(model, overrides, input_policy, cause)?;
    if budget == 0 {
        return Ok(selection);
    }
    match rumoca_phase_structural::repair_hidden_dependence(model, &selection.primary)? {
        Some(repaired) => prepare_quotient_within(
            repaired,
            overrides,
            input_policy,
            budget - 1,
            SelectionCause::HiddenDependenceRepaired,
        ),
        None => Ok(selection),
    }
}

fn select_source<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    cause: SelectionCause,
) -> Result<PreparedSelection<'source>, StructuralError> {
    let reducer = trace::start_reducer(cause);
    let finish = |outcome, tally| trace::finish(reducer, cause, outcome, tally);
    let failed = |error: StructuralError, tally| {
        finish(SelectionOutcome::Failed(error.code()), tally);
        error
    };
    // One structural analysis of the source serves the early loop-closure
    // decision and the reducer's first round (SPEC_0053 §1).
    let source = SourceStructuralAnalysis::of(model);
    match reduce_loop_closure(&source, overrides, input_policy) {
        Ok(Some(reduced)) => {
            finish(
                SelectionOutcome::LoopClosureFormal,
                ReductionTally::default(),
            );
            return Ok(reduced);
        }
        Ok(None) => {}
        Err(error) => return Err(failed(error, ReductionTally::default())),
    }
    // Where a reducer would run pass B, the failure branch runs first, once:
    // its outcome depends on `model` alone, so a later reducer of the same
    // preparation (the dependence repair's) is given the same answer. When it
    // finds a selection, the reducer ends singular without pass B and that
    // selection is reported below. Otherwise (it ends with an error, or the
    // formal path declines) pass B runs and the preparation goes on as without
    // the branch; if it then ends singular, the branch's outcome is reported,
    // as it would have been had the branch run after it.
    let mut branch: Option<FailureBranch> = None;
    let mut before_pass_b = || {
        let outcome = branch.get_or_insert_with(|| failure_branch(model, overrides, input_policy));
        if outcome.selects() {
            ControlFlow::Break(())
        } else {
            ControlFlow::Continue(())
        }
    };
    // The tally keeps no event, so the reduction runs as it does without it;
    // it is taken only for an installed observer.
    let (prepared, tally) = if trace::observed() {
        prepare_for_solve_from_source_tallied(source, &mut before_pass_b)
    } else {
        (
            prepare_for_solve_from_source(source, &mut before_pass_b),
            ReductionTally::default(),
        )
    };
    match prepared {
        Ok(prepared) => match reduce_or_retain(model, prepared, overrides, input_policy) {
            Ok((selection, outcome)) => {
                finish(outcome, tally);
                Ok(selection)
            }
            Err(error) => {
                finish(SelectionOutcome::DecisionFailed(error.code()), tally);
                Err(error)
            }
        },
        // The ordinary reducer cannot desingularize every constrained system: a
        // buried orientation lock (a quaternion body under a loop joint) leaves
        // an unmatched acceleration residual it reports as structurally
        // singular. The formal-derivative path differentiates and selects an
        // independent basis for exactly those coordinates, so route a singular
        // system through it before surfacing the reducer's failure. Nothing that
        // the reducer already accepts changes: this branch is reached only when
        // it fails. A state derivative no equation reads (STRUCT-T04) has an
        // empty source column, though index reduction can still match it
        // through a differentiated row that reads the state; a system the
        // reducer leaves singular is prepared again with those states declared
        // algebraic before the formal path. The branch runs before pass B
        // when a reducer reaches it (above), else here.
        Err(error) if matches!(error, StructuralError::Singular { .. }) => {
            finish(SelectionOutcome::Singular, tally);
            let branch = branch.unwrap_or_else(|| failure_branch(model, overrides, input_policy));
            let none = ReductionTally::default();
            match branch {
                FailureBranch::Prepared(prepared) => prepared,
                FailureBranch::Formal(Ok(Some(recovered))) => {
                    finish(SelectionOutcome::FormalDelivered, none);
                    Ok(recovered)
                }
                FailureBranch::Formal(Ok(None)) => {
                    finish(SelectionOutcome::FormalDeclined, none);
                    Err(error)
                }
                FailureBranch::Formal(Err(formal)) => Err(failed(formal, none)),
            }
        }
        Err(error) => Err(failed(error, tally)),
    }
}

/// What the failure branch of a singular selection found.
enum FailureBranch {
    /// The outcome of preparing the model with its inert states demoted, or
    /// with derivative inputs, or an error building either model.
    Prepared(Result<PreparedSelection<'static>, StructuralError>),
    /// Neither applies: the formal path's outcome, `None` when it declines.
    Formal(Result<Option<PreparedSelection<'static>>, StructuralError>),
}

impl FailureBranch {
    /// Whether the branch found a selection. Only then does it stop the
    /// reducer before pass B: an error of the branch is reported only where
    /// the reducer also fails, as when the branch ran after it, so pass B may
    /// still prepare the model.
    const fn selects(&self) -> bool {
        matches!(self, Self::Prepared(Ok(_)) | Self::Formal(Ok(Some(_))))
    }
}

/// The failure branch of a singular `model`: prepared again with its inert
/// states demoted, else with derivative inputs, else the formal path.
fn failure_branch(
    model: &dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> FailureBranch {
    match demote_inert_states(model) {
        Ok(Some(demoted)) => {
            return FailureBranch::Prepared(prepare_quotient(
                demoted,
                overrides,
                input_policy,
                SelectionCause::InertStatesDemoted,
            ));
        }
        Ok(None) => {}
        Err(error) => return FailureBranch::Prepared(Err(error)),
    }
    match prepare_with_input_derivatives(model, overrides, input_policy) {
        Ok(Some(prepared)) => return FailureBranch::Prepared(Ok(prepared)),
        Ok(None) => {}
        Err(error) => return FailureBranch::Prepared(Err(error)),
    }
    FailureBranch::Formal(recover_singular_via_formal(model, overrides, input_policy))
}

/// Prepare a structurally singular `model` with derivative inputs (SPEC_0040
/// STRUCT-T11).
///
/// A constraint that reads an input `u` differentiates to its derivative,
/// which the model cannot compute. As OpenModelica's `--fmiInputDerivatives`
/// does, the model gets an input `der(u)` for each input its equations read;
/// it is prepared again, and once more with only the derivative inputs that
/// reduction reads, so that a component lists only the ones it needs.
///
/// `None` when no input of `model` lacks a derivative input.
fn prepare_with_input_derivatives(
    model: &dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<Option<PreparedSelection<'static>>, StructuralError> {
    let Some(extended) = add_input_derivatives(model, &[])? else {
        return Ok(None);
    };
    let prepared = prepare_quotient(
        extended,
        overrides,
        input_policy,
        SelectionCause::InputDerivativesAdded,
    )?;
    let unread = unread_input_derivatives(prepared.primary.as_dae());
    if unread.is_empty() {
        return Ok(Some(prepared));
    }
    match add_input_derivatives(model, &unread)? {
        Some(trimmed) => prepare_quotient(
            trimmed,
            overrides,
            input_policy,
            SelectionCause::InputDerivativesAdded,
        )
        .map(Some),
        None => Ok(Some(prepared)),
    }
}

/// Decide the prepared system for a model the ordinary reducer accepted.
///
/// The choice is per-constraint and structural, read off the manifold the
/// structural phase already classified. A holonomic manifold constraint is
/// *definitional* when it is a conserved first integral: its lower-order form is
/// implied by the ODE, so a single differentiation reconstructs a matched state
/// derivative (a unit-quaternion norm whose rate vanishes identically under the
/// norm-preserving kinematics). It is *redundant* when it is a genuine loop
/// closure: over-determining at the position level and closed only by
/// differentiating to acceleration, which introduces a Lagrange multiplier.
///
/// Reduce iff at least one manifold constraint is redundant; retain when every
/// manifold constraint is definitional. Reducing a conserved invariant to a
/// fixed independent basis folds when a selected coordinate passes through zero,
/// whereas retaining its source coordinates and enforcing the invariant through
/// the manifold projection stays regular. A loop closure removes a shared degree
/// of freedom, so retaining it leaves a redundant acceleration residual that
/// costs the solver dearly; it must reduce. A system whose manifold mixes the two
/// across separate blocks reduces as a whole: the candidate construction cannot
/// yet retain one block while reducing another, and retaining a redundant loop
/// closure is the failure this decision exists to avoid, so the presence of any
/// redundant constraint chooses reduce.
fn reduce_or_retain<'source>(
    model: &'source dae::Dae,
    prepared: PreparedDae<'source>,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<(PreparedSelection<'source>, SelectionOutcome), StructuralError> {
    if prepared.inspect(|system| system.manifold.is_empty()) {
        let outcome = match prepared {
            PreparedDae::Borrowed { .. } => SelectionOutcome::NotSingular,
            PreparedDae::Transformed { .. } => SelectionOutcome::SortedDirect,
        };
        return prefer_or_retain(model, prepared, overrides, input_policy)
            .map(|selection| (selection, outcome));
    }
    let retained = |prepared| {
        Ok((
            PreparedSelection::retained(prepared),
            SelectionOutcome::SortedHolonomicRetained,
        ))
    };
    let Some(formal) = formal_below_retained_dimension(model, &prepared)? else {
        return retained(prepared);
    };
    // Construct the reduced candidate first so an infeasible request (an
    // over-constrained `StateSelect.always`, a singular stage Jacobian) still
    // surfaces its exact typed failure rather than being masked by retention.
    let reduced = ReducedCandidate::construct(&formal, overrides, input_policy)?;
    let basis = reduced.basis()?;
    // Retain the source basis when every manifold constraint is a conserved
    // first integral, reduce when any constraint is a redundant loop closure.
    // A selection that integrates an undifferentiated `StateSelect.prefer`
    // value and ranks above the retained source coordinates also reduces
    // (MLS 3.7 §4.9.7.1).
    if !prepared.manifold_requires_reduction()
        && !prepared.as_dae().inspect(integrates_never)
        && !prepared
            .as_dae()
            .inspect(|view| integrates_preferred_value(model, &basis, view))
    {
        return retained(prepared);
    }
    reduced
        .finish(&formal)
        .map(|selection| (selection, SelectionOutcome::SortedHolonomicReduced))
}

/// SPEC_0053 §1: decide reduction from the source when it holds a redundant
/// loop closure ([`SourceStructuralAnalysis::holds_redundant_loop_closure`]).
/// Such a closure survives every direct demotion into the reducer's manifold
/// and classifies redundant, so [`reduce_or_retain`] would reduce to exactly
/// this formal selection; it is built here without running the per-state
/// reducer. `None` leaves the decision to the reducer: no such closure, an
/// inert state that needs demotion first, no formal construction, or a formal
/// dimension that does not reduce the source states.
fn reduce_loop_closure(
    source: &SourceStructuralAnalysis<'_>,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<Option<PreparedSelection<'static>>, StructuralError> {
    let model = source.model();
    if !source.holds_redundant_loop_closure() || demote_inert_states(model)?.is_some() {
        return Ok(None);
    }
    let Ok(formal) = construct_formal_derivatives(model) else {
        return Ok(None);
    };
    let states = model.inspect(|view| {
        view.variables()
            .filter(|(_, v)| v.role() == dae::VariableRole::State)
            .map(|(_, v)| v.scalar_count())
            .sum::<usize>()
    });
    if formal.inspect(|formal| formal.formal_dimension()) >= states {
        return Ok(None);
    }
    ReducedCandidate::construct(&formal, overrides, input_policy)?
        .finish(&formal)
        .map(Some)
}

/// The primary reduced candidate of a formal system and the alternate
/// Independent sets its selection issued. Its basis is named from the state
/// coordinate map the candidate issued with its projection equations.
struct ReducedCandidate<'formal, 'source> {
    candidate: FormalStateCandidate<'formal, 'source>,
    alternates: AlternateSelections,
}

impl<'formal, 'source> ReducedCandidate<'formal, 'source> {
    fn construct(
        formal: &'formal FormalDerivativeSystem<'source>,
        overrides: &HashMap<String, f64>,
        input_policy: dae::InputInitializationPolicy,
    ) -> Result<Self, StructuralError> {
        let mut alternates = AlternateSelections::default();
        let candidate = formal.construct_state_candidate_with_charts(|formal| {
            let (selection, issued, _) = select(formal, overrides, input_policy)?;
            alternates = issued;
            Ok(selection)
        })?;
        Ok(Self {
            candidate,
            alternates,
        })
    }

    /// The integrated basis as source scalar names, in state scalar order.
    fn basis(&self) -> Result<Vec<String>, StructuralError> {
        candidate_basis(&self.candidate)
    }

    /// The prepared reduced selection: alternate charts prepared, the
    /// candidate's formal calls inlined and its formal aliases quotiented.
    fn finish(
        self,
        formal: &FormalDerivativeSystem<'_>,
    ) -> Result<PreparedSelection<'static>, StructuralError> {
        let alternates = prepare_alternate_charts(formal, &self.alternates)?;
        let (primary, formal_aliases) = quotient_formal_candidate(self.candidate.into_prepared()?)?;
        Ok(PreparedSelection {
            primary,
            alternates,
            exchanges: self.alternates.exchanges,
            formal_aliases,
            withheld_preferences: Vec::new(),
        })
    }
}

/// Whether Solve lowering replaces the constrained state manifold `prepared`
/// retains with a reduced state selection built from the formal derivatives of
/// `model`: exactly when [`reduce_or_retain`] reduces, which is when the manifold
/// is nonempty, the formal dimension is below the retained state count, and some
/// manifold constraint is a redundant loop closure or the selection integrates an
/// undifferentiated `StateSelect.prefer` value and ranks above the retained
/// coordinates, or when a
/// manifold-free
/// system's preferences select a basis other than the reducer's. `model` is
/// the system `prepared` was prepared from.
pub(crate) fn executes_reduced_selection(
    model: &dae::Dae,
    prepared: &PreparedDae<'_>,
) -> Result<bool, StructuralError> {
    if let Some(formal) = formal_below_retained_dimension(model, prepared)? {
        if prepared.manifold_requires_reduction() || prepared.as_dae().inspect(integrates_never) {
            return Ok(true);
        }
        let basis = formal.inspect(|formal| {
            select(
                formal,
                &HashMap::new(),
                dae::InputInitializationPolicy::default(),
            )
            .map(|(_, _, primary)| basis_names(formal.source, &primary))
        })?;
        return Ok(prepared
            .as_dae()
            .inspect(|view| integrates_preferred_value(model, &basis, view)));
    }
    executes_preferred_basis(model, prepared)
}

/// The formal derivatives of `model` when `prepared` retains a constrained
/// state manifold and the formal dimension is below the retained state count,
/// the precondition for a reduced selection; `None` retains `prepared`.
fn formal_below_retained_dimension<'model>(
    model: &'model dae::Dae,
    prepared: &PreparedDae<'_>,
) -> Result<Option<FormalDerivativeSystem<'model>>, StructuralError> {
    if prepared.inspect(|system| system.manifold.is_empty()) {
        return Ok(None);
    }
    let Ok(formal) = construct_formal_derivatives(model) else {
        return Ok(None);
    };
    let dimension = formal.inspect(|formal| formal.formal_dimension());
    let retained = prepared.as_dae().inspect(|view| {
        view.variables()
            .filter(|(_, v)| v.role() == dae::VariableRole::State)
            .map(|(_, v)| v.scalar_count())
            .sum::<usize>()
    });
    Ok((dimension < retained).then_some(formal))
}

/// Attempt the formal-derivative reduction for a system the ordinary reducer
/// left structurally singular. Returns `None` when the formal path does not
/// apply or its selection fails, so the caller reports the reducer's original
/// singularity unchanged. Once a candidate is prepared, a failure of the
/// transforms applied to it is its own error, never the reducer's singularity.
fn recover_singular_via_formal(
    model: &dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<Option<PreparedSelection<'static>>, StructuralError> {
    let repaired = rumoca_phase_structural::expose_conserved_balance(model)?;
    let model = repaired.as_ref().unwrap_or(model);
    let Ok(formal) = construct_formal_derivatives(model) else {
        return Ok(None);
    };
    let Ok(reduced) = ReducedCandidate::construct(&formal, overrides, input_policy) else {
        return Ok(None);
    };
    let Ok(alternates) = prepare_alternate_charts(&formal, &reduced.alternates) else {
        return Ok(None);
    };
    let Ok(candidate) = reduced.candidate.into_prepared() else {
        return Ok(None);
    };
    let (primary, formal_aliases) = quotient_formal_candidate(candidate)?;
    Ok(Some(PreparedSelection {
        primary,
        alternates,
        exchanges: reduced.alternates.exchanges,
        formal_aliases,
        withheld_preferences: Vec::new(),
    }))
}

/// Name a primary Independent set, given by source ordinal, formal order, and
/// scalar, as source scalar names; formal order `k` wraps the name in `k` `der`s.
fn basis_names(source: dae::DaeView<'_>, basis: &[(u32, usize, u32)]) -> Vec<String> {
    basis
        .iter()
        .map(|&(variable, order, scalar)| {
            let name = source
                .variable_id(variable as usize)
                .and_then(|id| source.variable(id))
                .and_then(|variable| variable.scalar_name(scalar as usize))
                .expect("a selected coordinate names an issuing source scalar");
            solve::derivative_name(&name, order)
        })
        .collect()
}

/// Inline the after-index-reduction calls of a prepared candidate, report its
/// formal-scope alias classes, and apply the formal quotient.
fn quotient_formal_candidate(
    candidate: PreparedDae<'_>,
) -> Result<(PreparedDae<'_>, AliasQuotientReport), StructuralError> {
    let candidate = inline_formal_calls(candidate)?;
    let report = formal_alias_quotient_report(&candidate);
    Ok((quotient_formal_aliases(candidate)?, report))
}

/// The generated state a formal selection finalized `system` with and, per
/// state scalar, the source scalar its value projection equation equates it
/// to, read from the map the formal state candidate issued with that equation;
/// `None` for a system no formal selection finalized. A map naming no
/// variable of `system` is a typed refusal.
pub(crate) fn state_coordinate_sources<'dae>(
    system: &rumoca_phase_structural::PreparedSystem<'_, 'dae>,
) -> Result<Option<(dae::VariableId<'dae>, Vec<solve::SolveStateCoordinate>)>, StructuralError> {
    system
        .state_coordinates
        .map(|map| bound_sources(system.view, map))
        .transpose()
}

/// The source names of the complete integrated basis, including direct
/// states and every scalar of the generated projection.
fn candidate_basis(
    candidate: &FormalStateCandidate<'_, '_>,
) -> Result<Vec<String>, StructuralError> {
    candidate.inspect(|system| source_names(system.view, system.state_coordinates()))
}

fn source_names(
    view: dae::DaeView<'_>,
    map: Option<&PreparedStateCoordinates>,
) -> Result<Vec<String>, StructuralError> {
    let generated = map.map(|map| bound_sources(view, map)).transpose()?;
    let mut names = Vec::new();
    for (id, variable) in view.variables() {
        if variable.role() != dae::VariableRole::State {
            continue;
        }
        if let Some((state, sources)) = &generated
            && *state == id
        {
            names.extend(sources.iter().map(solve::SolveStateCoordinate::source_name));
        } else {
            names.extend(variable.scalar_names());
        }
    }
    Ok(names)
}

fn bound_sources<'dae>(
    view: dae::DaeView<'dae>,
    map: &PreparedStateCoordinates,
) -> Result<(dae::VariableId<'dae>, Vec<solve::SolveStateCoordinate>), StructuralError> {
    let unbound = || failure("a state coordinate map names no prepared variable");
    let state = map.state(view).ok_or_else(unbound)?;
    let sources = map
        .coordinates()
        .iter()
        .map(|coordinate| {
            Ok(solve::SolveStateCoordinate {
                variable: coordinate.source_scalar_name(view).ok_or_else(unbound)?,
                derivative_order: coordinate.order,
            })
        })
        .collect::<Result<Vec<_>, StructuralError>>()?;
    Ok((state, sources))
}

impl<'source> PreparedSelection<'source> {
    /// The primary basis in state scalar order. Direct states name themselves,
    /// and each aggregate slot names its source scalar and derivative order.
    pub(crate) fn integrated_names(&self) -> Result<Vec<String>, StructuralError> {
        self.primary
            .inspect(|system| source_names(system.view, system.state_coordinates))
    }

    /// The retained (or reducer-accepted) basis with no alternate charts. Every
    /// model that keeps its source basis or reduces without a folding
    /// first-integral group carries no alternates.
    fn retained(primary: PreparedDae<'source>) -> Self {
        Self {
            primary,
            alternates: Vec::new(),
            exchanges: Vec::new(),
            formal_aliases: AliasQuotientReport::default(),
            withheld_preferences: Vec::new(),
        }
    }
}

/// Prepare one transformed DAE per alternate reduced chart by re-running the
/// ordinary coordinate transformation with the chart's Independent set as the
/// chosen states. Each alternate is a distinct, fully checked candidate; it
/// carries no reduced chart set of its own, so no re-enumeration recurses.
///
/// The selections name their coordinates by source variable ordinal, formal
/// derivative order, and tensor scalar, which the finalized transformed root
/// resolves back to branded coordinates. This reuses the same construction the
/// primary basis went through, so an alternate plan is as trustworthy as the
/// primary. A first-integral mirror that fails is the model's failure; an
/// exchange that fails is withheld (`None`) and its chart is dropped when the
/// plans are attached.
fn prepare_alternate_charts(
    formal: &FormalDerivativeSystem<'_>,
    alternates: &AlternateSelections,
) -> Result<Vec<Option<PreparedDae<'static>>>, StructuralError> {
    let exchange = !alternates.exchanges.is_empty();
    alternates
        .selections
        .iter()
        .map(
            |selection| match prepare_alternate_chart(formal, selection) {
                Ok(prepared) => Ok(Some(prepared)),
                Err(_) if exchange => Ok(None),
                Err(error) => Err(error),
            },
        )
        .collect()
}

/// Prepare one alternate chart's transformed DAE from its lifetime-free
/// Independent set.
fn prepare_alternate_chart(
    formal: &FormalDerivativeSystem<'_>,
    selection: &[(u32, usize, u32)],
) -> Result<PreparedDae<'static>, StructuralError> {
    formal
        .construct_state_candidate(|view| resolve_alternate_coordinates(view, selection))?
        .into_prepared()
        .and_then(inline_formal_calls)
        .and_then(quotient_formal_aliases)
}

/// Rebind an alternate chart's lifetime-free Independent set onto branded formal
/// coordinates of the inspected view.
fn resolve_alternate_coordinates<'source, 'formal>(
    view: FormalDerivativeView<'_, 'source, 'formal>,
    selection: &[(u32, usize, u32)],
) -> Result<Vec<FormalStateCoordinate<'formal>>, StructuralError> {
    selection
        .iter()
        .map(|&(source, order, scalar)| {
            let variable = view
                .source
                .variable_id(source as usize)
                .ok_or_else(|| failure("alternate chart coordinate has no source owner"))?;
            view.state_coordinate(variable, order, scalar)
        })
        .collect()
}

/// The primary reduced selection, the alternate Independent sets, and the
/// primary Independent set named by source ordinal, formal order, and scalar.
type SelectionWithAlternates<'formal> = (
    StateSelection<'formal>,
    AlternateSelections,
    Vec<(u32, usize, u32)>,
);

/// Refuse a `StateSelect.always` request for more independent coordinates than
/// the differential dimension provides, or for a value without a formal
/// derivative.
fn check_forced_state_count(
    formal: FormalDerivativeView<'_, '_, '_>,
) -> Result<(), StructuralError> {
    let required = formal
        .source
        .variables()
        .filter(|(id, _)| formal.requires_state(*id))
        .map(|(_, variable)| variable.scalar_count())
        .sum::<usize>();
    if required > formal.formal_dimension() {
        return Err(failure(format!(
            "StateSelect.always requires {required} independent coordinates, but the differential dimension is {}",
            formal.formal_dimension()
        )));
    }
    let underived = formal
        .source
        .variables()
        .filter(|&(id, _)| formal.requires_state(id) && formal.coordinate(id, 1).is_none())
        .map(|(_, variable)| variable.name().to_string())
        .collect::<Vec<_>>();
    if !underived.is_empty() {
        return Err(failure(format!(
            "the StateSelect.always values {} cannot be selected as states: their equations admit no derivative (MLS 3.7 §4.9.7.1, §3.7.3)",
            underived.join(", ")
        )));
    }
    Ok(())
}

fn select<'formal>(
    formal: FormalDerivativeView<'_, '_, 'formal>,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<SelectionWithAlternates<'formal>, StructuralError> {
    check_forced_state_count(formal)?;
    let programs = lower_state_selection_stages(formal).map_err(failure)?;
    let mut point = TrialPoint::new(formal, overrides, input_policy)?;
    let mut result = Vec::new();
    // Every selected independent coordinate in `result`, named by source ordinal,
    // formal order, and scalar. An alternate chart is this list with the folding
    // group's integrated scalar remapped, so it must be recorded as the primary
    // basis is built.
    let mut primary_selection: Vec<(u32, usize, u32)> = Vec::new();
    // The same coordinates grouped by stage, deepest first, with each level.
    let mut stage_integrated = Vec::new();
    let mut charts = Vec::new();
    let mut fold = None;
    let mut exchanges = None;
    let mut deepest_stage = true;
    for stage in programs.stages().iter().filter(|s| s.stage().level() < 0) {
        let coordinates = evaluation::stage_columns(stage);
        let matrix = point.settle(&programs, stage, &coordinates)?;
        let choices = coordinates
            .iter()
            .map(|&(coordinate, scalar)| {
                choice(formal, coordinate, initial_seed(&point, coordinate, scalar))
            })
            .collect::<Vec<_>>();
        let selected = matrix
            .independent_columns(&choices)
            .map_err(|error| match error {
                rumoca_eval_solve::dense_basis::DenseBasisError::Rank => {
                    rank_failure(formal, stage.stage().level(), &coordinates)
                }
                error => failure(format!(
                    "stage {} basis selection failed: {error:?}",
                    stage.stage().level()
                )),
            })?;
        // The deepest stage carries the lowest-order (position-level) holonomic
        // constraint, where a chart folds. Enumerate its bounded alternate charts
        // here: the mirrors of a definitional first-integral group, or else the
        // ranked single exchanges of a reduced constraint group. Every higher
        // stage follows the chosen basis and is not re-enumerated.
        if deepest_stage {
            let (enumerated, group) = enumerate_reduced_charts(&matrix, &coordinates, &selected);
            charts = enumerated;
            if group.is_none() {
                exchanges = exchange::stage_exchanges(
                    stage,
                    &matrix,
                    &coordinates,
                    &choices,
                    &selected,
                    || formal.stage_slope_is_invariant(stage.stage()),
                );
            }
            fold = group;
            deepest_stage = false;
        }
        let mut integrated = Vec::with_capacity(selected.len());
        for index in selected {
            let (coordinate, scalar) = coordinates[index];
            result.push(formal.state_coordinate(
                coordinate.source(),
                coordinate.order(),
                scalar as u32,
            )?);
            integrated.push(exchange::StageColumn {
                coordinate: selection_coordinate(coordinate, scalar),
                forced: choices[index] == ColumnChoice::Independent,
            });
        }
        primary_selection.extend(integrated.iter().map(|column| column.coordinate));
        stage_integrated.push((stage.stage().level(), integrated));
    }
    let alternates = match (fold, exchanges) {
        (Some(group), _) => AlternateSelections {
            selections: group.alternate_selections(&primary_selection),
            exchanges: Vec::new(),
        },
        (None, Some(plan)) => plan.into_alternates(&stage_integrated, &mut charts),
        (None, None) => AlternateSelections::default(),
    };
    Ok((
        StateSelection {
            coordinates: result,
            charts,
        },
        alternates,
        primary_selection,
    ))
}

/// A stage coordinate named by source ordinal, formal order, and scalar, so it
/// survives the branded-coordinate lifetime.
fn selection_coordinate(
    coordinate: FormalStageCoordinate<'_, '_>,
    scalar: usize,
) -> (u32, usize, u32) {
    (
        coordinate.source().index(),
        coordinate.order(),
        scalar as u32,
    )
}

/// Enumerate the bounded regular reconstruction charts of one folding
/// definitional first-integral coordinate group at the trial point.
///
/// The primary selection reconstructs a single dependent coordinate from a
/// conserved holonomic constraint (a norm `g = x*x - 1`, whose gradient
/// `g_d = 2*x_i` vanishes as `x_i` passes through zero). Every source scalar of
/// the group is an admissible reconstructed coordinate, so this issues one chart
/// per column: the primary (chart index zero) plus its mirrors. A mirror is kept
/// even when its dependent Jacobian is singular at the trial point, because its
/// purpose is regularity at the configuration where the primary folds; its
/// trial-point conditioning is recorded, not used as a filter.
///
/// Only a single-constraint group with a genuine alternate (two or more columns,
/// one reconstructed coordinate) is enumerated; any other stage carries no
/// alternates.
fn enumerate_reduced_charts(
    matrix: &rumoca_eval_solve::dense_basis::DenseStageMatrix,
    coordinates: &[(FormalStageCoordinate<'_, '_>, usize)],
    selected: &[usize],
) -> (Vec<ReducedSelectionChart>, Option<ReducedFoldGroup>) {
    let columns = coordinates.len();
    let independent: std::collections::BTreeSet<usize> = selected.iter().copied().collect();
    let dependent: Vec<usize> = (0..columns).filter(|c| !independent.contains(c)).collect();
    if dependent.len() != 1 || columns < 2 {
        return (Vec::new(), None);
    }
    let coordinate = |column: usize| {
        let (stage_coordinate, scalar) = coordinates[column];
        (stage_coordinate.value().index(), scalar as u32)
    };
    // The primary reconstructed column leads, so the primary basis is chart zero.
    let primary = dependent[0];
    let order = std::iter::once(primary).chain((0..columns).filter(|&c| c != primary));
    let charts = order
        .clone()
        .map(|reconstructed| {
            let (trial_rcond, trial_singular_threshold) = matrix
                .dependent_conditioning(&[reconstructed])
                .map_or((0.0, 0.0), |c| (c.rcond, c.singular_threshold));
            ReducedSelectionChart {
                dependent: vec![coordinate(reconstructed)],
                independent: (0..columns)
                    .filter(|&c| c != reconstructed)
                    .map(coordinate)
                    .collect(),
                trial_rcond,
                trial_singular_threshold,
            }
        })
        .collect();
    // The alternate plans are re-lowered only when the folding group is a single
    // source tensor (a norm-constrained coordinate whose scalars alias one
    // another across every differentiation order). A mixed-source deepest stage
    // keeps its partition-only charts unchanged but issues no re-lowered plan.
    let group = single_source(coordinates).map(|source| ReducedFoldGroup {
        source,
        primary_reconstructed_scalar: coordinates[primary].1 as u32,
        alternate_reconstructed_scalars: order
            .skip(1)
            .map(|reconstructed| coordinates[reconstructed].1 as u32)
            .collect(),
    });
    (charts, group)
}

/// The common source variable ordinal of a stage's coordinates, or `None` when
/// they span more than one source.
fn single_source(coordinates: &[(FormalStageCoordinate<'_, '_>, usize)]) -> Option<u32> {
    let mut sources = coordinates
        .iter()
        .map(|(coordinate, _)| coordinate.source().index());
    let first = sources.next()?;
    sources.all(|source| source == first).then_some(first)
}

/// A folding definitional first-integral group at the deepest selection stage:
/// one source tensor whose scalars are aliased by a conserved holonomic
/// constraint across every differentiation order. Its alternate charts are the
/// primary Independent set with the integrated scalar of this source remapped.
struct ReducedFoldGroup {
    /// Source variable ordinal of the folding tensor.
    source: u32,
    /// Scalar the primary basis reconstructs (its Dependent coordinate).
    primary_reconstructed_scalar: u32,
    /// Scalar each alternate chart reconstructs instead, in chart order.
    alternate_reconstructed_scalars: Vec<u32>,
}

impl ReducedFoldGroup {
    /// The full Independent set of each alternate chart, derived from the primary
    /// selection by swapping the folding source's integration role: the scalar an
    /// alternate reconstructs leaves the integrated set and the scalar the primary
    /// reconstructed enters it. Because the conserved constraint aliases the same
    /// scalar indices at every order, the swap applies to every selected
    /// coordinate of this source across all stages.
    fn alternate_selections(
        &self,
        primary_selection: &[(u32, usize, u32)],
    ) -> Vec<Vec<(u32, usize, u32)>> {
        self.alternate_reconstructed_scalars
            .iter()
            .map(|&reconstructed| self.remap_selection(primary_selection, reconstructed))
            .collect()
    }

    /// The primary Independent set with this source's `reconstructed` scalar
    /// swapped out of the integrated role and the primary's reconstructed scalar
    /// swapped in.
    fn remap_selection(
        &self,
        primary_selection: &[(u32, usize, u32)],
        reconstructed: u32,
    ) -> Vec<(u32, usize, u32)> {
        primary_selection
            .iter()
            .map(|&coordinate| self.remap_coordinate(coordinate, reconstructed))
            .collect()
    }

    fn remap_coordinate(
        &self,
        (source, order, scalar): (u32, usize, u32),
        reconstructed: u32,
    ) -> (u32, usize, u32) {
        if source == self.source && scalar == reconstructed {
            (source, order, self.primary_reconstructed_scalar)
        } else {
            (source, order, scalar)
        }
    }
}

/// MLS 3.7 §4.9.7.1: `StateSelect.always` means "Do use it as a state", and
/// §3.7.3 makes it "an error if the variable cannot be selected as a state".
/// Every continuous Real `always` value, differentiated in the source or not, is
/// a forced independent coordinate; a stage that cannot keep it independent is
/// a typed refusal naming it.
fn requests_forced_state(variable: dae::VariableView<'_>) -> bool {
    variable.continuous_state_select() == Some(StateSelect::Always)
}

/// Priority classes of an eligible coordinate, lowest first (MLS 3.7
/// §4.9.7.1: `avoid` < `default` < `prefer`; a source state ranks above a
/// default algebraic).
pub(super) const AVOID_CLASS: u8 = 0;
pub(super) const ALGEBRAIC_CLASS: u8 = 1;
pub(super) const STATE_CLASS: u8 = 2;
pub(super) const PREFER_CLASS: u8 = 3;

/// How much initial-value information a coordinate scalar carries. Within a
/// priority class, a stated initial value (`fixed = true` or an initial pin)
/// precedes a nonzero unfixed `start`, which precedes a default guess, so a
/// reduced selection integrates the coordinate whose start the author wrote,
/// as the unreduced selection does. A nonzero start is the same seed
/// information the alias quotient anchors on (SPEC_0040 STRUCT-T02); DAE
/// construction gives every unstarted declaration a zero start, so zero
/// carries none.
pub(super) const GUESS_SEED: u8 = 0;
pub(super) const START_SEED: u8 = 1;
pub(super) const STATED_SEED: u8 = 2;

/// The eligible priority of a coordinate in `class` carrying `seed`.
pub(super) const fn eligible_priority(class: u8, seed: u8) -> u8 {
    class * (STATED_SEED + 1) + seed
}

fn initial_seed(
    point: &TrialPoint,
    coordinate: FormalStageCoordinate<'_, '_>,
    scalar: usize,
) -> u8 {
    if point.has_stated_initial_value(coordinate, scalar) {
        STATED_SEED
    } else if point.has_nonzero_start(coordinate, scalar) {
        START_SEED
    } else {
        GUESS_SEED
    }
}

fn choice<'source, 'formal>(
    formal: FormalDerivativeView<'_, 'source, 'formal>,
    coordinate: FormalStageCoordinate<'source, 'formal>,
    seed: u8,
) -> ColumnChoice {
    let source = coordinate.source_variable();
    if coordinate.order() == 0 {
        match source.state_select() {
            _ if formal.requires_state(coordinate.source()) => return ColumnChoice::Independent,
            StateSelect::Never => return ColumnChoice::Dependent,
            _ => {}
        }
    }
    if formal
        .coordinate(coordinate.source(), coordinate.order() + 1)
        .is_none()
    {
        return ColumnChoice::Dependent;
    }
    let class = match source.state_select() {
        StateSelect::Prefer => PREFER_CLASS,
        StateSelect::Avoid => AVOID_CLASS,
        _ if source.role() == dae::VariableRole::State => STATE_CLASS,
        _ => ALGEBRAIC_CLASS,
    };
    ColumnChoice::Eligible(eligible_priority(class, seed))
}

fn failure(error: impl std::fmt::Display) -> StructuralError {
    StructuralError::UnspannedContractViolation {
        reason: format!("independent state selection: {error}"),
    }
}

/// The typed refusal for a stage without a regular dependent complement. The
/// stage's requested values are named: `StateSelect.always` values it must
/// integrate and `StateSelect.never` values it must keep dependent (MLS 3.7
/// §4.9.7.1; §3.7.3: "It is an error if the variable cannot be selected as a
/// state").
fn rank_failure<'source>(
    formal: FormalDerivativeView<'_, 'source, '_>,
    level: i64,
    coordinates: &[(FormalStageCoordinate<'source, '_>, usize)],
) -> StructuralError {
    let requested = |selection: StateSelect| {
        coordinates
            .iter()
            .filter(|(coordinate, _)| {
                coordinate.order() == 0
                    && if selection == StateSelect::Always {
                        formal.requires_state(coordinate.source())
                    } else {
                        coordinate.source_variable().continuous_state_select() == Some(selection)
                    }
            })
            .filter_map(|&(coordinate, scalar)| coordinate.source_variable().scalar_name(scalar))
            .collect::<Vec<_>>()
    };
    let (always, never) = (
        requested(StateSelect::Always),
        requested(StateSelect::Never),
    );
    let mut conditions = Vec::new();
    if !always.is_empty() {
        conditions.push(format!(
            "integrates the StateSelect.always values {}",
            always.join(", ")
        ));
    }
    if !never.is_empty() {
        conditions.push(format!(
            "keeps the StateSelect.never values {} out of the integrated states",
            never.join(", ")
        ));
    }
    if conditions.is_empty() {
        return failure(format!(
            "stage {level} has a singular dependent Jacobian under the required state selection"
        ));
    }
    failure(format!(
        "stage {level} has no regular basis that {} (MLS 3.7 §4.9.7.1, §3.7.3)",
        conditions.join(" and ")
    ))
}
