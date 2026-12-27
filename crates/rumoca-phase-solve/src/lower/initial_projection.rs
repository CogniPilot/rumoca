//! Which coordinates the MLS 3.6 §8.6 initialization system solves, and which
//! rows solve them.
//!
//! MLS 3.6 §8.6: "Before any operation is carried out with a Modelica model
//! (e.g., simulation or linearization), initialization takes place to assign
//! consistent values for all variables present in the model. During this phase,
//! also the derivatives `der(...)` and the pre-variables […] are interpreted as
//! unknown algebraic variables. The initialization uses all equations and
//! algorithms that are utilized in the intended operation."
//!
//! ## The unknowns/equations accounting rule
//!
//! The system MLS states is over *every* coordinate at once. This phase solves
//! the reduced form of it, which is exact because the reduction is by
//! substitution rather than by dropping rows:
//!
//! * **`der(x)` is not a free unknown here.** The structural matching already
//!   named the continuous row that determines each state derivative, and the
//!   Solve lowering replaces every `der(x)` an initialization row reads by that
//!   row's right-hand side (`ScalarCompiler::derivative_value`). So the
//!   der-equations are *active* at the initial instant — exactly the §8.6
//!   reading — but they are folded into the rows that read them instead of
//!   standing as extra rows over extra unknowns. `initial equation der(x) = 0`
//!   is therefore a row over `x`, not over `der(x)`.
//! * **A `fixed = true` start determines its state.** A source start proved
//!   independent of initialization unknowns supplies a given coordinate that
//!   projection cannot write. A start that depends on an unknown parameter is
//!   only a seed until its `state = startExpression` residual joins the same
//!   projection as the initial equations and retained manifold.
//! * **A start with `fixed = false`, or with no `fixed` at all, is a guess.**
//!   MLS 3.6 §4.8.1 gives `fixed` the default `false` for everything that is
//!   not a parameter or constant, and §8.6 says of such a start only that "the
//!   start value is used as a guess value". So a state's seed is an iteration
//!   guess and the initialization equations are what determine it.
//! * **A `fixed = false` parameter is an unknown** (§8.6: "All variables
//!   declared as parameter having `fixed = false` are treated as unknowns during
//!   the initialization phase, i.e., there must be additional equations for
//!   them"). `initial_parameters` owns that half and its binding-substitution
//!   ordering; this module only reads the coordinates it published.
//!
//! The resulting unknowns are states without given values and unbound
//! `fixed = false` parameters. Dependent fixed starts and transferred pins
//! remain explicit equations, alongside initial equations and every retained
//! manifold row.
//! A rectangular system keeps its surplus equations as consistency checks;
//! a free state without a determining equation retains its start guess.
//!
//! ## What is deliberately not an unknown, and what that costs
//!
//! A row reaching a coordinate outside that space is left unplanned. It stays in
//! the residual block, so the complete-residual test at the end of the projection
//! still evaluates it — but *what that evaluation proves* differs by kind, and
//! [`solve::InitializationRowRole`] carries the difference to the runtime so a
//! failure names the right defect instead of the friendliest one.
//!
//! **Algebraic and output reads follow the continuous matching.** Each read
//! expands its matched source row, including the exact tensor component and
//! structured domain point. A visited-coordinate set closes algebraic cycles;
//! their external state and parameter dependencies determine the reduced
//! projection incidence. The runtime reconstructs algebraics at each residual
//! evaluation and differentiates that complete map. Stored algebraic seeds
//! cannot certify initialization, and a missing defining row remains unowned.
//!
//! **Discrete reads are held and iterated.** A discrete whose initial definition
//! reads only values known before the projection is settled first and read as a
//! known value. Any other discrete a planned row reads is held at its current
//! value during one projection, and the plan says so
//! (`InitializationProjectionPlan::iterates_discretes`): the runtime then
//! re-evaluates the discrete assignments from the projected values and projects
//! again until the discrete values stop changing. That fixed point satisfies
//! every continuous, initial, and discrete equation at once, which is the MLS
//! §8.6 mixed system; an iteration that does not settle is refused. A value
//! applied once after the projection (a post-projection discrete definition)
//! still may not read an unsettled discrete, because nothing orders that read.
//!
//! **Array coordinates retain their exact scalar identity.** Initial equations,
//! structured family points, substituted parameter bindings, and matched
//! derivative rows use the same checked scalar dependency projection as
//! structural incidence. A projection failure remains unowned. A fixed state
//! declaration or transferred pin contributes only its actual scalar equations.
//!
//! ## Two choices this phase makes that the model does not
//!
//! **Which under-determined state keeps its guess.** For `x + y = 5` over two
//! guessed states, one equation cannot fix two coordinates, and the normative
//! §8.6 picks neither. Its non-normative §8.6.2 "Start Value Recommended
//! Priority" does: the start set nearest the top of the model component
//! hierarchy is the most confident, and a start that is exactly a parameter is as
//! confident as that parameter's binding. This planner follows it, so the states
//! left at their starts are the most confident ones any assignment could leave
//! (`solving_priority`, with the argument on `match_component`); the rows are
//! `suite_core::initial_start_priority`.
//!
//! Where two starts are equally confident the model still states nothing, and
//! the planner takes the first augmenting assignment in solver-slot order: for
//! `x(start = 0)` and `y(start = 3)` declared side by side it keeps `y`, solving
//! `x = 2`, where OpenModelica warns ("The initial conditions are not fully
//! specified") and keeps `x`, solving `y = 5`. That choice is pinned by
//! `an_under_determined_state_component_keeps_the_remaining_start_guesses` so it
//! stays a recorded fact rather than drift.
//!
//! **Which root of a nonlinear initialization block.** §8.6 says the `start` value
//! "is used as a guess value", and Newton from that guess converges to whichever
//! root it is nearest: `q*q = 4` from `start = 3` gives `q = 2`, from `start = -3`
//! it gives `q = -2`. Both satisfy the model, both are legal §8.6 answers, and the
//! declared `start` is the only thing that decides — so a model that cares must
//! say so with its `start`, and a comparison against another tool is a comparison
//! of guesses as much as of equations.

mod basis;

use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet, HashMap, VecDeque};

use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

use super::initial_parameters::InitializationParameterOwnership;
use super::{ContinuousRowIndex, ScalarRowSource, scalar_count, variable_scalar_slot};
use crate::LowerError;
use crate::layout::LoweredLayout;

/// One coordinate the initialization projection may own.
///
/// The ordering is the planner's priority as well as its determinism: a
/// `fixed = false` parameter has no value at all without an initialization
/// equation (MLS §8.6), while an unmatched state falls back to the guess its
/// `start` carries. Matching the parameters first is what makes the augmenting
/// search spend its rows on the coordinates that cannot do without one.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
enum InitialUnknown {
    /// A `fixed = false` parameter scalar, named by its P-slot index.
    Parameter(usize),
    /// A state scalar whose `start` §8.6 leaves as a guess, named by its Y-slot
    /// index.
    State(usize),
}

impl InitialUnknown {
    fn slot(self) -> solve::ScalarSlot {
        match self {
            Self::Parameter(index) => solve::scalar_slot_p(index),
            Self::State(index) => solve::scalar_slot_y(index),
        }
    }

    const fn is_parameter(self) -> bool {
        matches!(self, Self::Parameter(_))
    }
}

/// The coordinate space one model's initialization system solves over.
pub(super) struct InitializationUnknownSpace<'a, 'dae> {
    view: dae::DaeView<'dae>,
    pub(super) ownership: &'a InitializationParameterOwnership<'dae>,
    derivatives: &'a ContinuousRowIndex<'dae>,
    states: HashMap<(u32, usize), usize>,
    /// How confident each state scalar's start is as a guess, keyed by Y-slot
    /// index (MLS §8.6.2); a state whose declaration gives no start has no entry.
    state_start_confidence: HashMap<usize, rumoca_core::StartConfidence>,
    given_state_indices: BTreeSet<usize>,
    /// The declared `nominal` of each `fixed = false` parameter scalar the
    /// projection solves, keyed by P-slot index (MLS §4.8.1).
    parameter_nominals: HashMap<usize, f64>,
    /// Discrete coordinates (by variable index) whose MLS §8.6 initial value
    /// is a definition reading only `time`, inputs, given states, parameters
    /// the projection does not solve, and other such coordinates. The runtime
    /// applies those definitions before every projection pass, so the
    /// projection reads them, and their `pre` storage, as known values.
    settled_discretes: BTreeSet<u32>,
}

/// Everything the initialization unknown space is assembled from.
pub(super) struct InitializationUnknownInputs<'a, 'dae> {
    pub(super) view: dae::DaeView<'dae>,
    pub(super) layout: &'a LoweredLayout<'dae>,
    pub(super) ownership: &'a InitializationParameterOwnership<'dae>,
    pub(super) derivatives: &'a ContinuousRowIndex<'dae>,
    pub(super) given_state_indices: &'a [usize],
}

/// Decide, once per model, who owns every coordinate the §8.6 system touches.
pub(super) fn initialization_unknown_space<'a, 'dae>(
    inputs: InitializationUnknownInputs<'a, 'dae>,
) -> Result<InitializationUnknownSpace<'a, 'dae>, LowerError> {
    let InitializationUnknownInputs {
        view,
        layout,
        ownership,
        derivatives,
        given_state_indices,
    } = inputs;
    let (states, state_start_confidence) = state_initial_slots(view, layout)?;
    let mut space = InitializationUnknownSpace {
        view,
        ownership,
        derivatives,
        states,
        state_start_confidence,
        given_state_indices: given_state_indices.iter().copied().collect(),
        parameter_nominals: parameter_nominals(view, ownership)?,
        settled_discretes: BTreeSet::new(),
    };
    settle_discretes(&mut space);
    Ok(space)
}

/// Collect the discrete coordinates whose initial definitions the runtime
/// settles before the projection runs.
///
/// A definition qualifies when its complete read cone, expanded exactly as an
/// initialization row's is, reaches no projection unknown, no algebraic, and no
/// discrete coordinate outside the set. The set grows to a fixed point, so a
/// definition reading another settled coordinate joins it. The settle loop
/// applies every update row before each projection pass, so such a value is
/// final when the projection reads it: a known coefficient of the projection,
/// like an input, rather than a coordinate the projection would have to own.
fn settle_discretes(space: &mut InitializationUnknownSpace<'_, '_>) {
    let definitions = space.view.initial_discrete_values().collect::<Vec<_>>();
    let mut cache = rumoca_eval_dae::ScalarCoordinateProjectionCache::default();
    loop {
        let settled = definitions
            .iter()
            .filter(|definition| {
                !space
                    .settled_discretes
                    .contains(&definition.target().index())
                    && reads_only_settled_values(space, definition.value(), &mut cache)
            })
            .map(|definition| definition.target().index())
            .collect::<Vec<_>>();
        if settled.is_empty() {
            return;
        }
        space.settled_discretes.extend(settled);
    }
}

/// Whether every scalar of `value` reads only values known before the
/// projection: no projection unknown, no algebraic, no unsettled discrete.
fn reads_only_settled_values<'dae>(
    space: &InitializationUnknownSpace<'_, 'dae>,
    value: dae::ExprId<'dae>,
    cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
) -> bool {
    (0..scalar_count(space.view, value)).all(|scalar| {
        let source = InitialRowIncidence::Residual(ScalarRowSource {
            expression: value,
            scalar,
            domain_point: None,
        });
        matches!(
            row_unknowns(space, &source, cache, DiscreteReads::Exclude),
            RowIncidence::Owned { unknowns, algebraic_reads: false, .. } if unknowns.is_empty()
        )
    })
}

/// The declared `nominal` of every projection-owned `fixed = false` parameter
/// scalar, evaluated once from parameters and constants. A parameter without
/// `nominal` is absent, and the projection scales it by its start guess.
fn parameter_nominals(
    view: dae::DaeView<'_>,
    ownership: &InitializationParameterOwnership<'_>,
) -> Result<HashMap<usize, f64>, LowerError> {
    let mut nominals = HashMap::new();
    let mut evaluator = rumoca_eval_dae::NumericEvaluator::new(view);
    for (id, variable) in view.variables() {
        let (Some(slots), Some(nominal)) = (
            ownership.projection_unknown_slots(id.index()),
            variable.nominal(),
        ) else {
            continue;
        };
        let span = variable.declaration().span();
        let mut values = evaluator.expression(nominal).map_err(|error| {
            LowerError::contract(
                format!(
                    "nominal of `{}` does not evaluate: {error}",
                    variable.name()
                ),
                span,
            )
        })?;
        dae::broadcast_scalar_values(&mut values, slots.len());
        if values.len() != slots.len()
            || values
                .iter()
                .any(|value| !value.is_finite() || *value <= 0.0)
        {
            return Err(LowerError::contract(
                format!(
                    "nominal of `{}` must be {} finite positive values",
                    variable.name(),
                    slots.len()
                ),
                span,
            ));
        }
        nominals.extend(slots.iter().copied().zip(values));
    }
    Ok(nominals)
}

/// The state scalars of one model: the Y-slot of each, and the confidence of
/// each one's start.
type StateInitialSlots = (
    HashMap<(u32, usize), usize>,
    HashMap<usize, rumoca_core::StartConfidence>,
);

/// Exact state coordinates of the simultaneous initialization system.
fn state_initial_slots(
    view: dae::DaeView<'_>,
    layout: &LoweredLayout<'_>,
) -> Result<StateInitialSlots, LowerError> {
    let mut slots = HashMap::new();
    let mut confidence = HashMap::new();
    for (id, variable) in view.variables() {
        if variable.role() != dae::VariableRole::State {
            continue;
        }
        let span = variable.declaration().span();
        for scalar in 0..variable.scalar_count() {
            let solve::ScalarSlot::Y { index, .. } =
                variable_scalar_slot(layout, id.index(), scalar, span)?
            else {
                return Err(LowerError::contract(
                    "a state does not occupy solver storage",
                    span,
                ));
            };
            slots.insert((id.index(), scalar), index);
            if let Some(start) = variable.start_confidence(scalar) {
                confidence.insert(index, start);
            }
        }
    }
    Ok((slots, confidence))
}

/// Where one initialization row's coordinate incidence is read from.
///
/// The three forms differ in what the walk may start from, not in what it proves.
pub(super) enum InitialRowIncidence<'dae> {
    /// The same scalar and structured domain point the emitted residual reads.
    Residual(ScalarRowSource<'dae>),
    /// An explicit fixed-value equation about one exact state scalar.
    StateValue {
        index: usize,
        terms: Vec<(dae::ExprId<'dae>, usize)>,
    },
    /// A fixed algebraic/output follows its matched continuous definition and
    /// its start expression, just like an authored initial residual.
    AlgebraicValue {
        variable: dae::AlgebraicId<'dae>,
        scalar: usize,
        terms: Vec<(dae::ExprId<'dae>, usize)>,
    },
}

pub(super) struct InitialProjection {
    pub(super) plan: solve::InitializationProjectionPlan,
    /// What the projection does with each row, positionally by equation index.
    pub(super) row_roles: Vec<solve::InitializationRowRole>,
}

/// Plan the initialization unknowns the initialization system itself determines.
///
/// A block the runtime can solve has one equation per unknown, and the matching
/// is what names those equations. A component with rows to spare is legal — MLS
/// §8.6 lets a coordinate be determined by a declaration *and* be read by another
/// initialization equation — so a surplus row whose every unknown some other row
/// matched stays a consistency check the complete-residual test still has to
/// satisfy. That reading holds only for such a row, and the module header records
/// what an *unplanned* row's residual does and does not prove; every row is
/// labelled with which case it is so the runtime never has to guess.
///
/// A component whose rows cannot cover every unknown is under-determined, and the
/// two kinds of unknown answer that differently. A state falls back to the guess
/// its `start` carries, which is the §8.6 default-`fixed` reading and the same
/// value the runtime already seeds, so the rest of the component is still planned
/// around it. A `fixed = false` parameter has no such fallback — §8.6 says "there
/// must be additional equations for them" — so a component that cannot determine
/// one is left entirely unplanned, keeping the typed residual failure rather than
/// silently shipping the parameter's guess as its value.
///
/// Prefer sparse rows. When substitution would use one algebraic twice
/// to determine different unknowns, select rows on the graph before
/// substitution. This is still structural. Numerical checks of the blocks
/// and the complete residual remain necessary.
pub(super) fn plan_initialization_projection<'dae>(
    space: &InitializationUnknownSpace<'_, 'dae>,
    rows: &[InitialRowIncidence<'dae>],
) -> Result<InitialProjection, LowerError> {
    // Every row starts as a check between values the rest of the system fixed,
    // and is downgraded or promoted below by what the walk and the matching find.
    let mut row_roles = vec![solve::InitializationRowRole::SurplusCheck; rows.len()];
    let mut incidence: Vec<(usize, BTreeSet<InitialUnknown>)> = Vec::new();
    let mut algebraic_rows = BTreeSet::new();
    let mut iterates_discretes = false;
    let mut projection_cache = rumoca_eval_dae::ScalarCoordinateProjectionCache::default();
    for (row, source) in rows.iter().enumerate() {
        match row_unknowns(space, source, &mut projection_cache, DiscreteReads::Hold) {
            RowIncidence::Owned {
                unknowns,
                algebraic_reads,
                held_discretes,
            } => {
                iterates_discretes |= held_discretes;
                if algebraic_reads {
                    algebraic_rows.insert(row);
                }
                if !unknowns.is_empty() {
                    incidence.push((row, unknowns));
                }
            }
            RowIncidence::Unowned(kind) => {
                row_roles[row] = solve::InitializationRowRole::UnownedCoordinate(kind);
            }
        }
    }
    let mut blocks = Vec::new();
    for component in connected_components(&incidence) {
        let matched =
            match_component(&component, &space.state_start_confidence).unwrap_or_default();
        let matched =
            basis::preserve_shared_reads(space, rows, &mut projection_cache, &component, matched);
        record_component_roles(&component, &matched, &mut row_roles);
        if matched.is_empty() {
            continue;
        }
        blocks.extend(ordered_projection_blocks(
            &component,
            &matched,
            &space.parameter_nominals,
        )?);
    }
    for row in algebraic_rows {
        row_roles[row] = match row_roles[row] {
            solve::InitializationRowRole::Solved => {
                solve::InitializationRowRole::SolvedThroughAlgebraicRefresh
            }
            solve::InitializationRowRole::SurplusCheck => {
                solve::InitializationRowRole::SurplusAlgebraicCheck
            }
            // Even an unmatched row must observe reconstructed values. Do not
            // turn its unsolved algebraic dependency into a declaration seed.
            solve::InitializationRowRole::UnownedCoordinate(_) => {
                solve::InitializationRowRole::UnownedCoordinate(
                    solve::InitializationCoordinateKind::Algebraic,
                )
            }
            role => role,
        };
    }
    Ok(InitialProjection {
        plan: solve::InitializationProjectionPlan {
            blocks,
            iterates_discretes,
        },
        row_roles,
    })
}

/// Triangularize the selected matching before numerical projection.
///
/// Sharing an unknown does not imply mutual dependence. A row defining `q`
/// must run before a row defining `y` from `q`, particularly when the latter
/// changes a Boolean branch between the start guess and the solved value.
fn ordered_projection_blocks(
    component: &ProjectionComponent,
    matched: &[(usize, InitialUnknown)],
    nominals: &HashMap<usize, f64>,
) -> Result<Vec<solve::InitializationProjectionBlock>, LowerError> {
    let producer: BTreeMap<_, _> = matched
        .iter()
        .enumerate()
        .map(|(position, (_, unknown))| (*unknown, position))
        .collect();
    let reads: BTreeMap<_, _> = component
        .rows
        .iter()
        .copied()
        .zip(&component.row_unknowns)
        .collect();
    let dependencies = matched
        .iter()
        .enumerate()
        .map(|(position, (row, _))| {
            reads[row]
                .iter()
                .filter_map(|unknown| producer.get(unknown).copied())
                .filter(|dependency| *dependency != position)
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    let components =
        rumoca_core::dependency_graph::dependency_first_sccs(&dependencies).map_err(|error| {
            LowerError::UnspannedContractViolation {
                reason: format!("initialization matching has invalid dependency indices: {error}"),
            }
        })?;
    Ok(components
        .into_iter()
        .map(|component| {
            let (rows, unknowns): (Vec<usize>, Vec<solve::ScalarSlot>) = component
                .members
                .iter()
                .map(|position| {
                    let (row, unknown) = matched[*position];
                    (row, unknown.slot())
                })
                .unzip();
            let scales = unknowns
                .iter()
                .map(|unknown| match unknown {
                    solve::ScalarSlot::P { index, .. } => nominals.get(index).map_or(
                        solve::InitializationUnknownScale::GuessMagnitude,
                        |nominal| solve::InitializationUnknownScale::Nominal(*nominal),
                    ),
                    _ => solve::InitializationUnknownScale::Solver,
                })
                .collect();
            solve::InitializationProjectionBlock {
                rows,
                unknowns,
                scales,
            }
        })
        .collect())
}

/// Say, per row of one component, what the projection ended up doing with it.
///
/// A matched row is solved. An unmatched row is a *surplus check* only when every
/// unknown it reads was matched by some other row — then the value it checks is
/// one the block determined, which is the §8.6 shape that legitimately has more
/// equations than unknowns. An unmatched row that still reads an unmatched
/// coordinate is checking a number nothing solved, and saying "surplus check"
/// about it would name the wrong defect.
fn record_component_roles(
    component: &ProjectionComponent,
    matched: &[(usize, InitialUnknown)],
    row_roles: &mut [solve::InitializationRowRole],
) {
    let solved_rows: BTreeSet<usize> = matched.iter().map(|(row, _)| *row).collect();
    let solved_unknowns: BTreeSet<InitialUnknown> =
        matched.iter().map(|(_, unknown)| *unknown).collect();
    for (position, row) in component.rows.iter().copied().enumerate() {
        if solved_rows.contains(&row) {
            row_roles[row] = solve::InitializationRowRole::Solved;
            continue;
        }
        if component.row_unknowns[position].is_subset(&solved_unknowns) {
            row_roles[row] = solve::InitializationRowRole::SurplusCheck;
            continue;
        }
        row_roles[row] = solve::InitializationRowRole::UnownedCoordinate(
            solve::InitializationCoordinateKind::Unmatched,
        );
    }
}

/// The projection coordinates a row reads, or `None` when it also reads a
/// coordinate the initialization projection cannot own.
///
/// A parameter a binding owns is not itself an unknown, but the binding the row
/// was lowered to recompute is: the walk follows that binding so the incidence
/// matches the program the projection actually evaluates. A `der(x)` is followed
/// the same way, into the continuous row the Solve lowering substitutes for it.
fn row_unknowns<'dae>(
    space: &InitializationUnknownSpace<'_, 'dae>,
    row: &InitialRowIncidence<'dae>,
    projection_cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
    discrete_reads: DiscreteReads,
) -> RowIncidence {
    let incidence = direct_or_expanded_reads(
        space,
        row,
        projection_cache,
        discrete_reads,
        AlgebraicReads::Expand,
    );
    match incidence.excluded {
        None => RowIncidence::Owned {
            unknowns: incidence.unknowns,
            algebraic_reads: !incidence.algebraics.is_empty(),
            held_discretes: incidence.held_discretes,
        },
        Some(kind) => RowIncidence::Unowned(if incidence.algebraics.is_empty() {
            kind
        } else {
            solve::InitializationCoordinateKind::Algebraic
        }),
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum AlgebraicReads {
    Direct,
    Expand,
}

fn direct_or_expanded_reads<'dae>(
    space: &InitializationUnknownSpace<'_, 'dae>,
    row: &InitialRowIncidence<'dae>,
    projection_cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
    discrete_reads: DiscreteReads,
    algebraic_reads: AlgebraicReads,
) -> InitialIncidence<'dae> {
    let pending = match row {
        InitialRowIncidence::Residual(residual) => vec![residual.clone()],
        InitialRowIncidence::StateValue { terms, .. }
        | InitialRowIncidence::AlgebraicValue { terms, .. } => terms
            .iter()
            .map(|(expression, scalar)| ScalarRowSource {
                expression: *expression,
                scalar: *scalar,
                domain_point: None,
            })
            .collect(),
    };
    let mut incidence = InitialIncidence {
        unknowns: match row {
            InitialRowIncidence::StateValue { index, .. }
                if !space.given_state_indices.contains(index) =>
            {
                BTreeSet::from([InitialUnknown::State(*index)])
            }
            _ => BTreeSet::new(),
        },
        excluded: None,
        discrete_reads,
        held_discretes: false,
        substituted: BTreeSet::new(),
        expanded: BTreeSet::new(),
        algebraic_reads,
        algebraics: BTreeSet::new(),
        delays: BTreeSet::new(),
        conditions: BTreeSet::new(),
        pending,
    };
    if let InitialRowIncidence::AlgebraicValue {
        variable, scalar, ..
    } = row
    {
        incidence.visit_algebraic(space, *variable, *scalar);
    }
    // One coordinate the projection cannot own already disqualifies the row, but
    // *which* one decides what the runtime is told, and the algebraic reading is
    // the one worth reporting (see the module header). So the walk keeps going
    // until it has found an algebraic or run out of expressions to expand.
    while !matches!(
        incidence.excluded,
        Some(solve::InitializationCoordinateKind::Algebraic)
    ) && let Some(row) = incidence.pending.pop()
    {
        let projected = rumoca_eval_dae::for_each_scalar_coordinate_cached(
            space.view,
            row.expression,
            row.scalar,
            row.domain_point
                .as_ref()
                .map(|(domain, point)| (*domain, point.as_slice())),
            projection_cache,
            |coordinate, scalar| incidence.visit(space, coordinate, scalar),
        );
        if projected.is_err() {
            incidence.exclude(solve::InitializationCoordinateKind::Unreadable);
        }
    }
    incidence
}

/// Prove that one MLS §8.6 discrete initial definition reads only coordinates
/// the projection settles independently of every discrete value.
///
/// The definition is applied as an update after the projection. Its reads are
/// expanded exactly as an initialization row's are: an algebraic through its
/// matched continuous definition, `der(x)` through its defining row, a bound
/// parameter through its substituted binding. What remains is parameters,
/// inputs, `time`, states, and `fixed = false` parameters. The projection
/// determines those from rows that read no discrete coordinate (a row that
/// does is never planned), and the algebraic expansion reached none either, so
/// the value cannot depend on the coordinate it defines: one application after
/// the projection is the simultaneous solution, and the next pass of
/// `settle_initialization_system` changes nothing. A read that reaches a
/// discrete or `pre` value, an algebraic without a matched definition, or any
/// other unplanned coordinate has no such proof and is rejected here.
pub(super) fn prove_initial_definition_reads<'dae>(
    space: &InitializationUnknownSpace<'_, 'dae>,
    value: dae::ExprId<'dae>,
    scalar: usize,
    span: rumoca_core::Span,
) -> Result<(), LowerError> {
    let mut cache = rumoca_eval_dae::ScalarCoordinateProjectionCache::default();
    let source = InitialRowIncidence::Residual(ScalarRowSource {
        expression: value,
        scalar,
        domain_point: None,
    });
    match row_unknowns(space, &source, &mut cache, DiscreteReads::Exclude) {
        RowIncidence::Owned { .. } => Ok(()),
        RowIncidence::Unowned(kind) => Err(LowerError::unsupported(
            format!(
                "a discrete initial value reads a coordinate ({kind:?}) whose initialization \
                 value is not proven independent of discrete values, so applying it after the \
                 initialization projection has no proven evaluation order"
            ),
            span,
        )),
    }
}

/// How a walk treats a discrete coordinate the projection does not settle.
#[derive(Clone, Copy, PartialEq, Eq)]
enum DiscreteReads {
    /// A planned projection row holds it at its current value; the runtime
    /// iterates the projection and the discrete assignments to a fixed point.
    Hold,
    /// A value applied once (a settled or post-projection definition) cannot
    /// read it, because nothing orders that read against the iteration.
    Exclude,
}

/// What one initialization row contributes to the plan.
enum RowIncidence {
    /// The projection coordinates the row reads. May be empty: the row is then a
    /// check over coordinates the initialization instant has already determined.
    Owned {
        unknowns: BTreeSet<InitialUnknown>,
        algebraic_reads: bool,
        /// Whether the row reads an unsettled discrete it holds fixed.
        held_discretes: bool,
    },
    /// The row reads a coordinate outside the planned unknown space, of this kind.
    Unowned(solve::InitializationCoordinateKind),
}

/// How loudly one exclusion kind deserves to be reported, largest first.
///
/// An unavailable algebraic dependency still requires reconstruction before
/// checking the residual, even if another read is also unowned. Keep that
/// requirement visible independently of expression traversal order.
const fn exclusion_rank(kind: solve::InitializationCoordinateKind) -> u8 {
    match kind {
        solve::InitializationCoordinateKind::Algebraic => 4,
        solve::InitializationCoordinateKind::Discrete => 3,
        solve::InitializationCoordinateKind::Unreadable => 2,
        solve::InitializationCoordinateKind::Other => 1,
        solve::InitializationCoordinateKind::Unmatched => 0,
    }
}

/// The projection unknowns one initialization residual program reaches.
struct InitialIncidence<'dae> {
    unknowns: BTreeSet<InitialUnknown>,
    excluded: Option<solve::InitializationCoordinateKind>,
    discrete_reads: DiscreteReads,
    held_discretes: bool,
    /// Parameter bindings already followed, so a diamond is walked once.
    substituted: BTreeSet<(u32, usize)>,
    /// State derivatives already followed, so a derivative that reads itself
    /// through its own defining row terminates.
    expanded: BTreeSet<(u32, usize)>,
    algebraic_reads: AlgebraicReads,
    /// Distinct algebraic coordinates reached, including coupled-loop members.
    algebraics: BTreeSet<(dae::AlgebraicId<'dae>, usize)>,
    /// Delayed values already followed into their sources.
    delays: BTreeSet<(u32, usize)>,
    conditions: BTreeSet<dae::ConditionId<'dae>>,
    pending: Vec<ScalarRowSource<'dae>>,
}

impl<'dae> InitialIncidence<'dae> {
    fn visit(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        coordinate: dae::CoordinateView<'dae>,
        scalar: usize,
    ) {
        match coordinate {
            dae::CoordinateView::Parameter(parameter) => self.visit_parameter(space, parameter, scalar),
            dae::CoordinateView::State(state) => self.visit_state(space, state, scalar),
            dae::CoordinateView::Derivative(state) => self.visit_derivative(space, state, scalar),
            // MLS §8.6.1: the environment supplies inputs as known values.
            // Complete Solve-model construction requires a checked binding or
            // an explicit host value for every scalar before initialization.
            // They are coefficients of this solve, never projection unknowns.
            dae::CoordinateView::Input(_) => {}
            dae::CoordinateView::Algebraic(variable) => {
                self.visit_algebraic(space, variable, scalar);
            }
            dae::CoordinateView::Condition(id) => self.visit_condition(space.view, id),
            dae::CoordinateView::Delay(delay) => self.visit_delay(space, delay, scalar),
            // A discrete whose initial definition settles before the projection
            // is a known value of it, and so is its `pre` storage, which the
            // same definition writes.
            dae::CoordinateView::DiscreteReal(variable)
            | dae::CoordinateView::PreDiscreteReal(variable)
                if space.settled_discretes.contains(&variable.index()) => {}
            dae::CoordinateView::DiscreteValue(variable)
            | dae::CoordinateView::PreDiscreteValue(variable)
                if space.settled_discretes.contains(&variable.index()) => {}
            // An unsettled discrete is held at its current value by a planned
            // row, which the runtime then iterates with the discrete
            // assignments to a fixed point (MLS §8.6 mixed system).
            dae::CoordinateView::DiscreteReal(_)
            | dae::CoordinateView::DiscreteValue(_)
            | dae::CoordinateView::PreDiscreteReal(_)
            | dae::CoordinateView::PreDiscreteValue(_)
                if self.discrete_reads == DiscreteReads::Hold =>
            {
                self.held_discretes = true;
            }
            dae::CoordinateView::DiscreteReal(_)
            | dae::CoordinateView::DiscreteValue(_)
            | dae::CoordinateView::PreDiscreteReal(_)
            | dae::CoordinateView::PreDiscreteValue(_)
            // A `pre()` read holds a settled event-history value at
            // initialization, so it is a discrete input to the row rather than
            // the continuous coordinate it names. Grouping it here rather than
            // leaving it to the `_` arm below is the same planning outcome —
            // both exclude the row — and only changes the reported exclusion
            // kind, which `exclusion_rank` ranks Discrete above Other.
            | dae::CoordinateView::PreState(_)
            | dae::CoordinateView::PreAlgebraic(_) => {
                self.exclude(solve::InitializationCoordinateKind::Discrete);
            }
            // A domain binder and a clock interval are compile-time constants, and
            // `time` is the known initialization instant.
            dae::CoordinateView::Time
            | dae::CoordinateView::ClockInterval(_)
            | dae::CoordinateView::Binder(_) => {}
            _ => self.exclude(solve::InitializationCoordinateKind::Other),
        }
    }

    /// The scalar program evaluates the issued condition at the trial point.
    /// Follow both its data and its activation through the same projection as
    /// the residual. The initialization flag itself is a known coefficient.
    fn visit_condition(&mut self, view: dae::DaeView<'dae>, id: dae::ConditionId<'dae>) {
        self.pending.extend(
            view.condition_expressions(id, &mut self.conditions)
                .flat_map(|expression| view.model_expression_roots(expression))
                .map(|expression| ScalarRowSource {
                    expression,
                    scalar: 0,
                    domain_point: None,
                }),
        );
    }

    fn visit_algebraic(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        variable: dae::AlgebraicId<'dae>,
        scalar: usize,
    ) {
        if !self.algebraics.insert((variable, scalar))
            || self.algebraic_reads == AlgebraicReads::Direct
        {
            return;
        }
        match space.derivatives.algebraic_definition(variable, scalar) {
            Some(definition) => self.pending.push(definition.into_owned()),
            None => self.exclude(solve::InitializationCoordinateKind::Algebraic),
        }
    }

    /// Follow a delayed value into its source.
    ///
    /// MLS 3.6 §3.7.2: `delay(expr, ...)` is `expr` during initialization, and
    /// `settle_initialization_system` holds every delayed value at its source
    /// before each projection pass and refreshes it after the pass, so the
    /// value a row reads is a function of what the source reads. Within one
    /// pass the delayed value is held, like a held discrete: the pass solves
    /// the unknowns the source reaches through the other rows, and a moved
    /// source sends the settle loop round again.
    fn visit_delay(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        delay: dae::DelayId<'dae>,
        scalar: usize,
    ) {
        if !self.delays.insert((delay.index(), scalar)) {
            return;
        }
        let Some(view) = space.view.delay(delay) else {
            self.exclude(solve::InitializationCoordinateKind::Unreadable);
            return;
        };
        let source = view.source();
        self.pending.push(ScalarRowSource {
            expression: source,
            scalar: if scalar_count(space.view, source) == 1 {
                0
            } else {
                scalar
            },
            domain_point: None,
        });
    }

    /// Record why the row cannot be planned, keeping the loudest reason found.
    fn exclude(&mut self, kind: solve::InitializationCoordinateKind) {
        if self
            .excluded
            .is_none_or(|held| exclusion_rank(kind) > exclusion_rank(held))
        {
            self.excluded = Some(kind);
        }
    }

    fn visit_parameter(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        parameter: dae::ParameterId<'dae>,
        scalar: usize,
    ) {
        if let Some(indices) = space.ownership.projection_unknown_slots(parameter.index()) {
            match indices.get(scalar) {
                Some(index) => {
                    self.unknowns.insert(InitialUnknown::Parameter(*index));
                }
                None => self.exclude(solve::InitializationCoordinateKind::Unreadable),
            }
            return;
        }
        if let Some(binding) = space.ownership.substitution(parameter.index())
            && self.substituted.insert((parameter.index(), scalar))
        {
            self.pending.push(ScalarRowSource {
                expression: binding,
                scalar: if scalar_count(space.view, binding) == 1 {
                    0
                } else {
                    scalar
                },
                domain_point: None,
            });
        }
    }

    fn visit_state(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        state: dae::StateId<'dae>,
        scalar: usize,
    ) {
        match space.states.get(&(state.index(), scalar)) {
            Some(index) if !space.given_state_indices.contains(index) => {
                self.unknowns.insert(InitialUnknown::State(*index));
            }
            Some(_) => {}
            None => self.exclude(solve::InitializationCoordinateKind::Unreadable),
        }
    }

    /// Follow `der(x)` into the continuous row that defines it.
    ///
    /// This mirrors `ScalarCompiler::derivative_value`, which is what the lowered
    /// row evaluates: the derivative is not a coordinate of its own, it is that
    /// row solved for `der(x)`. Reading its incidence from anywhere else would
    /// plan a block over unknowns the program does not actually depend on.
    fn visit_derivative(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        state: dae::StateId<'dae>,
        scalar: usize,
    ) {
        let Some(definition) = space.derivatives.definition(state, scalar) else {
            self.exclude(solve::InitializationCoordinateKind::Other);
            return;
        };
        if self.expanded.insert((state.index(), scalar)) {
            self.pending.push(definition.clone());
        }
    }
}

/// Assign each unknown of a component a distinct row that reads it.
///
/// Returns the matched `(row, unknown)` pairs, or `None` when a `fixed = false`
/// parameter of the component is left without one. This is an augmenting-path
/// search for a maximum matching over the row/unknown bipartite graph: each round
/// either matches the next unknown to a free row or reroutes an already-matched
/// row to make one free, and an unknown that neither reaches is one no row can
/// determine. The augmenting-path characterization is C. Berge, PNAS
/// 43(9):842-844, 1957; the alternating-tree search per vertex is the
/// unweighted case of H. W. Kuhn's Hungarian method, "The Hungarian method for
/// the assignment problem", Naval Research Logistics Quarterly 2(1-2):83-97,
/// 1955, doi:10.1002/nav.3800020109, refined in matrix form by J. Munkres,
/// "Algorithms for the assignment and transportation problems", Journal of the
/// SIAM 5(1):32-38, 1957. This code solves the unweighted matching problem, not
/// the weighted assignment problem the Hungarian method is named for, so no
/// cost matrix or dual potentials appear.
/// Augmenting never un-matches an unknown, so the order the unknowns are
/// augmented from decides which of them a short component leaves without a row.
/// For such a component that order is [`solving_priority`]: the parameters
/// first, which guarantees the maximum number of them is covered, then the
/// states from the least confident start to the most confident one. A component
/// whose rows cover every unknown leaves no state at its start, so it keeps the
/// slot order and with it the pairing of rows and unknowns it always had.
///
/// The sets of unknowns some matching covers are the independent sets of a
/// transversal matroid (J. Edmonds and D. R. Fulkerson, "Transversals and
/// matroid partition", Journal of Research of the National Bureau of Standards
/// 69B:147-153, 1965), and keeping each unknown that can still be covered, in
/// priority order, is the greedy algorithm on it. So
/// the covered set is not merely one maximal choice: no other matching covers a
/// set that comes earlier in the priority order, and the states left at their
/// starts are the most confident ones any matching could leave.
fn match_component(
    component: &ProjectionComponent,
    state_start_confidence: &HashMap<usize, rumoca_core::StartConfidence>,
) -> Option<Vec<(usize, InitialUnknown)>> {
    let row_count = component.rows.len();
    let unknown_count = component.unknowns.len();
    let position: HashMap<InitialUnknown, usize> = component
        .unknowns
        .iter()
        .enumerate()
        .map(|(position, unknown)| (*unknown, position))
        .collect();
    let mut adjacency: Vec<Vec<usize>> = vec![Vec::new(); unknown_count];
    for (row, unknowns) in component.row_unknowns.iter().enumerate() {
        for unknown in unknowns {
            if let Some(unknown) = position.get(unknown) {
                adjacency[*unknown].push(row);
            }
        }
    }
    for rows in &mut adjacency {
        rows.sort_by_key(|&row| (component.row_unknowns[row].len(), component.rows[row]));
    }
    // Augment from every unknown in `order`; `None` when a parameter is left
    // without a row.
    let matched_in = |order: &[usize]| {
        let mut matching = RowUnknownMatching::empty(unknown_count, row_count);
        for &start in order {
            if !matching.augment_from(start, &adjacency) && component.unknowns[start].is_parameter()
            {
                return None;
            }
        }
        Some(matching)
    };
    // `unknowns` is sorted, parameters before states, each in slot order. Where
    // the rows cover every unknown, the order only pairs rows with unknowns and
    // no state keeps its start, so that order stands and confidence has nothing
    // to decide. Only a component the rows leave short is matched again, by
    // priority.
    let slot_order: Vec<usize> = (0..unknown_count).collect();
    let mut matching = matched_in(&slot_order)?;
    if matching.row_of_unknown.iter().any(Option::is_none) {
        let mut by_priority = slot_order;
        by_priority.sort_by_key(|&position| {
            solving_priority(component.unknowns[position], state_start_confidence)
        });
        matching = matched_in(&by_priority)?;
    }
    Some(
        matching
            .row_of_unknown
            .iter()
            .enumerate()
            .filter_map(|(unknown, row)| {
                Some((component.rows[(*row)?], component.unknowns[unknown]))
            })
            .collect(),
    )
}

/// The order a component's unknowns claim rows in; the earlier, the surer of one.
///
/// A `fixed = false` parameter has no value without a row (MLS §8.6), so the
/// parameters come first. A state left without a row keeps the guess its `start`
/// carries, so the states follow from the start least worth keeping to the one
/// most worth keeping, after the non-normative MLS §8.6.2: a state whose
/// declaration gives no start at all, then a start that only the type gives,
/// then the starts set on a level, from the highest confidence number down to
/// the lowest. States of equal confidence keep their slot order.
///
/// This is least confident first, which is the order the greedy argument on
/// [`match_component`] needs: an unknown claims its row before every unknown
/// more worth leaving at its start, and augmenting never takes a row back.
fn solving_priority(
    unknown: InitialUnknown,
    state_start_confidence: &HashMap<usize, rumoca_core::StartConfidence>,
) -> (
    bool,
    Option<Reverse<rumoca_core::StartConfidence>>,
    InitialUnknown,
) {
    let confidence = match unknown {
        InitialUnknown::Parameter(_) => None,
        InitialUnknown::State(slot) => state_start_confidence.get(&slot).copied().map(Reverse),
    };
    (!unknown.is_parameter(), confidence, unknown)
}

/// A partial assignment of component rows to the unknowns they determine.
struct RowUnknownMatching {
    row_of_unknown: Vec<Option<usize>>,
    unknown_of_row: Vec<Option<usize>>,
}

impl RowUnknownMatching {
    fn empty(unknowns: usize, rows: usize) -> Self {
        Self {
            row_of_unknown: vec![None; unknowns],
            unknown_of_row: vec![None; rows],
        }
    }

    /// Grow the matching by one, starting the alternating search at `start`.
    ///
    /// Returns whether an augmenting path was found. `adjacency` lists, per
    /// unknown, the component-local rows that read it.
    fn augment_from(&mut self, start: usize, adjacency: &[Vec<usize>]) -> bool {
        let mut search = AlternatingSearch {
            visited_row: vec![false; self.unknown_of_row.len()],
            visited_unknown: vec![false; self.row_of_unknown.len()],
            reached_from: vec![None; self.unknown_of_row.len()],
            queue: VecDeque::from([start]),
        };
        search.visited_unknown[start] = true;
        while let Some(unknown) = search.queue.pop_front() {
            let Some(free_row) = self.reach_rows_of(unknown, adjacency, &mut search) else {
                continue;
            };
            self.flip_path_to(free_row, &search.reached_from);
            return true;
        }
        false
    }

    /// Visit every not-yet-reached row this unknown occurs in.
    ///
    /// Returns the first row that no unknown holds yet — the end of an
    /// augmenting path. A row that is already matched instead enqueues the
    /// unknown holding it, which is how the search looks for a reroute.
    fn reach_rows_of(
        &self,
        unknown: usize,
        adjacency: &[Vec<usize>],
        search: &mut AlternatingSearch,
    ) -> Option<usize> {
        for row in adjacency[unknown].iter().copied() {
            if search.visited_row[row] {
                continue;
            }
            search.visited_row[row] = true;
            search.reached_from[row] = Some(unknown);
            let Some(matched) = self.unknown_of_row[row] else {
                return Some(row);
            };
            if !search.visited_unknown[matched] {
                search.visited_unknown[matched] = true;
                search.queue.push_back(matched);
            }
        }
        None
    }

    /// Walk the alternating path back to its free unknown, flipping each edge.
    ///
    /// Every row on the path is reassigned to the unknown that reached it, and
    /// the unknown it displaced takes the row *it* had reached — so the path
    /// ends at the search's starting unknown, which had no row, and the matching
    /// grows by exactly one.
    fn flip_path_to(&mut self, free_row: usize, reached_from: &[Option<usize>]) {
        let mut row = free_row;
        while let Some(unknown) = reached_from[row] {
            let displaced = self.row_of_unknown[unknown];
            self.row_of_unknown[unknown] = Some(row);
            self.unknown_of_row[row] = Some(unknown);
            let Some(displaced) = displaced else {
                return;
            };
            row = displaced;
        }
    }
}

/// Breadth-first state of one alternating-path search.
struct AlternatingSearch {
    visited_row: Vec<bool>,
    visited_unknown: Vec<bool>,
    reached_from: Vec<Option<usize>>,
    queue: VecDeque<usize>,
}

struct ProjectionComponent {
    rows: Vec<usize>,
    /// The unknowns each entry of `rows` reads, positionally paired with it.
    row_unknowns: Vec<BTreeSet<InitialUnknown>>,
    unknowns: Vec<InitialUnknown>,
}

/// Group rows that share an initialization unknown into one solvable component.
///
/// These components bound the matching problem. The selected matching later
/// determines which rows are mutually dependent and need a simultaneous solve.
fn connected_components(
    incidence: &[(usize, BTreeSet<InitialUnknown>)],
) -> Vec<ProjectionComponent> {
    let mut sets = DisjointSets::new(incidence.len());
    let mut owner: HashMap<InitialUnknown, usize> = HashMap::new();
    for (position, (_, unknowns)) in incidence.iter().enumerate() {
        for unknown in unknowns {
            let first = *owner.entry(*unknown).or_insert(position);
            sets.union(first, position);
        }
    }
    let mut grouped: Vec<ProjectionComponent> = Vec::new();
    let mut group_of: BTreeMap<usize, usize> = BTreeMap::new();
    for (position, (row, unknowns)) in incidence.iter().enumerate() {
        let root = sets.find(position);
        let group = *group_of.entry(root).or_insert_with(|| {
            grouped.push(ProjectionComponent {
                rows: Vec::new(),
                row_unknowns: Vec::new(),
                unknowns: Vec::new(),
            });
            grouped.len() - 1
        });
        grouped[group].rows.push(*row);
        grouped[group].row_unknowns.push(unknowns.clone());
        grouped[group].unknowns.extend(unknowns.iter().copied());
    }
    for component in &mut grouped {
        component.unknowns.sort_unstable();
        component.unknowns.dedup();
    }
    grouped
}

/// Union-find over the rows of one initialization incidence.
struct DisjointSets {
    parent: Vec<usize>,
}

impl DisjointSets {
    fn new(len: usize) -> Self {
        Self {
            parent: (0..len).collect(),
        }
    }

    fn find(&mut self, mut node: usize) -> usize {
        while self.parent[node] != node {
            self.parent[node] = self.parent[self.parent[node]];
            node = self.parent[node];
        }
        node
    }

    fn union(&mut self, left: usize, right: usize) {
        let (left, right) = (self.find(left), self.find(right));
        if left != right {
            self.parent[right] = left;
        }
    }
}
