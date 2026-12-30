//! Construction-issued same-tick producer ordering for clocked discrete owners.
//!
//! This is the structural half of the SPEC_0040 `SOLVE-C57`
//! `ClockPartitionTransactionProgram` design
//! (SPEC_0046 §2/§6 step 3),
//! implemented toward the SPEC_0046 SDO-001/SDO-002 semantics: inside one
//! event/clock tick an ordinary same-instant read consumes this tick's value
//! (`next`), and only an explicit `pre`, `previous`, or `sample(u)` consumes
//! its named history lane.
//!
//! The caller (Solve lowering) describes each clocked producer — its complete
//! target tuple and the expressions and conditions it evaluates at the tick —
//! and this module *issues* the executable order: a topological schedule of
//! producers by their same-instant reads, alias-followed through the exact
//! definitions of [`SameTickDefinitions`]. Rank is the issued position; no
//! consumer recovers it by searching an order list or by matching targets,
//! names, spans, or provenance.
//!
//! An algebraic intermediate on a same-tick path between two producers (an
//! alias chain such as `slow = fastAlias; fastAlias = fast`) is issued as its
//! own [`SameTickStep::IntermediateDefinition`] step, ordered after the
//! producers it reads and before the producers that read it. The runtime
//! refreshes it into private work state so later producers observe this tick's
//! value; it is never committed by the discrete pass ("intermediates become
//! visible to later producers without committing unrelated targets").
//!
//! [`SameTickDefinitions`] is deliberately wider than [`CausalDefinitions`]:
//! the proven acyclic algebraic elimination only orients whole *algebraic*
//! coordinates whose value type matches exactly, so `Real nAlias = n` with an
//! `Integer` producer `n`, `Integer nAlias = n`, and a connector-routed
//! `Integer` port all fall outside it. Those are precisely the RDD2/eFMI
//! mode/status-code shapes, so this module derives its own exact
//! single-writer definitions for them (SPEC_0046 SDO-002) and *fails
//! construction* rather than assuming a read whose producer-reachable owner it
//! cannot refresh is already current at tick entry.
//!
//! A directed cycle among same-tick reads with no `pre`/`previous` boundary is
//! a construction-time rejection at the blocked producer's span (the MLS
//! Appendix B discrete algebraic-loop rule), never a runtime fallback.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_core::Span;
use rumoca_ir_dae as dae;

use crate::CausalDefinitions;

mod event_reads;
mod intermediates;
mod matched;
pub use event_reads::{EventReadCollector, EventReadFacts, SameTickReadContext};
use intermediates::{IntermediateKey, IntermediateNode, discover_intermediates};
pub use matched::MatchedAlgebraicSource;

/// One clocked producer described by the Solve construction.
///
/// `value_reads` and `condition_reads` are the expression and condition roots
/// the producer evaluates at its tick. A producer whose reads all resolve
/// through a history lane (for example a `sample(u)` source) passes no roots.
pub struct SameTickProducer<'dae> {
    /// Construction-issued current/entry facts, or the synchronous boundary.
    pub read_context: SameTickReadContext<'dae>,
    /// Canonical periodic-clock domains on which this producer can execute.
    /// Same-tick exchange exists only between producers whose domains can
    /// fire on one shared instant under the caller's [`ClockCoincidence`]
    /// relation (identical domains always do); a never-coincident read
    /// observes held entry storage.
    pub clock_domains: Vec<u32>,
    /// Complete target tuple (DAE variable identities written by the producer).
    pub targets: Vec<dae::VariableId<'dae>>,
    /// Value expression roots evaluated at the tick.
    pub value_reads: Vec<dae::ExprId<'dae>>,
    /// Condition roots (guards/triggers) evaluated at the tick.
    pub condition_reads: Vec<dae::ConditionId<'dae>>,
    /// Producer source span for rejection diagnostics.
    pub span: Span,
}

/// Which distinct periodic-clock domains can fire on one shared instant.
///
/// Same-tick value exchange between two producers exists exactly when their
/// clocks can tick together: on such an instant the reader must observe the
/// freshly issued value, while clocks that never coincide keep the held
/// entry-storage read (the SOLVE-C22 left-limit lane). Clock identity is not
/// the right test: two distinct periodic clocks whose phase difference is an
/// integer multiple of the gcd of their periods (a whole-interval
/// `shiftSample`, any `subSample`/`superSample`) fire together, so the caller
/// proves coincidence over its clock lattice and states the result here. The
/// relation is reflexive by construction and stored symmetric; it is a
/// required argument of [`issue_same_tick_schedule`] so no caller can skip
/// the coincidence question.
pub struct ClockCoincidence {
    /// Cross-identity pairs proved coincident, stored as `(low, high)`.
    coincident_pairs: BTreeSet<(u32, u32)>,
}

impl ClockCoincidence {
    /// The relation in which no two distinct clock domains ever share a tick.
    #[must_use]
    pub const fn never() -> Self {
        Self {
            coincident_pairs: BTreeSet::new(),
        }
    }

    /// The relation containing exactly `pairs` as coincident distinct-domain
    /// pairs, order-insensitively; a reflexive `(a, a)` entry is redundant and
    /// ignored because identical domains always coincide.
    #[must_use]
    pub fn of_pairs(pairs: impl IntoIterator<Item = (u32, u32)>) -> Self {
        Self {
            coincident_pairs: pairs
                .into_iter()
                .filter(|&(left, right)| left != right)
                .map(|(left, right)| (left.min(right), left.max(right)))
                .collect(),
        }
    }

    /// Whether domains `left` and `right` can fire on one shared instant.
    #[must_use]
    pub fn coincident(&self, left: u32, right: u32) -> bool {
        left == right
            || self
                .coincident_pairs
                .contains(&(left.min(right), left.max(right)))
    }

    /// Whether any domain of `lhs` can fire together with any domain of `rhs`.
    fn domains_overlap(&self, lhs: &[u32], rhs: &[u32]) -> bool {
        lhs.iter()
            .any(|&left| rhs.iter().any(|&right| self.coincident(left, right)))
    }
}

/// Identity issued with an intermediate's consumer-specific execution context.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct SameTickIntermediateId(usize);

/// One issued step of the same-tick schedule.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SameTickStep<'dae> {
    /// Execute the producer at the given caller index.
    Producer(usize),
    /// Refresh the exact definition of one algebraic intermediate into private
    /// work state. The definition travels with the step: the consumer lowers
    /// exactly the expression this module ordered, never one it re-derives.
    IntermediateDefinition {
        identity: SameTickIntermediateId,
        variable: dae::VariableId<'dae>,
        definition: dae::ExprId<'dae>,
        /// This row refreshes an ordinary event value, not an MLS16 history view.
        read_boundary: SameTickReadBoundary,
    },
}

/// The issued schedule: every producer exactly once, interleaved with the
/// intermediate definitions same-tick consumers need, in causal order.
pub struct SameTickSchedule<'dae> {
    pub steps: Vec<SameTickStep<'dae>>,
    /// Consumer producer indices for every issued intermediate variable.
    ///
    /// This is derived by the same dependency walk that issued `steps`. Solve
    /// lowering maps the consumers to their typed clock domains once; a
    /// runtime must not rediscover this liveness from programs or storage.
    pub intermediate_consumers: BTreeMap<SameTickIntermediateId, Vec<usize>>,
}

#[derive(Debug, Clone, PartialEq, thiserror::Error)]
pub enum SameTickOrderError {
    #[error(transparent)]
    Projection(#[from] rumoca_eval_dae::ProjectionError),
    #[error("derivative dependency has no structurally matched scalar source row")]
    MissingDerivative { span: Span },
    #[error("same-tick derivative dependency requires a non-record scalar view")]
    UnsupportedDerivativeValue { span: Span },
    #[error("same-tick producer clock domains are not a nonempty canonical set")]
    InvalidClockDomains { span: Span },
    #[error(
        "same-tick discrete producers form an algebraic loop with no pre()/previous() boundary: {detail}"
    )]
    Cycle { span: Span, detail: String },
    #[error("variable `{name}` is written by more than one same-tick producer")]
    DuplicateOwner { span: Span, name: String },
    #[error(
        "same-tick ordering of selected discrete-value array `{name}` requires element-aware producer ownership"
    )]
    UnsupportedSelectedTarget { span: Span, name: String },
    #[error("same-tick read of `{name}` cannot be refreshed inside the clock partition: {detail}")]
    UnrefreshableRead {
        span: Span,
        name: String,
        detail: String,
    },
}

impl SameTickOrderError {
    #[must_use]
    pub const fn span(&self) -> Span {
        match self {
            Self::Projection(error) => error.span(),
            Self::MissingDerivative { span }
            | Self::UnsupportedDerivativeValue { span }
            | Self::InvalidClockDomains { span }
            | Self::Cycle { span, .. }
            | Self::DuplicateOwner { span, .. }
            | Self::UnsupportedSelectedTarget { span, .. }
            | Self::UnrefreshableRead { span, .. } => *span,
        }
    }
}

/// One ephemeral scalar view of the actual structurally matched derivative row.
#[derive(Clone)]
pub struct MatchedDerivativeSource<'dae> {
    pub state: dae::StateId<'dae>,
    pub state_scalar: usize,
    pub expression: dae::ExprId<'dae>,
    pub expression_scalar: usize,
    pub domain_point: Option<(dae::DomainId<'dae>, Vec<i64>)>,
}

type DerivativeSources<'dae> = BTreeMap<(u32, usize), MatchedDerivativeSource<'dae>>;

/// Exact same-tick definitions, derived once per DAE.
///
/// `exact` holds the single unconditional definition of a coordinate that a
/// same-tick consumer can be refreshed from; `opaque` holds the coordinates
/// that *are* written by some owner whose value this module cannot reproduce
/// exactly, together with what those writers read. A coordinate in neither map
/// has no writer at all (a state, parameter, input, or history lane) and is
/// therefore genuinely current at tick entry.
#[derive(Default)]
pub struct SameTickDefinitions<'dae> {
    derivative_sources: DerivativeSources<'dae>,
    ids: Vec<Option<dae::VariableId<'dae>>>,
    exact: BTreeMap<u32, ExactDefinition<'dae>>,
    opaque: BTreeMap<u32, OwnerReadViews>,
    /// Exact always-active discrete definitions must execute inside a clock
    /// partition when one of its producers reads them. Their stored entry
    /// value predates the tick, even when they do not depend on another
    /// clock-owned producer (for example `fresh = valid and sample(...)`).
    refresh_on_tick: BTreeSet<u32>,
    selected_variables: BTreeSet<u32>,
    /// The scalar refresh order of each coordinate whose matched rows read
    /// other scalars of the same coordinate (see `matched`).
    scalar_orders: BTreeMap<u32, std::rc::Rc<[usize]>>,
}

/// One coordinate's accumulated writers while [`SameTickDefinitions`] derives.
#[derive(Default)]
struct WriterAccumulator<'dae> {
    count: usize,
    definition: Option<ExactDefinition<'dae>>,
    reads: OwnerReadViews,
}

#[derive(Clone)]
struct ExactDefinition<'dae> {
    /// The coordinate's value, or its first scalar's when `elements` is set.
    value: dae::ExprId<'dae>,
    /// Structured domain whose binders `value` reads, if any.
    domain: Option<dae::DomainId<'dae>>,
    /// Row-major point of `domain` at which `value` gives the coordinate's
    /// first scalar; scalar `i` is `value` at point `point + i`.
    point: usize,
    /// One definition per scalar, when the scalars come from separate rows
    /// (the matched rows of an array a `for` loop defines element by element).
    elements: Option<std::rc::Rc<[ElementDefinition<'dae>]>>,
}

/// The definition of one scalar of a coordinate.
#[derive(Clone, Copy)]
struct ElementDefinition<'dae> {
    value: dae::ExprId<'dae>,
    domain: Option<dae::DomainId<'dae>>,
    point: usize,
    expression_scalar: usize,
}

/// How to evaluate one scalar of an exact definition: `value`'s component
/// `expression_scalar`, with the binders of `domain` set to its row-major
/// point `point` when a domain is present.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ScalarDefinition<'dae> {
    pub value: dae::ExprId<'dae>,
    pub domain: Option<dae::DomainId<'dae>>,
    pub point: usize,
    pub expression_scalar: usize,
}

/// Executable read facts for the two existing semantic boundaries.
#[derive(Default)]
struct OwnerReadViews {
    current: BTreeSet<u32>,
    clock_partition: BTreeSet<u32>,
}

/// Executable dependency boundary of an issued intermediate refresh.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum SameTickReadBoundary {
    Current,
    ClockPartition,
}

type ReadRole = SameTickReadBoundary;

mod reads;
pub use reads::{collect_condition_same_instant_reads, collect_same_instant_reads};

type Writers<'dae> = BTreeMap<u32, WriterAccumulator<'dae>>;

impl<'dae> SameTickDefinitions<'dae> {
    /// Derive the exact-definition map for one branded DAE view.
    ///
    /// The plan's [`CausalDefinitions`] are authoritative wherever they apply:
    /// they already prove orientation and acyclicity for whole algebraic
    /// aliases, and the plan orients every two-sided discrete Real row. Holding
    /// a derived plan is the precondition, so a row the plan cannot orient is
    /// reported by its derivation instead of silently left undefined here. This
    /// derivation adds the exact single-writer definitions that proof declines
    /// (a widening `Real x = integerDiscrete`, a `B.1c` value owner, an exact
    /// generated connection row) and records every other writer as opaque.
    pub fn derive(
        view: dae::DaeView<'dae>,
        plan: &crate::CausalDiscretePlan<'dae>,
    ) -> Result<Self, SameTickOrderError> {
        Self::derive_with_derivative_sources(view, plan, std::iter::empty())
    }

    /// Extend the exact dependency plan with source rows from structural matching.
    /// Solve supplies the same matched rows it substitutes for derivative reads;
    /// no matching or equation orientation is performed by this query.
    pub fn derive_with_derivative_sources(
        view: dae::DaeView<'dae>,
        plan: &crate::CausalDiscretePlan<'dae>,
        sources: impl IntoIterator<Item = MatchedDerivativeSource<'dae>>,
    ) -> Result<Self, SameTickOrderError> {
        Self::derive_with_matched_sources(view, plan, sources, std::iter::empty())
    }

    /// Extend the derivation with every structurally matched row: derivative
    /// rows as in [`Self::derive_with_derivative_sources`], and the matched row
    /// of each algebraic scalar, so a coordinate no shape-driven rule
    /// recognises is defined exactly from its explicit row or recorded as
    /// opaque, never assumed current at tick entry (SPEC_0046 SDO-001).
    pub fn derive_with_matched_sources(
        view: dae::DaeView<'dae>,
        plan: &crate::CausalDiscretePlan<'dae>,
        sources: impl IntoIterator<Item = MatchedDerivativeSource<'dae>>,
        algebraic: impl IntoIterator<Item = MatchedAlgebraicSource<'dae>>,
    ) -> Result<Self, SameTickOrderError> {
        let derivative_sources = sources
            .into_iter()
            .map(|source| ((source.state.index(), source.state_scalar), source))
            .collect::<DerivativeSources<'dae>>();
        let causal: &CausalDefinitions<'dae> = plan.causal_definitions();
        let mut ids = vec![None; view.variable_count()];
        for (id, _) in view.variables() {
            if let Some(slot) = ids.get_mut(id.index() as usize) {
                *slot = Some(id);
            }
        }
        let algebraic = algebraic.into_iter().collect::<Vec<_>>();
        // The structural matching, when supplied, decides which family solves
        // each algebraic scalar: a family's shape-derived claim must agree
        // with it, so an alias row such as `p[k].x = q[k]` cannot claim `q`
        // when the matching solves `q` elsewhere.
        let matching = (!algebraic.is_empty()).then(|| FamilyMatching::new(&algebraic));
        let mut writers = Writers::new();
        let mut refresh_on_tick = BTreeSet::new();
        collect_continuous_writers(view, &derivative_sources, matching.as_ref(), &mut writers)?;
        collect_discrete_real_writers(
            view,
            plan,
            &derivative_sources,
            &mut writers,
            &mut refresh_on_tick,
        )?;
        collect_discrete_value_writers(
            view,
            &derivative_sources,
            &mut writers,
            &mut refresh_on_tick,
        )?;

        let mut exact = BTreeMap::new();
        let mut opaque = BTreeMap::new();
        for (variable, writer) in writers {
            match writer.definition {
                Some(definition) if writer.count == 1 => {
                    exact.insert(variable, definition);
                }
                _ => {
                    opaque.insert(variable, writer.reads);
                }
            }
        }
        for (id, _) in view.variables() {
            if let Some(definition) = causal.definition_for_variable(id) {
                opaque.remove(&id.index());
                exact.insert(
                    id.index(),
                    ExactDefinition {
                        value: definition,
                        domain: None,
                        point: 0,
                        elements: None,
                    },
                );
            }
        }
        let mut scalar_orders = BTreeMap::new();
        matched::admit_matched_algebraic(
            view,
            &derivative_sources,
            algebraic,
            &mut exact,
            &mut opaque,
            &mut scalar_orders,
        )?;
        refresh_on_tick.retain(|variable| exact.contains_key(variable));
        let selected_variables = (0..view.discrete_value_owner_count())
            .filter_map(|index| view.discrete_value_owner_id(index))
            .filter_map(|id| view.discrete_value_owner(id))
            .flat_map(|owner| owner.targets().iter())
            .filter(|target| target.scalar_selection().is_some())
            .map(|target| target.variable().index())
            .collect();
        Ok(Self {
            derivative_sources,
            ids,
            exact,
            opaque,
            refresh_on_tick,
            selected_variables,
            scalar_orders,
        })
    }

    /// The order in which a same-tick refresh evaluates this coordinate's
    /// scalars: each after every scalar of the coordinate it reads. `None`
    /// when no scalar reads another, so any order (row-major) is exact.
    #[must_use]
    pub fn scalar_order(&self, variable: u32) -> Option<&[usize]> {
        self.scalar_orders.get(&variable).map(|order| &order[..])
    }

    /// The exact definition a same-tick consumer refreshes this coordinate from.
    #[must_use]
    pub fn definition(&self, variable: u32) -> Option<dae::ExprId<'dae>> {
        self.exact.get(&variable).map(|definition| definition.value)
    }

    /// Domain retained by a complete element-wise family definition. Its
    /// row-major scalar projection must bind this domain before reading value.
    #[must_use]
    pub fn definition_domain(
        &self,
        _view: dae::DaeView<'dae>,
        variable: u32,
    ) -> Option<dae::DomainId<'dae>> {
        self.exact
            .get(&variable)
            .and_then(|definition| definition.domain)
    }

    /// Every value expression of this coordinate's exact definition: one, or
    /// one per scalar when its scalars come from separate rows.
    #[must_use]
    pub fn definition_values(&self, variable: u32) -> Vec<dae::ExprId<'dae>> {
        match self.exact.get(&variable) {
            Some(ExactDefinition {
                elements: Some(elements),
                ..
            }) => elements.iter().map(|element| element.value).collect(),
            Some(definition) => vec![definition.value],
            None => Vec::new(),
        }
    }

    /// How to evaluate scalar `scalar` of this coordinate's exact definition.
    #[must_use]
    pub fn scalar_definition(
        &self,
        variable: u32,
        scalar: usize,
    ) -> Option<ScalarDefinition<'dae>> {
        let definition = self.exact.get(&variable)?;
        if let Some(elements) = &definition.elements {
            let element = elements.get(scalar)?;
            return Some(ScalarDefinition {
                value: element.value,
                domain: element.domain,
                point: element.point,
                expression_scalar: element.expression_scalar,
            });
        }
        Some(match definition.domain {
            Some(domain) => ScalarDefinition {
                value: definition.value,
                domain: Some(domain),
                point: definition.point + scalar,
                expression_scalar: 0,
            },
            None => ScalarDefinition {
                value: definition.value,
                domain: None,
                point: 0,
                expression_scalar: scalar,
            },
        })
    }

    /// The branded identity of one variable index (no linear rescan).
    #[must_use]
    pub fn variable_id(&self, variable: u32) -> Option<dae::VariableId<'dae>> {
        self.ids.get(variable as usize).copied().flatten()
    }

    /// Whether this exact definition owns stored discrete output that is stale
    /// until the current tick evaluates its always-active equation.
    #[must_use]
    pub fn refreshes_on_tick(&self, variable: u32) -> bool {
        self.refresh_on_tick.contains(&variable)
    }

    /// MLS §8.5 and Appendix B.1c: at a current event read, an exact scalar
    /// alias of an importer input has the input's current value. A pure
    /// copy chain needs neither temporary tick storage nor another producer.
    /// This proof excludes history, selected elements, casts and expressions
    /// that can fault or emit a warning.
    pub fn scalar_event_input_alias(
        &self,
        view: dae::DaeView<'dae>,
        mut variable: u32,
    ) -> Option<dae::ExprId<'dae>> {
        let declaration = view.variable(self.variable_id(variable)?)?;
        let value_type = declaration.value_type();
        if !matches!(
            declaration.identity(),
            dae::VariableIdentity::DiscreteValue(_)
        ) || !value_type.is_scalar()
        {
            return None;
        }
        let mut visited = BTreeSet::new();
        while self.refreshes_on_tick(variable) && visited.insert(variable) {
            let definition = self.exact.get(&variable)?;
            let value = view.expression(definition.value)?;
            if definition.domain.is_some()
                || definition.elements.is_some()
                || value.value_type() != value_type
            {
                return None;
            }
            match value.operation() {
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Input(_)) => {
                    return Some(definition.value);
                }
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::DiscreteValue(
                    source,
                )) => {
                    variable = source.index();
                }
                _ => return None,
            }
        }
        None
    }
}

fn record_definition<'dae>(
    view: dae::DaeView<'dae>,
    sources: &DerivativeSources<'dae>,
    writers: &mut Writers<'dae>,
    target: u32,
    definition: ExactDefinition<'dae>,
) -> Result<(), SameTickOrderError> {
    let entry = writers.entry(target).or_default();
    entry.count += 1;
    let value = definition.value;
    entry.definition = (entry.count == 1).then_some(definition);
    collect_writer_reads(view, value, sources, &mut entry.reads)?;
    Ok(())
}

fn collect_writer_reads<'dae>(
    view: dae::DaeView<'dae>,
    value: dae::ExprId<'dae>,
    sources: &DerivativeSources<'dae>,
    reads: &mut OwnerReadViews,
) -> Result<(), SameTickOrderError> {
    reads::collect_expression_reads(view, value, sources, &|_| false, &mut reads.current)?;
    collect_same_instant_reads(view, value, &mut reads.clock_partition);
    Ok(())
}

fn record_opaque_writer<'dae>(writers: &mut Writers<'dae>, target: u32, reads: &OwnerReadViews) {
    let entry = writers.entry(target).or_default();
    entry.count += 1;
    entry.definition = None;
    entry.reads.current.extend(reads.current.iter().copied());
    entry
        .reads
        .clock_partition
        .extend(reads.clock_partition.iter().copied());
}

/// The family bodies the structural matching assigns to each algebraic
/// coordinate's scalars.
struct FamilyMatching<'dae> {
    rows: BTreeMap<u32, Vec<dae::ExprId<'dae>>>,
}

impl<'dae> FamilyMatching<'dae> {
    fn new(matched: &[MatchedAlgebraicSource<'dae>]) -> Self {
        let mut rows = BTreeMap::<u32, Vec<dae::ExprId<'dae>>>::new();
        for source in matched {
            rows.entry(dae::VariableId::from(source.variable).index())
                .or_default()
                .push(source.expression);
        }
        Self { rows }
    }

    /// Whether the matching solves every scalar of `target` from `family`.
    fn solves(
        &self,
        target: dae::AlgebraicId<'dae>,
        family: dae::StructuredFamilyView<'dae>,
    ) -> bool {
        self.solves_variable(dae::VariableId::from(target).index(), family)
    }

    fn solves_variable(&self, target: u32, family: dae::StructuredFamilyView<'dae>) -> bool {
        self.rows.get(&target).is_some_and(|rows| {
            rows.iter()
                .all(|row| family.bodies().iter().any(|body| body == *row))
        })
    }
}

/// Continuous residual owners contribute a definition only in the exact
/// `algebraic - value` shape. A whole-alias pair (`x - y = 0`) is left to
/// [`CausalDefinitions`], which owns its orientation proof. A structured family's
/// shape-derived claim stands only where a supplied structural matching solves
/// the claimed coordinate from that family.
fn collect_continuous_writers<'dae>(
    view: dae::DaeView<'dae>,
    sources: &DerivativeSources<'dae>,
    matching: Option<&FamilyMatching<'dae>>,
    writers: &mut Writers<'dae>,
) -> Result<(), SameTickOrderError> {
    let derivative_rows = reads::complete_derivative_residuals(view, sources);
    for owner in view.continuous_owners() {
        let residual = match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => equation.residual(),
            dae::ContinuousOwnerView::Structured { family, .. } => {
                if let Some((target, value)) =
                    crate::causal_definitions::families::family_element_definition(view, family)
                        .filter(|(target, _)| {
                            matching.is_none_or(|matching| matching.solves(*target, family))
                        })
                {
                    let target = dae::VariableId::from(target).index();
                    record_definition(
                        view,
                        sources,
                        writers,
                        target,
                        ExactDefinition {
                            value,
                            domain: Some(family.domain()),
                            point: 0,
                            elements: None,
                        },
                    )?;
                    continue;
                }
                let Some(body) =
                    crate::causal_definitions::exact_row_major_family_body(view, family)
                else {
                    continue;
                };
                if let Some(matching) = matching
                    && let Some((target, _)) =
                        single_coordinate_definition(view, body, CoordinateKinds::Algebraic)
                    && !matching.solves_variable(target, family)
                {
                    continue;
                }
                body
            }
        };
        if derivative_rows.contains(&residual) {
            continue;
        }
        if let Some((target, value)) =
            single_coordinate_definition(view, residual, CoordinateKinds::Algebraic)
        {
            record_definition(
                view,
                sources,
                writers,
                target,
                ExactDefinition {
                    value,
                    domain: None,
                    point: 0,
                    elements: None,
                },
            )?;
        }
    }
    Ok(())
}

/// Always-active discrete Real equations (the generated connection rows) may
/// define a whole algebraic or discrete-Real coordinate.
fn collect_discrete_real_writers<'dae>(
    view: dae::DaeView<'dae>,
    plan: &crate::CausalDiscretePlan<'dae>,
    sources: &DerivativeSources<'dae>,
    writers: &mut Writers<'dae>,
    refresh_on_tick: &mut BTreeSet<u32>,
) -> Result<(), SameTickOrderError> {
    for index in 0..view.discrete_real_equation_count() {
        let equation = view
            .discrete_real_equation(index)
            .expect("dense checked discrete Real equation resolves");
        if equation.activation() != dae::DiscreteRealActivation::Always {
            continue;
        }
        // A row between two discrete Real coordinates (a connection) names no
        // side by shape; its proven orientation is the causal discrete plan's.
        let definition = single_coordinate_definition(
            view,
            equation.residual(),
            CoordinateKinds::AlgebraicOrDiscreteReal,
        );
        let definition = if definition.is_some() {
            definition
        } else if let Some(oriented) = plan.discrete_real_definition(index) {
            let target = dae::VariableId::from(oriented.target()).index();
            // One element of an array coordinate is not an exact definition of
            // the whole coordinate: it is one of several writers.
            if oriented.element().is_some() {
                let mut reads = OwnerReadViews::default();
                collect_writer_reads(view, oriented.value(), sources, &mut reads)?;
                record_opaque_writer(writers, target, &reads);
                None
            } else {
                Some((target, oriented.value()))
            }
        } else {
            None
        };
        if let Some((target, value)) = definition {
            record_definition(
                view,
                sources,
                writers,
                target,
                ExactDefinition {
                    value,
                    domain: None,
                    point: 0,
                    elements: None,
                },
            )?;
            refresh_on_tick.insert(target);
        }
    }
    Ok(())
}

/// `B.1c` value owners name their targets explicitly, so both their exact
/// unconditional definitions and their unrefreshable conditional forms are
/// recorded without guessing an orientation.
fn collect_discrete_value_writers<'dae>(
    view: dae::DaeView<'dae>,
    sources: &DerivativeSources<'dae>,
    writers: &mut Writers<'dae>,
    refresh_on_tick: &mut BTreeSet<u32>,
) -> Result<(), SameTickOrderError> {
    for index in 0..view.discrete_value_owner_count() {
        let id = view
            .discrete_value_owner_id(index)
            .expect("dense B.1c owner identity resolves");
        let owner = view
            .discrete_value_owner(id)
            .expect("checked B.1c owner resolves");
        let branches = owner.branches();
        let first = branches.get(0);
        let unconditional = owner.structure().is_none()
            && branches.len() == 1
            && first.is_some_and(|branch| {
                matches!(branch.activation(), dae::DiscreteBranchActivation::Always)
                    && branch.values().len() == owner.targets().len()
            });
        if unconditional {
            let branch = first.expect("checked unconditional B.1c branch resolves");
            for (target, (value, _)) in owner.targets().iter().zip(branch.values().iter()) {
                record_discrete_value_writer(
                    view,
                    sources,
                    writers,
                    refresh_on_tick,
                    target,
                    value,
                )?;
            }
            continue;
        }
        // A branch has one value per target in owner order. Union the
        // alternatives for each target separately. Otherwise a read of a
        // sibling's result in a later value also makes its inputs depend on it.
        for (column, target) in owner.targets().iter().enumerate() {
            let mut reads = OwnerReadViews::default();
            for branch in branches.iter() {
                let (value, _) = branch
                    .values()
                    .get(column)
                    .expect("checked B.1c branch covers every target");
                collect_writer_reads(view, value, sources, &mut reads)?;
            }
            record_opaque_writer(writers, target.variable().index(), &reads);
        }
    }
    Ok(())
}

fn record_discrete_value_writer<'dae>(
    view: dae::DaeView<'dae>,
    sources: &DerivativeSources<'dae>,
    writers: &mut Writers<'dae>,
    refresh_on_tick: &mut BTreeSet<u32>,
    target: dae::DiscreteValueTarget<'dae>,
    value: dae::ExprId<'dae>,
) -> Result<(), SameTickOrderError> {
    let variable = target.variable().index();
    if target.scalar_selection().is_some() {
        let mut reads = OwnerReadViews::default();
        collect_writer_reads(view, value, sources, &mut reads)?;
        record_opaque_writer(writers, variable, &reads);
    } else {
        record_definition(
            view,
            sources,
            writers,
            variable,
            ExactDefinition {
                value,
                domain: None,
                point: 0,
                elements: None,
            },
        )?;
        refresh_on_tick.insert(variable);
    }
    Ok(())
}

/// Which whole-coordinate kinds may appear as the *target* side of an exact
/// definition residual.
#[derive(Clone, Copy, PartialEq, Eq)]
enum CoordinateKinds {
    Algebraic,
    AlgebraicOrDiscreteReal,
}

impl CoordinateKinds {
    fn admits(self, coordinate: dae::CoordinateView<'_>) -> bool {
        matches!(
            (self, coordinate),
            (_, dae::CoordinateView::Algebraic(_))
                | (
                    Self::AlgebraicOrDiscreteReal,
                    dae::CoordinateView::DiscreteReal(_)
                )
        )
    }
}

/// The exact `target - value` (or `value - target`) definition of one residual.
///
/// Exactly one side must be a whole admissible coordinate; the value side may
/// be any expression, including a whole coordinate of a *different* kind or
/// value type — that widening alias (`Real nAlias = n`) is exactly the shape
/// the causal elimination declines and the one a same-tick reader needs.
fn single_coordinate_definition<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    kinds: CoordinateKinds,
) -> Option<(u32, dae::ExprId<'dae>)> {
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Subtract,
        lhs,
        rhs,
    } = view.expression(residual)?.operation()
    else {
        return None;
    };
    let lhs_target = admissible_target(view, lhs, kinds);
    let rhs_target = admissible_target(view, rhs, kinds);
    match (lhs_target, rhs_target) {
        (Some(target), None) => Some((target, rhs)),
        (None, Some(target)) => Some((target, lhs)),
        _ => None,
    }
}

fn admissible_target<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    kinds: CoordinateKinds,
) -> Option<u32> {
    let dae::ExpressionOperation::Coordinate(coordinate) = view.expression(expression)?.operation()
    else {
        return None;
    };
    kinds.admits(coordinate).then(|| match coordinate {
        dae::CoordinateView::Algebraic(id) => dae::VariableId::from(id).index(),
        dae::CoordinateView::DiscreteReal(id) => dae::VariableId::from(id).index(),
        _ => unreachable!("only admitted coordinate kinds reach the target projection"),
    })
}

/// Issue the same-tick execution schedule for one set of clocked producers.
///
/// `excluded` names the targets a DAE-C21/SOLVE-C55 event transaction owns:
/// those commit before the issued order runs, so they are current at tick
/// entry and are never scheduled or refreshed here.
///
/// See the module documentation for the ordering relation. The result is a
/// value the consumer replays; nothing about it is rediscovered at runtime.
pub fn issue_same_tick_schedule<'dae>(
    view: dae::DaeView<'dae>,
    definitions: &SameTickDefinitions<'dae>,
    producers: &[SameTickProducer<'dae>],
    excluded: &BTreeSet<u32>,
    coincidence: &ClockCoincidence,
) -> Result<SameTickSchedule<'dae>, SameTickOrderError> {
    if producers.is_empty() {
        return Ok(SameTickSchedule {
            steps: Vec::new(),
            intermediate_consumers: BTreeMap::new(),
        });
    }
    if let Some(producer) = producers.iter().find(|producer| {
        producer.clock_domains.is_empty()
            || producer
                .clock_domains
                .windows(2)
                .any(|pair| pair[0] >= pair[1])
    }) {
        return Err(SameTickOrderError::InvalidClockDomains {
            span: producer.span,
        });
    }
    for producer in producers {
        if !matches!(producer.read_context, SameTickReadContext::ClockPartition) {
            continue;
        }
        if let Some(target) = producer
            .targets
            .iter()
            .find(|target| definitions.selected_variables.contains(&target.index()))
        {
            return Err(SameTickOrderError::UnsupportedSelectedTarget {
                span: producer.span,
                name: variable_name(view, target.index()),
            });
        }
    }
    let producer_of = map_producer_targets(view, definitions, producers)?;
    let direct_reads = collect_producer_reads(view, producers)?;
    let intermediates = discover_intermediates(
        view,
        definitions,
        &producer_of,
        excluded,
        &direct_reads,
        producers,
    )?;
    emit_schedule(
        view,
        definitions,
        producers,
        &producer_of,
        &direct_reads,
        &intermediates,
        coincidence,
    )
}

/// The refusal for a second producer of `target`: unsupported when the
/// target is a selected discrete-value array, whose element owners the
/// whole-variable ownership cannot order yet; otherwise a broken contract.
fn second_owner_error(
    view: dae::DaeView<'_>,
    definitions: &SameTickDefinitions<'_>,
    span: Span,
    target: u32,
) -> SameTickOrderError {
    let name = variable_name(view, target);
    if definitions.selected_variables.contains(&target) {
        SameTickOrderError::UnsupportedSelectedTarget { span, name }
    } else {
        SameTickOrderError::DuplicateOwner { span, name }
    }
}

/// Map every producer target to its owning producer, rejecting a target two
/// producers claim (the partition would have no single owner to order).
///
/// Two producers of one selected discrete-value array are a model the schedule
/// cannot order yet, since it keys ownership by whole variable (for example
/// `v[1] = pre(v[1]) + 1; v[2] = 2*v[1];` in one `when`); that is refused as
/// unsupported. Two producers of one whole variable break the caller's contract.
fn map_producer_targets<'dae>(
    view: dae::DaeView<'dae>,
    definitions: &SameTickDefinitions<'dae>,
    producers: &[SameTickProducer<'dae>],
) -> Result<BTreeMap<u32, usize>, SameTickOrderError> {
    let mut producer_of = BTreeMap::<u32, usize>::new();
    for (index, producer) in producers.iter().enumerate() {
        for target in &producer.targets {
            if let Some(previous) = producer_of.insert(target.index(), index)
                && previous != index
            {
                return Err(second_owner_error(
                    view,
                    definitions,
                    producer.span,
                    target.index(),
                ));
            }
        }
    }
    Ok(producer_of)
}

/// The same-instant reads of each producer's values and conditions.
fn collect_producer_reads<'dae>(
    view: dae::DaeView<'dae>,
    producers: &[SameTickProducer<'dae>],
) -> Result<Vec<BTreeSet<u32>>, SameTickOrderError> {
    producers
        .iter()
        .map(|producer| {
            if let SameTickReadContext::OrdinaryEvent(facts) = &producer.read_context {
                return Ok(facts.current().clone());
            }
            let mut reads = BTreeSet::new();
            for &value in &producer.value_reads {
                collect_same_instant_reads(view, value, &mut reads);
            }
            for &condition in &producer.condition_reads {
                collect_condition_same_instant_reads(view, condition, &mut reads);
            }
            Ok(reads)
        })
        .collect()
}

/// Node universe: producers in caller order, then intermediates by variable
/// index. Emission scans this fixed sequence, so the issued order is
/// deterministic and biased toward source order, exactly like the proven GALEC
/// `order_clocked_assignments`.
#[derive(Clone, Copy)]
enum Node {
    Producer(usize),
    Intermediate(IntermediateKey),
}

/// Emit the topological order, or reject the same-tick cycle that blocks it.
fn emit_schedule<'dae>(
    view: dae::DaeView<'dae>,
    definitions: &SameTickDefinitions<'dae>,
    producers: &[SameTickProducer<'dae>],
    producer_of: &BTreeMap<u32, usize>,
    direct_reads: &[BTreeSet<u32>],
    intermediates: &BTreeMap<IntermediateKey, IntermediateNode<'dae>>,
    coincidence: &ClockCoincidence,
) -> Result<SameTickSchedule<'dae>, SameTickOrderError> {
    let event_order = event_reads::EventOrdering::derive(producers, producer_of, coincidence);
    let graph = ScheduleGraph {
        event_order,
        producers,
        direct_reads,
        intermediates,
        coincidence,
        // A read is satisfied when its owning node (producer target or kept
        // intermediate) has been emitted. A read owned by no node reached no
        // producer target during discovery, so its tick-entry value holds for
        // the whole tick; discovery already failed construction for every read
        // that would have needed a refresh it could not issue.
        // The variable -> node index map is built once: no node recovers
        // another node's position by scanning the node sequence.
        node_of_intermediate: intermediates
            .keys()
            .enumerate()
            .map(|(position, &variable)| (variable, producers.len() + position))
            .collect(),
        producer_of,
        nodes: (0..producers.len())
            .map(Node::Producer)
            .chain(intermediates.keys().copied().map(Node::Intermediate))
            .collect(),
    };
    let mut emitted = vec![false; graph.nodes.len()];
    let mut steps = Vec::with_capacity(graph.nodes.len());
    loop {
        let next = graph
            .nodes
            .iter()
            .copied()
            .enumerate()
            .position(|(index, node)| {
                !emitted[index]
                    && graph.entry_readers_emitted(node, &emitted)
                    && graph.node_reads(node).iter().all(|&read| {
                        graph
                            .owner_of(node, read)
                            .is_none_or(|owner| owner == index || emitted[owner])
                    })
            });
        let Some(index) = next else { break };
        emitted[index] = true;
        steps.push(match graph.nodes[index] {
            Node::Producer(producer) => SameTickStep::Producer(producer),
            Node::Intermediate(variable) => SameTickStep::IntermediateDefinition {
                identity: SameTickIntermediateId(graph.node_of_intermediate[&variable]),
                variable: definitions
                    .variable_id(variable.variable)
                    .expect("a discovered intermediate has a DAE variable identity"),
                definition: intermediates[&variable]
                    .definition
                    .expect("a kept intermediate has an exact definition"),
                read_boundary: variable.role,
            },
        });
    }
    if steps.len() != graph.nodes.len() {
        return Err(graph.cycle_error(view, &emitted));
    }
    let intermediate_consumers = intermediates
        .iter()
        .map(|(&variable, node)| {
            (
                SameTickIntermediateId(graph.node_of_intermediate[&variable]),
                node.consumers.iter().copied().collect(),
            )
        })
        .collect();
    Ok(SameTickSchedule {
        steps,
        intermediate_consumers,
    })
}

/// The read adjacency the emission loop and its rejection diagnostic share.
struct ScheduleGraph<'a, 'dae> {
    event_order: event_reads::EventOrdering,
    producers: &'a [SameTickProducer<'dae>],
    direct_reads: &'a [BTreeSet<u32>],
    intermediates: &'a BTreeMap<IntermediateKey, IntermediateNode<'dae>>,
    coincidence: &'a ClockCoincidence,
    node_of_intermediate: BTreeMap<IntermediateKey, usize>,
    producer_of: &'a BTreeMap<u32, usize>,
    nodes: Vec<Node>,
}

impl ScheduleGraph<'_, '_> {
    fn node_reads(&self, node: Node) -> &BTreeSet<u32> {
        match node {
            Node::Producer(index) => &self.direct_reads[index],
            Node::Intermediate(variable) => &self.intermediates[&variable].reads,
        }
    }

    fn owner_of(&self, consumer: Node, variable: u32) -> Option<usize> {
        if let Some(&producer) = self.producer_of.get(&variable) {
            let reader = match consumer {
                Node::Producer(reader) => Some(reader),
                Node::Intermediate(key) => key.current_consumer,
            };
            if reader.is_some_and(|reader| !self.event_order.requires_current(reader, producer)) {
                return None;
            }
            return self
                .node_overlaps_producer(consumer, producer)
                .then_some(producer);
        }
        let role = match consumer {
            Node::Intermediate(key) => key.role,
            Node::Producer(reader) => match self.producers[reader].read_context {
                SameTickReadContext::ClockPartition => ReadRole::ClockPartition,
                SameTickReadContext::OrdinaryEvent(_) => ReadRole::Current,
            },
        };
        let current_consumer = match consumer {
            Node::Producer(reader) => (role == ReadRole::Current).then_some(reader),
            Node::Intermediate(key) => key.current_consumer,
        };
        let key = IntermediateKey {
            variable,
            role,
            current_consumer,
        };
        if let Node::Producer(reader) = consumer
            && !self.intermediates.get(&key)?.consumers.contains(&reader)
        {
            return None;
        }
        self.node_of_intermediate.get(&key).copied()
    }

    fn entry_readers_emitted(&self, node: Node, emitted: &[bool]) -> bool {
        let Node::Producer(producer) = node else {
            return true;
        };
        self.event_order
            .entry_readers(producer)
            .iter()
            .all(|&reader| emitted[reader])
    }

    fn node_overlaps_producer(&self, node: Node, producer: usize) -> bool {
        let owner_domains = &self.producers[producer].clock_domains;
        match node {
            Node::Producer(index) => self
                .coincidence
                .domains_overlap(&self.producers[index].clock_domains, owner_domains),
            Node::Intermediate(variable) => {
                self.intermediates[&variable]
                    .consumers
                    .iter()
                    .any(|&consumer| {
                        self.coincidence
                            .domains_overlap(&self.producers[consumer].clock_domains, owner_domains)
                    })
            }
        }
    }

    /// Report the same-tick cycle that left the schedule unfinished, preferring
    /// a blocked producer: it carries the source span the model author wrote.
    /// Among blocked producers, one with a named target is preferred, so an
    /// event transaction that projects no targets never leaves the message
    /// naming an empty string.
    fn cycle_error(&self, view: dae::DaeView<'_>, emitted: &[bool]) -> SameTickOrderError {
        let unemitted = || {
            self.nodes
                .iter()
                .copied()
                .enumerate()
                .filter(|(index, _)| !emitted[*index])
        };
        let (blocked_index, blocked_node) = unemitted()
            .find(|(_, node)| {
                matches!(node, Node::Producer(producer) if !self.producers[*producer].targets.is_empty())
            })
            .or_else(|| unemitted().find(|(_, node)| matches!(node, Node::Producer(_))))
            .or_else(|| unemitted().next())
            .expect("an unfinished schedule has an unemitted node");
        let (span, target_names) = match blocked_node {
            Node::Producer(producer) => (
                self.producers[producer].span,
                if self.producers[producer].targets.is_empty() {
                    "<unnamed clocked producer>".to_owned()
                } else {
                    self.producers[producer]
                        .targets
                        .iter()
                        .map(|target| variable_name(view, target.index()))
                        .collect::<Vec<_>>()
                        .join(", ")
                },
            ),
            Node::Intermediate(variable) => (
                self.producers
                    .iter()
                    .zip(self.direct_reads)
                    .find_map(|(producer, reads)| {
                        reads.contains(&variable.variable).then_some(producer.span)
                    })
                    .unwrap_or(self.producers[0].span),
                variable_name(view, variable.variable),
            ),
        };
        let mut dependencies = self
            .node_reads(blocked_node)
            .iter()
            .filter_map(|&read| {
                self.owner_of(blocked_node, read).and_then(|owner| {
                    (!emitted[owner] && owner != blocked_index)
                        .then(|| format!("`{}`", variable_name(view, read)))
                })
            })
            .collect::<Vec<_>>();
        dependencies.sort();
        dependencies.dedup();
        SameTickOrderError::Cycle {
            span,
            detail: format!(
                "the definition of `{target_names}` reads {} on the same tick; write the reads \
                 through pre()/previous() or restructure the equations (MLS Appendix B solves a \
                 clock partition once per tick and admits no simultaneous discrete loop)",
                dependencies.join(", ")
            ),
        }
    }
}

fn variable_name(view: dae::DaeView<'_>, variable: u32) -> String {
    view.variables()
        .find(|(id, _)| id.index() == variable)
        .map(|(_, node)| node.name().to_string())
        .unwrap_or_else(|| format!("#{variable}"))
}

#[cfg(test)]
mod tests;
