//! Event-transaction programs: the checked aggregate inputs, targets, and
//! statement bodies that a discrete pass replays atomically.
//!
//! Kept beside [`DiscreteSolveSystem`] so the discrete system stays a shape
//! declaration while the transaction body keeps its own construction rules.

use super::*;

/// One aggregate model-storage input to an event transaction.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct EventTransactionInput {
    source: ScalarSlot,
    value_type: SolveValueType,
}

impl EventTransactionInput {
    #[must_use]
    pub const fn source(&self) -> ScalarSlot {
        self.source
    }

    #[must_use]
    pub const fn value_type(&self) -> &SolveValueType {
        &self.value_type
    }
}

/// The source region that defines a transaction target. Initialization
/// and the terminal event each read their own one-shot Boolean parameter.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum EventTransactionActivation {
    /// A definition under the section's Always trigger, in source order
    /// with the activated definitions of the same section.
    Unclocked,
    Periodic(PeriodicClockId),
    Initial {
        parameter_index: usize,
    },
    Terminal {
        parameter_index: usize,
    },
}

impl EventTransactionActivation {
    #[must_use]
    pub const fn periodic_clock(self) -> Option<PeriodicClockId> {
        match self {
            Self::Periodic(clock) => Some(clock),
            Self::Unclocked | Self::Initial { .. } | Self::Terminal { .. } => None,
        }
    }
}

/// One aggregate atomic-commit destination of an event transaction.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct EventTransactionTarget {
    base: ScalarSlot,
    value_type: SolveValueType,
    activation: EventTransactionActivation,
}

/// Exact executable producer represented by one aggregate transaction target.
///
/// This is a compiler-issued projection, not a runtime recovery hint. Whole
/// problem validation proves that it defines the same compact storage range as
/// the aligned transaction target and that producer programs are covered as
/// complete execution units.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub enum EventTransactionProducerOwner {
    ScalarRows {
        start_row: usize,
    },
    StructuredUpdate {
        update_index: usize,
    },
    GuardedAssignment {
        program_index: usize,
        target_range_index: usize,
    },
}

impl EventTransactionTarget {
    #[must_use]
    pub const fn base(&self) -> ScalarSlot {
        self.base
    }

    #[must_use]
    pub const fn value_type(&self) -> &SolveValueType {
        &self.value_type
    }

    #[must_use]
    pub const fn clock_owner(&self) -> Option<PeriodicClockId> {
        self.activation.periodic_clock()
    }

    pub(super) const fn clock_owners(&self) -> &[PeriodicClockId] {
        match &self.activation {
            EventTransactionActivation::Periodic(clock) => std::slice::from_ref(clock),
            _ => &[],
        }
    }
}

/// One checked tensor-native executable model-event transaction.
///
/// The typed body is owned once by `site` in the model pure-call table. Inputs
/// and targets retain aggregate types and compact storage bases; coordinates
/// are materialized only by the final execution or emission adapter.
#[derive(Clone, Debug, Serialize)]
pub struct EventTransactionProgram {
    site: SolvePureCallSite,
    inputs: Box<[EventTransactionInput]>,
    targets: Box<[EventTransactionTarget]>,
    producer_owners: Box<[EventTransactionProducerOwner]>,
    assertions: Box<[SolveEventAction]>,
    assertion_action_indices: Box<[Box<[usize]>]>,
    statement_count: usize,
    clock_owners: Box<[PeriodicClockId]>,
    #[serde(skip)]
    activations: ActivationInputs,
    span: Span,
}

/// Uncommitted inputs to the checked event-transaction constructor.
///
/// This carrier may be assembled by a phase or wire adapter, but it cannot be
/// used as executable Solve IR until [`EventTransactionProgram::checked`]
/// validates and owns every column.
pub struct EventTransactionConstruction {
    pub site: SolvePureCallSite,
    pub inputs: Vec<(ScalarSlot, SolveValueType)>,
    pub targets: Vec<(ScalarSlot, SolveValueType, EventTransactionActivation)>,
    pub producer_owners: Vec<EventTransactionProducerOwner>,
    pub assertions: Vec<SolveEventAction>,
    pub assertion_action_indices: Vec<Vec<usize>>,
    pub statement_count: usize,
    pub clock_owners: Vec<PeriodicClockId>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct EventTransactionProgramWire {
    site: SolvePureCallSite,
    inputs: Vec<EventTransactionInputWire>,
    targets: Vec<EventTransactionTargetWire>,
    producer_owners: Vec<EventTransactionProducerOwner>,
    assertions: Vec<SolveEventAction>,
    assertion_action_indices: Vec<Vec<usize>>,
    statement_count: usize,
    clock_owners: Vec<PeriodicClockId>,
    span: Span,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct EventTransactionInputWire {
    source: ScalarSlot,
    value_type: SolveValueType,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct EventTransactionTargetWire {
    base: ScalarSlot,
    value_type: SolveValueType,
    activation: EventTransactionActivation,
}

impl<'de> Deserialize<'de> for EventTransactionProgram {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let wire = EventTransactionProgramWire::deserialize(deserializer)?;
        let provenance = wire
            .span
            .require_provenance("EventTransactionProgram")
            .map_err(serde::de::Error::custom)?;
        Self::checked(
            EventTransactionConstruction {
                site: wire.site,
                inputs: wire
                    .inputs
                    .into_iter()
                    .map(|input| (input.source, input.value_type))
                    .collect(),
                targets: wire
                    .targets
                    .into_iter()
                    .map(|target| (target.base, target.value_type, target.activation))
                    .collect(),
                producer_owners: wire.producer_owners,
                assertions: wire.assertions,
                assertion_action_indices: wire.assertion_action_indices,
                statement_count: wire.statement_count,
                clock_owners: wire.clock_owners,
            },
            provenance,
        )
        .map_err(serde::de::Error::custom)
    }
}

impl EventTransactionProgram {
    pub fn checked(
        construction: EventTransactionConstruction,
        provenance: ProvenanceSpan,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let span = provenance.span();
        let inputs = construction
            .inputs
            .into_iter()
            .map(|(source, value_type)| EventTransactionInput { source, value_type })
            .collect::<Box<[_]>>();
        let targets = construction
            .targets
            .into_iter()
            .map(|(base, value_type, activation)| EventTransactionTarget {
                base,
                value_type,
                activation,
            })
            .collect::<Box<[_]>>();
        let producer_owners = construction.producer_owners.into_boxed_slice();
        let assertions = construction.assertions.into_boxed_slice();
        let assertion_action_indices = construction
            .assertion_action_indices
            .into_iter()
            .map(Vec::into_boxed_slice)
            .collect::<Box<[_]>>();
        let activations =
            ActivationInputs::checked(&targets, &construction.clock_owners, &inputs, span)?;
        let program = Self {
            activations,
            site: construction.site,
            inputs,
            targets,
            producer_owners,
            assertions,
            assertion_action_indices,
            statement_count: construction.statement_count,
            clock_owners: construction.clock_owners.into_boxed_slice(),
            span,
        };
        validate_event_transaction_interface(&program)?;
        Ok(program)
    }

    #[must_use]
    pub const fn site(&self) -> &SolvePureCallSite {
        &self.site
    }

    #[must_use]
    pub const fn inputs(&self) -> &[EventTransactionInput] {
        &self.inputs
    }

    #[must_use]
    pub const fn targets(&self) -> &[EventTransactionTarget] {
        &self.targets
    }

    /// Row-aligned compiler-issued projection to the B.1b/B.1c producer owner.
    #[must_use]
    pub const fn producer_owners(&self) -> &[EventTransactionProducerOwner] {
        &self.producer_owners
    }

    /// Ordered actions aligned with predicate roles in the assertion suffix.
    #[must_use]
    pub const fn assertions(&self) -> &[SolveEventAction] {
        &self.assertions
    }

    /// Exact event-action output replaced by each predicate suffix lane.
    #[must_use]
    pub const fn assertion_action_indices(&self) -> &[Box<[usize]>] {
        &self.assertion_action_indices
    }

    /// Number of call-scoped assertion predicates returned atomically after
    /// the target tuple.
    #[must_use]
    pub fn assertion_count(&self) -> usize {
        self.assertions.len()
    }

    #[must_use]
    pub const fn statement_count(&self) -> usize {
        self.statement_count
    }

    #[must_use]
    pub const fn clock_owners(&self) -> &[PeriodicClockId] {
        &self.clock_owners
    }

    #[must_use]
    pub const fn is_clock_owned(&self) -> bool {
        !self.clock_owners.is_empty()
    }

    #[must_use]
    pub const fn has_unclocked_region(&self) -> bool {
        self.activations.section
            || self.activations.initial.is_some()
            || self.activations.terminal.is_some()
    }

    #[must_use]
    pub const fn has_section_statements(&self) -> bool {
        self.activations.section
    }

    #[must_use]
    pub const fn initial_parameter_index(&self) -> Option<usize> {
        self.activations.initial
    }

    #[must_use]
    pub const fn terminal_parameter_index(&self) -> Option<usize> {
        self.activations.terminal
    }

    pub(crate) fn validate_activation_layout(
        &self,
        program_index: usize,
        problem: &SolveProblem,
    ) -> Result<(), SolveProblemShapeContractError> {
        let invalid =
            |detail| crate::event_transaction_contract(program_index, detail, self.span());
        let layout = &problem.solve_layout;
        if let Some(index) = self.initial_parameter_index()
            && Some(index) != layout.initial_event_parameter_index
        {
            return Err(invalid(
                "initial activation does not use the initial event parameter",
            ));
        }
        if let Some(index) = self.terminal_parameter_index()
            && Some(index) != layout.terminal_event_parameter_index
        {
            return Err(invalid(
                "terminal activation does not use the terminal event parameter",
            ));
        }
        let parameters = &problem.clocks.activation_parameter_indices;
        for (clock, input) in self
            .clock_owners()
            .iter()
            .zip(&self.inputs[self.activations.periodic.clone()])
        {
            let index = *parameters
                .get(clock.index())
                .ok_or_else(|| invalid("unknown transaction clock"))?;
            if input.source() != crate::scalar_slot_p(index) {
                return Err(invalid(
                    "periodic activation does not use the clock's parameter",
                ));
            }
        }
        Ok(())
    }

    #[must_use]
    pub const fn span(&self) -> Span {
        self.span
    }
}

fn validate_event_transaction_interface(
    program: &EventTransactionProgram,
) -> Result<(), SolveProblemShapeContractError> {
    let EventTransactionProgram {
        site,
        inputs,
        targets,
        producer_owners,
        assertions,
        assertion_action_indices,
        statement_count,
        span,
        ..
    } = program;
    let invalid = |detail| SolveProblemShapeContractError::EventTransactionProgram {
        program_index: 0,
        detail,
        span: Some(*span),
    };
    if *statement_count == 0 || targets.is_empty() {
        return Err(invalid("statement or target catalog is empty"));
    }
    if producer_owners.len() != targets.len() {
        return Err(invalid(
            "producer projections do not cover the complete target tuple",
        ));
    }
    validate_event_transaction_call(site, inputs, targets, assertions, &invalid)?;
    validate_event_transaction_assertions(assertions, assertion_action_indices, program, &invalid)?;
    for input in inputs {
        validate_event_transaction_source(input, &invalid)?;
    }
    validate_event_transaction_targets(targets, &invalid)
}

/// Checked layout of the activation suffix. The wire carries only the
/// target activations and inputs. Construction and replay both derive this
/// index once so dispatch never scans the output tuple at an event.
#[derive(Clone, Debug)]
struct ActivationInputs {
    periodic: std::ops::Range<usize>,
    initial: Option<usize>,
    terminal: Option<usize>,
    section: bool,
}

impl ActivationInputs {
    fn checked(
        targets: &[EventTransactionTarget],
        clocks: &[PeriodicClockId],
        inputs: &[EventTransactionInput],
        span: Span,
    ) -> Result<Self, SolveProblemShapeContractError> {
        let invalid = |detail| crate::event_transaction_contract(0, detail, span);
        let mut periodic = std::collections::BTreeSet::new();
        let mut initial = None;
        let mut terminal = None;
        let mut section = false;
        for target in targets {
            let (slot, parameter) = match target.activation {
                EventTransactionActivation::Unclocked => {
                    section = true;
                    continue;
                }
                EventTransactionActivation::Periodic(clock) => {
                    periodic.insert(clock);
                    continue;
                }
                EventTransactionActivation::Initial { parameter_index } => {
                    (&mut initial, parameter_index)
                }
                EventTransactionActivation::Terminal { parameter_index } => {
                    (&mut terminal, parameter_index)
                }
            };
            if clocks.is_empty() || *slot.get_or_insert(parameter) != parameter {
                return Err(invalid("inconsistent transaction target activation"));
            }
        }
        if periodic.into_iter().ne(clocks.iter().copied()) {
            return Err(invalid(
                "target clocks do not exactly cover the canonical activation-clock set",
            ));
        }
        let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
        let mut tail = inputs.iter().rev();
        for (index, detail) in [
            (terminal, "terminal activation requires its Boolean input"),
            (initial, "initial activation requires its Boolean input"),
        ] {
            if let Some(index) = index
                && !tail.next().is_some_and(|input| {
                    input.source() == crate::scalar_slot_p(index) && input.value_type() == &boolean
                })
            {
                return Err(invalid(detail));
            }
        }
        let end = tail.len();
        let start = end
            .checked_sub(clocks.len())
            .ok_or_else(|| invalid("missing periodic inputs"))?;
        if inputs[start..end]
            .iter()
            .any(|input| input.value_type() != &boolean)
        {
            return Err(invalid(
                "periodic activations require one Boolean input per clock",
            ));
        }
        Ok(Self {
            periodic: start..end,
            initial,
            terminal,
            section,
        })
    }
}
fn validate_event_transaction_call(
    site: &SolvePureCallSite,
    inputs: &[EventTransactionInput],
    targets: &[EventTransactionTarget],
    assertions: &[SolveEventAction],
    invalid: &impl Fn(&'static str) -> SolveProblemShapeContractError,
) -> Result<(), SolveProblemShapeContractError> {
    if site.inputs().len() != inputs.len()
        || site
            .inputs()
            .iter()
            .zip(inputs)
            .any(|(expected, input)| expected != &input.value_type)
    {
        return Err(invalid("typed call inputs do not match storage inputs"));
    }
    if site.outputs().len() < targets.len()
        || site.outputs()[..targets.len()]
            .iter()
            .zip(targets)
            .any(|(output, target)| {
                output.kind() != SolvePureCallOutputKind::Result
                    || output.value_type() != &target.value_type
            })
    {
        return Err(invalid("typed call outputs do not match atomic targets"));
    }
    let suffix = &site.outputs()[targets.len()..];
    if suffix
        .iter()
        .any(|output| output.kind() == SolvePureCallOutputKind::Result)
    {
        return Err(invalid("transaction suffix contains an ordinary result"));
    }
    let predicates = suffix
        .iter()
        .filter(|output| output.kind() == SolvePureCallOutputKind::AssertionPredicate)
        .collect::<Vec<_>>();
    if predicates.len() != assertions.len() {
        return Err(invalid(
            "assertion actions do not cover the checked predicate suffix",
        ));
    }
    for (predicate, action) in predicates.into_iter().zip(assertions) {
        let level = match action.kind {
            SolveEventActionKind::Assert => SolveAssertionLevel::Error,
            SolveEventActionKind::Warning => SolveAssertionLevel::Warning,
            _ => return Err(invalid("transaction assertion action kind is invalid")),
        };
        if predicate.value_type() != &SolveValueType::scalar(SolveScalarType::Boolean)
            || predicate.assertion_level() != Some(level)
        {
            return Err(invalid(
                "transaction predicate type or severity disagrees with its action",
            ));
        }
    }
    Ok(())
}

fn validate_event_transaction_assertions(
    assertions: &[SolveEventAction],
    assertion_action_indices: &[Box<[usize]>],
    program: &EventTransactionProgram,
    invalid: &impl Fn(&'static str) -> SolveProblemShapeContractError,
) -> Result<(), SolveProblemShapeContractError> {
    if assertion_action_indices.len() != assertions.len() {
        return Err(invalid(
            "event-action projections do not cover the predicate suffix",
        ));
    }
    if assertion_action_indices
        .iter()
        .any(|indices| indices.is_empty())
    {
        return Err(invalid(
            "one assertion predicate has no event-action projection",
        ));
    }
    let clock_owners = program.clock_owners();
    let allows_unclocked = program.has_unclocked_region();
    if assertions.iter().any(|action| {
        !matches!(
            action.kind,
            SolveEventActionKind::Assert | SolveEventActionKind::Warning
        ) || (action.clock_owner.is_none() && !allows_unclocked)
            || action
                .clock_owner
                .is_some_and(|clock| clock_owners.binary_search(&clock).is_err())
            || action.span.is_dummy()
    }) {
        return Err(invalid(
            "assertion action kind, clock owner, or provenance is invalid",
        ));
    }
    Ok(())
}

fn validate_event_transaction_source(
    input: &EventTransactionInput,
    invalid: &impl Fn(&'static str) -> SolveProblemShapeContractError,
) -> Result<(), SolveProblemShapeContractError> {
    match input.source {
        ScalarSlot::Y { index, .. } | ScalarSlot::P { index, .. } => {
            index
                .checked_add(input.value_type.scalar_count() as usize)
                .ok_or_else(|| invalid("input storage range overflows"))?;
        }
        ScalarSlot::Time | ScalarSlot::Constant(_) => {
            if input.value_type.scalar_count() != 1 {
                return Err(invalid("time or constant input is not scalar"));
            }
        }
    }
    Ok(())
}

fn validate_event_transaction_targets(
    targets: &[EventTransactionTarget],
    invalid: &impl Fn(&'static str) -> SolveProblemShapeContractError,
) -> Result<(), SolveProblemShapeContractError> {
    let mut ranges = Vec::with_capacity(targets.len());
    for target in targets {
        let (storage, start) = match target.base {
            ScalarSlot::Y { index, .. } => (0_u8, index),
            ScalarSlot::P { index, .. } => (1_u8, index),
            ScalarSlot::Time | ScalarSlot::Constant(_) => {
                return Err(invalid("target is not mutable Y/P storage"));
            }
        };
        let end = start
            .checked_add(target.value_type.scalar_count() as usize)
            .ok_or_else(|| invalid("target storage range overflows"))?;
        if ranges
            .iter()
            .any(|&(other_storage, other_start, other_end)| {
                storage == other_storage && start < other_end && other_start < end
            })
        {
            return Err(invalid("target storage ranges overlap"));
        }
        ranges.push((storage, start, end));
    }
    Ok(())
}
