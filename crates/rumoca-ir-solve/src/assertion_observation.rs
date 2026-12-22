//! Borrowed observation authority for one exact scalar-program invocation.

mod execution_source;
mod parameter_reuse;
mod refresh;
mod retained;
pub use execution_source::{RetainedEventInvocation, RetainedEventProgram, SolveExecutionSource};
pub use parameter_reuse::{ParameterAssertionReceipts, ParameterAssertionReuse};
pub(crate) use refresh::RefreshAssertionDischarge;
pub use retained::{
    RetainedAssertionAction, RetainedAssertionInputError, RetainedAssertionInvocation,
    RetainedAssertionMessagePart, RetainedAssertionResolutionError, RetainedAssertionRoot,
    RetainedAssertionSource, RetainedNativePreparation, RetainedNativeSchedule,
    RetainedNativeScheduleError,
};

use crate::{
    LinearOp, ScalarProgramRegisterFlow, SolveAssertionLevel, SolveEventAction,
    SolveEventActionKind, SolveEventMessagePart, SolvePureCallOwner, SolvePureCallOwnerId,
    SolvePureCallSite, SolvePureCallTable, SolveStringConversionFormat,
    SolveStringConversionSource,
};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::Arc;

/// Construction recipe for only the assertion observations of an issued
/// value owner. It carries no ordinary result projection.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct SolveAssertionObservationSite {
    value_site: Box<SolvePureCallSite>,
    predicates: Arc<[usize]>,
}

impl SolveAssertionObservationSite {
    pub fn new(value_site: SolvePureCallSite) -> Option<Self> {
        let predicates: Vec<_> = value_site
            .outputs()
            .iter()
            .enumerate()
            .filter_map(|(index, output)| output.assertion_level().map(|_| index))
            .collect();
        if predicates.is_empty() {
            return None;
        }
        Some(Self {
            value_site: Box::new(value_site),
            predicates: predicates.into(),
        })
    }

    #[must_use]
    pub fn value_site(&self) -> &SolvePureCallSite {
        &self.value_site
    }
    #[must_use]
    pub fn predicate_outputs(&self) -> &[usize] {
        &self.predicates
    }
    #[must_use]
    pub fn output_scalar_count(&self) -> usize {
        self.predicates.len()
    }

    /// Reconstruct the recipe from the exact model table before admitting it.
    #[must_use]
    pub fn matches_table(&self, table: &SolvePureCallTable) -> bool {
        table.matches_site(&self.value_site)
            && table
                .owner(self.value_site.owner())
                .is_some_and(|owner| owner.assertion_flow().is_some())
            && Self::new((*self.value_site).clone()).as_ref() == Some(self)
    }
}

/// A selector reconstructed from the source-issued message row. Captured
/// selectors read initialized observations; they never execute the row.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AssertionCaptureSelector {
    output: usize,
}

impl AssertionCaptureSelector {
    #[must_use]
    pub const fn output(self) -> usize {
        self.output
    }
}

pub struct CheckedAssertionConversion {
    pub value: AssertionCaptureSelector,
    pub source: SolveStringConversionSource,
    pub minimum_length: Option<AssertionCaptureSelector>,
    pub left_justified: Option<AssertionCaptureSelector>,
    pub significant_digits: Option<AssertionCaptureSelector>,
}

pub enum CheckedAssertionMessagePart<'model> {
    Text(&'model str),
    Conversion(CheckedAssertionConversion),
}

pub struct CheckedAssertionAction<'model> {
    action: &'model SolveEventAction,
    action_index: usize,
    predicate_output: usize,
    message: Box<[CheckedAssertionMessagePart<'model>]>,
}

impl CheckedAssertionAction<'_> {
    #[must_use]
    pub const fn action(&self) -> &SolveEventAction {
        self.action
    }

    #[must_use]
    pub const fn action_index(&self) -> usize {
        self.action_index
    }

    #[must_use]
    pub const fn predicate_output(&self) -> usize {
        self.predicate_output
    }

    #[must_use]
    pub fn message(&self) -> &[CheckedAssertionMessagePart<'_>] {
        &self.message
    }
}

/// Authority borrows all three immutable issuing inventories together.
/// Neither a detached recipe nor a failed-call diagnostic can construct it.
pub struct CheckedAssertionInvocation<'model> {
    table: &'model SolvePureCallTable,
    program: &'model [LinearOp],
    operation: usize,
    owner: &'model SolvePureCallOwner,
    actions: &'model [SolveEventAction],
    projections: Box<[CheckedAssertionAction<'model>]>,
}

/// The register-flow proof of one exact program slice, derived once and held
/// by an owner that outlives every evaluation of the slice. It covers only the
/// slice it was derived from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct AssertionProgramProof {
    start: usize,
    len: usize,
}

impl AssertionProgramProof {
    #[must_use]
    pub fn derive(program: &[LinearOp]) -> Option<Self> {
        ScalarProgramRegisterFlow::derive(program).ok()?;
        Some(Self {
            start: program.as_ptr() as usize,
            len: program.len(),
        })
    }

    fn covers(&self, program: &[LinearOp]) -> bool {
        self.start == program.as_ptr() as usize && self.len == program.len()
    }
}

/// One canonical register-flow proof tied to its exact immutable source slice.
pub(crate) struct CheckedAssertionProgram<'model> {
    program: &'model [LinearOp],
}

impl<'model> CheckedAssertionProgram<'model> {
    pub(crate) fn new(program: &'model [LinearOp]) -> Option<Self> {
        ScalarProgramRegisterFlow::derive(program).ok()?;
        Some(Self { program })
    }

    pub(crate) fn invocation(
        &self,
        table: &'model SolvePureCallTable,
        operation: usize,
        actions: &'model [SolveEventAction],
    ) -> Option<CheckedAssertionInvocation<'model>> {
        self.invocation_among(table, operation, ActionCandidates::Every(actions))
    }

    /// [`Self::invocation`] reading only the actions `index` groups under
    /// each assertion output's owner: the same invocation, without a scan of
    /// every action per call.
    pub(crate) fn indexed_invocation(
        &self,
        table: &'model SolvePureCallTable,
        operation: usize,
        index: &AssertionActionIndex<'model>,
    ) -> Option<CheckedAssertionInvocation<'model>> {
        self.invocation_among(table, operation, ActionCandidates::Indexed(index))
    }

    fn invocation_among(
        &self,
        table: &'model SolvePureCallTable,
        operation: usize,
        candidates: ActionCandidates<'_, 'model>,
    ) -> Option<CheckedAssertionInvocation<'model>> {
        let actions = candidates.actions();
        let program = self.program;
        let site = match program.get(operation)? {
            LinearOp::PureCall { site, .. } => site,
            LinearOp::PureCallObservation { site, .. } if site.matches_table(table) => {
                site.value_site()
            }
            _ => return None,
        };
        if !table.matches_site(site) {
            return None;
        }
        let owner = table.owner(site.owner())?;
        owner.assertion_flow()?;
        let mut projections = Vec::new();
        for (predicate_output, output) in site.outputs().iter().enumerate() {
            let Some(level) = output.assertion_level() else {
                continue;
            };
            let checked = match candidates {
                ActionCandidates::Every(actions) => {
                    checked_actions(actions.iter().enumerate(), site, predicate_output, level)
                }
                ActionCandidates::Indexed(index) => checked_actions(
                    index.candidates(site.owner(), predicate_output),
                    site,
                    predicate_output,
                    level,
                ),
            };
            projections.extend(checked?);
        }
        Some(CheckedAssertionInvocation {
            table,
            program,
            operation,
            owner,
            actions,
            projections: projections.into_boxed_slice(),
        })
    }
}

impl<'model> CheckedAssertionInvocation<'model> {
    /// The invocation of `operation` in the slice `proof` was derived from:
    /// the register flow is not derived again.
    pub fn with_proof(
        proof: &AssertionProgramProof,
        table: &'model SolvePureCallTable,
        program: &'model [LinearOp],
        operation: usize,
        actions: &'model [SolveEventAction],
    ) -> Option<Self> {
        if !proof.covers(program) {
            return None;
        }
        CheckedAssertionProgram { program }.invocation(table, operation, actions)
    }

    pub fn new(
        table: &'model SolvePureCallTable,
        program: &'model [LinearOp],
        operation: usize,
        actions: &'model [SolveEventAction],
    ) -> Option<Self> {
        CheckedAssertionProgram::new(program)?.invocation(table, operation, actions)
    }

    #[must_use]
    pub const fn table(&self) -> &'model SolvePureCallTable {
        self.table
    }
    #[must_use]
    pub const fn program(&self) -> &'model [LinearOp] {
        self.program
    }
    #[must_use]
    pub const fn operation(&self) -> usize {
        self.operation
    }
    #[must_use]
    pub const fn owner(&self) -> &'model SolvePureCallOwner {
        self.owner
    }
    #[must_use]
    pub const fn actions(&self) -> &'model [SolveEventAction] {
        self.actions
    }
    #[must_use]
    pub fn projections(&self) -> &[CheckedAssertionAction<'model>] {
        &self.projections
    }
}

/// Whether operation `operation` of `ops` is an admitted assertion
/// observation: its program's register flow is proved once, into `checked`,
/// and `actions` are grouped once, at the first observation, into its index.
pub(crate) fn admitted_observation<'program, 'model: 'program>(
    table: &'program SolvePureCallTable,
    (actions, index): (
        &'model [SolveEventAction],
        &mut Option<AssertionActionIndex<'model>>,
    ),
    ops: &'program [LinearOp],
    operation: usize,
    checked: &mut Option<CheckedAssertionProgram<'program>>,
) -> bool {
    if checked.is_none() {
        *checked = CheckedAssertionProgram::new(ops);
    }
    let index = index.get_or_insert_with(|| AssertionActionIndex::new(actions));
    checked
        .as_ref()
        .and_then(|program| program.indexed_invocation(table, operation, index))
        .is_some()
}

/// Which event actions an invocation compares with its assertion outputs.
#[derive(Clone, Copy)]
enum ActionCandidates<'index, 'model> {
    /// Every action of the slice, in order.
    Every(&'model [SolveEventAction]),
    /// Only the actions an index groups under the output's owner.
    Indexed(&'index AssertionActionIndex<'model>),
}

impl<'model> ActionCandidates<'_, 'model> {
    const fn actions(self) -> &'model [SolveEventAction] {
        match self {
            Self::Every(actions) => actions,
            Self::Indexed(index) => index.actions,
        }
    }
}

/// The assertion-projected actions of one slice, grouped by the owner and
/// predicate output their projection names, each group in action order.
/// The grouping only narrows which actions are compared: an action whose
/// projection names another owner or output fails the comparison anyway
/// (site equality includes the owner), and each candidate is still compared
/// in full, so an invocation reads exactly the actions a scan would.
pub(crate) struct AssertionActionIndex<'model> {
    actions: &'model [SolveEventAction],
    by_owner_output: HashMap<(SolvePureCallOwnerId, usize), Vec<usize>>,
}

impl<'model> AssertionActionIndex<'model> {
    pub(crate) fn new(actions: &'model [SolveEventAction]) -> Self {
        let mut by_owner_output: HashMap<_, Vec<usize>> = HashMap::new();
        for (index, action) in actions.iter().enumerate() {
            if let Some(recipe) = &action.assertion_projection {
                by_owner_output
                    .entry((recipe.site().owner(), recipe.predicate_output()))
                    .or_default()
                    .push(index);
            }
        }
        Self {
            actions,
            by_owner_output,
        }
    }

    fn candidates(
        &self,
        owner: SolvePureCallOwnerId,
        predicate_output: usize,
    ) -> impl Iterator<Item = (usize, &'model SolveEventAction)> + '_ {
        let actions = self.actions;
        self.by_owner_output
            .get(&(owner, predicate_output))
            .into_iter()
            .flatten()
            .map(move |&index| (index, &actions[index]))
    }
}

fn checked_actions<'model>(
    candidates: impl Iterator<Item = (usize, &'model SolveEventAction)>,
    site: &SolvePureCallSite,
    predicate_output: usize,
    level: SolveAssertionLevel,
) -> Option<Vec<CheckedAssertionAction<'model>>> {
    let projections = candidates
        .filter(|(_, action)| {
            action.assertion_projection.as_ref().is_some_and(|recipe| {
                recipe.predicate_output() == predicate_output && recipe.site() == site
            })
        })
        .map(|(index, action)| check_action(action, index, site, predicate_output, level))
        .collect::<Option<Vec<_>>>()?;
    (!projections.is_empty()).then_some(projections)
}

fn check_action<'model>(
    action: &'model SolveEventAction,
    action_index: usize,
    site: &SolvePureCallSite,
    predicate_output: usize,
    level: SolveAssertionLevel,
) -> Option<CheckedAssertionAction<'model>> {
    let kind = match level {
        SolveAssertionLevel::Error => SolveEventActionKind::Assert,
        SolveAssertionLevel::Warning => SolveEventActionKind::Warning,
    };
    if action.kind != kind {
        return None;
    }
    let message = action
        .message
        .parts
        .iter()
        .map(|part| match part {
            SolveEventMessagePart::Text(text) => Some(CheckedAssertionMessagePart::Text(text)),
            SolveEventMessagePart::Conversion {
                value,
                source,
                format,
            } => {
                let SolveStringConversionFormat::Options {
                    minimum_length,
                    left_justified,
                    significant_digits,
                } = format;
                Some(CheckedAssertionMessagePart::Conversion(
                    CheckedAssertionConversion {
                        value: select_capture(value, site, predicate_output, *source)?,
                        source: *source,
                        minimum_length: select_option(
                            minimum_length.as_deref(),
                            site,
                            predicate_output,
                            SolveStringConversionSource::Integer,
                        )?,
                        left_justified: select_option(
                            left_justified.as_deref(),
                            site,
                            predicate_output,
                            SolveStringConversionSource::Boolean,
                        )?,
                        significant_digits: select_option(
                            significant_digits.as_deref(),
                            site,
                            predicate_output,
                            SolveStringConversionSource::Integer,
                        )?,
                    },
                ))
            }
        })
        .collect::<Option<Vec<_>>>()?;
    Some(CheckedAssertionAction {
        action,
        action_index,
        predicate_output,
        message: message.into_boxed_slice(),
    })
}

fn select_option(
    row: Option<&[LinearOp]>,
    site: &SolvePureCallSite,
    predicate: usize,
    source: SolveStringConversionSource,
) -> Option<Option<AssertionCaptureSelector>> {
    match row {
        Some(row) => Some(Some(select_capture(row, site, predicate, source)?)),
        None => Some(None),
    }
}

fn select_capture(
    row: &[LinearOp],
    site: &SolvePureCallSite,
    predicate: usize,
    source: SolveStringConversionSource,
) -> Option<AssertionCaptureSelector> {
    ScalarProgramRegisterFlow::derive(row).ok()?;
    let LinearOp::StoreOutput { src } = row.last()? else {
        return None;
    };
    let producer = row[..row.len() - 1].iter().rev().find(|op| {
        op.dst_register().is_some_and(|start| {
            *src >= start
                && usize::try_from(*src - start)
                    .ok()
                    .is_some_and(|offset| offset < op.dst_register_count())
        })
    })?;
    match producer {
        LinearOp::PureCall {
            site: message_site,
            dst_start,
            ..
        } if message_site == site => select_output(site, *dst_start, *src, predicate, source),
        _ => None,
    }
}

fn select_output(
    site: &SolvePureCallSite,
    mut offset: u32,
    source_register: u32,
    predicate: usize,
    source: SolveStringConversionSource,
) -> Option<AssertionCaptureSelector> {
    for (output, leaf) in site.outputs().iter().enumerate() {
        if offset == source_register
            && leaf.value_type().scalar_count() == 1
            && leaf.message_predicate_output(output) == Some(predicate)
        {
            let matches = matches!(
                (leaf.value_type().element_type(), source),
                (
                    crate::SolveScalarType::Real { .. },
                    SolveStringConversionSource::Real
                ) | (
                    crate::SolveScalarType::Integer(_),
                    SolveStringConversionSource::Integer
                ) | (
                    crate::SolveScalarType::Boolean,
                    SolveStringConversionSource::Boolean
                )
            );
            return matches.then_some(AssertionCaptureSelector { output });
        }
        offset = offset.checked_add(leaf.value_type().scalar_count())?;
    }
    None
}
